package just.http.jdk

import just.http.jdk.ResponseInputStream.ContentLength

import java.io.{FilterInputStream, IOException, InputStream}
import java.util.concurrent.atomic.{AtomicLong, AtomicReference}

/** The body of a response. It remembers each IOException from the connection, so that isFailure can tell it from
  * an IOException that the response handler throws for a different reason, such as a file that it cannot write.
  *
  * Reading the end of the body throws an IOException when the body has fewer bytes than the contentLength,
  * because HttpURLConnection does not report the missing bytes before Java 24 (JDK-8335135). The message is
  * the same as the one in Java 24, and as the one for a cut body with Transfer-Encoding: chunked.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
private[jdk] final class ResponseInputStream(input: InputStream, contentLength: Option[ContentLength])
    extends FilterInputStream(input) {

  private val failures: AtomicReference[List[IOException]] = new AtomicReference(List.empty)

  /** The number of bytes before the next byte to read. */
  private val position: AtomicLong = new AtomicLong(0L)

  private val markedPosition: AtomicLong = new AtomicLong(0L)

  /** It is true only for the same instance that this InputStream threw. */
  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def isFailure(ioException: IOException): Boolean = failures.get.exists(_ eq ioException)

  override def read(): Int = remember {
    val byte = super.read()
    if (byte < 0) failIfCut() else moveForward(1L)
    byte
  }

  // FilterInputStream.read(Array[Byte]) uses this method too.
  override def read(bytes: Array[Byte], offset: Int, length: Int): Int = remember {
    val count = super.read(bytes, offset, length)
    if (count < 0) failIfCut() else moveForward(count.toLong)
    count
  }

  override def skip(n: Long): Long = remember {
    val count = super.skip(n)
    moveForward(count)
    count
  }

  override def mark(readLimit: Int): Unit = {
    super.mark(readLimit)
    markedPosition.set(position.get)
  }

  override def reset(): Unit = {
    super.reset()
    position.set(markedPosition.get)
  }

  override def available(): Int = remember(super.available())

  override def close(): Unit = remember(super.close())

  private def moveForward(count: Long): Unit = {
    val _ = position.addAndGet(count)
  }

  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  private def failIfCut(): Unit =
    if (contentLength.exists(_.value > position.get)) throw new IOException("Premature EOF") else ()

  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  private def remember[A](a: => A): A =
    try {
      a
    } catch {
      case ex: IOException =>
        failures.updateAndGet(ex :: _)
        throw ex
    }

}

private[jdk] object ResponseInputStream {

  /** The number of bytes that the body must have. */
  final case class ContentLength(value: Long) extends AnyVal

}
