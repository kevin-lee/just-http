package just.http.jdk

import cats.syntax.all._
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
  * The body ends after contentLength bytes, also when the connection has more, because HttpURLConnection can return
  * the bytes after them (JDK-8393415). Nothing is read from the connection after the last byte of the body.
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
    if (isAtEnd) {
      endOfStream
    } else {
      val byte = super.read()
      if (byte < 0) failIfCut() else moveForward(1L)
      byte
    }
  }

  // FilterInputStream.read(Array[Byte]) uses this method too.
  override def read(bytes: Array[Byte], offset: Int, length: Int): Int = remember {
    if (isAtEnd && length > 0) {
      endOfStream
    } else {
      val count = super.read(bytes, offset, limit(length))
      if (count < 0) failIfCut() else moveForward(count.toLong)
      count
    }
  }

  override def skip(n: Long): Long = remember {
    val count = super.skip(math.min(n, remaining))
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

  override def available(): Int = remember(limit(super.available()))

  override def close(): Unit = remember(super.close())

  private val endOfStream: Int = -1

  /** The number of bytes that the body still has. Without a contentLength, only the connection knows the end. */
  private def remaining: Long = contentLength.fold(Long.MaxValue)(_.value - position.get)

  private def isAtEnd: Boolean = remaining === 0L

  private def limit(count: Int): Int = math.min(count.toLong, remaining).toInt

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

  /** The number of bytes that the body must have. It is not negative. */
  final case class ContentLength(value: Long) extends AnyVal

}
