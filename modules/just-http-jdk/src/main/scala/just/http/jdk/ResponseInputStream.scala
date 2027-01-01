package just.http.jdk

import java.io.{FilterInputStream, IOException, InputStream}
import java.util.concurrent.atomic.AtomicReference

/** The body of a response. It remembers each IOException from the connection, so that isFailure can tell it from
  * an IOException that the response handler throws for a different reason, such as a file that it cannot write.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
private[jdk] final class ResponseInputStream(input: InputStream) extends FilterInputStream(input) {

  private val failures: AtomicReference[List[IOException]] = new AtomicReference(List.empty)

  /** It is true only for the same instance that this InputStream threw. */
  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def isFailure(ioException: IOException): Boolean = failures.get.exists(_ eq ioException)

  override def read(): Int = remember(super.read())

  // FilterInputStream.read(Array[Byte]) uses this method too.
  override def read(bytes: Array[Byte], offset: Int, length: Int): Int = remember(super.read(bytes, offset, length))

  override def skip(n: Long): Long = remember(super.skip(n))

  override def available(): Int = remember(super.available())

  override def close(): Unit = remember(super.close())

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
