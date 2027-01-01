package just.http.core

import just.http.CanClose

import java.io.{InputStream, OutputStream}

/** @author Kevin Lee
  * @since 2019-05-26
  */
object IoUtil {

  /** Opens the resource once, gives it to `f`, and closes it once.
    *
    *   - When opening the resource fails, it throws that error and closes nothing.
    *   - When both `f` and `close` fail, it throws the error from `f` with the error from `close` as suppressed.
    */
  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  def tryWith[A: CanClose, B](a: => A)(f: A => B): B = {
    val resource = a
    val result   =
      try {
        f(resource)
      } catch {
        case ex: Throwable =>
          closeAfterFailure(resource, ex)
          throw ex
      }
    CanClose[A].close(resource)
    result
  }

  /** `addSuppressed` throws `IllegalArgumentException` for the same instance, so that case is skipped. */
  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  private def closeAfterFailure[A: CanClose](resource: A, failure: Throwable): Unit =
    try {
      CanClose[A].close(resource)
    } catch {
      case ex: Throwable =>
        if (ex ne failure) failure.addSuppressed(ex) else ()
    }

  @SuppressWarnings(Array("org.wartremover.warts.Var", "org.wartremover.warts.While"))
  def transfer(bufferSize: Int, inputStream: InputStream, outputStream: OutputStream): Unit = {
    val buff = new Array[Byte](bufferSize)
    var n    = inputStream.read(buff)
    while (n > 0) {
      outputStream.write(buff, 0, n)
      n = inputStream.read(buff)
    }
    ()
  }

}
