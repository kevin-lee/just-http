package just.http.core

/**
 * @author Kevin Lee
 * @since 2022-02-27
 */
trait Client[F[*]] {
  def run(request: Request): F[Response]
}

object Client {
  def apply[F[*]: Client]: Client[F] = implicitly[Client[F]]
}
