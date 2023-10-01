package just.http.core

import cats.Monad
import cats.syntax.all._
import just.http.core.Request.ToRequest

/** @author Kevin Lee
  * @since 2022-02-27
  */
object Http {
  def run[F[*]: Client: Monad, A: ToRequest, B](a: A)(
    responseHandler: Response => Either[HttpError, B]
  ): F[Either[HttpError, B]] =
    Client[F]
      .run(ToRequest[A].toRequest(a))
      .map(responseHandler)
}
