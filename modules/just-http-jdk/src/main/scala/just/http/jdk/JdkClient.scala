package just.http.jdk

import cats.FlatMap
import cats.syntax.all._
import effectie.core.FxCtor
import effectie.syntax.all._
import extras.cats.syntax.all._
import just.http.core
import just.http.core.{Client, Request}
import just.http.jdk.Response.Headers

import java.io.InputStream
import java.net.URI

/** @author Kevin Lee
  * @since 2023-07-01
  */
trait JdkClient[F[*]] extends Client[F] {

  /** It raises an HttpError in F when the request fails. An exception that the downloadHandler throws for
    * a different reason is raised in F as it is.
    */
  def download[A](request: Request)(
    downloadHandler: (URI, Response.Headers, InputStream) => A
  ): F[A]
}
object JdkClient {
  def apply[F[*]: FxCtor: FlatMap]: JdkClient[F] = new JdkClientF[F]

  private final class JdkClientF[F[*]: FxCtor: FlatMap] extends JdkClient[F] {

    override def run(request: core.Request): F[core.Response] =
      effectOf(Http.request(request))
        .innerFoldF(errorOf[F][Response](_))(pureOf(_))
        .map {
          case Response(status, headers, body) =>
            core.Response(status, headers, body)
        }

    override def download[A](request: Request)(downloadHandler: (URI, Headers, InputStream) => A): F[A] =
      effectOf(Http.download(request)(downloadHandler))
        .innerFoldF(errorOf[F][A](_))(pureOf(_))
  }

}
