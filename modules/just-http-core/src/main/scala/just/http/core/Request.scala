package just.http.core

import cats.{Eq, Show}
import extras.render.Render

import java.net.URI

/** @author Kevin Lee
  * @since 2022-02-27
  */
final case class Request(
  uri: URI,
  method: Request.Method,
  headers: Request.Headers,
  params: Request.Params,
  body: Body
) {

  /** It shows the user info and the query of the URI as ***, because they can have a password or a token. */
  override def toString: String =
    List(
      UriSecrets.hide(String.valueOf(uri)),
      String.valueOf(method),
      String.valueOf(headers),
      String.valueOf(params),
      String.valueOf(body),
    ).mkString("Request(", ",", ")")
}

object Request extends RequestCompat {
  trait ToRequest[A] {
    def toRequest(a: A): Request
  }

  object ToRequest {
    def apply[A: ToRequest]: ToRequest[A] = implicitly[ToRequest[A]]
  }

  sealed trait Method

  object Method {
    case object Get extends Method
    case object Post extends Method
    case object Put extends Method
    case object Delete extends Method
    case object Head extends Method

    def get: Method    = Get
    def post: Method   = Post
    def put: Method    = Put
    def delete: Method = Delete
    def head: Method   = Head

    def render(method: Method): String = method match {
      case Get => "GET"
      case Post => "POST"
      case Put => "PUT"
      case Delete => "DELETE"
      case Head => "HEAD"
    }

    implicit val methodEq: Eq[Method] = Eq.fromUniversalEquals

    implicit val methodRender: Render[Method] = this.render(_)

    implicit val methodShow: Show[Method] = Show.fromToString
  }

  /** toString shows this text instead of a value that can be a secret. */
  private val hiddenValue: String = "***"

  final case class Headers(headers: List[Header]) {

    /** It hides the values of the standard headers that hold credentials. It shows the values of all other headers,
      * also of a custom header with a secret, for example X-Api-Key.
      */
    override def toString: String = s"Headers(${Headers.hideCredentials(headers).toString})"
  }

  object Headers {

    private val credentialHeaderNames: List[String] =
      List("Authorization", "Proxy-Authorization", "Cookie", "Set-Cookie")

    def empty: Headers = Headers(List.empty)

    private def hideCredentials(headers: List[Header]): List[(String, String)] =
      headers.map {
        case Header(name, value) =>
          (name, if (credentialHeaderNames.exists(_.equalsIgnoreCase(name))) hiddenValue else value)
      }

    implicit class HeadersOps(private val headers: Headers) extends AnyVal {

      def +:(header: Header): Headers = headers.copy(header +: headers.headers)

      @SuppressWarnings(Array("org.wartremover.warts.ListAppend"))
      def :+(header: Header): Headers = headers.copy(headers.headers :+ header)

    }
  }

  final case class Params(params: List[Param]) {

    /** It shows only the names, because the value of any param can be a secret. */
    override def toString: String = s"Params(${Params.hideValues(params).toString})"
  }
  object Params {
    def empty: Params = Params(List.empty)

    private def hideValues(params: List[Param]): List[(String, String)] =
      params.map { case Param(name, _) => (name, hiddenValue) }

    implicit final class ParamsOps(private val params: Params) extends AnyVal {
      def +:(param: Param): Params = params.copy(param +: params.params)

      @SuppressWarnings(Array("org.wartremover.warts.ListAppend"))
      def :+(param: Param): Params = params.copy(params.params :+ param)
    }
  }

}
