package just.http.core

import cats.{Eq, Show}
import cats.syntax.all._
import extras.render.Render
import io.estatico.newtype.macros.newtype

import java.net.URI

/** @author Kevin Lee
  * @since 2022-02-27
  */
final case class Request(uri: URI, method: Request.Method, headers: Request.Headers, params: Request.Params, body: Body)

object Request {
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

  @newtype case class Header(value: (String, String))
  object Header {
    def unapply(header: Header): Option[(String, String)] = header.value.some
  }

  final case class Headers(headers: List[Header])

  object Headers {

    def empty: Headers = Headers(List.empty)

    implicit class HeadersOps(private val headers: Headers) extends AnyVal {

      def +:(header: Header): Headers = headers.copy(header +: headers.headers)

      @SuppressWarnings(Array("org.wartremover.warts.ListAppend"))
      def :+(header: Header): Headers = headers.copy(headers.headers :+ header)

    }
  }

  @newtype case class Param(value: (String, String))
  object Param {
    def unapply(param: Param): Option[(String, String)] = param.value.some
  }

  final case class Params(params: List[Param])
  object Params {
    def empty: Params = Params(List.empty)

    implicit final class ParamsOps(private val params: Params) extends AnyVal {
      def +:(param: Param): Params = params.copy(param +: params.params)

      @SuppressWarnings(Array("org.wartremover.warts.ListAppend"))
      def :+(param: Param): Params = params.copy(params.params :+ param)
    }
  }

}
