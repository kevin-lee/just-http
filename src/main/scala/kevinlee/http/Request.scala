package kevinlee.http

/**
  * @author Kevin Lee
  * @since 2019-04-17
  */
final case class Request(url: String, method: Request.Method, headers: Request.Headers)

object Request {

  sealed trait Method

  object Method {
    final case object Get extends Method
    final case object Post extends Method
    final case object Put extends Method
    final case object Delete extends Method
    final case object Head extends Method

    def get: Method = Get
    def post:Method = Post
    def put: Method = Put
    def delete: Method = Delete
    def head: Method = Head

    def render(method: Method): String = method match {
      case Get => "GET"
      case Post => "POST"
      case Put => "PUT"
      case Delete => "DELETE"
      case Head => "HEAD"
    }
  }

  final case class Headers(headers: List[(String, String)])

  object Headers {
    def empty: Headers = Headers(List.empty)
  }
}
