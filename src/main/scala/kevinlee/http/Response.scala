package kevinlee.http

/**
  * @author Kevin Lee
  * @since 2019-04-17
  */
final case class Response(status: Status, headers: Response.Headers, body: Body)

object Response {
  final case class Headers(headers: List[(String, List[String])])

  object Headers {
    def empty: Headers = Headers(List.empty)
  }

}
