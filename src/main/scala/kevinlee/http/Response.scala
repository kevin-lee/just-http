package kevinlee.http

/**
  * @author Kevin Lee
  * @since 2019-04-17
  */
final case class Response(status: Status, headers: Headers, body: Body)
