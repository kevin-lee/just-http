package kevinlee.http

/**
  * @author Kevin Lee
  * @since 2019-04-17
  */
final case class Request(url: String, method: HttpMethod, headers: Headers)
