//package just.http.jdk

//import just.http.core.Auth
//import just.http.core.Request.{Headers, Method}
//
//import java.net.{URI, URLEncoder}
//
///** @author Kevin Lee
//  * @since 2019-04-17
//  */
//final case class Request(uri: URI, method: Method, headers: Headers)
//
//object Request {
//
//  type Method = just.http.core.Request.Method
//  val Method: just.http.core.Request.Method.type = just.http.core.Request.Method
//
//  type Header = just.http.core.Request.Header
//  val Header: just.http.core.Request.Header.type = just.http.core.Request.Header
//
//  type Headers = just.http.core.Request.Headers
//  val Headers: just.http.core.Request.Headers.type = just.http.core.Request.Headers
//
//  def get(url: String): Either[HttpError, Request] =
//    Connection.uri(url).map(uri => Request(uri, Method.get, Headers.empty))
//
//  def withAuth(request: Request, auth: Auth): Request =
//    request.copy(headers = request.headers :+ Auth.toHeader(auth))
//
//  final case class Params(params: List[(String, String)]) extends AnyVal
//  object Params {
//    def empty: Params = Params(List.empty)
//  }
//
//  def urlEncodeWithUtf8(keyValuePairs: List[(String, String)]): List[(String, String)] =
//    keyValuePairs.map {
//      case (key, value) =>
//        (
//          URLEncoder.encode(key, "UTF-8").replace("+", "%20"),
//          URLEncoder.encode(value, "UTF-8").replace("+", "%20")
//        )
//    }
//
//  def buildParams(params: Params): String =
//    (for {
//      (encodedName, encodedValue) <- urlEncodeWithUtf8(params.params)
//      if encodedName.nonEmpty
//    } yield s"$encodedName=$encodedValue").mkString("&")
//
//}
