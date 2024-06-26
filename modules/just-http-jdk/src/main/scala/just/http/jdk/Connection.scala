package just.http.jdk

import java.io.IOException
import java.net._
import javax.net.ssl.HttpsURLConnection
import cats.syntax.all._
import just.http.core.Request
import just.http.core.Request.Params
import just.http.core.Request.Param

import java.util.Locale

/** @author Kevin Lee
  * @since 2019-05-26
  */
object Connection {

  final case class HttpConnection(httpUrlConnection: HttpURLConnection)

  def httpConnection(httpUrlConnection: HttpURLConnection): HttpConnection =
    HttpConnection(httpUrlConnection)

  def httpsConnection(httpsUrlConnection: HttpsURLConnection): HttpConnection =
    HttpConnection(httpsUrlConnection)

  def uri(uri: String): Either[HttpError, URI] =
    try {
      URI.create(uri).asRight
    } catch {
      case ex: URISyntaxException =>
        HttpError.uriSyntaxError(uri, ex).asLeft
    }

  def urlEncodeWithUtf8(params: List[Param]): List[(String, String)] =
    params.map {
      case Param(key, value) =>
        (
          URLEncoder.encode(key, "UTF-8").replace("+", "%20"),
          URLEncoder.encode(value, "UTF-8").replace("+", "%20")
        )
    }
  def buildParams(params: Params): String                            =
    (for {
      (encodedName, encodedValue) <- urlEncodeWithUtf8(params.params)
      if encodedName.nonEmpty
    } yield s"$encodedName=$encodedValue").mkString("&")

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def uriWithParams(uri: URI, params: Params): Either[HttpError, URI] = {
    val query = buildParams(params)
    try {
      new URI(
        uri.getScheme,
        uri.getAuthority,
        uri.getPath,
        query,
        null
      ).asRight
    } catch {
      case ex: URISyntaxException =>
        HttpError
          .uriSyntaxError(
            s"""schema: ${uri.getScheme}
             |authority: ${uri.getAuthority}
             |path: ${uri.getPath}
             |query: $query""".stripMargin,
            ex
          )
          .asLeft
    }
  }

  def toUrl(uri: URI): Either[HttpError, URL] =
    try {
      uri.toURL.asRight
    } catch {
      case _: IllegalArgumentException =>
        HttpError.nonAbsoluteUri(uri).asLeft
      case ex: MalformedURLException =>
        HttpError.malformedUrl(uri, ex.getMessage).asLeft
    }

  def openConnection(url: URL): Either[HttpError, URLConnection] =
    try {
      url.openConnection().asRight
    } catch {
      case ex: IOException =>
        HttpError.ioError(ex).asLeft
    }

  def toHttpConnection(uri: URI): Either[HttpError, HttpConnection] =
    for {
      validUrl      <- toUrl(uri)
      urlConnection <- openConnection(validUrl)
      response      <- urlConnection match {
                         case connection: HttpsURLConnection =>
                           httpsConnection(connection).asRight
                         case connection: HttpURLConnection =>
                           httpConnection(connection).asRight
                         case urlConnection: URLConnection =>
                           HttpError.unsupportedUrlConnection(urlConnection).asLeft
                       }
    } yield response

  def setMethod(connection: HttpConnection, requestMethod: Request.Method): Unit =
    connection.httpUrlConnection.setRequestMethod(Request.Method.render(requestMethod))

  def setRequestHeaders(connection: HttpConnection, headers: Request.Headers): Unit =
    headers.headers.foreach {
      case Request.Header(name, value) if name.nonEmpty =>
        connection.httpUrlConnection.setRequestProperty(name.toLowerCase(Locale.ENGLISH), value)

      case Request.Header(name @ _, value @ _) =>
        ()
    }
}
