package just.http.jdk

import java.io.IOException
import java.net._
import javax.net.ssl.HttpsURLConnection
import cats.syntax.all._
import just.http.core.Request
import just.http.core.Request.Params
import just.http.core.Request.Param

import java.util.Locale
import scala.util.matching.Regex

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
      new URI(uri).asRight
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

  /** It adds the params to the end of the query, before the fragment.
    * It uses the text of the URI, because the getters without Raw in their names decode the parts of the URI,
    * and the constructors of URI with more than one parameter encode each % again.
    */
  def uriWithParams(uri: URI, params: Params): Either[HttpError, URI] = {
    val encodedParams = buildParams(params)
    if (encodedParams.isEmpty) {
      uri.asRight
    } else {
      val (beforeFragment, fragment) = uri.toString.span(_ =!= '#')
      val (beforeQuery, query)       = beforeFragment.span(_ =!= '?')

      // The query has its question mark here, and it can have more question marks in it.
      val newQuery = query match {
        case "" | "?" => s"?$encodedParams"
        case _ => s"$query&$encodedParams"
      }
      Connection.uri(s"$beforeQuery$newQuery$fragment")
    }
  }

  /** The scheme and the authority of a URI, which can both be missing. */
  private val beforePath: Regex = "^(?:[^:/?#]+:)?(?://[^/?#]*)?".r

  private val nonAscii: Regex = "[^\\x00-\\x7F]+".r

  /** It percent-encodes the non-ASCII characters after the authority and changes nothing else.
    * It does not use URI.toASCIIString, because that method also normalizes the characters, so the URI
    * can name a different resource. A host is not encoded, because a name lookup does not decode it.
    */
  private def percentEncodeNonAscii(uri: URI): Either[HttpError, URI] = {
    val (schemeAndAuthority, rest) = uri.toString.splitAt(beforePath.findPrefixOf(uri.toString).fold(0)(_.length))
    val encoded                    = nonAscii.replaceAllIn(rest, found => URLEncoder.encode(found.matched, "UTF-8"))
    Connection.uri(s"$schemeAndAuthority$encoded")
  }

  /** The path and the query of the URL have only ASCII characters, because HttpURLConnection sends them as they are
    * in the default encoding of Java. An error has the given URI.
    */
  def toUrl(uri: URI): Either[HttpError, URL] =
    percentEncodeNonAscii(uri).flatMap { encodedUri =>
      try {
        encodedUri.toURL.asRight
      } catch {
        case _: IllegalArgumentException =>
          HttpError.nonAbsoluteUri(uri).asLeft
        case ex: MalformedURLException =>
          HttpError.malformedUrl(uri, ex.getMessage).asLeft
      }
    }

  def openConnection(url: URL): Either[HttpError, URLConnection] =
    catchIoException(url.openConnection())

  private[jdk] def catchIoException[A](a: => A): Either[HttpError, A] =
    try {
      a.asRight
    } catch {
      case ex: IOException =>
        HttpError.ioError(ex).asLeft
    }

  private val MaxPort: Int = 65535

  /** HttpURLConnection checks the host and the port only when it connects, and then it throws
    * IllegalArgumentException, or connects to the local computer when there is a user or a port but no host.
    * It uses the URL, because the host of a URI is null for some valid hosts, for example a_b.
    */
  private def validateHostAndPort(uri: URI, url: URL): Either[HttpError, Unit] =
    for {
      _ <- Either.cond(url.getHost.nonEmpty, (), HttpError.malformedUrl(uri, "No host"))
      _ <- Either.cond(
             url.getPort <= MaxPort,
             (),
             HttpError.malformedUrl(uri, s"Port out of range: ${url.getPort.toString}")
           )
    } yield ()

  /** An http or https URI without a host or with a port that is out of range is HttpError.MalformedUrl. */
  def toHttpConnection(uri: URI): Either[HttpError, HttpConnection] =
    for {
      validUrl      <- toUrl(uri)
      urlConnection <- openConnection(validUrl)
      response      <- urlConnection match {
                         case connection: HttpsURLConnection =>
                           validateHostAndPort(uri, validUrl).as(httpsConnection(connection))
                         case connection: HttpURLConnection =>
                           validateHostAndPort(uri, validUrl).as(httpConnection(connection))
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

      case Request.Header(_, _) =>
        ()
    }
}
