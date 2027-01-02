package just.http.jdk

import java.io.IOException
import java.net._
import javax.net.ssl.HttpsURLConnection
import cats.syntax.all._
import com.ibm.icu.text.IDNA
import just.http.core.Request
import just.http.core.Request.Params
import just.http.core.Request.Param

import java.util.{EnumSet, Locale, Set => JSet}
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
  private val beforePath: Regex = "^(?:[A-Za-z][A-Za-z0-9+.-]*:)?(?://[^/?#]*)?".r

  private val nonAscii: Regex = "[^\\x00-\\x7F]+".r

  /** It percent-encodes the non-ASCII characters after the authority and changes nothing else.
    * It does not use URI.toASCIIString, because that method also normalizes the characters, so the URI
    * can name a different resource. A host is not encoded, because a name lookup does not decode it.
    */
  private[jdk] def percentEncodeNonAscii(uri: String, charsetName: String): String = {
    val (schemeAndAuthority, rest) = uri.splitAt(beforePath.findPrefixOf(uri).fold(0)(_.length))
    val encoded                    = nonAscii.replaceAllIn(rest, found => URLEncoder.encode(found.matched, charsetName))
    s"$schemeAndAuthority$encoded"
  }

  /** The text before the host, which has the user info, and then the host. The host is empty for an IPv6 address. */
  private val beforeHostAndHost: Regex = "^((?:[A-Za-z][A-Za-z0-9+.-]*:)?//(?:[^/?#]*@)?)([^/?#:\\[]*)".r

  private val invalidHostChar: Regex = "[^A-Za-z0-9._-]".r

  /** It converts a host with the same standard and options as browsers (UTS #46, non-transitional). java.net.IDN uses
    * the standard of 2003, which gives a different host for many characters. For example, it changes faß.de to fass.de.
    *
    * It is lazy, because it loads its data from files, and a host with only ASCII characters does not need it.
    */
  private lazy val browserIdna: IDNA =
    IDNA.getUTS46Instance(IDNA.CHECK_BIDI | IDNA.CHECK_CONTEXTJ | IDNA.NONTRANSITIONAL_TO_ASCII)

  /** Browsers accept a hyphen at each place of a label. */
  private lazy val ignoredIdnaErrors: JSet[IDNA.Error] =
    EnumSet.of(IDNA.Error.LEADING_HYPHEN, IDNA.Error.TRAILING_HYPHEN, IDNA.Error.HYPHEN_3_4)

  /** The conversion changes some characters to ASCII ones that are not valid in a host. For example, a fullwidth slash
    * becomes a slash, so the request would go to a different host. IDNA has an option to check this, but it also
    * refuses an underscore.
    */
  private def toAsciiHost(host: String): Option[String] = {
    val info      = new IDNA.Info
    val asciiHost = browserIdna.nameToASCII(host, new java.lang.StringBuilder, info).toString
    if (ignoredIdnaErrors.containsAll(info.getErrors)) {
      asciiHost.some.filter(invalidHostChar.findFirstIn(_).isEmpty)
    } else {
      none
    }
  }

  /** It converts a host with non-ASCII characters to Punycode, because a name lookup does not do it, and changes
    * nothing else. It uses the text of the URI, because URI.getHost is null for such a host.
    *
    * The decodeHost function gets only a host with non-ASCII characters. It returns the text of the host, or None
    * when it cannot decode it.
    *
    * It is None when the host cannot be decoded or has no valid form in Punycode.
    */
  private[jdk] def withAsciiHost(uri: String)(decodeHost: String => Option[String]): Option[String] =
    beforeHostAndHost
      .findFirstMatchIn(uri)
      .filter(found => nonAscii.findFirstIn(found.group(2)).nonEmpty)
      .fold(uri.some) { found =>
        decodeHost(found.group(2))
          .flatMap(toAsciiHost)
          .map(asciiHost => s"${found.group(1)}$asciiHost${uri.drop(found.end)}")
      }

  /** The host, the path and the query of the URL have only ASCII characters. A name lookup needs the host in Punycode,
    * and HttpURLConnection sends the path and the query as they are in the default encoding of Java.
    *
    * It returns HttpError.MalformedUrl for a non-ASCII host that has no valid form in Punycode. An error has
    * the given URI.
    */
  def toUrl(uri: URI): Either[HttpError, URL] =
    for {
      uriWithAsciiHost <- withAsciiHost(uri.toString)(_.some).toRight(HttpError.malformedUrl(uri, "Invalid host"))
      encodedUri       <- Connection.uri(percentEncodeNonAscii(uriWithAsciiHost, "UTF-8"))
      url              <- encodedUriToUrl(uri, encodedUri)
    } yield url

  /** The uri is the given URI, for the errors. */
  private def encodedUriToUrl(uri: URI, encodedUri: URI): Either[HttpError, URL] =
    try {
      encodedUri.toURL.asRight
    } catch {
      case _: IllegalArgumentException =>
        HttpError.nonAbsoluteUri(uri).asLeft
      case ex: MalformedURLException =>
        HttpError.malformedUrl(uri, ex.getMessage).asLeft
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
  private def validateHostAndPort(url: URL): Either[String, Unit] =
    for {
      _ <- Either.cond(url.getHost.nonEmpty, (), "No host")
      _ <- Either.cond(url.getPort <= MaxPort, (), s"Port out of range: ${url.getPort.toString}")
    } yield ()

  /** An http or https URI without a host or with a port that is out of range is HttpError.MalformedUrl.
    * The URL of the connection does not have the user info of the URI.
    */
  def toHttpConnection(uri: URI): Either[HttpError, HttpConnection] =
    for {
      validUrl   <- toUrl(uri)
      connection <- openHttpConnection(validUrl)(HttpError.malformedUrl(uri, _))
    } yield connection

  /** Java sends a request on a connection that another request used only when both have the same Authenticator. So
    * with its own Authenticator, the request gets a new connection. Else it can get the extra bytes that the server
    * sent after the body of an earlier response, and Java does not find them.
    *
    * When the application has a default Authenticator, it must stay, because it has the credentials and Java keeps
    * them for the next requests. Then only closeIdleConnection and the disconnect in Response.fromConnection prevent
    * the use of the same connection. Another request at the same time can get the connection before them.
    *
    * An HttpURLConnection that is not from Java can refuse an Authenticator.
    */
  private def useNewConnection(httpUrlConnection: HttpURLConnection): Unit =
    if (hasDefaultAuthenticator) {
      ()
    } else {
      Either
        .catchOnly[UnsupportedOperationException](
          // This Authenticator has no credentials, which is the same as no Authenticator.
          httpUrlConnection.setAuthenticator(new Authenticator {})
        )
        .getOrElse(())
    }

  private def hasDefaultAuthenticator: Boolean = Option(Authenticator.getDefault).isDefined

  /** Java refuses this host without a name lookup, because it starts as an IPv6 address but is not one. */
  private val unusableProxy: Proxy = new Proxy(Proxy.Type.HTTP, InetSocketAddress.createUnresolved("[", 1))

  /** It closes the connection of a response without a body when there is a default Authenticator. Without one, no other
    * request uses the connection (see useNewConnection).
    *
    * Java makes such a connection available again when it gets the response, so HttpURLConnection.disconnect has no
    * effect on it. But before Java opens a connection to the same server with a different proxy, it closes
    * the available one that it used last. So this method tries to connect with a proxy that never works, which sends
    * nothing.
    *
    * For a response with a body, it can close an unused connection of other code. Java then opens a new one.
    *
    * It never fails, because the response is fine without it. An HttpURLConnection that is not from Java can refuse
    * a proxy with any exception.
    */
  private[jdk] def closeIdleConnection(httpUrlConnection: HttpURLConnection): Unit =
    if (hasDefaultAuthenticator) {
      Either
        .catchNonFatal {
          val other = httpUrlConnection.getURL.openConnection(unusableProxy)
          useSameSocketFactory(httpUrlConnection, other)
          other.connect()
        }
        .getOrElse(())
    } else {
      ()
    }

  /** For https, Java finds only the connections that have the same SSLSocketFactory. */
  private def useSameSocketFactory(from: URLConnection, to: URLConnection): Unit =
    (from, to) match {
      case (httpsFrom: HttpsURLConnection, httpsTo: HttpsURLConnection) =>
        httpsTo.setSSLSocketFactory(httpsFrom.getSSLSocketFactory)
      case (_, _) =>
        ()
    }

  /** The scheme of a URL, and then its user info with the at sign. */
  private val schemeAndUserInfo: Regex = "^([^:/?#]+://)[^/?#]*@".r

  /** HttpURLConnection sends the URL with its user info to an HTTP proxy, but a request must not have the user info
    * (RFC 9110, section 4.2.4). HttpURLConnection does not use the user info as credentials.
    *
    * The url is the context of the new one, so that the new one has the same URLStreamHandler.
    *
    * The constructors of URL are deprecated since Java 20, but the alternatives need a valid URI, and the Location of
    * a redirect can be invalid as a URI.
    */
  @SuppressWarnings(Array("org.wartremover.warts.JavaNetURLConstructors"))
  private def withoutUserInfo(url: URL): Either[HttpError, URL] = {
    val text = url.toExternalForm
    schemeAndUserInfo.findFirstMatchIn(text).fold(url.asRight[HttpError]) { found =>
      catchIoException(new URL(url, s"${found.group(1)}${text.drop(found.end)}"))
    }
  }

  /** The function gets the reason when the host or the port of the url is invalid. The url is checked with its
    * user info, because without it an invalid URL such as http://a@b@localhost/ would be a valid one.
    *
    * The connection is a new one for each request (see useNewConnection), and its URL has no user info.
    */
  private[jdk] def openHttpConnection(url: URL)(toError: String => HttpError): Either[HttpError, HttpConnection] =
    withoutUserInfo(url)
      .flatMap(openConnection)
      .flatMap {
        case connection: HttpsURLConnection =>
          validateHostAndPort(url).bimap(toError, _ => httpsConnection(connection))
        case connection: HttpURLConnection =>
          validateHostAndPort(url).bimap(toError, _ => httpConnection(connection))
        case urlConnection: URLConnection =>
          HttpError.unsupportedUrlConnection(urlConnection).asLeft
      }
      .map { connection =>
        useNewConnection(connection.httpUrlConnection)
        connection
      }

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
