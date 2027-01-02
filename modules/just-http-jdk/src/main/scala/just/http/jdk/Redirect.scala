package just.http.jdk

import cats.syntax.all._
import just.http.core.{Request, UriSecrets}
import just.http.jdk.Connection.HttpConnection

import java.net.{HttpURLConnection, MalformedURLException, ProtocolException, URI, URL}
import java.nio.ByteBuffer
import java.nio.charset.{CharacterCodingException, Charset, StandardCharsets}
import java.util.Locale
import scala.annotation.tailrec
import scala.util.matching.Regex

/** It follows the redirects of GET and HEAD with the rules of HttpURLConnection, except for the statuses 305 and 308.
  * HttpURLConnection cannot do it, because it sends the non-ASCII characters of a Location as they are
  * in the default encoding of Java, and nothing can change the Location before that.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
private[jdk] object Redirect {

  /** HttpURLConnection does not follow 308, but RFC 9110 (section 15.4.9) defines it as a redirect, so it is followed here
    * as a 307 is.
    *
    * HttpURLConnection uses the Location of a 305 as a proxy, and sends the credentials to it.
    * RFC 9110 deprecates 305 for security reasons, so a 305 is not followed here.
    */
  private val followedStatuses: Set[Int] = Set(300, 301, 302, 303, 307, 308)

  /** The maximum number of requests, which includes the first one. HttpURLConnection uses the same property. */
  private def maxRequests: Int = Integer.getInteger("http.maxRedirects", 20).intValue

  /** A request that is ready to send or already sent, with the headers that the caller set. */
  private final case class Sent(connection: HttpConnection, headers: Request.Headers)

  /** It sends the request of the connection, which must have its method and headers, and follows the redirects.
    * It returns the connection with the last response. That is the given one when it must not follow redirects.
    *
    * The uri is the URI of the request, for the errors.
    */
  def follow(
    uri: URI,
    connection: HttpConnection,
    method: Request.Method,
    headers: Request.Headers
  ): Either[HttpError, HttpConnection] =
    if (connection.httpUrlConnection.getInstanceFollowRedirects) {
      followNext(uri, method, Sent(connection, headers), 1)
    } else {
      connection.asRight
    }

  @tailrec
  private def followNext(
    uri: URI,
    method: Request.Method,
    sent: Sent,
    requestCount: Int
  ): Either[HttpError, HttpConnection] =
    nextRequest(uri, method, sent, requestCount) match {
      case Right(Some(next)) => followNext(uri, method, next, requestCount + 1)
      case Right(None) => sent.connection.asRight
      case Left(error) => error.asLeft
    }

  /** It is None when the response is not a redirect to follow. */
  private def nextRequest(
    uri: URI,
    method: Request.Method,
    sent: Sent,
    requestCount: Int
  ): Either[HttpError, Option[Sent]] = {
    val httpUrlConnection = sent.connection.httpUrlConnection
    httpUrlConnection.setInstanceFollowRedirects(false)
    findRedirectUrl(uri, httpUrlConnection) match {
      case Left(error) =>
        disconnect(httpUrlConnection)
        error.asLeft

      case Right(None) =>
        none.asRight

      case Right(Some(redirectUrl)) =>
        disconnect(httpUrlConnection)
        for {
          _          <- Either.cond(requestCount < maxRequests, (), tooManyRedirects(requestCount))
          connection <- Connection.openHttpConnection(redirectUrl)(invalidHostOrPort(uri, redirectUrl, _))
          headers = headersFor(httpUrlConnection.getURL, redirectUrl, sent.headers)
          _       = Connection.setMethod(connection, method)
          _       = Connection.setRequestHeaders(connection, headers)
        } yield Sent(connection, headers).some
    }
  }

  /** HttpError.render checks only the uri for a misplaced user info, and finds a user info in the message only after two
    * slashes. So when the redirectUrl has a misplaced user info, the message does not have it, and it has no reason,
    * because the port in the reason can be a part of the password.
    */
  private def invalidHostOrPort(uri: URI, redirectUrl: URL, reason: String): HttpError = {
    val url     = redirectUrl.toString
    val message =
      if (UriSecrets.hasMisplacedUserInfo(url)) {
        s"${UriSecrets.misplacedUserInfoReason}, in the redirect to ${UriSecrets.hide(url)}"
      } else {
        s"${UriSecrets.hideInMessage(reason, url)} in the redirect to $url"
      }
    HttpError.malformedUrl(uri, message)
  }

  private def disconnect(httpUrlConnection: HttpURLConnection): Unit = {
    Connection.closeIdleConnection(httpUrlConnection)
    httpUrlConnection.disconnect()
  }

  private def tooManyRedirects(requestCount: Int): HttpError =
    HttpError.ioError(new ProtocolException(s"Server redirected too many times (${requestCount.toString})"))

  private def findRedirectUrl(uri: URI, httpUrlConnection: HttpURLConnection): Either[HttpError, Option[URL]] =
    Connection.catchIoException(findLocation(httpUrlConnection)).flatMap {
      case None =>
        none.asRight

      case Some(location) =>
        val url = httpUrlConnection.getURL
        for {
          locationWithAsciiHost <- withAsciiHost(uri, url, location)
          redirectUrl           <- resolve(url, locationWithAsciiHost)
        } yield redirectUrl
    }

  private def findLocation(httpUrlConnection: HttpURLConnection): Option[String] =
    if (followedStatuses.contains(httpUrlConnection.getResponseCode)) {
      Option(httpUrlConnection.getHeaderField("Location"))
    } else {
      none
    }

  /** HttpURLConnection reads each byte of a header as one character, which is this charset. */
  private val headerCharset: Charset = StandardCharsets.ISO_8859_1

  /** It is None when the bytes are not valid UTF-8. */
  private def decodeUtf8(headerText: String): Option[String] =
    Either
      .catchOnly[CharacterCodingException](
        StandardCharsets.UTF_8.newDecoder().decode(ByteBuffer.wrap(headerText.getBytes(headerCharset))).toString
      )
      .toOption

  private val protocolOfUrl: Regex = "^([A-Za-z][A-Za-z0-9+.-]*):".r

  private def hasDifferentProtocol(url: URL, location: String): Boolean =
    protocolOfUrl.findFirstMatchIn(location).exists(found => !found.group(1).equalsIgnoreCase(url.getProtocol))

  /** It converts a non-ASCII host in the location, which must be in UTF-8, to Punycode.
    * A location with a different protocol does not change, because it is not followed.
    */
  private def withAsciiHost(uri: URI, url: URL, location: String): Either[HttpError, String] =
    if (hasDifferentProtocol(url, location)) {
      location.asRight
    } else {
      Connection
        .withAsciiHost(location)(decodeUtf8)
        .toRight(HttpError.malformedUrl(uri, s"Invalid host in the redirect to ${locationForError(url, location)}"))
    }

  /** A location that starts with // gets the protocol, because HttpError.render hides the user info only in a URL
    * with a protocol. A byte that is not valid UTF-8 becomes a replacement character.
    */
  private def locationForError(url: URL, location: String): String = {
    val decoded = new String(location.getBytes(headerCharset), StandardCharsets.UTF_8)
    if (decoded.startsWith("//")) s"${url.getProtocol}:$decoded" else decoded
  }

  /** It returns None for a URL with a different protocol. It does not use URI, because a Location can have characters
    * that are invalid in a URI, for example a space.
    *
    * The charset of the header encodes the bytes that the server sent, in UTF-8 or in any other encoding.
    *
    * The constructors of URL are deprecated since Java 20, but the alternatives need a valid URI.
    */
  @SuppressWarnings(Array("org.wartremover.warts.JavaNetURLConstructors"))
  private def resolve(url: URL, location: String): Either[HttpError, Option[URL]] = {
    val encodedLocation = Connection.percentEncodeNonAscii(location, headerCharset.name)
    Either
      .catchOnly[MalformedURLException](new URL(encodedLocation))
      .map(_.some.filter(_.getProtocol.equalsIgnoreCase(url.getProtocol)))
      .orElse(Either.catchOnly[MalformedURLException](new URL(url, encodedLocation)).map(_.some))
      .leftMap(invalidLocation(encodedLocation, _))
  }

  /** The message of Java can have a part of the user info, for example Error at index 0 in: "pass" for
    * http://user:pass/word@localhost. A user info always has an at sign after it, so the message is shown only for
    * a location without one. The error does not have the exception of Java, because a stack trace shows its message.
    */
  private def invalidLocation(location: String, exception: MalformedURLException): HttpError = {
    val reason = Option(exception.getMessage)
      .filterNot(_ => location.contains("@"))
      .fold("")(message => s": ${UriSecrets.hideInMessage(message, location)}")
    HttpError.ioError(new MalformedURLException(s"The Location of the redirect is not a valid URL$reason"))
  }

  private val credentialHeaderNames: Set[String] = Set("authorization", "cookie", "cookie2")

  /** A different server must not get the credentials. The Host is the one of the next URL. */
  private[jdk] def headersFor(url: URL, nextUrl: URL, headers: Request.Headers): Request.Headers = {
    val namesToRemove = (if (isSameServer(url, nextUrl)) Set.empty[String] else credentialHeaderNames) + "host"
    Request.Headers(
      headers.headers.filterNot {
        case Request.Header(name, _) => namesToRemove.contains(name.toLowerCase(Locale.ENGLISH))
      }
    )
  }

  /** The protocols are the same here. */
  private def isSameServer(a: URL, b: URL): Boolean =
    a.getHost.equalsIgnoreCase(b.getHost) && portOf(a) === portOf(b)

  private def portOf(url: URL): Int = if (url.getPort < 0) url.getDefaultPort else url.getPort

}
