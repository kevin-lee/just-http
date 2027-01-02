package just.http.jdk

import cats.syntax.all._
import just.http.core.Request
import just.http.jdk.Connection.HttpConnection

import java.net.{HttpURLConnection, MalformedURLException, ProtocolException, URI, URL}
import java.util.Locale
import scala.annotation.tailrec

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
    Connection.catchIoException(findRedirectUrl(httpUrlConnection)).flatMap {
      case None =>
        none.asRight

      case Some(redirectUrl) =>
        httpUrlConnection.disconnect()
        for {
          _          <- Either.cond(requestCount < maxRequests, (), tooManyRedirects(requestCount))
          connection <- Connection.openHttpConnection(redirectUrl) { reason =>
                          HttpError.malformedUrl(uri, s"$reason in the redirect to ${redirectUrl.toString}")
                        }
          headers = headersFor(httpUrlConnection.getURL, redirectUrl, sent.headers)
          _       = Connection.setMethod(connection, method)
          _       = Connection.setRequestHeaders(connection, headers)
        } yield Sent(connection, headers).some
    }
  }

  private def tooManyRedirects(requestCount: Int): HttpError =
    HttpError.ioError(new ProtocolException(s"Server redirected too many times (${requestCount.toString})"))

  private def findRedirectUrl(httpUrlConnection: HttpURLConnection): Option[URL] =
    if (followedStatuses.contains(httpUrlConnection.getResponseCode)) {
      Option(httpUrlConnection.getHeaderField("Location")).flatMap(resolve(httpUrlConnection.getURL, _))
    } else {
      none
    }

  /** It returns None for a URL with a different protocol. It does not use URI, because a Location can have characters
    * that are invalid in a URI, for example a space.
    *
    * HttpURLConnection reads each byte of a header as one character, which is ISO-8859-1. So this charset encodes
    * the bytes that the server sent, in UTF-8 or in any other encoding.
    *
    * The constructors of URL are deprecated since Java 20, but the alternatives need a valid URI.
    */
  @SuppressWarnings(Array("org.wartremover.warts.JavaNetURLConstructors"))
  private def resolve(url: URL, location: String): Option[URL] = {
    val encodedLocation = Connection.percentEncodeNonAscii(location, "ISO-8859-1")
    try {
      Option(new URL(encodedLocation)).filter(_.getProtocol.equalsIgnoreCase(url.getProtocol))
    } catch {
      case _: MalformedURLException =>
        new URL(url, encodedLocation).some
    }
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
