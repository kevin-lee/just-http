package just.http.jdk

import cats.syntax.all._
import just.http.core.{Body, Request, Status}

import java.io.IOException
import java.net.{URI, URISyntaxException, URLConnection}

/** @author Kevin Lee
  * @since 2019-05-26
  */
@SuppressWarnings(Array("org.wartremover.warts.Null"))
sealed abstract class HttpError(cause: Option[Throwable]) extends Exception(cause.orNull) {

  /** It is not a constructor argument of Exception, because the fields of the case classes are not set yet
    * when the constructor of Exception runs.
    */
  override def getMessage: String = HttpError.render(this)
}

object HttpError {
  final case class UnsupportedUrlConnection(urlConnection: URLConnection) extends HttpError(none)
  final case class UriSyntaxError(uri: String, uriSyntaxException: URISyntaxException)
      extends HttpError(uriSyntaxException.some)
  final case class NonAbsoluteUri(uri: URI) extends HttpError(none)
  final case class MalformedUrl(uri: URI, message: String) extends HttpError(none)
  final case class IoError(ioException: IOException) extends HttpError(ioException.some)
  final case class ServerError(nonFatal: Throwable) extends HttpError(nonFatal.some)
  final case class UnsupportedMethod(request: Request) extends HttpError(none)

  /** The request has a body, but its method is GET or HEAD, which cannot have one here. The request is not sent. */
  final case class UnsupportedRequestBody(request: Request) extends HttpError(none)
  final case class UnexpectedStatus(status: Status, headers: Response.Headers, body: Body) extends HttpError(none)

  def unsupportedUrlConnection(urlConnection: URLConnection): HttpError =
    UnsupportedUrlConnection(urlConnection)

  def uriSyntaxError(uri: String, uriSyntaxException: URISyntaxException): HttpError =
    UriSyntaxError(uri, uriSyntaxException)

  def nonAbsoluteUri(uri: URI): HttpError =
    NonAbsoluteUri(uri)

  def malformedUrl(uri: URI, message: String): HttpError =
    MalformedUrl(uri, message)

  def ioError(ioException: IOException): HttpError =
    IoError(ioException)

  def serverError(nonFatal: Throwable): HttpError =
    ServerError(nonFatal)

  def unsupportedMethod(request: Request): HttpError = UnsupportedMethod(request)

  def unsupportedRequestBody(request: Request): HttpError = UnsupportedRequestBody(request)

  def unexpectedStatus(status: Status, headers: Response.Headers, body: Body): HttpError =
    UnexpectedStatus(status, headers, body)

  def render(httpError: HttpError): String = httpError match {
    case UnsupportedUrlConnection(urlConnection) =>
      s"URLConnection is not supported. URLConnection: ${urlConnection.toString}"

    case UriSyntaxError(uri, uriSyntaxException) =>
      s"URI syntax error: URI: $uri - ${uriSyntaxException.getMessage}"

    case NonAbsoluteUri(uri) =>
      s"URI is not absolute. URI: ${uri.toString}"

    case MalformedUrl(uri, message) =>
      s"$message. URL: ${uri.toString}"

    case IoError(ioException) =>
      s"IOException: ${messageOrClassName(ioException)}"

    case ServerError(nonFatal) =>
      s"ServerError: ${messageOrClassName(nonFatal)}"

    case UnsupportedMethod(request) =>
      s"${Request.Method.render(request.method)} method is unsupported for this request: ${request.uri.toString}"

    case UnsupportedRequestBody(request) =>
      s"${Request.Method.render(request.method)} request cannot have a body. URI: ${request.uri.toString}"

    case UnexpectedStatus(status, _, _) =>
      s"Unexpected status: ${status.status.toString}"
  }

  /** getMessage is null when the exception has no message. */
  private def messageOrClassName(throwable: Throwable): String =
    Option(throwable.getMessage).getOrElse(throwable.getClass.getName)
}
