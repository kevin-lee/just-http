package just.http.jdk

import cats.syntax.all._
import just.http.core.{Body, Request, Status}

import java.io.IOException
import java.net.{URI, URISyntaxException, URLConnection}
import scala.util.matching.Regex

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

  /** getCause is not the given exception when its text has a user info or a query, because a stack trace shows
    * the message of the cause.
    */
  final case class UriSyntaxError(uri: String, uriSyntaxException: URISyntaxException)
      extends HttpError(HttpError.hideSecretsInCause(uriSyntaxException).some)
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

  /** It shows the user info and the query of a URI as ***, because they can have a password or a token.
    * The fields of the error have the whole URI.
    */
  def render(httpError: HttpError): String = httpError match {
    case UnsupportedUrlConnection(urlConnection) =>
      s"URLConnection is not supported. URLConnection: ${hideSecrets(urlConnection.toString)}"

    case UriSyntaxError(uri, uriSyntaxException) =>
      s"URI syntax error: URI: ${hideSecrets(uri)} - ${hideSecretsInCause(uriSyntaxException).getMessage}"

    case NonAbsoluteUri(uri) =>
      s"URI is not absolute. URI: ${hideSecrets(uri.toString)}"

    case MalformedUrl(uri, message) =>
      s"${hideSecrets(message)}. URL: ${hideSecrets(uri.toString)}"

    case IoError(ioException) =>
      s"IOException: ${messageOrClassName(ioException)}"

    case ServerError(nonFatal) =>
      s"ServerError: ${messageOrClassName(nonFatal)}"

    case UnsupportedMethod(request) =>
      s"${Request.Method.render(request.method)} method is unsupported for this request: ${hideSecrets(request.uri.toString)}"

    case UnsupportedRequestBody(request) =>
      s"${Request.Method.render(request.method)} request cannot have a body. URI: ${hideSecrets(request.uri.toString)}"

    case UnexpectedStatus(status, _, _) =>
      s"Unexpected status: ${status.status.toString}"
  }

  /** The user info is in the authority, which starts with two slashes after the scheme, or at the start of the text
    * when there is no scheme. It ends at the last at sign of the authority.
    */
  private val userInfo: Regex = "(^|:)//[^/?#]*@".r

  private val query: Regex = "\\?[^#]+".r

  /** It uses the text and not the parts of a URI, because an invalid URI has no parts, and a URL can be inside
    * another one or inside a message of Java.
    */
  private def hideSecrets(text: String): String =
    query.replaceAllIn(userInfo.replaceAllIn(text, "$1//***@"), "?***")

  /** The index still refers to the given text. */
  private def hideSecretsInCause(cause: URISyntaxException): URISyntaxException = {
    val input = hideSecrets(cause.getInput)
    if (input === cause.getInput) {
      cause
    } else {
      val causeWithoutSecrets = new URISyntaxException(input, cause.getReason, cause.getIndex)
      causeWithoutSecrets.setStackTrace(cause.getStackTrace)
      causeWithoutSecrets
    }
  }

  /** getMessage is null when the exception has no message. */
  private def messageOrClassName(throwable: Throwable): String =
    Option(throwable.getMessage).getOrElse(throwable.getClass.getName)
}
