package just.http.core

import cats.syntax.all._

import scala.annotation.tailrec

/** The message shows the user info and the query of the URI as ***, because they can have a password or a token.
  * The fields of the errors have the whole URI.
  *
  * getCause is not the given cause when that has a user info or a query in its text, or in the text of its causes or
  * suppressed exceptions, because a stack trace shows these texts. Then getCause has the same text and stack trace
  * without the secrets, and it has the type of the given cause only when that is a URISyntaxException. The cause field
  * of the errors has the given cause.
  *
  * When the user info of the URI is written wrongly, for example http://user:pass/word@localhost, a fixed text is in the
  * place of each of these texts, because a message of Java can have a part of the password without the URL.
  *
  * @author Kevin Lee
  * @since 2022-02-27
  */
@SuppressWarnings(Array("org.wartremover.warts.Null"))
abstract class HttpError(request: Request, cause: Option[Throwable])
    extends Exception(
      show"Error when sending: ${request.method} ${UriSecrets.hide(request.uri.toString)}",
      cause.map(CauseWithoutSecrets.hide(_, request.uri.toString)).orNull,
    )

object HttpError {

  final case class ConnectionError(request: Request, cause: Exception) extends HttpError(request, cause.some)

  final case class TimeoutError(request: Request, cause: Exception) extends HttpError(request, cause.some)

  final case class ResponseError(request: Request, cause: Exception) extends HttpError(request, cause.some)

  final case class DecodingError(request: Request, cause: Throwable) extends HttpError(request, cause.some)

  final case class UnexpectedStatus(request: Request, status: Status, body: Option[String])
      extends HttpError(request, none)

  def connectionError(request: Request, cause: Exception): HttpError = ConnectionError(request, cause)

  def timeoutError(request: Request, cause: Exception): HttpError = TimeoutError(request, cause)

  def responseError(request: Request, cause: Exception): HttpError = ResponseError(request, cause)

  def decodingError(request: Request, cause: Throwable): HttpError = DecodingError(request, cause)

  def unexpectedStatus(request: Request, status: Status, body: Option[String]): HttpError =
    UnexpectedStatus(request, status, body)

  @tailrec
  def otherHttpException(request: Request, ex: Exception): Option[HttpError] = ex match {
    case e: java.net.ConnectException => connectionError(request, e).some
    case e: java.net.UnknownHostException => connectionError(request, e).some
    case e: java.net.MalformedURLException => connectionError(request, e).some
    case e: java.net.NoRouteToHostException => connectionError(request, e).some
    case e: java.net.PortUnreachableException => connectionError(request, e).some
    case e: java.net.ProtocolException => connectionError(request, e).some
    case e: java.net.URISyntaxException => connectionError(request, e).some

    case e: java.util.concurrent.TimeoutException => timeoutError(request, e).some
    case e: java.net.http.HttpTimeoutException => timeoutError(request, e).some
    case e: java.net.SocketTimeoutException => timeoutError(request, e).some

    case e: java.net.UnknownServiceException => responseError(request, e).some
    case e: java.net.SocketException => responseError(request, e).some
    case e: java.io.IOException => responseError(request, e).some
    case e =>
      e.getCause match {
        case ex: Exception => otherHttpException(request, ex)
        case _ => none
      }
  }
}
