package just.http.jdk

import cats.syntax.all._
import just.http.CrossVersion.JavaConverters._
import just.http.core.{Body, IoUtil, Status}
import just.http.jdk.Connection.HttpConnection

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, IOException, InputStream}
import java.net.HttpURLConnection

/** @author Kevin Lee
  * @since 2019-04-17
  */
final case class Response(status: Status, headers: Response.Headers, body: Body)

object Response {

  type Header = just.http.core.Response.Header
  val Header: just.http.core.Response.Header.type = just.http.core.Response.Header

  type Headers = just.http.core.Response.Headers
  val Headers: just.http.core.Response.Headers.type = just.http.core.Response.Headers

  def toResponse(status: Status, headers: Headers, input: InputStream): Response =
    IoUtil.tryWith(new ByteArrayOutputStream()) { output =>
      IoUtil.transfer(8192, input, output)
      Response(
        status,
        headers,
        Body(output.toByteArray)
      )
    }

  /** It returns the Response for any status, so the caller has to check the status. */
  def fromConnectionToResponse(connection: HttpConnection): Either[HttpError, Response] =
    fromConnection(connection)(Response.toResponse)

  /** It calls the responseHandler for any status. The InputStream is empty when the response has no body.
    *
    * It returns HttpError.IoError when the connection fails, also when the responseHandler throws the IOException
    * from reading its InputStream. Any other exception that the responseHandler throws is not an HttpError,
    * so this method throws it as it is.
    */
  def fromConnection[A](connection: HttpConnection)(
    responseHandler: (Status, Headers, InputStream) => A
  ): Either[HttpError, A] = {
    val httpUrlConnection = connection.httpUrlConnection
    for {
      status <- Connection.catchIoException(Status(httpUrlConnection.getResponseCode))
      body   <- Connection.catchIoException(openBody(httpUrlConnection, status))
      result <- handleBody(new ResponseInputStream(body)) { input =>
                  val headers =
                    httpUrlConnection.getHeaderFields.asScala.toList.map {
                      case (k, v) =>
                        Response.Header(k -> v.asScala.toList)
                    }
                  responseHandler(status, Response.Headers(headers), input)
                }
    } yield result
  }

  private def handleBody[A](body: ResponseInputStream)(f: InputStream => A): Either[HttpError, A] =
    try {
      IoUtil.tryWith(body)(f).asRight
    } catch {
      case ex: IOException if body.isFailure(ex) =>
        HttpError.ioError(ex).asLeft
    }

  /** It calls the responseHandler only for the success statuses (2xx).
    * For any other status, it returns HttpError.UnexpectedStatus.
    */
  def fromSuccessfulConnection[A](connection: HttpConnection)(
    responseHandler: (Status, Headers, InputStream) => A
  ): Either[HttpError, A] =
    fromConnection(connection) { (status, headers, input) =>
      if (isSuccess(status)) {
        responseHandler(status, headers, input).asRight[HttpError]
      } else {
        HttpError.unexpectedStatus(status, headers, toResponse(status, headers, input).body).asLeft[A]
      }
    }.flatten

  private def isSuccess(status: Status): Boolean = status.status / 100 === 2

  /** HttpURLConnection.getInputStream throws an IOException for 4xx and 5xx.
    * The body is then in getErrorStream, which is null when the response has no body.
    */
  private def openBody(httpUrlConnection: HttpURLConnection, status: Status): InputStream =
    if (status.status >= 400) {
      Option(httpUrlConnection.getErrorStream).getOrElse(new ByteArrayInputStream(Array.emptyByteArray))
    } else {
      httpUrlConnection.getInputStream
    }

}
