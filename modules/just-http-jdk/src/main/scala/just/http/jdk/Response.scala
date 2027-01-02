package just.http.jdk

import cats.syntax.all._
import just.http.CrossVersion.JavaConverters._
import just.http.core.{Body, IoUtil, Request, Status}
import just.http.jdk.Connection.HttpConnection
import just.http.jdk.ResponseInputStream.ContentLength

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
    *
    * The InputStream throws an IOException at the end of a body that is shorter than its Content-Length.
    * So a responseHandler that does not read to the end does not get that error.
    * When the server sends more bytes than the Content-Length, the InputStream ends before the extra bytes.
    *
    * It disconnects the connection after the responseHandler, so that no other request reads the extra bytes as
    * its response. It closes the connection of a response without a body before the responseHandler, because
    * the disconnect has no effect on it.
    */
  def fromConnection[A](connection: HttpConnection)(
    responseHandler: (Status, Headers, InputStream) => A
  ): Either[HttpError, A] = {
    val httpUrlConnection = connection.httpUrlConnection
    for {
      status <- Connection.catchIoException(Status(httpUrlConnection.getResponseCode))
      _ = Connection.closeIdleConnection(httpUrlConnection)
      body   <- Connection.catchIoException(openBody(httpUrlConnection, status))
      result <- handleBody(httpUrlConnection, body) { input =>
                  val headers =
                    httpUrlConnection.getHeaderFields.asScala.toList.map {
                      case (k, v) =>
                        Response.Header(k -> v.asScala.toList)
                    }
                  responseHandler(status, Response.Headers(headers), input)
                }
    } yield result
  }

  /** The disconnect is before the close of the body, because it has no effect after the close. */
  private def handleBody[A](httpUrlConnection: HttpURLConnection, body: ResponseInputStream)(
    f: InputStream => A
  ): Either[HttpError, A] =
    try {
      IoUtil
        .tryWith(body) { input =>
          try f(input)
          finally httpUrlConnection.disconnect()
        }
        .asRight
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
    * The body is then in getErrorStream, which is null when Java has no body for the response, for example
    * when a proxy refuses the tunnel for https. That body is not cut, so its Content-Length is ignored.
    */
  private def openBody(httpUrlConnection: HttpURLConnection, status: Status): ResponseInputStream = {
    val contentLength = findContentLength(httpUrlConnection, status)
    if (status.status >= 400) {
      Option(httpUrlConnection.getErrorStream)
        .fold(new ResponseInputStream(new ByteArrayInputStream(Array.emptyByteArray), none))(
          new ResponseInputStream(_, contentLength)
        )
    } else {
      new ResponseInputStream(httpUrlConnection.getInputStream, contentLength)
    }
  }

  /** The Content-Length is the length of the body only when the response can have a body and has no Transfer-Encoding
    * (RFC 9112, section 6.3). getContentLengthLong is negative when the header is missing or invalid.
    */
  private def findContentLength(httpUrlConnection: HttpURLConnection, status: Status): Option[ContentLength] =
    if (
      httpUrlConnection.getRequestMethod === Request.Method.render(Request.Method.head) ||
      isWithoutBody(status) ||
      Option(httpUrlConnection.getHeaderField("Transfer-Encoding")).isDefined
    ) {
      none
    } else {
      ContentLength(httpUrlConnection.getContentLengthLong).some.filter(_.value >= 0L)
    }

  private def isWithoutBody(status: Status): Boolean =
    status.status / 100 === 1 || status.status === 204 || status.status === 304

}
