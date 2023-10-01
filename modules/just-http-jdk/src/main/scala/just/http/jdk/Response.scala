package just.http.jdk

import cats.syntax.all._
import just.http.CrossVersion.JavaConverters._
import just.http.core.Constants.charsets
import just.http.core.{Body, IoUtil, Status}
import just.http.jdk.Connection.HttpConnection

import java.io.{ByteArrayOutputStream, InputStream}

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

  def fromConnectionToResponse(connection: HttpConnection): Either[HttpError, Response] =
    fromConnection(connection)(Response.toResponse)

  def fromConnection[A](connection: HttpConnection)(
    responseHandler: (Status, Headers, InputStream) => A
  ): Either[HttpError, A] = {
    val httpUrlConnection = connection.httpUrlConnection
    val status            = Status(httpUrlConnection.getResponseCode)

    status match {
      case Status(200) =>
        IoUtil.tryWith(httpUrlConnection.getInputStream) { input =>
          val headers =
            httpUrlConnection.getHeaderFields.asScala.toList.map {
              case (k, v) =>
                Response.Header(k -> v.asScala.toList)
            }
          responseHandler(status, Response.Headers(headers), input).asRight
        }

      case Status(statusCode) if statusCode / 100 === 3 =>
        // TODO: finish it
        println(s"""${statusCode.toString}
             |""".stripMargin)
        ???

      case Status(statusCode) =>
        // TODO: finish it
        val error = Option(httpUrlConnection.getErrorStream)
          .fold("") {
            IoUtil.tryWith(_) { input =>
              IoUtil.tryWith(new ByteArrayOutputStream()) { output =>
                IoUtil.transfer(8192, input, output)
                new String(output.toByteArray, charsets.Utf8)
              }
            }
          }
        println(s"""${statusCode.toString}
             |error: $error
             |""".stripMargin)
        ???

    }
  }

}
