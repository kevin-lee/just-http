package just.http

import java.io.ByteArrayOutputStream

import Connection.HttpConnection

import CrossVersion.JavaConverters._

import just.fp.syntax._

/**
  * @author Kevin Lee
  * @since 2019-04-17
  */
final case class Response(status: Status, headers: Response.Headers, body: Body)

object Response {
  final case class Headers(headers: List[(String, List[String])])

  object Headers {
    def empty: Headers = Headers(List.empty)
  }

  def fromConnection(connection: HttpConnection): Either[HttpError, Response] = {
    val httpUrlConnection = connection.httpUrlConnection
    val status = Status(httpUrlConnection.getResponseCode)

    status match {
      case Status(200) =>
        IoUtil.tryWith(httpUrlConnection.getInputStream) { input =>
          IoUtil.tryWith(new ByteArrayOutputStream()) { output =>
            IoUtil.transfer(8192, input, output)
            val headers =
              httpUrlConnection.getHeaderFields.asScala.toList.map { case (k, v) =>
                (k, v.asScala.toList)
              }
            Response(
              status
              , Response.Headers(headers)
              , Body(output.toByteArray)
            ).right
          }
        }
      case Status(statusCode) if statusCode / 100 === 3 =>
        // TODO: finish it
        println(
          s"""${statusCode.toString}
             |""".stripMargin)
        ???
      case Status(statusCode) =>
        // TODO: finish it

        val error = IoUtil.tryWith(httpUrlConnection.getErrorStream) { input =>
          IoUtil.tryWith(new ByteArrayOutputStream()) { output =>
            Option(input)
              .foreach(is => IoUtil.transfer(8192, is, output))
            new String(output.toByteArray)
          }
        }
        println(
          s"""${statusCode.toString}
             |error: $error
             |""".stripMargin)
        ???


    }
  }

}
