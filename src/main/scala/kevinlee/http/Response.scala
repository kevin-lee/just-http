package kevinlee.http

import java.io.ByteArrayOutputStream

import kevinlee.http.Connection.HttpConnection

import scala.collection.JavaConverters._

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

  def fromConnection(connection: HttpConnection): Response = {
    val httpUrlConnection = connection.httpUrlConnection
    val status = Status(httpUrlConnection.getResponseCode)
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
        )
      }
    }
  }

}
