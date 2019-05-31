package kevinlee.http

import java.io.DataOutputStream
import java.nio.charset.StandardCharsets

import kevinlee.http.Request.Params

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
object Http extends CrossVersion {

  def request(request: Request, params: Params): Either[HttpError, Response] = request match {
    case Request(uri, Request.Method.Get, headers) =>
      for {
        uriWithParams <- Connection.uriWithParams(uri, params)
        connection <- Connection.toHttpConnection(uriWithParams)
        _ = Connection.setMethod(connection, Request.Method.Get)
        _ = Connection.setRequestHeaders(connection, headers)
      } yield Response.fromConnection(connection)

    case Request(uri, Request.Method.Post, headers) =>
      Connection.toHttpConnection(uri).map { connection =>
        Connection.setMethod(connection, Request.Method.Post)
        val byteParams = Request.buildParams(params).getBytes(StandardCharsets.UTF_8)
        val length = byteParams.length
        Connection.setRequestHeaders(
          connection, headers.copy(headers.headers ++
            List(
              "Content-Type" -> "application/x-www-form-urlencoded"
            , "charset" -> "UTF-8"
            , "Content-Length" -> length.toString
            )
          )
        )
        connection.httpUrlConnection.setDoOutput(true)
        connection.httpUrlConnection.setInstanceFollowRedirects(false)
        connection.httpUrlConnection.setUseCaches(false)
        IoUtil.tryWith(new DataOutputStream(connection.httpUrlConnection.getOutputStream)) {
          outputStream =>
            outputStream.write(byteParams)
            outputStream.flush()
          }
        Response.fromConnection(connection)
      }
    case _ =>
      ???
  }

  def get(url: String, params: Params): Either[HttpError, Response] = for {
    uri <- Connection.uri(url)
    response <- request(Request(uri, Request.Method.get, Request.Headers.empty), params)
  } yield response

  def post(url: String, params: Params): Either[HttpError, Response] = for {
    uri <- Connection.uri(url)
    response <- request(Request(uri, Request.Method.post, Request.Headers.empty), params)
  } yield response

}
