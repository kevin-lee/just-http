package just.http

import java.io.DataOutputStream
import java.net.URI
import java.nio.charset.StandardCharsets

import Request.Params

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
        _ = Connection.setMethod(connection, Request.Method.get)
        _ = Connection.setRequestHeaders(connection, headers)
        response <- Response.fromConnection(connection)
      } yield response

    case Request(uri, Request.Method.Post, headers) =>
      processPostOrPut(uri, PostOrPut.post, params, headers)

    case Request(uri, Request.Method.Put, headers) =>
      processPostOrPut(uri, PostOrPut.put, params, headers)

    case Request(uri, Request.Method.Delete, headers) =>
      processPostOrPut(uri, PostOrPut.delete, params, headers)

    case Request(uri, Request.Method.Head, headers) =>
      for {
        uriWithParams <- Connection.uriWithParams(uri, params)
        connection <- Connection.toHttpConnection(uriWithParams)
        _ = Connection.setMethod(connection, Request.Method.head)
        _ = Connection.setRequestHeaders(connection, headers)
        response <- Response.fromConnection(connection)
      } yield response
  }

  private[this] sealed trait PostOrPut

  private[this] object PostOrPut {
    final case object Post extends PostOrPut
    final case object Put extends PostOrPut
    final case object Delete extends PostOrPut

    def post: PostOrPut = Post
    def put: PostOrPut = Put
    def delete: PostOrPut = Delete

    def toRequestMethod(postOrPut: PostOrPut): Request.Method = postOrPut match {
      case PostOrPut.Post => Request.Method.Post
      case PostOrPut.Put => Request.Method.Put
      case PostOrPut.Delete => Request.Method.Delete
    }
  }

  private def processPostOrPut(
    uri: URI
  , method: PostOrPut
  , params: Params
  , headers: Request.Headers
  ): Either[HttpError, Response] =
    Connection.toHttpConnection(uri).flatMap { connection =>
      Connection.setMethod(connection, PostOrPut.toRequestMethod(method))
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

  def head(url: String, params: Params): Either[HttpError, Response] =
    headWithHeaders(url, Request.Headers.empty, params)

  def headWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.head, headers), params)
    } yield response

  def get(url: String, params: Params): Either[HttpError, Response] =
    getWithHeaders(url, Request.Headers.empty, params)

  def getWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.get, headers), params)
    } yield response

  def post(url: String, params: Params): Either[HttpError, Response] =
    postWithHeaders(url, Request.Headers.empty, params)

  def postWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.post, headers), params)
    } yield response

  def put(url: String, params: Params): Either[HttpError, Response] =
    putWithHeaders(url, Request.Headers.empty, params)

  def putWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.put, headers), params)
    } yield response

  def delete(url: String, params: Params): Either[HttpError, Response] =
    deleteWithHeaders(url, Request.Headers.empty, params)

  def deleteWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.delete, headers), params)
    } yield response

}
