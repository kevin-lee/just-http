package just.http.jdk

import cats.syntax.all._
import just.http.CrossVersion
import just.http.core.Body
import just.http.core.Constants.charsets
//import just.http.jdk.{Request => _}
import just.http.core.IoUtil
import just.http.core.Request
import just.http.core.Request.Params
import just.http.jdk.Connection.HttpConnection

import java.io.{DataOutputStream, InputStream}
import java.net.URI

/** @author Kevin Lee
  * @since 2019-05-26
  */
object Http extends CrossVersion {

  /** It returns HttpError.UnsupportedRequestBody and sends nothing when a GET or HEAD request has a body. */
  def request(request: Request): Either[HttpError, Response] = request match {
    case Request(uri, method @ (Request.Method.Get | Request.Method.Head), headers, params, _) =>
      for {
        uriWithParams <- Connection.uriWithParams(uri, params)
        connection    <- Connection.toHttpConnection(uriWithParams)
        _             <- requireNoBody(request)
        _ = Connection.setMethod(connection, method)
        _ = Connection.setRequestHeaders(connection, headers)
        last     <- Redirect.follow(uriWithParams, connection, method, headers)
        response <- Response.fromConnectionToResponse(last)
      } yield response

    case Request(uri, Request.Method.Post, headers, params, body) =>
      processNonGetMethod(uri, NonGetMethod.post, params, headers, body)

    case Request(uri, Request.Method.Put, headers, params, body) =>
      processNonGetMethod(uri, NonGetMethod.put, params, headers, body)

    case Request(uri, Request.Method.Delete, headers, params, body) =>
      processNonGetMethod(uri, NonGetMethod.delete, params, headers, body)
  }

  /** It returns HttpError.IoError when the connection fails, also when the downloadHandler throws the IOException
    * from reading its InputStream. Any other exception that the downloadHandler throws is not an HttpError,
    * so this method throws it as it is.
    *
    * It returns HttpError.UnsupportedRequestBody and sends nothing when a GET request has a body.
    */
  def download[A](request: Request)(
    downloadHandler: (URI, Response.Headers, InputStream) => A
  ): Either[HttpError, A] = request match {
    case Request(uri, Request.Method.Get, headers, params, _) =>
      for {
        uriWithParams <- Connection.uriWithParams(uri, params)
        connection    <- Connection.toHttpConnection(uriWithParams)
        _             <- requireNoBody(request)
        _ = Connection.setMethod(connection, Request.Method.get)
        _ = Connection.setRequestHeaders(connection, headers)
        last <- Redirect.follow(uriWithParams, connection, Request.Method.get, headers)
        r    <- Response.fromSuccessfulConnection(last)((_, headers, input) => downloadHandler(uri, headers, input))
      } yield r

    case Request(uri, Request.Method.Post, headers, params, body) =>
      for {
        connection <- sendNonGetMethod(uri, NonGetMethod.post, params, headers, body)
        r <- Response.fromSuccessfulConnection(connection)((_, headers, input) => downloadHandler(uri, headers, input))
      } yield r

    case request: Request =>
      Left(HttpError.unsupportedMethod(request))

  }

  /** A body has no defined meaning for GET and HEAD, and HttpURLConnection changes a GET with a body to a POST. */
  private def requireNoBody(request: Request): Either[HttpError, Unit] =
    Either.cond(request.body.bytes.isEmpty, (), HttpError.unsupportedRequestBody(request))

  private[Http] sealed trait NonGetMethod

  private[Http] object NonGetMethod {
    case object Post extends NonGetMethod
    case object Put extends NonGetMethod
    case object Delete extends NonGetMethod

    def post: NonGetMethod   = Post
    def put: NonGetMethod    = Put
    def delete: NonGetMethod = Delete

    def toRequestMethod(postOrPut: NonGetMethod): Request.Method = postOrPut match {
      case NonGetMethod.Post => Request.Method.post
      case NonGetMethod.Put => Request.Method.put
      case NonGetMethod.Delete => Request.Method.delete
    }
  }

  private def processNonGetMethod(
    uri: URI,
    method: NonGetMethod,
    params: Params,
    headers: Request.Headers,
    body: Body
  ): Either[HttpError, Response] =
    sendNonGetMethod(uri, method, params, headers, body).flatMap(Response.fromConnectionToResponse)

  private def sendNonGetMethod(
    uri: URI,
    method: NonGetMethod,
    params: Params,
    headers: Request.Headers,
    body: Body
  ): Either[HttpError, HttpConnection] =
    for {
      content    <- toContent(uri, params, headers, body)
      connection <- Connection.toHttpConnection(content.uri)
      _ = Connection.setMethod(connection, NonGetMethod.toRequestMethod(method))
      _ = Connection.setRequestHeaders(
            connection,
            content.headers :+ Request.Header("Content-Length" -> content.body.bytes.length.toString)
          )
      _ = connection.httpUrlConnection.setDoOutput(true)
      _ = connection.httpUrlConnection.setInstanceFollowRedirects(false)
      _ = connection.httpUrlConnection.setUseCaches(false)
      _ <- Connection.catchIoException {
             IoUtil.tryWith(new DataOutputStream(connection.httpUrlConnection.getOutputStream)) { outputStream =>
               outputStream.write(content.body.bytes)
               outputStream.flush()
             }
           }
    } yield connection

  /** What to send for a method that can have a body. The params are already in the uri or in the body. */
  private final case class Content(uri: URI, headers: Request.Headers, body: Body)

  /** The params are the body, as a form, only when the request has no body. Otherwise, they are in the query,
    * as they are for GET, because the body can have any format.
    *
    * A header replaces the one before it with the same name. So a Content-Type before the headers is the default,
    * and one after them replaces the Content-Type of the caller. There is always a default, because
    * HttpURLConnection sends the form Content-Type for a POST and a DELETE without one.
    */
  private def toContent(
    uri: URI,
    params: Params,
    headers: Request.Headers,
    body: Body
  ): Either[HttpError, Content] =
    if (body.bytes.nonEmpty) {
      Connection
        .uriWithParams(uri, params)
        .map(Content(_, Request.Header("Content-Type" -> "application/octet-stream") +: headers, body))
    } else {
      val formContentType = Request.Header("Content-Type" -> "application/x-www-form-urlencoded")
      val form            = Connection.buildParams(params)
      val formHeaders     = if (form.isEmpty) formContentType +: headers else headers :+ formContentType
      Content(uri, formHeaders, Body(form.getBytes(charsets.Utf8))).asRight
    }

  def head(url: String, params: Params): Either[HttpError, Response] =
    headWithHeaders(url, Request.Headers.empty, params)

  def headWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri      <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.head, headers, params, Body.empty))
    } yield response

  def get(url: String, params: Params): Either[HttpError, Response] =
    getWithHeaders(url, Request.Headers.empty, params)

  def getWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri      <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.get, headers, params, Body.empty))
    } yield response

  def post(url: String, params: Params): Either[HttpError, Response] =
    postWithHeaders(url, Request.Headers.empty, params)

  def postWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri      <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.post, headers, params, Body.empty))
    } yield response

  def put(url: String, params: Params): Either[HttpError, Response] =
    putWithHeaders(url, Request.Headers.empty, params)

  def putWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri      <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.put, headers, params, Body.empty))
    } yield response

  def delete(url: String, params: Params): Either[HttpError, Response] =
    deleteWithHeaders(url, Request.Headers.empty, params)

  def deleteWithHeaders(url: String, headers: Request.Headers, params: Params): Either[HttpError, Response] =
    for {
      uri      <- Connection.uri(url)
      response <- request(Request(uri, Request.Method.delete, headers, params, Body.empty))
    } yield response

}
