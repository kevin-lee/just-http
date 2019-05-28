package kevinlee.http

import kevinlee.http.Request.Params

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
object Http extends CrossVersion {
  def get(url: String, params: Params): Either[HttpError, Response] = for {
    uri <- Connection.uri(url)
    response <- request(Request(uri, Request.Method.get, Request.Headers.empty), params)
  } yield response

  def request(request: Request, params: Params): Either[HttpError, Response] =
    for {
      uriWithParams <- Connection.uriWithParams(request.uri, params)
      connection <- Connection.toHttpConnection(uriWithParams)
      _ = Connection.setMethod(connection, request.method)
      _ = Connection.setRequestHeaders(connection, request.headers)
    } yield {
      request.method match {
        case Request.Method.Get =>
          Connection.getResponse(connection)

        case _ =>
          ???
      }
    }

}
