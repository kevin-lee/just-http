package kevinlee.http

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
object Http {
  def get(url: String): Either[HttpError, Response] =
    request(Request(url, Request.Method.get, Request.Headers.empty))

  def request(request: Request): Either[HttpError, Response] = request match {
    case Request(url, method, headers) =>
      val httpConnection = Connection.toHttpConnection(url)
      httpConnection match {
        case Right(connection) =>
          Connection.setMethod(connection, method)
          Connection.setRequestHeaders(connection, headers)

          method match {
            case Request.Method.Get =>
              Right(Connection.getResponse(connection))

            case _ =>
              ???
          }
        case Left(error) =>
          Left(error)
      }
  }
}
