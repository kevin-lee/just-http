package just.http.core

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._

import java.net.URI

/** @author Kevin Lee
  * @since 2027-01-01
  */
object HttpErrorSpec extends Properties {

  override def tests: List[Test] = List(
    property("test HttpError constructors", testConstructors),
    property("test HttpError message and cause", testMessageAndCause),
    example("test otherHttpException with connection errors", testConnectionErrors),
    example("test otherHttpException with timeout errors", testTimeoutErrors),
    example("test otherHttpException with response errors", testResponseErrors),
    property("test otherHttpException should use the cause of an unknown exception", testNestedCause),
    example("test otherHttpException with an unknown exception without a cause", testUnknownWithoutCause),
    example("test otherHttpException with an unknown exception caused by an Error", testUnknownCausedByError),
  )

  private val request: Request =
    Request(
      URI.create("http://localhost:8000/get"),
      Request.Method.get,
      Request.Headers.empty,
      Request.Params.empty,
      Body.empty
    )

  private def genMethod: Gen[Request.Method] =
    Gen.element1(
      Request.Method.get,
      Request.Method.post,
      Request.Method.put,
      Request.Method.delete,
      Request.Method.head,
    )

  def testConstructors: Property = for {
    message    <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("message")
    statusCode <- Gen.int(Range.linear(100, 599)).log("statusCode")
    body       <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).option.log("body")
  } yield {
    val cause  = new RuntimeException(message)
    val status = Status(statusCode)
    Result.all(
      List(
        HttpError.connectionError(request, cause) ==== HttpError.ConnectionError(request, cause),
        HttpError.timeoutError(request, cause) ==== HttpError.TimeoutError(request, cause),
        HttpError.responseError(request, cause) ==== HttpError.ResponseError(request, cause),
        HttpError.decodingError(request, cause) ==== HttpError.DecodingError(request, cause),
        HttpError.unexpectedStatus(request, status, body) ==== HttpError.UnexpectedStatus(request, status, body),
      )
    )
  }

  def testMessageAndCause: Property = for {
    method <- genMethod.log("method")
    path   <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
  } yield {
    val uri             = s"http://localhost:8000/$path"
    val theRequest      = request.copy(uri = URI.create(uri), method = method)
    val cause           = new RuntimeException("cause")
    val expectedMessage = s"Error when sending: ${method.show} $uri"

    val errorsWithCause   = List(
      HttpError.connectionError(theRequest, cause),
      HttpError.timeoutError(theRequest, cause),
      HttpError.responseError(theRequest, cause),
      HttpError.decodingError(theRequest, cause),
    )
    val errorWithoutCause = HttpError.unexpectedStatus(theRequest, Status(500), none[String])

    Result.all(
      errorsWithCause.flatMap { error =>
        List(
          error.getMessage ==== expectedMessage,
          Option(error.getCause) ==== Some(cause),
        )
      } ++ List(
        errorWithoutCause.getMessage ==== expectedMessage,
        Option(errorWithoutCause.getCause) ==== None,
      )
    )
  }

  private def assertEach(exceptions: List[Exception])(expected: Exception => HttpError): Result =
    Result.all(
      exceptions.map { exception =>
        (HttpError.otherHttpException(request, exception) ==== Some(expected(exception)))
          .log(s"exception: ${exception.getClass.getName}")
      }
    )

  def testConnectionErrors: Result =
    assertEach(
      List(
        new java.net.ConnectException("test"),
        new java.net.UnknownHostException("test"),
        new java.net.MalformedURLException("test"),
        new java.net.NoRouteToHostException("test"),
        new java.net.PortUnreachableException("test"),
        new java.net.ProtocolException("test"),
        new java.net.URISyntaxException("input", "test"),
      )
    )(HttpError.ConnectionError(request, _))

  def testTimeoutErrors: Result =
    assertEach(
      List(
        new java.util.concurrent.TimeoutException("test"),
        new java.net.http.HttpTimeoutException("test"),
        new java.net.http.HttpConnectTimeoutException("test"),
        new java.net.SocketTimeoutException("test"),
      )
    )(HttpError.TimeoutError(request, _))

  def testResponseErrors: Result =
    assertEach(
      List(
        new java.net.UnknownServiceException("test"),
        new java.net.SocketException("test"),
        new java.io.IOException("test"),
      )
    )(HttpError.ResponseError(request, _))

  def testNestedCause: Property = for {
    depth <- Gen.int(Range.linear(1, 10)).log("depth")
  } yield {
    val cause  = new java.net.ConnectException("test")
    val nested =
      List.fill(depth)("nested").foldLeft[Exception](cause)((inner, message) => new Exception(message, inner))
    HttpError.otherHttpException(request, nested) ==== Some(HttpError.ConnectionError(request, cause))
  }

  def testUnknownWithoutCause: Result =
    HttpError.otherHttpException(request, new RuntimeException("test")) ==== None

  def testUnknownCausedByError: Result =
    HttpError.otherHttpException(request, new RuntimeException("test", new LinkageError("error"))) ==== None
}
