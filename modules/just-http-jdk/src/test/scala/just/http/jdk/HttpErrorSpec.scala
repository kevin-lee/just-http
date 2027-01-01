package just.http.jdk

import hedgehog._
import hedgehog.runner._
import just.http.core.{Body, Request, Status}

import java.io.{EOFException, IOException}
import java.net.{URI, URISyntaxException}

/** @author Kevin Lee
  * @since 2027-01-01
  */
object HttpErrorSpec extends Properties {

  override def tests: List[Test] = List(
    example("test UnsupportedUrlConnection", testUnsupportedUrlConnection),
    property("test UriSyntaxError", testUriSyntaxError),
    property("test NonAbsoluteUri", testNonAbsoluteUri),
    property("test MalformedUrl", testMalformedUrl),
    property("test IoError", testIoError),
    property("test ServerError", testServerError),
    example("test UnsupportedMethod", testUnsupportedMethod),
    example("test UnsupportedRequestBody", testUnsupportedRequestBody),
    property("test UnexpectedStatus", testUnexpectedStatus),
    example("test the message when the cause has no message", testCauseWithoutMessage),
    example("test the message when the cause has an empty message", testCauseWithEmptyMessage),
    property("test the message should not have the headers, the params and the body", testMessageWithoutSecrets),
  )

  private def genText: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(1, 20))

  private def assertError(
    actual: HttpError,
    expected: HttpError,
    expectedCause: Option[Throwable],
    expectedRendered: String
  ): Result =
    Result.all(
      List(
        actual ==== expected,
        Option(actual.getCause) ==== expectedCause,
        HttpError.render(actual) ==== expectedRendered,
        actual.getMessage ==== expectedRendered,
      )
    )

  def testUnsupportedUrlConnection: Result = {
    val urlConnection = URI.create("file:///tmp").toURL.openConnection()
    assertError(
      HttpError.unsupportedUrlConnection(urlConnection),
      HttpError.UnsupportedUrlConnection(urlConnection),
      None,
      s"URLConnection is not supported. URLConnection: ${String.valueOf(urlConnection)}"
    )
  }

  def testUriSyntaxError: Property = for {
    uri    <- genText.log("uri")
    reason <- genText.log("reason")
  } yield {
    val cause = new URISyntaxException(uri, reason)
    assertError(
      HttpError.uriSyntaxError(uri, cause),
      HttpError.UriSyntaxError(uri, cause),
      Some(cause),
      s"URI syntax error: URI: $uri - $reason: $uri"
    )
  }

  def testNonAbsoluteUri: Property = for {
    path <- genText.log("path")
  } yield {
    val uri = URI.create(path)
    assertError(
      HttpError.nonAbsoluteUri(uri),
      HttpError.NonAbsoluteUri(uri),
      None,
      s"URI is not absolute. URI: $path"
    )
  }

  def testMalformedUrl: Property = for {
    path    <- genText.log("path")
    message <- genText.log("message")
  } yield {
    val uri = URI.create(path)
    assertError(
      HttpError.malformedUrl(uri, message),
      HttpError.MalformedUrl(uri, message),
      None,
      s"$message. URL: $path"
    )
  }

  def testIoError: Property = for {
    message <- genText.log("message")
  } yield {
    val cause = new IOException(message)
    assertError(HttpError.ioError(cause), HttpError.IoError(cause), Some(cause), s"IOException: $message")
  }

  def testServerError: Property = for {
    message <- genText.log("message")
  } yield {
    val cause = new RuntimeException(message)
    assertError(HttpError.serverError(cause), HttpError.ServerError(cause), Some(cause), s"ServerError: $message")
  }

  def testUnexpectedStatus: Property = for {
    status <- Gen.int(Range.linear(300, 599)).log("status")
  } yield {
    val headers = Response.Headers(List(Response.Header("X-Test" -> List("a"))))
    val bytes   = Array[Byte](1, 2, 3)
    assertError(
      HttpError.unexpectedStatus(Status(status), headers, Body(bytes)),
      HttpError.UnexpectedStatus(Status(status), headers, Body(bytes.clone())),
      None,
      s"Unexpected status: ${status.toString}"
    )
  }

  def testUnsupportedMethod: Result = Result.all(
    List(
      Request.Method.get    -> "GET",
      Request.Method.post   -> "POST",
      Request.Method.put    -> "PUT",
      Request.Method.delete -> "DELETE",
      Request.Method.head   -> "HEAD",
    ).map {
      case (method, name) =>
        val request = Request(
          URI.create("http://localhost:8000/get"),
          method,
          Request.Headers.empty,
          Request.Params.empty,
          Body.empty
        )
        assertError(
          HttpError.unsupportedMethod(request),
          HttpError.UnsupportedMethod(request),
          None,
          s"$name method is unsupported for this request: http://localhost:8000/get"
        )
    }
  )

  def testUnsupportedRequestBody: Result = Result.all(
    List(
      Request.Method.get  -> "GET",
      Request.Method.head -> "HEAD",
    ).map {
      case (method, name) =>
        val request = Request(
          URI.create("http://localhost:8000/get"),
          method,
          Request.Headers.empty,
          Request.Params.empty,
          Body(Array[Byte](1, 2, 3))
        )
        assertError(
          HttpError.unsupportedRequestBody(request),
          HttpError.UnsupportedRequestBody(request),
          None,
          s"$name request cannot have a body. URI: http://localhost:8000/get"
        )
    }
  )

  def testCauseWithoutMessage: Result = Result.all(
    List(
      new IOException()  -> "java.io.IOException",
      new EOFException() -> "java.io.EOFException",
    ).map {
      case (cause, className) =>
        assertError(
          HttpError.ioError(cause),
          HttpError.IoError(cause),
          Some(cause),
          s"IOException: $className"
        )
    } ++ List(
      new RuntimeException()      -> "java.lang.RuntimeException",
      new IllegalStateException() -> "java.lang.IllegalStateException",
    ).map {
      case (cause, className) =>
        assertError(
          HttpError.serverError(cause),
          HttpError.ServerError(cause),
          Some(cause),
          s"ServerError: $className"
        )
    }
  )

  def testCauseWithEmptyMessage: Result = {
    val ioException = new IOException("")
    val nonFatal    = new RuntimeException("")
    Result.all(
      List(
        assertError(
          HttpError.ioError(ioException),
          HttpError.IoError(ioException),
          Some(ioException),
          "IOException: "
        ),
        assertError(
          HttpError.serverError(nonFatal),
          HttpError.ServerError(nonFatal),
          Some(nonFatal),
          "ServerError: "
        ),
      )
    )
  }

  def testMessageWithoutSecrets: Property = for {
    secret <- genText.map(text => s"secret-$text").log("secret")
  } yield {
    val body    = Body(secret.getBytes("UTF-8"))
    val request = Request(
      URI.create("http://localhost:8000/get"),
      Request.Method.put,
      Request.Headers(List(Request.Header("Authorization" -> secret))),
      Request.Params(List(Request.Param("token" -> secret))),
      body
    )
    val headers = Response.Headers(List(Response.Header("Set-Cookie" -> List(secret))))
    Result.all(
      List(
        HttpError.unsupportedMethod(request).getMessage ====
          "PUT method is unsupported for this request: http://localhost:8000/get",
        HttpError.unsupportedRequestBody(request.copy(method = Request.Method.get)).getMessage ====
          "GET request cannot have a body. URI: http://localhost:8000/get",
        HttpError.unexpectedStatus(Status(404), headers, body).getMessage ==== "Unexpected status: 404",
      )
    )
  }
}
