package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.{Body, Request, Status}

import java.net.URI
import java.util.Locale

/** These tests use a local server, so that they can set the status, the headers and the body of each response.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
object ResponseSpec extends Properties {

  override def tests: List[Test] = List(
    property("test Http.request should return the Response for any status", testRequestAnyStatus),
    example("test Http.request should return an empty body for the statuses without a body", testRequestNoBody),
    example("test Http.request should return an empty body when an error has no body", testRequestErrorWithoutBody),
    property("test Http.request with HEAD should return the Response for any status", testHeadAnyStatus),
    example("test Http.request should return the redirect that is not followed", testRequestRedirect),
    property("test Http.download should call the handler for any success status", testDownloadSuccess),
    property("test Http.download should return UnexpectedStatus for the other statuses", testDownloadUnexpectedStatus),
    property("test toString of the Response should hide the value of Set-Cookie", testResponseToString),
    property("test toString of the headers in UnexpectedStatus should hide Set-Cookie", testUnexpectedStatusToString),
  )

  private val successStatuses: List[Int] = List(200, 201, 202, 203, 206, 226, 299)
  private val otherStatuses: List[Int]   =
    List(300, 301, 302, 303, 307, 308, 400, 401, 403, 404, 405, 407, 409, 418, 422, 429, 499, 500, 501, 502, 503, 504,
      599)

  private val testHeaderName: String = "X-Test"

  private def genStatus(statuses: List[Int]): Gen[Int] = Gen.elementUnsafe(statuses)

  private def genBody: Gen[String] = Gen.string(Gen.unicode, Range.linear(1, 100))

  private def genHeaderValue: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(1, 20))

  private def genMethodWithBody: Gen[Request.Method] =
    Gen.element1(Request.Method.get, Request.Method.post, Request.Method.put, Request.Method.delete)

  private def genDownloadMethod: Gen[Request.Method] = Gen.element1(Request.Method.get, Request.Method.post)

  /** Run f with the URI of a server that returns the given response for each request. */
  private def withServer[A](status: Int, headers: List[(String, String)], body: String)(f: URI => A): A =
    TestServer.withServer { exchange =>
      val bytes = body.getBytes(charsets.Utf8)
      headers.foreach { case (name, value) => exchange.getResponseHeaders.add(name, value) }
      if (bytes.isEmpty || exchange.getRequestMethod === "HEAD") {
        exchange.sendResponseHeaders(status, -1L)
      } else {
        exchange.sendResponseHeaders(status, bytes.length.toLong)
        exchange.getResponseBody.write(bytes)
      }
    }(f)

  private def requestTo(uri: URI, method: Request.Method): Request =
    Request(uri, method, Request.Headers.empty, Request.Params.empty, Body.empty)

  private def bodyToString(body: Body): String = new String(body.bytes, charsets.Utf8)

  private def assertParts(
    status: Status,
    headers: Response.Headers,
    body: Body
  )(expectedStatus: Int, expectedHeader: (String, String), expectedBody: String): Result = {
    val (name, value) = expectedHeader
    Result.all(
      List(
        status ==== Status(expectedStatus),
        Response.Headers.find(name, headers) ==== Some(List(value)),
        bodyToString(body) ==== expectedBody,
      )
    )
  }

  private def assertResponse(
    actual: Either[HttpError, Response]
  )(expectedStatus: Int, expectedHeader: (String, String), expectedBody: String): Result = actual match {
    case Right(Response(status, headers, body)) =>
      assertParts(status, headers, body)(expectedStatus, expectedHeader, expectedBody)
    case Left(error) =>
      Result.failure.log(s"error: ${HttpError.render(error)}")
  }

  def testRequestAnyStatus: Property =
    for {
      status <- genStatus(successStatuses ++ otherStatuses).log("status")
      method <- genMethodWithBody.log("method")
      header <- genHeaderValue.map(testHeaderName -> _).log("header")
      body   <- genBody.log("body")
    } yield withServer(status, List(header), body) { uri =>
      assertResponse(Http.request(requestTo(uri, method)))(status, header, body)
    }

  def testRequestNoBody: Result = {
    val header = testHeaderName -> "a"
    Result.all(
      for {
        status <- List(204, 205, 304)
        method <- List(Request.Method.get, Request.Method.post, Request.Method.put, Request.Method.delete)
      } yield withServer(status, List(header), "") { uri =>
        assertResponse(Http.request(requestTo(uri, method)))(status, header, "")
      }
    )
  }

  def testRequestErrorWithoutBody: Result = {
    val header = testHeaderName -> "a"
    Result.all(
      for {
        status <- List(400, 404, 500)
        method <- List(Request.Method.get, Request.Method.post, Request.Method.put, Request.Method.delete)
      } yield withServer(status, List(header), "") { uri =>
        assertResponse(Http.request(requestTo(uri, method)))(status, header, "")
      }
    )
  }

  def testHeadAnyStatus: Property =
    for {
      status <- genStatus(successStatuses ++ otherStatuses).log("status")
      header <- genHeaderValue.map(testHeaderName -> _).log("header")
    } yield withServer(status, List(header), "") { uri =>
      assertResponse(Http.request(requestTo(uri, Request.Method.head)))(status, header, "")
    }

  def testRequestRedirect: Result = {
    // Java does not follow a redirect to a different protocol.
    val location = "Location" -> "https://localhost:1/other"
    Result.all(
      for {
        status <- List(301, 302, 303)
        method <- List(Request.Method.get, Request.Method.post, Request.Method.put, Request.Method.delete)
      } yield withServer(status, List(location), "moved") { uri =>
        assertResponse(Http.request(requestTo(uri, method)))(status, location, "moved")
      }
    )
  }

  def testDownloadSuccess: Property =
    for {
      status <- genStatus(successStatuses).log("status")
      method <- genDownloadMethod.log("method")
      header <- genHeaderValue.map(testHeaderName -> _).log("header")
      body   <- genBody.log("body")
    } yield withServer(status, List(header), body) { uri =>
      assertResponse(
        Http.download(requestTo(uri, method))((_, headers, input) =>
          Response.toResponse(Status(status), headers, input)
        )
      )(status, header, body)
    }

  def testDownloadUnexpectedStatus: Property =
    for {
      status <- genStatus(otherStatuses).log("status")
      method <- genDownloadMethod.log("method")
      header <- genHeaderValue.map(testHeaderName -> _).log("header")
      body   <- genBody.log("body")
    } yield withServer(status, List(header), body) { uri =>
      Http.download(requestTo(uri, method))((_, _, _) => "downloaded") match {
        case Left(HttpError.UnexpectedStatus(actualStatus, headers, actualBody)) =>
          assertParts(actualStatus, headers, actualBody)(status, header, body)
        case Left(error) =>
          Result.failure.log(s"UnexpectedStatus was expected but got: ${HttpError.render(error)}")
        case Right(result) =>
          Result.failure.log(s"An error was expected but got: $result")
      }
    }

  /** The prefix makes sure that the secret is not in the text by accident, for example in the Date header. */
  private def genSecret: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(1, 20)).map(secret => s"secret-$secret")

  private def assertHiddenCookie(shown: String, secret: String): Result =
    Result
      .all(
        List(
          Result.assert(shown.toLowerCase(Locale.ENGLISH).contains("(set-cookie,***)")),
          Result.assert(shown.contains("HTTP/1.1")),
          Result.assert(!shown.contains(secret)),
        )
      )
      .log(s"shown: $shown")

  def testResponseToString: Property =
    for {
      status <- genStatus(successStatuses).log("status")
      secret <- genSecret.log("secret")
    } yield withServer(status, List("Set-Cookie" -> s"session=$secret; HttpOnly"), "body") { uri =>
      Http.request(requestTo(uri, Request.Method.get)) match {
        case Right(response) =>
          assertHiddenCookie(String.valueOf(response), secret)
        case Left(error) =>
          Result.failure.log(s"error: ${HttpError.render(error)}")
      }
    }

  def testUnexpectedStatusToString: Property =
    for {
      status <- genStatus(List(400, 401, 403, 404, 500, 503)).log("status")
      secret <- genSecret.log("secret")
    } yield withServer(status, List("Set-Cookie" -> s"session=$secret; HttpOnly"), "body") { uri =>
      Http.download(requestTo(uri, Request.Method.get))((_, _, _) => "downloaded") match {
        case Left(error @ HttpError.UnexpectedStatus(_, headers, _)) =>
          Result.all(
            List(
              assertHiddenCookie(String.valueOf(headers), secret),
              Result.assert(!String.valueOf(error).contains(secret)).log(s"error: ${String.valueOf(error)}"),
            )
          )
        case Left(error) =>
          Result.failure.log(s"UnexpectedStatus was expected but got: ${HttpError.render(error)}")
        case Right(result) =>
          Result.failure.log(s"An error was expected but got: $result")
      }
    }

}
