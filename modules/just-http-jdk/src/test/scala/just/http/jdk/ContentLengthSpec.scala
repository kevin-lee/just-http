package just.http.jdk

import cats.effect.IO
import cats.syntax.all._
import effectie.instances.ce2.fx.ioFx
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.{Body, FileUtil, Request, Status}

import java.io.{ByteArrayInputStream, InputStream}
import java.net.{HttpURLConnection, URI}

/** These tests compare the Content-Length of a response with the number of bytes in its body.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
object ContentLengthSpec extends Properties {

  override def tests: List[Test] = List(
    property("test Http.request should return IoError when the body is shorter than Content-Length", testRequestCut),
    property("test Http.request should return the body that is as long as Content-Length", testRequestComplete),
    example("test Http.request should return IoError when Content-Length is more than Int.MaxValue", testRequestLong),
    property("test Http.download should return IoError when the body is shorter than Content-Length", testDownloadCut),
    property("test Http.download should return IoError when the body of an error status is cut", testDownloadCutError),
    example("test Download.download should not save a cut file without an error", testDownloadCutFile),
    example("test Http.download should return the value of a handler that does not read to the end", testHandlerStops),
    property("test Http.request with HEAD should ignore Content-Length", testHead),
    example("test Http.request should ignore Content-Length for 204 and 304", testStatusWithoutBody),
    example("test fromConnection should ignore Content-Length for 1xx", testInformational),
    example("test fromConnection should ignore Content-Length when an error has no InputStream", testNoErrorStream),
    example("test Http.request should ignore Content-Length with Transfer-Encoding", testTransferEncoding),
    example("test Http.request should ignore an invalid Content-Length", testInvalidContentLength),
    example("test JdkClient should raise IoError in the effect when the body is cut", testJdkClient),
    property("test fromConnection should find the cut body for each way to read it", testEachRead),
    property("test fromConnection should find the cut body after skip", testSkip),
    property("test fromConnection should find the cut body after mark and reset", testMarkAndReset),
    example("test fromConnection should not fail when the handler reads 0 bytes", testReadNothing),
  )

  private val prematureEof: String = "Premature EOF"

  private val methodsWithBody: List[Request.Method] =
    List(Request.Method.get, Request.Method.post, Request.Method.put, Request.Method.delete)

  private val downloadMethods: List[Request.Method] = List(Request.Method.get, Request.Method.post)

  private def genMethodWithBody: Gen[Request.Method] = Gen.elementUnsafe(methodsWithBody)

  private def genDownloadMethod: Gen[Request.Method] = Gen.elementUnsafe(downloadMethods)

  private def genErrorStatus: Gen[Int] = Gen.element1(302, 400, 401, 404, 500)

  private def genStatus: Gen[Int] = Gen.choice1(Gen.element1(200, 201, 205, 206), genErrorStatus)

  private def genBody: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(0, 100))

  private def genMissing: Gen[Int] = Gen.int(Range.linear(1, 100))

  /** Java uses a different InputStream when the connection is not kept alive. */
  private def genConnectionHeader: Gen[List[String]] = Gen.element1(List.empty[String], List("Connection: close"))

  private def rawResponse(status: Int, headers: List[String], body: String): String =
    s"HTTP/1.1 ${status.toString} Test\r\n${headers.map(header => s"$header\r\n").mkString}\r\n$body"

  private def contentLength(length: Int): String = s"Content-Length: ${length.toString}"

  private def cutResponse(status: Int, headers: List[String], body: String, missing: Int): String =
    rawResponse(status, contentLength(body.length + missing) :: headers, body)

  private def requestTo(uri: URI, method: Request.Method): Request =
    Request(uri, method, Request.Headers.empty, Request.Params.empty, Body.empty)

  private def readBody(input: InputStream): String =
    bodyToString(Response.toResponse(Status(200), Response.Headers.empty, input).body)

  private def bodyToString(body: Body): String = new String(body.bytes, charsets.Utf8)

  private def assertPrematureEof[A](actual: Either[HttpError, A]): Result = actual match {
    case Left(HttpError.IoError(ioException)) =>
      ioException.getMessage ==== prematureEof
    case Left(error) =>
      Result.failure.log(s"IoError was expected but got: ${HttpError.render(error)}")
    case Right(_) =>
      Result.failure.log("IoError was expected but got a Right")
  }

  private def assertRight[A](actual: Either[HttpError, A], expected: A): Result = actual match {
    case Right(value) => value ==== expected
    case Left(error) => Result.failure.log(s"error: ${HttpError.render(error)}")
  }

  private def assertResponse(actual: Either[HttpError, Response], status: Int, body: String): Result =
    assertRight(
      actual.map { case Response(actualStatus, _, actualBody) => (actualStatus, bodyToString(actualBody)) },
      (Status(status), body)
    )

  def testRequestCut: Property =
    for {
      status  <- genStatus.log("status")
      method  <- genMethodWithBody.log("method")
      headers <- genConnectionHeader.log("headers")
      body    <- genBody.log("body")
      missing <- genMissing.log("missing")
    } yield TestServer.withRawServer(cutResponse(status, headers, body, missing)) { uri =>
      assertPrematureEof(Http.request(requestTo(uri, method)))
    }

  def testRequestComplete: Property =
    for {
      status  <- genStatus.log("status")
      method  <- genMethodWithBody.log("method")
      headers <- genConnectionHeader.log("headers")
      body    <- genBody.log("body")
    } yield TestServer.withRawServer(rawResponse(status, contentLength(body.length) :: headers, body)) { uri =>
      assertResponse(Http.request(requestTo(uri, method)), status, body)
    }

  def testRequestLong: Result =
    TestServer.withRawServer(rawResponse(200, List("Content-Length: 5000000000"), "abc")) { uri =>
      assertPrematureEof(Http.request(requestTo(uri, Request.Method.get)))
    }

  def testDownloadCut: Property =
    for {
      method  <- genDownloadMethod.log("method")
      headers <- genConnectionHeader.log("headers")
      body    <- genBody.log("body")
      missing <- genMissing.log("missing")
    } yield TestServer.withRawServer(cutResponse(200, headers, body, missing)) { uri =>
      assertPrematureEof(Http.download(requestTo(uri, method))((_, _, input) => readBody(input)))
    }

  def testDownloadCutError: Property =
    for {
      status  <- genErrorStatus.log("status")
      method  <- genDownloadMethod.log("method")
      body    <- genBody.log("body")
      missing <- genMissing.log("missing")
    } yield TestServer.withRawServer(cutResponse(status, List.empty, body, missing)) { uri =>
      assertPrematureEof(Http.download(requestTo(uri, method))((_, _, _) => "downloaded"))
    }

  def testDownloadCutFile: Result =
    FileUtil.runWithCleanUp("just-http-content-length-") { dir =>
      TestServer.withRawServer(cutResponse(200, List.empty, "abc", 97)) { uri =>
        assertPrematureEof(
          Http.download(requestTo(uri, Request.Method.get)) { (uri, headers, input) =>
            Download.download(Download.FileDownload(dir, "test.txt".some), uri, headers, 32)(input)
          }
        )
      }
    }

  def testHandlerStops: Result =
    Result.all(
      downloadMethods.map { method =>
        TestServer.withRawServer(cutResponse(200, List.empty, "abc", 97)) { uri =>
          Result.all(
            List(
              assertRight(Http.download(requestTo(uri, method))((_, _, input) => input.read()), 'a'.toInt),
              assertRight(Http.download(requestTo(uri, method))((_, _, _) => "not read"), "not read"),
            )
          )
        }
      }
    )

  def testHead: Property =
    for {
      status  <- genStatus.log("status")
      headers <- genConnectionHeader.log("headers")
      missing <- genMissing.log("missing")
    } yield TestServer.withRawServer(cutResponse(status, headers, "", missing)) { uri =>
      assertResponse(Http.request(requestTo(uri, Request.Method.head)), status, "")
    }

  def testStatusWithoutBody: Result =
    Result.all(
      for {
        status <- List(204, 304)
        method <- methodsWithBody
      } yield TestServer.withRawServer(cutResponse(status, List.empty, "", 100)) { uri =>
        assertResponse(Http.request(requestTo(uri, method)), status, "")
      }
    )

  /** A connection for the cases that a server cannot make with each Java version. */
  private def connectionWith(
    status: Int,
    length: Int,
    input: InputStream,
    errorStream: Option[InputStream]
  ): Connection.HttpConnection =
    Connection.httpConnection(
      new HttpURLConnection(URI.create("http://localhost:1/").toURL) {
        override def connect(): Unit                      = ()
        override def disconnect(): Unit                   = ()
        override def usingProxy(): Boolean                = false
        override def getResponseCode: Int                 = status
        override def getInputStream: InputStream          = input
        @SuppressWarnings(Array("org.wartremover.warts.Null"))
        override def getErrorStream: InputStream          = errorStream.orNull
        @SuppressWarnings(Array("org.wartremover.warts.Null"))
        override def getHeaderField(name: String): String =
          if (name.equalsIgnoreCase("Content-Length")) length.toString else super.getHeaderField(name)
      }
    )

  private def inputOf(body: String): InputStream = new ByteArrayInputStream(body.getBytes(charsets.Utf8))

  /** Newer versions of Java return an error for 101, so a server cannot test this. */
  def testInformational: Result =
    Result.all(
      List(100, 101, 199).map { status =>
        assertResponse(
          Response.fromConnectionToResponse(connectionWith(status, 100, inputOf(""), none)),
          status,
          ""
        )
      }
    )

  /** Java has the headers but no InputStream when a proxy refuses the tunnel for https, for example with 407. */
  def testNoErrorStream: Result =
    Result.all(
      List(403, 407, 502).map { status =>
        assertResponse(
          Response.fromConnectionToResponse(connectionWith(status, 100, inputOf(""), none)),
          status,
          ""
        )
      }
    )

  def testTransferEncoding: Result =
    Result.all(
      List("chunked", "Chunked").map { encoding =>
        TestServer.withRawServer(
          rawResponse(
            200,
            List("Content-Length: 100", s"Transfer-Encoding: $encoding"),
            "3\r\nabc\r\n0\r\n\r\n"
          )
        ) { uri =>
          assertResponse(Http.request(requestTo(uri, Request.Method.get)), 200, "abc")
        }
      }
    )

  def testInvalidContentLength: Result =
    Result.all(
      List("", "abc", "-5", "100, 100", "99999999999999999999").map { length =>
        TestServer
          .withRawServer(rawResponse(200, List(s"Content-Length: $length"), "abc")) { uri =>
            assertResponse(Http.request(requestTo(uri, Request.Method.get)), 200, "abc")
          }
          .log(s"Content-Length: $length")
      }
    )

  private def runIo[A](io: IO[A]): Either[HttpError, A] =
    io.attempt.unsafeRunSync().leftMap {
      case error: HttpError => error
      case other => HttpError.serverError(other)
    }

  def testJdkClient: Result =
    TestServer.withRawServer(cutResponse(200, List.empty, "abc", 97)) { uri =>
      val request = requestTo(uri, Request.Method.get)
      Result.all(
        List(
          assertPrematureEof(runIo(JdkClient[IO].run(request))),
          assertPrematureEof(runIo(JdkClient[IO].download(request)((_, _, input) => readBody(input)))),
        )
      )
    }

  /** It uses the given function until the function returns a negative number. */
  private def readToEnd(read: InputStream => Int)(input: InputStream): Unit =
    Iterator.continually(read(input)).takeWhile(_ >= 0).foreach(_ => ())

  /** The handler gets a body that is complete or cut, and it has to fail only for the cut one. */
  private def assertOnlyCutFails(body: String, missing: Int)(handler: InputStream => Unit): Result = {
    def run(length: Int): Either[HttpError, Unit] =
      Response.fromConnection(connectionWith(200, length, inputOf(body), none))((_, _, input) => handler(input))
    Result.all(
      List(
        assertRight(run(body.length), ()).log("complete body"),
        assertPrematureEof(run(body.length + missing)).log("cut body"),
      )
    )
  }

  def testEachRead: Property =
    for {
      body    <- genBody.log("body")
      missing <- genMissing.log("missing")
      size    <- Gen.int(Range.linear(1, 20)).log("size")
    } yield Result.all(
      List[InputStream => Int](
        _.read(),
        _.read(new Array[Byte](size)),
        _.read(new Array[Byte](size + 2), 1, size),
      ).map(read => assertOnlyCutFails(body, missing)(readToEnd(read)))
    )

  def testSkip: Property =
    for {
      body    <- genBody.log("body")
      missing <- genMissing.log("missing")
      skipped <- Gen.int(Range.linear(0, 110)).log("skipped")
    } yield assertOnlyCutFails(body, missing) { input =>
      input.skip(skipped.toLong)
      readToEnd(_.read())(input)
    }

  def testMarkAndReset: Property =
    for {
      body    <- genBody.log("body")
      missing <- genMissing.log("missing")
      before  <- Gen.int(Range.linear(0, 50)).log("before")
      after   <- Gen.int(Range.linear(1, 50)).log("after")
    } yield assertOnlyCutFails(body, missing) { input =>
      input.skip(before.toLong)
      input.mark(body.length)
      input.skip(after.toLong)
      input.reset()
      readToEnd(_.read())(input)
    }

  def testReadNothing: Result =
    assertRight(
      Response.fromConnection(connectionWith(200, 100, inputOf("abc"), none))((_, _, input) =>
        input.read(new Array[Byte](0))
      ),
      0
    )

}
