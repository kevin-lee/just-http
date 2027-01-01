package just.http.jdk

import cats.effect.IO
import cats.syntax.all._
import effectie.instances.ce2.fx.ioFx
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.{Body, IoUtil, Request, Status}

import java.io.{ByteArrayInputStream, FileNotFoundException, IOException, InputStream}
import java.net.{ConnectException, HttpURLConnection, ProtocolException, SocketException, URI}

/** These tests use servers that fail in each step: the connection, the status and the body.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
object IoErrorSpec extends Properties {

  override def tests: List[Test] = List(
    example("test Http.request should return IoError when the connection is refused", testRequestRefused),
    example("test Http.download should return IoError when the connection is refused", testDownloadRefused),
    example("test Http.get and the others should return IoError when the connection is refused", testUrlMethodsRefused),
    example("test Http.request should return IoError when the server closes without a response", testRequestNoResponse),
    example(
      "test Http.download should return IoError when the server closes without a response",
      testDownloadNoResponse
    ),
    example("test Http.request should return IoError for an invalid response", testRequestInvalidResponse),
    example("test Http.request should return IoError when Java stops a redirect loop", testRequestRedirectLoop),
    property("test Http.request should return IoError when the body is cut", testRequestCutBody),
    property("test Http.download should return IoError when the body is cut", testDownloadCutBody),
    property("test Http.download should return IoError when the body of an error status is cut", testDownloadCutError),
    example("test Http.download should throw the exception of the handler as it is", testDownloadHandlerException),
    example("test Http.download should return the value of a handler that handles the error", testDownloadHandled),
    example("test fromConnection should return IoError for any method of the body that fails", testAnyBodyMethod),
    example(
      "test fromConnection should return the first IoError when closing the body fails too",
      testReadAndCloseFail
    ),
    example("test fromConnection should return IoError when only closing the body fails", testCloseFails),
    example(
      "test fromConnection should throw the exception of the handler when closing fails too",
      testHandlerAndClose
    ),
    example("test JdkClient.run should raise IoError in the effect", testJdkClientRun),
    example("test JdkClient.download should raise IoError in the effect", testJdkClientDownload),
    example("test JdkClient.download should raise the exception of the handler in the effect", testJdkClientHandler),
  )

  // Nothing listens on port 1.
  private val refusedUrl: String = "http://localhost:1/"

  private val allMethods: List[Request.Method] =
    List(Request.Method.get, Request.Method.head, Request.Method.post, Request.Method.put, Request.Method.delete)

  private val downloadMethods: List[Request.Method] = List(Request.Method.get, Request.Method.post)

  private def genMethodWithBody: Gen[Request.Method] =
    Gen.element1(Request.Method.get, Request.Method.post, Request.Method.put, Request.Method.delete)

  private def genDownloadMethod: Gen[Request.Method] = Gen.element1(Request.Method.get, Request.Method.post)

  private def genStatus: Gen[Int] = Gen.element1(200, 201, 302, 400, 404, 500)

  private def genErrorStatus: Gen[Int] = Gen.element1(302, 400, 404, 500)

  private def genBody: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(1, 100))

  /** The chunk has fewer bytes than its size says, and the last chunk is missing. */
  private def cutResponse(status: Int, body: String): String =
    s"HTTP/1.1 ${status.toString} Test\r\nTransfer-Encoding: chunked\r\n\r\nfff\r\n$body"

  private def requestTo(uri: URI, method: Request.Method): Request =
    Request(uri, method, Request.Headers.empty, Request.Params.empty, Body.empty)

  private def readBody(input: InputStream): String =
    new String(Response.toResponse(Status(200), Response.Headers.empty, input).body.bytes, charsets.Utf8)

  private def assertIoError[A](actual: => Either[HttpError, A])(assertion: IOException => Result): Result =
    Either.catchNonFatal(actual) match {
      case Right(Left(HttpError.IoError(ioException))) =>
        assertion(ioException)
      case Right(Left(error)) =>
        Result.failure.log(s"IoError was expected but got: ${HttpError.render(error)}")
      case Right(Right(_)) =>
        Result.failure.log("IoError was expected but got a Right")
      case Left(thrown) =>
        Result.failure.log(s"IoError was expected but it threw: ${thrown.toString}")
    }

  private def assertRefused(ioException: IOException): Result = ioException match {
    case _: ConnectException => Result.success
    case other => Result.failure.log(s"ConnectException was expected but got: ${other.toString}")
  }

  private def assertNoResponse(ioException: IOException): Result = ioException match {
    case _: SocketException => Result.success
    case other => Result.failure.log(s"SocketException was expected but got: ${other.toString}")
  }

  /** Exceptions have no equals, so this is true only for the same instance. */
  private def assertSame(actual: Throwable, expected: Throwable): Result = actual ==== expected

  private def assertThrown[A](actual: => A)(expected: Throwable): Result =
    Either.catchNonFatal(actual) match {
      case Left(thrown) => assertSame(thrown, expected)
      case Right(_) => Result.failure.log(s"${expected.toString} was expected but nothing was thrown")
    }

  def testRequestRefused: Result =
    Result.all(
      allMethods.map { method =>
        assertIoError(Http.request(requestTo(URI.create(refusedUrl), method)))(assertRefused)
      }
    )

  def testDownloadRefused: Result =
    Result.all(
      downloadMethods.map { method =>
        assertIoError(
          Http.download(requestTo(URI.create(refusedUrl), method))((_, _, _) => "downloaded")
        )(assertRefused)
      }
    )

  def testUrlMethodsRefused: Result = {
    val params = Request.Params.empty
    Result.all(
      List(
        assertIoError(Http.get(refusedUrl, params))(assertRefused),
        assertIoError(Http.head(refusedUrl, params))(assertRefused),
        assertIoError(Http.post(refusedUrl, params))(assertRefused),
        assertIoError(Http.put(refusedUrl, params))(assertRefused),
        assertIoError(Http.delete(refusedUrl, params))(assertRefused),
      )
    )
  }

  def testRequestNoResponse: Result =
    Result.all(
      allMethods.map { method =>
        TestServer.withRawServer("") { uri =>
          assertIoError(Http.request(requestTo(uri, method)))(assertNoResponse)
        }
      }
    )

  def testDownloadNoResponse: Result =
    Result.all(
      downloadMethods.map { method =>
        TestServer.withRawServer("") { uri =>
          assertIoError(Http.download(requestTo(uri, method))((_, _, _) => "downloaded"))(assertNoResponse)
        }
      }
    )

  def testRequestInvalidResponse: Result =
    TestServer.withRawServer("This is not HTTP\r\n\r\n") { uri =>
      assertIoError(Http.request(requestTo(uri, Request.Method.get)))(_.getMessage ==== "Invalid Http response")
    }

  def testRequestRedirectLoop: Result =
    TestServer.withRawServer("HTTP/1.1 302 Found\r\nLocation: /\r\nContent-Length: 0\r\n\r\n") { uri =>
      assertIoError(Http.request(requestTo(uri, Request.Method.get))) {
        case _: ProtocolException => Result.success
        case other => Result.failure.log(s"ProtocolException was expected but got: ${other.toString}")
      }
    }

  def testRequestCutBody: Property =
    for {
      status <- genStatus.log("status")
      method <- genMethodWithBody.log("method")
      body   <- genBody.log("body")
    } yield TestServer.withRawServer(cutResponse(status, body)) { uri =>
      assertIoError(Http.request(requestTo(uri, method)))(_.getMessage ==== "Premature EOF")
    }

  def testDownloadCutBody: Property =
    for {
      method <- genDownloadMethod.log("method")
      body   <- genBody.log("body")
    } yield TestServer.withRawServer(cutResponse(200, body)) { uri =>
      assertIoError(
        Http.download(requestTo(uri, method))((_, _, input) => readBody(input))
      )(_.getMessage ==== "Premature EOF")
    }

  def testDownloadCutError: Property =
    for {
      status <- genErrorStatus.log("status")
      method <- genDownloadMethod.log("method")
      body   <- genBody.log("body")
    } yield TestServer.withRawServer(cutResponse(status, body)) { uri =>
      assertIoError(
        Http.download(requestTo(uri, method))((_, _, _) => "downloaded")
      )(_.getMessage ==== "Premature EOF")
    }

  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  private def throwIt[A](throwable: Throwable): A = throw throwable

  private val okResponse: String = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"

  def testDownloadHandlerException: Result =
    Result.all(
      for {
        method   <- downloadMethods
        expected <- List[Exception](
                      new FileNotFoundException("no such directory"),
                      new IOException("no space left"),
                      new IllegalStateException("handler"),
                    )
      } yield TestServer.withRawServer(okResponse) { uri =>
        assertThrown(
          Http.download(requestTo(uri, method))((_, _, _) => throwIt[String](expected))
        )(expected)
      }
    )

  def testDownloadHandled: Result =
    TestServer.withRawServer(cutResponse(200, "abc")) { uri =>
      Http.download(requestTo(uri, Request.Method.get)) { (_, _, input) =>
        Either.catchNonFatal(readBody(input)).leftMap(_.getMessage)
      } match {
        case Right(result) => result ==== Left("Premature EOF")
        case Left(error) => Result.failure.log(s"error: ${HttpError.render(error)}")
      }
    }

  /** A connection with the status 200 and the given body, because a real one does not fail when it is closed. */
  private def connectionWith(input: InputStream): Connection.HttpConnection =
    Connection.httpConnection(
      new HttpURLConnection(URI.create(refusedUrl).toURL) {
        override def connect(): Unit             = ()
        override def disconnect(): Unit          = ()
        override def usingProxy(): Boolean       = false
        override def getResponseCode: Int        = 200
        override def getInputStream: InputStream = input
      }
    )

  private def failingInput(onRead: Option[IOException], onClose: IOException): InputStream =
    new ByteArrayInputStream("ok".getBytes(charsets.Utf8)) {
      override def read(bytes: Array[Byte], offset: Int, length: Int): Int =
        onRead.fold(super.read(bytes, offset, length))(throwIt[Int](_))

      override def read(): Int = onRead.fold(super.read())(throwIt[Int](_))

      override def skip(n: Long): Long = onRead.fold(super.skip(n))(throwIt[Long](_))

      override def available(): Int = onRead.fold(super.available())(throwIt[Int](_))

      override def close(): Unit = throwIt[Unit](onClose)
    }

  def testAnyBodyMethod: Result = {
    val onRead  = new IOException("read")
    val onClose = new IOException("close")
    Result.all(
      List[InputStream => Long](
        _.read().toLong,
        _.read(new Array[Byte](2)).toLong,
        _.read(new Array[Byte](2), 0, 2).toLong,
        _.skip(1L),
        _.available().toLong,
      ).map { useBody =>
        assertIoError(
          Response.fromConnection(connectionWith(failingInput(onRead.some, onClose)))((_, _, input) => useBody(input))
        )(assertSame(_, onRead))
      }
    )
  }

  def testReadAndCloseFail: Result = {
    val onRead     = new IOException("read")
    val onClose    = new IOException("close")
    val connection = connectionWith(failingInput(onRead.some, onClose))
    // The handler closes the body too, so closing fails before the handler throws the error from reading.
    assertIoError(
      Response.fromConnection(connection)((_, _, input) => IoUtil.tryWith(input)(readBody))
    )(assertSame(_, onRead))
  }

  def testCloseFails: Result = {
    val onClose = new IOException("close")
    assertIoError(
      Response.fromConnection(connectionWith(failingInput(none, onClose)))((_, _, input) => readBody(input))
    )(assertSame(_, onClose))
  }

  def testHandlerAndClose: Result = {
    val expected = new IOException("handler")
    val onClose  = new IOException("close")
    assertThrown(
      Response.fromConnection(connectionWith(failingInput(none, onClose)))((_, _, _) => throwIt[String](expected))
    )(expected)
  }

  def testJdkClientRun: Result =
    assertIoError(
      JdkClient[IO]
        .run(requestTo(URI.create(refusedUrl), Request.Method.get))
        .attempt
        .unsafeRunSync()
        .leftMap(toHttpError)
    )(assertRefused)

  def testJdkClientDownload: Result =
    TestServer.withRawServer(cutResponse(200, "abc")) { uri =>
      assertIoError(
        JdkClient[IO]
          .download(requestTo(uri, Request.Method.get))((_, _, input) => readBody(input))
          .attempt
          .unsafeRunSync()
          .leftMap(toHttpError)
      )(_.getMessage ==== "Premature EOF")
    }

  def testJdkClientHandler: Result = {
    val expected = new FileNotFoundException("no such directory")
    TestServer.withRawServer(okResponse) { uri =>
      assertThrown(
        JdkClient[IO]
          .download(requestTo(uri, Request.Method.get))((_, _, _) => throwIt[String](expected))
          .unsafeRunSync()
      )(expected)
    }
  }

  private def toHttpError(throwable: Throwable): HttpError = throwable match {
    case error: HttpError => error
    case other => throwIt[HttpError](other)
  }

}
