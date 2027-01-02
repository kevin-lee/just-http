package just.http.jdk

import cats.effect.IO
import cats.syntax.all._
import effectie.instances.ce2.fx.ioFx
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.{Body, IoUtil, Request, Status}
import just.http.jdk.TestServer.{KeptAliveConnections, KeptAliveResponse}

import java.io.{ByteArrayInputStream, InputStream}
import java.net.{Authenticator, HttpURLConnection, PasswordAuthentication, URI, URL, URLConnection, URLStreamHandler}
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration._
import scala.concurrent.{Await, ExecutionContext, Future}

/** These tests use a server that keeps its connections open and sends extra bytes after the body of a response.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
object ConnectionReuseSpec extends Properties {

  override def tests: List[Test] = List(
    example("test Http.request should get its own response after extra bytes", testRequest),
    example("test Http.download should get its own response after extra bytes", testDownload),
    example("test Http.download should get its own response after extra bytes of an error status", testDownloadError),
    example("test Http.download should get its own response after a handler that does not read", testHandlerStops),
    example("test Http.download should get its own response after a handler that throws", testHandlerThrows),
    example("test Http.request should get its own response after the extra bytes of an empty response", testNoBody),
    example("test JdkClient should get its own response after extra bytes", testJdkClient),
    example("test Http.request should get its own response after the extra bytes of a redirect", testRedirect),
    example("test Http.request should not use a connection of other code", testConnectionOfOtherCode),
    example("test that requests at the same time should not use the same connection", testSameTime),
    example("test Http.request should close its connection", testClose),
    example(
      "test Http.request should close its connection when there is a default Authenticator",
      testCloseWithDefault
    ),
    example("test Http.request should get its own response with a default Authenticator", testRequestWithDefault),
    example(
      "test Http.request should get its own response after an empty response with a default Authenticator",
      testNoBodyWithDefault
    ),
    example(
      "test https requests should get their own response after an empty response with a default Authenticator",
      testHttpsNoBodyWithDefault
    ),
    example(
      "test Http.request should get its own response after an empty redirect with a default Authenticator",
      testRedirectNoBodyWithDefault
    ),
    example(
      "test Http.request should get its own response after an empty invalid redirect with a default Authenticator",
      testInvalidRedirectNoBodyWithDefault
    ),
    example(
      "test Http.download should close the connection of an empty response before the handler",
      testCloseNoBodyBeforeHandler
    ),
    example("test Http.request should use the credentials of the default Authenticator", testCredentials),
    example("test Http.request should return a 401 response without a default Authenticator", testUnauthorized),
    example("test toHttpConnection should accept a connection without setAuthenticator", testNoSetAuthenticator),
    example(
      "test toHttpConnection should accept a connection of an application with a default Authenticator",
      testOtherConnectionWithDefault
    ),
    example("test fromConnection should disconnect after the handler", testDisconnectAfterHandler),
  )

  private val methods: List[Request.Method] =
    List(Request.Method.get, Request.Method.post, Request.Method.put, Request.Method.delete)

  private val downloadMethods: List[Request.Method] = List(Request.Method.get, Request.Method.post)

  private def rawResponse(status: Int, headers: List[String], body: String): String =
    s"HTTP/1.1 ${status.toString} Test\r\n${headers.map(header => s"$header\r\n").mkString}Content-Length: ${body.length.toString}\r\n\r\n$body"

  /** Text that is not a response, and a whole response that the server did not make for a request. */
  private val extras: List[String] = List("x" * 100, rawResponse(200, List.empty, "WRONG!!"))

  private def pathOf(head: String): String = head.split(" ").drop(1).headOption.getOrElse("")

  /** The body is the path of the request, so it shows which request a response is for. */
  private def respondWithPath(status: Int, extra: String)(head: String): KeptAliveResponse =
    KeptAliveResponse(rawResponse(status, List.empty, pathOf(head)), extra)

  private def requestTo(uri: URI, method: Request.Method, path: String): Request =
    Request(uri.resolve(path), method, Request.Headers.empty, Request.Params.empty, Body.empty)

  private def bodyToString(body: Body): String = new String(body.bytes, charsets.Utf8)

  private def readBody(input: InputStream): String =
    bodyToString(Response.toResponse(Status(200), Response.Headers.empty, input).body)

  private def renderError[A](result: Either[HttpError, A]): Either[String, A] = result.leftMap(HttpError.render)

  private def request(uri: URI, method: Request.Method, path: String): Either[String, (Int, String)] =
    renderError(
      Http.request(requestTo(uri, method, path)).map {
        case Response(status, _, body) => (status.status, bodyToString(body))
      }
    )

  private def download(uri: URI, method: Request.Method, path: String): Either[String, String] =
    renderError(Http.download(requestTo(uri, method, path))((_, _, input) => readBody(input)))

  /** The extra bytes of the first response are there before the second request. */
  private def waitForExtra(): Unit = TimeUnit.MILLISECONDS.sleep(100L)

  /** It runs the first and then the second function for each of the extras and the methods. */
  private def twice[A, B](methods: List[Request.Method], status: Int)(first: (URI, Request.Method) => A)(
    second: (URI, Request.Method) => B
  )(assert: (A, B) => Result): Result =
    Result.all(
      for {
        extra  <- extras
        method <- methods
      } yield TestServer.withKeptAliveServer(respondWithPath(status, extra)) { (uri, _) =>
        val firstResult = first(uri, method)
        waitForExtra()
        assert(firstResult, second(uri, method)).log(s"${Request.Method.render(method)} with the extra bytes: $extra")
      }
    )

  def testRequest: Result =
    twice(methods, 200)(request(_, _, "/first"))(request(_, _, "/second")) { (first, second) =>
      (first, second) ==== ((Right((200, "/first")), Right((200, "/second"))))
    }

  def testDownload: Result =
    twice(downloadMethods, 200)(download(_, _, "/first"))(download(_, _, "/second")) { (first, second) =>
      (first, second) ==== ((Right("/first"), Right("/second")))
    }

  def testDownloadError: Result =
    twice(downloadMethods, 404)(download(_, _, "/first"))(request(_, _, "/second")) { (first, second) =>
      Result.all(
        List(
          Result.assert(first.isLeft).log("first is not an error"),
          second ==== Right((404, "/second")),
        )
      )
    }

  def testHandlerStops: Result =
    twice(downloadMethods, 200)((uri, method) =>
      renderError(Http.download(requestTo(uri, method, "/first"))((_, _, _) => "not read"))
    )(download(_, _, "/second")) { (first, second) =>
      (first, second) ==== ((Right("not read"), Right("/second")))
    }

  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  def testHandlerThrows: Result =
    twice(downloadMethods, 200)((uri, method) =>
      Either.catchOnly[IllegalStateException](
        Http.download(requestTo(uri, method, "/first")) { (_, _, input) =>
          throw new IllegalStateException(readBody(input))
        }
      )
    )(download(_, _, "/second")) { (first, second) =>
      (first.leftMap(_.getMessage).swap.toOption, second) ==== ((Some("/first"), Right("/second")))
    }

  /** Only the first response has no body. */
  private def respondWithNoBodyFirst(status: Int, extra: String)(head: String): KeptAliveResponse =
    if (pathOf(head) === "/first") {
      KeptAliveResponse(rawResponse(status, List.empty, ""), extra)
    } else {
      respondWithPath(200, extra)(head)
    }

  /** Java can use the connection again at once when a response has no body. */
  def testNoBody: Result =
    Result.all(
      for {
        extra            <- extras
        (method, status) <- List(
                              (Request.Method.head, 200),
                              (Request.Method.get, 204),
                              (Request.Method.get, 304),
                              (Request.Method.post, 200),
                            )
      } yield TestServer.withKeptAliveServer(respondWithNoBodyFirst(status, extra)) { (uri, _) =>
        val first = request(uri, method, "/first")
        waitForExtra()
        ((first, request(uri, Request.Method.get, "/second")) ==== ((Right((status, "")), Right((200, "/second")))))
          .log(s"${Request.Method.render(method)} and ${status.toString} with the extra bytes: $extra")
      }
    )

  private def runIo[A](io: IO[A]): Either[String, A] = io.attempt.unsafeRunSync().leftMap(_.toString)

  def testJdkClient: Result = {
    val client = JdkClient[IO]
    twice(List(Request.Method.get), 200)((uri, method) =>
      runIo(client.run(requestTo(uri, method, "/first"))).map(response => bodyToString(response.body))
    )((uri, method) => runIo(client.download(requestTo(uri, method, "/second"))((_, _, input) => readBody(input)))) {
      (first, second) =>
        (first, second) ==== ((Right("/first"), Right("/second")))
    }
  }

  def testRedirect: Result = redirect("moved")

  private def redirect(redirectBody: String): Result =
    Result.all(
      extras.map { extra =>
        TestServer.withKeptAliveServer { head =>
          if (pathOf(head) === "/redirect") {
            KeptAliveResponse(rawResponse(302, List("Location: /redirected"), redirectBody), extra)
          } else {
            respondWithPath(200, extra)(head)
          }
        } { (uri, connections) =>
          Result.all(
            List(
              request(uri, Request.Method.get, "/redirect") ==== Right((200, "/redirected")),
              connections.requestsOfConnections.map(_.map(pathOf)) ==== List(List("/redirect"), List("/redirected")),
            )
          )
        }
      }
    )

  /** Other code in the same Java virtual machine can leave a connection that has extra bytes. */
  def testConnectionOfOtherCode: Result =
    TestServer.withKeptAliveServer(respondWithPath(200, "x" * 100)) { (uri, connections) =>
      val other = IoUtil.tryWith(uri.resolve("/other").toURL.openConnection().getInputStream)(readBody)
      waitForExtra()
      Result.all(
        List(
          other ==== "/other",
          request(uri, Request.Method.get, "/second") ==== Right((200, "/second")),
          connections.requestsOfConnections.map(_.map(pathOf)) ==== List(List("/other"), List("/second")),
        )
      )
    }

  @SuppressWarnings(Array("org.wartremover.warts.GlobalExecutionContext"))
  def testSameTime: Result =
    TestServer.withKeptAliveServer(respondWithPath(200, "")) { (uri, connections) =>
      implicit val executionContext: ExecutionContext = ExecutionContext.global

      val paths   = (1 to 300).map(n => s"/${n.toString}").toList
      val results =
        Await.result(Future.traverse(paths)(path => Future(request(uri, Request.Method.get, path))), 30.seconds)
      Result.all(
        List(
          results ==== paths.map(path => Right((200, path))),
          connections.requestsOfConnections.map(_.length).filter(_ > 1) ==== List.empty,
        )
      )
    }

  /** Java closes an unused connection after 5 seconds. */
  private def assertClosed(uri: URI, connections: KeptAliveConnections): Result =
    Result.all(
      List(
        request(uri, Request.Method.get, "/first") ==== Right((200, "/first")),
        Result.assert(connections.isOneClosedIn(2000L)).log("The connection is still open"),
      )
    )

  def testClose: Result = TestServer.withKeptAliveServer(respondWithPath(200, ""))(assertClosed)

  private def withDefaultAuthenticator[A](f: => A): A = {
    @SuppressWarnings(Array("org.wartremover.warts.Null"))
    def reset(): Unit = Authenticator.setDefault(null)
    Authenticator.setDefault(new Authenticator {
      override def getPasswordAuthentication: PasswordAuthentication =
        new PasswordAuthentication("user", "password".toCharArray)
    })
    try f
    finally reset()
  }

  def testCloseWithDefault: Result =
    withDefaultAuthenticator(TestServer.withKeptAliveServer(respondWithPath(200, ""))(assertClosed))

  def testRequestWithDefault: Result = withDefaultAuthenticator(testRequest)

  def testNoBodyWithDefault: Result = withDefaultAuthenticator(testNoBody)

  /** The second request has the same SSLSocketFactory, because Java uses a connection again only then. */
  def testHttpsNoBodyWithDefault: Result =
    withDefaultAuthenticator {
      val sslContext    = TestSsl.createContext()
      val socketFactory = sslContext.getSocketFactory

      def httpsRequest(uri: URI, method: Request.Method, path: String): Either[String, (Int, String)] =
        renderError(
          for {
            connection <- Connection.toHttpConnection(uri.resolve(path))
            _ = TestSsl.setSocketFactory(connection, socketFactory)
            _ = Connection.setMethod(connection, method)
            response <- Response.fromConnectionToResponse(connection)
          } yield (response.status.status, bodyToString(response.body))
        )

      Result.all(
        extras.map { extra =>
          TestServer.withKeptAliveHttpsServer(sslContext)(respondWithNoBodyFirst(200, extra)) { (uri, connections) =>
            val first  = httpsRequest(uri, Request.Method.head, "/first")
            waitForExtra()
            val second = httpsRequest(uri, Request.Method.get, "/second")
            Result
              .all(
                List(
                  (first, second) ==== ((Right((200, "")), Right((200, "/second")))),
                  connections.requestsOfConnections.map(_.map(pathOf)) ==== List(List("/first"), List("/second")),
                )
              )
              .log(s"The extra bytes: $extra")
          }
        }
      )
    }

  def testRedirectNoBodyWithDefault: Result = withDefaultAuthenticator(redirect(""))

  def testInvalidRedirectNoBodyWithDefault: Result =
    withDefaultAuthenticator {
      Result.all(
        extras.map { extra =>
          TestServer.withKeptAliveServer { head =>
            if (pathOf(head) === "/redirect") {
              KeptAliveResponse(rawResponse(302, List("Location: unknown://localhost/"), ""), extra)
            } else {
              respondWithPath(200, extra)(head)
            }
          } { (uri, _) =>
            val first = request(uri, Request.Method.get, "/redirect")
            waitForExtra()
            Result
              .all(
                List(
                  Result.assert(first.isLeft).log("first is not an error"),
                  request(uri, Request.Method.get, "/second") ==== Right((200, "/second")),
                )
              )
              .log(s"The extra bytes: $extra")
          }
        }
      )
    }

  /** A handler can take a long time, and another request must not get the connection in that time. */
  def testCloseNoBodyBeforeHandler: Result =
    withDefaultAuthenticator {
      TestServer.withKeptAliveServer(respondWithNoBodyFirst(200, "")) { (uri, connections) =>
        renderError(
          Http.download(requestTo(uri, Request.Method.get, "/first"))((_, _, _) => connections.isOneClosedIn(2000L))
        ) ==== Right(true)
      }
    }

  private def respondWithAuthentication(head: String): KeptAliveResponse =
    if (head.contains("Authorization: Basic dXNlcjpwYXNzd29yZA==")) {
      respondWithPath(200, "")(head)
    } else {
      KeptAliveResponse(rawResponse(401, List("WWW-Authenticate: Basic realm=\"test\""), "no"), "")
    }

  /** Java keeps the credentials, so it sends them at once with the second request. */
  def testCredentials: Result =
    withDefaultAuthenticator {
      TestServer.withKeptAliveServer(respondWithAuthentication) { (uri, connections) =>
        Result.all(
          List(
            request(uri, Request.Method.get, "/first") ==== Right((200, "/first")),
            request(uri, Request.Method.get, "/second") ==== Right((200, "/second")),
            connections.requestsOfConnections.flatten.map(pathOf) ==== List("/first", "/first", "/second"),
          )
        )
      }
    }

  def testUnauthorized: Result =
    TestServer.withKeptAliveServer(respondWithAuthentication) { (uri, connections) =>
      Result.all(
        List(
          request(uri, Request.Method.get, "/first") ==== Right((401, "no")),
          connections.requestsOfConnections.flatten.map(pathOf) ==== List("/first"),
        )
      )
    }

  /** A connection of an application that has its own URLStreamHandler. HttpURLConnection.setAuthenticator throws
    * UnsupportedOperationException when a subclass does not override it.
    */
  private final class OtherConnection(url: URL, disconnectCount: AtomicInteger) extends HttpURLConnection(url) {
    override def connect(): Unit             = ()
    override def disconnect(): Unit          = {
      val _ = disconnectCount.incrementAndGet()
    }
    override def usingProxy(): Boolean       = false
    override def getResponseCode: Int        = 200
    override def getInputStream: InputStream = new ByteArrayInputStream("abc".getBytes(charsets.Utf8))
  }

  @SuppressWarnings(Array("org.wartremover.warts.JavaNetURLConstructors", "org.wartremover.warts.Null"))
  private def otherUrl(uri: String, disconnectCount: AtomicInteger): URL =
    new URL(
      null,
      uri,
      new URLStreamHandler {
        override def openConnection(url: URL): URLConnection = new OtherConnection(url, disconnectCount)
      }
    )

  // The URL without the user info must keep the URLStreamHandler of the application.
  def testNoSetAuthenticator: Result =
    Result.all(
      List("http://localhost:1/", "http://user:password@localhost:1/").map { uri =>
        (renderError(
          Connection
            .openHttpConnection(otherUrl(uri, new AtomicInteger(0)))(HttpError.malformedUrl(URI.create(uri), _))
            .flatMap(Response.fromConnectionToResponse)
            .map(response => bodyToString(response.body))
        ) ==== Right("abc")).log(uri)
      }
    )

  /** Such an application does not have to support a proxy. */
  def testOtherConnectionWithDefault: Result = withDefaultAuthenticator(testNoSetAuthenticator)

  def testDisconnectAfterHandler: Result = {
    val disconnectCount = new AtomicInteger(0)
    val connection      =
      Connection.httpConnection(new OtherConnection(URI.create("http://localhost:1/").toURL, disconnectCount))
    val inHandler       = renderError(
      Response.fromConnection(connection)((_, _, input) => (readBody(input), disconnectCount.get))
    )
    (inHandler, disconnectCount.get) ==== ((Right(("abc", 0)), 1))
  }

}
