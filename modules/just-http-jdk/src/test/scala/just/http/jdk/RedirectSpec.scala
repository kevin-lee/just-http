package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.{Body, Request, UriSecrets}

import java.io.{PrintWriter, StringWriter}
import java.net.{MalformedURLException, ProtocolException, URI}
import java.nio.charset.{Charset, StandardCharsets}
import java.util.concurrent.atomic.AtomicInteger

/** These tests use local servers to see each request as the client sent it after a redirect.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
object RedirectSpec extends Properties {

  override def tests: List[Test] = List(
    example("test that each redirect status is followed", testFollowedStatuses),
    example("test that the other 3xx statuses are returned", testOtherStatuses),
    example("test that a redirect without a Location is returned", testNoLocation),
    example("test how the Location is resolved", testResolve),
    example("test a redirect after a redirect", testTwoRedirects),
    example("test that a redirect to the same server keeps the headers", testHeadersSameServer),
    example("test that a redirect to a different server has no credentials", testHeadersDifferentServer),
    example("test that the credentials do not come back after a different server", testHeadersBack),
    example("test the headers for the next URL", testHeadersFor),
    example("test the maximum number of redirects", testMaxRedirects),
    example("test the maximum number of redirects from the system property", testMaxRedirectsProperty),
    example("test that a 305 response is returned and its proxy gets no request", testUseProxy),
    example("test a Location that is not a URL", testNotUrl),
    example("test that the error of an invalid Location hides its user info", testNotUrlWithUserInfo),
    property("test that the error of an invalid Location has no password", testNotUrlWithPassword),
    example("test that the error of an invalid Location hides its query", testNotUrlWithQuery),
    example("test a Location with non-ASCII characters in UTF-8", testNonAscii),
    property("test a Location with any Unicode character in UTF-8", testUnicode),
    property("test that a Location with any non-ASCII byte keeps the byte", testAnyByte),
    example("test a Location without a host or with an invalid port", testInvalidHostOrPort),
    example("test that the error of an invalid host or port hides the user info", testInvalidHostOrPortWithUserInfo),
    property("test that the error of an invalid host or port has no password", testInvalidHostOrPortWithPassword),
    example("test that a connection that must not follow redirects is returned", testFollowDisabled),
  )

  private val redirectPath: String = "/a/redirect?q=1"

  /** The server sends, and Java reads, one character for each byte in this charset. */
  private val oneBytePerChar: Charset = StandardCharsets.ISO_8859_1

  /** The text as Java reads it when a server sends it in UTF-8. */
  private def utf8(text: String): String = new String(text.getBytes(charsets.Utf8), oneBytePerChar)

  private def requestLine(head: String): String = head.takeWhile(_ =!= '\r')

  /** The location is missing when it is None. */
  private def redirectResponse(status: Int, location: Option[String]): Array[Byte] =
    s"HTTP/1.1 ${status.toString} Test\r\n${location.fold("")(value => s"Location: $value\r\n")}Content-Length: 0\r\n\r\n"
      .getBytes(oneBytePerChar)

  /** The request that the server got is in the headers of the response, so that HEAD can have it too. */
  private def echoResponse(head: String): Array[Byte] =
    s"HTTP/1.1 200 Test\r\n${head.linesIterator.filter(_.nonEmpty).map(line => s"X-Got: $line\r\n").mkString}Content-Length: 0\r\n\r\n"
      .getBytes(oneBytePerChar)

  private def sentLines(headers: Response.Headers): List[String] =
    Response.Headers.find("X-Got", headers).fold(List.empty[String])(_.sorted)

  private def sentRequestLine(headers: Response.Headers): Option[String] =
    sentLines(headers).find(_.endsWith(" HTTP/1.1"))

  private def sentHeader(name: String, headers: Response.Headers): Option[String] =
    sentLines(headers).find(_.takeWhile(_ =!= ':').equalsIgnoreCase(name)).map(_.drop(name.length + 2))

  private def render[A](actual: Either[HttpError, A]): String = actual.fold(HttpError.render, _ => "a response")

  /** The server redirects each request to redirectPath, and returns the request to any other path. */
  private def withRedirect[A](status: Int, location: URI => Option[String])(f: URI => A): A =
    withRoutes { (serverUri, line) =>
      if (line.contains(s" $redirectPath ")) redirectResponse(status, location(serverUri)).some else none
    }(f)

  /** The server returns the request when the routes have no response for its request line. */
  private def withRoutes[A](routes: (URI, String) => Option[Array[Byte]])(f: URI => A): A =
    TestServer.withRawHandler { head =>
      val serverUri = URI.create(s"http://${head.linesIterator.find(_.startsWith("Host: ")).fold("")(_.drop(6))}/")
      routes(serverUri, requestLine(head)).getOrElse(echoResponse(head))
    }(f)

  private def toHeaders(headers: List[(String, String)]): Request.Headers =
    Request.Headers(headers.map(Request.Header(_)))

  private def requestTo(serverUri: URI, method: Request.Method, headers: List[(String, String)]): Request =
    Request(
      serverUri.resolve(redirectPath),
      method,
      toHeaders(headers),
      Request.Params.empty,
      Body.empty
    )

  /** Send a request in each way that follows a redirect, and return the headers of each response. */
  private def sendAll(
    serverUri: URI,
    headers: List[(String, String)]
  ): List[(String, Either[HttpError, Response.Headers])] =
    List(
      "GET"  -> Http.request(requestTo(serverUri, Request.Method.get, headers)).map(_.headers),
      "HEAD" -> Http.request(requestTo(serverUri, Request.Method.head, headers)).map(_.headers),
      "GET"  -> Http.download(requestTo(serverUri, Request.Method.get, headers))((_, headers, _) => headers),
    )

  private def assertRedirected(status: Int, location: URI => String, expectedPath: String): Result =
    withRedirect(status, location(_).some) { serverUri =>
      Result.all(
        sendAll(serverUri, List.empty).map {
          case (method, actual) =>
            (actual.map(sentRequestLine) ==== Right(Some(s"$method $expectedPath HTTP/1.1")))
              .log(s"$method ${status.toString} ${location(serverUri)}")
        }
      )
    }

  def testFollowedStatuses: Result =
    Result.all(List(300, 301, 302, 303, 307, 308).map(assertRedirected(_, _ => "/other", "/other")))

  private def assertNotFollowed(status: Int, location: Option[String]): Result =
    withRedirect(status, _ => location) { serverUri =>
      Result.all(
        List(Request.Method.get, Request.Method.head).map { method =>
          Http
            .request(requestTo(serverUri, method, List.empty))
            .map(response =>
              (response.status.status, Response.Headers.find("Location", response.headers).flatMap(_.headOption))
            ) ==== Right((status, location))
        }
      )
    }

  def testOtherStatuses: Result =
    Result.all(List(304, 306).map(assertNotFollowed(_, Some("/other"))))

  def testNoLocation: Result = assertNotFollowed(302, None)

  def testResolve: Result =
    Result.all(
      List[(URI => String, String)](
        ((_: URI) => "other", "/a/other"),
        ((_: URI) => "../other", "/other"),
        ((_: URI) => "/other?x=1&y=%25#fragment", "/other?x=1&y=%25"),
        ((_: URI) => "/a%2Fb", "/a%2Fb"),
        ((uri: URI) => s"//${uri.getRawAuthority}/other", "/other"),
        ((uri: URI) => s"http://${uri.getRawAuthority}/other", "/other"),
        ((uri: URI) => s"HTTP://${uri.getRawAuthority}", "/"),
        // These are not valid URIs.
        ((_: URI) => "/a|b", "/a|b"),
        ((_: URI) => "/a%zz", "/a%zz"),
        ((_: URI) => "/a b", "/a b"),
      ).map { case (location, expectedPath) => assertRedirected(302, location, expectedPath) }
    )

  def testTwoRedirects: Result =
    withRoutes { (_, line) =>
      if (line.contains(s" $redirectPath ")) redirectResponse(302, Some("/b/second")).some
      else if (line.contains(" /b/second ")) redirectResponse(301, Some("third")).some
      else none
    } { serverUri =>
      Result.all(
        sendAll(serverUri, List.empty).map {
          case (method, actual) => actual.map(sentRequestLine) ==== Right(Some(s"$method /b/third HTTP/1.1"))
        }
      )
    }

  private val credentials: List[(String, String)] = List("Authorization" -> "Basic secret", "Cookie" -> "a=secret")

  private val allHeaders: List[(String, String)] = ("X-Test" -> "test") :: credentials

  private def assertSentHeaders(
    actual: Either[HttpError, Response.Headers],
    expectedHost: URI,
    expectedCredentials: List[Option[String]]
  ): Result =
    actual.map(headers =>
      (
        sentHeader("host", headers),
        sentHeader("x-test", headers),
        credentials.map { case (name, _) => sentHeader(name, headers) }
      )
    ) ==== Right((Some(expectedHost.getRawAuthority), Some("test"), expectedCredentials))

  def testHeadersSameServer: Result =
    withRedirect(302, _ => "/other".some) { serverUri =>
      Result.all(
        sendAll(serverUri, allHeaders).map {
          case (_, actual) => assertSentHeaders(actual, serverUri, credentials.map { case (_, value) => value.some })
        }
      )
    }

  def testHeadersDifferentServer: Result =
    TestServer.withRawHandler(echoResponse) { otherUri =>
      withRedirect(302, _ => otherUri.resolve("/other").toString.some) { serverUri =>
        Result.all(
          sendAll(serverUri, allHeaders).map {
            case (_, actual) => assertSentHeaders(actual, otherUri, credentials.map(_ => none))
          }
        )
      }
    }

  def testHeadersBack: Result =
    TestServer.withRawHandler { head =>
      // The path has the URI of the first server.
      redirectResponse(302, Some(s"http://${requestLine(head).split(' ').toList.slice(1, 2).mkString.drop(1)}/back"))
    } { otherUri =>
      withRedirect(302, uri => otherUri.resolve(s"/${uri.getRawAuthority}").toString.some) { serverUri =>
        Result.all(
          sendAll(serverUri, allHeaders).map {
            case (_, actual) => assertSentHeaders(actual, serverUri, credentials.map(_ => none))
          }
        )
      }
    }

  def testHeadersFor: Result = {
    val headers = allHeaders ++ List("COOKIE2" -> "b", "host" -> "a.example")
    val kept    = allHeaders ++ List("COOKIE2" -> "b")
    val removed = List("X-Test" -> "test")
    Result.all(
      List(
        ("http://a.example/", "http://a.example/b", kept),
        ("http://a.example/", "http://A.EXAMPLE:80/", kept),
        ("https://a.example:443/", "https://a.example/", kept),
        ("http://a.example:8080/", "http://a.example:8080/", kept),
        ("http://a.example/", "http://a.example:8080/", removed),
        ("http://a.example/", "http://b.example/", removed),
      ).map {
        case (url, nextUrl, expected) =>
          val actual = Redirect.headersFor(URI.create(url).toURL, URI.create(nextUrl).toURL, toHeaders(headers))
          (actual ==== toHeaders(expected)).log(s"$url $nextUrl")
      }
    )
  }

  private def assertMaxRequests(expected: Int): Result = {
    val requestCount = new AtomicInteger(0)
    TestServer.withRawHandler { _ =>
      redirectResponse(302, Some(s"/${requestCount.incrementAndGet().toString}"))
    } { serverUri =>
      Http.request(requestTo(serverUri, Request.Method.get, List.empty)) match {
        case Left(HttpError.IoError(error: ProtocolException)) =>
          Result.all(
            List(
              requestCount.get ==== expected,
              Result.assert(error.getMessage.startsWith("Server redirected too many")).log(error.getMessage),
            )
          )
        case other =>
          Result.failure.log(s"ProtocolException was expected but got: ${render(other)}")
      }
    }
  }

  def testMaxRedirects: Result = assertMaxRequests(20)

  def testMaxRedirectsProperty: Result = {
    val name = "http.maxRedirects"
    System.setProperty(name, "5")
    try assertMaxRequests(5)
    finally {
      val _ = System.clearProperty(name)
    }
  }

  def testUseProxy: Result = {
    val requestCount = new AtomicInteger(0)
    TestServer.withRawHandler { head =>
      requestCount.incrementAndGet()
      echoResponse(head)
    } { proxyUri =>
      Result.all(List(assertNotFollowed(305, Some(proxyUri.toString)), requestCount.get ==== 0))
    }
  }

  private val notUrl: String = "The Location of the redirect is not a valid URL"

  private def stackTraceOf(throwable: Throwable): String = {
    val writer = new StringWriter()
    throwable.printStackTrace(new PrintWriter(writer, true))
    writer.toString
  }

  /** The assertion gets the error of each way to send a request. */
  private def assertNotUrl(location: String)(assertion: HttpError => Result): Result =
    withRedirect(302, _ => location.some) { serverUri =>
      Result.all(
        sendAll(serverUri, List.empty).map {
          case (_, Left(error @ HttpError.IoError(_: MalformedURLException))) =>
            assertion(error).log(s"Location: $location")
          case (_, actual) =>
            Result.failure.log(s"MalformedURLException was expected for $location but got: ${render(actual)}")
        }
      )
    }

  def testNotUrl: Result =
    Result.all(
      List(
        // The rest of the message for an invalid port depends on the version of Java.
        "unknown://localhost/"   -> "unknown protocol: unknown",
        "http://localhost:port/" -> "\"port\"",
      ).map {
        case (location, expectedReason) =>
          assertNotUrl(location) { error =>
            Result.all(
              List(
                Result.diff(error.getMessage, s"IOException: $notUrl: ")(_.startsWith(_)),
                Result.diff(error.getMessage, expectedReason)(_.endsWith(_)),
              )
            )
          }
      }
    )

  def testNotUrlWithUserInfo: Result =
    Result.all(
      List(
        "http://secret:secret/word@localhost/",
        "http://secret:secret?word@localhost/",
        "http://secret:secret#word@localhost/",
        "//secret:secret/word@localhost/",
        "secret:password@localhost/",
        "secret:/password@localhost/",
        "secret:12/password@localhost/",
        "unknown://secret:secret@localhost/",
        "jar:unknown://secret:secret@localhost/a.jar!/",
      ).map { location =>
        assertNotUrl(location) { error =>
          Result.all(
            List(
              HttpError.render(error) ==== s"IOException: $notUrl",
              error.getMessage ==== s"IOException: $notUrl",
              Result.diff(stackTraceOf(error), "secret")(!_.contains(_)),
            )
          )
        }
      }
    )

  def testNotUrlWithPassword: Property =
    for {
      password  <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).map(text => s"secret-$text").log("password")
      delimiter <- Gen.element1("/", "?", "#").log("delimiter")
      prefix    <- Gen.element1("http://", "//", "http://user:", "//user:").log("prefix")
    } yield assertNotUrl(s"${prefix}user:$password${delimiter}secret-@localhost/") { error =>
      Result.diff(stackTraceOf(error), "secret-")(!_.contains(_))
    }

  /** The message of Java has the nested URL of a jar URL, but not since Java 25. */
  def testNotUrlWithQuery: Result =
    assertNotUrl("jar:unknown://localhost/a.jar?token=secret!/") { error =>
      Result.all(
        List(
          Result.diff(error.getMessage, s"IOException: $notUrl: invalid url:")(_.startsWith(_)),
          Result.diff(stackTraceOf(error), "secret")(!_.contains(_)),
        )
      )
    }

  def testNonAscii: Result =
    Result.all(
      List[(URI => String, String)](
        ((_: URI) => "/한", "/%ED%95%9C"),
        ((_: URI) => "한글/b", "/a/%ED%95%9C%EA%B8%80/b"),
        ((_: URI) => "한:글", "/a/%ED%95%9C:%EA%B8%80"),
        ((_: URI) => "/a%2Fb/é?é=값&q=%25#한", "/a%2Fb/%C3%A9?%C3%A9=%EA%B0%92&q=%25"),
        ((uri: URI) => s"//${uri.getRawAuthority}/한", "/%ED%95%9C"),
        ((uri: URI) => s"http://${uri.getRawAuthority}/한?é", "/%ED%95%9C?%C3%A9"),
        ((uri: URI) => s"http://${uri.getRawAuthority}?한", "/?%ED%95%9C"),
        // The second one is e with a combining accent.
        ((_: URI) => "/\u00e9/e\u0301", "/%C3%A9/e%CC%81"),
      ).map { case (location, expectedPath) => assertRedirected(302, uri => utf8(location(uri)), expectedPath) }
    )

  def testUnicode: Property =
    for {
      text <- Gen.string(Gen.unicode.filter(_ >= '\u0080'), Range.linear(1, 20)).log("text")
    } yield {
      val encoded = text.getBytes(charsets.Utf8).map(byte => f"%%$byte%02X").mkString
      assertRedirected(302, _ => utf8(s"/a$text?b=$text"), s"/a$encoded?b=$encoded")
    }

  def testAnyByte: Property =
    for {
      byte <- Gen.int(Range.linear(0x80, 0xff)).log("byte")
    } yield assertRedirected(302, _ => s"/a${byte.toChar.toString}b", f"/a%%$byte%02Xb")

  def testInvalidHostOrPort: Result =
    Result.all(
      List(
        "http://localhost:99999/a?secret" ->
          "Port out of range: 99999 in the redirect to http://localhost:99999/a?secret",
        "http:///a"                       -> "No host in the redirect to http:/a",
      ).map {
        case (location, expectedMessage) =>
          withRedirect(302, _ => location.some) { serverUri =>
            Result.all(
              List(
                Http.request(requestTo(serverUri, Request.Method.get, List.empty)).void,
                Http.request(requestTo(serverUri, Request.Method.head, List.empty)).void,
                Http.download(requestTo(serverUri, Request.Method.get, List.empty))((_, _, _) => ()),
              ).map(_ ==== Left(HttpError.malformedUrl(serverUri.resolve(redirectPath), expectedMessage)))
            )
          }
      }
    )

  private val misplacedUserInfo: String =
    "The URL is written wrongly, for example without a scheme or with a character in the user info " +
      "that is not percent-encoded"

  /** The assertion gets the URI of the request and the error of each way to send it. */
  private def assertMalformedUrl(location: String)(assertion: (URI, HttpError) => Result): Result =
    withRedirect(302, _ => location.some) { serverUri =>
      Result.all(
        sendAll(serverUri, List.empty).map {
          case (_, Left(error @ HttpError.MalformedUrl(uri, _))) =>
            assertion(uri, error).log(s"Location: $location")
          case (_, actual) =>
            Result.failure.log(s"MalformedUrl was expected for $location but got: ${render(actual)}")
        }
      )
    }

  def testInvalidHostOrPortWithUserInfo: Result =
    Result.all(
      List(
        "http:///user:password@localhost/"       -> s"$misplacedUserInfo, in the redirect to http:/***@localhost/",
        "http:/user:password@localhost/"         -> s"$misplacedUserInfo, in the redirect to http:/***@localhost/",
        "http:user:password@localhost/"          -> s"$misplacedUserInfo, in the redirect to http:***@localhost/",
        "http://user:123456/word@localhost/"     -> s"$misplacedUserInfo, in the redirect to http://***@localhost/",
        "http://user:123456#word@localhost/"     -> s"$misplacedUserInfo, in the redirect to http://***@localhost/",
        "http://user:123456?word@localhost/"     -> s"$misplacedUserInfo, in the redirect to http://***",
        "//user:123456/word@localhost/"          -> s"$misplacedUserInfo, in the redirect to http://***@localhost/",
        "http://user:p@ss:99999/word@localhost/" -> "Port out of range: *** in the redirect to http://***@localhost/",
        "http://user:password@localhost:99999/a?secret" ->
          "Port out of range: 99999 in the redirect to http://***@localhost:99999/a?***",
        "http://user:password@/a"                       -> "No host in the redirect to http://***@/a",
      ).map {
        case (location, expectedMessage) =>
          assertMalformedUrl(location) { (uri, error) =>
            val expected = s"$expectedMessage. URL: ${UriSecrets.hide(uri.toString)}"
            Result.all(
              List(
                HttpError.render(error) ==== expected,
                error.getMessage ==== expected,
              )
            )
          }
      }
    )

  def testInvalidHostOrPortWithPassword: Property =
    for {
      password  <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).map(text => s"secret-$text").log("password")
      port      <- Gen.int(Range.linear(100000, 999999)).log("port")
      delimiter <- Gen.element1("/", "?", "#").log("delimiter")
      userInfo  <- Gen
                     .element1(
                       s"http:///user:$password",
                       s"http:/user:$password",
                       s"http:user:$password",
                       s"http://user:${port.toString}$delimiter$password",
                       s"//user:${port.toString}$delimiter$password",
                       s"http://user:secret-@secret-:99999/$password",
                     )
                     .log("userInfo")
    } yield assertMalformedUrl(s"$userInfo@localhost/") { (_, error) =>
      Result.all(
        List(
          Result.diff(stackTraceOf(error), "secret-")(!_.contains(_)),
          // Not in the stack trace, because a class name there can have the same digits.
          Result.diff(error.getMessage, port.toString)(!_.contains(_)),
          Result.diff(error.getMessage, "99999")(!_.contains(_)),
        )
      )
    }

  def testFollowDisabled: Result =
    withRedirect(302, _ => "/other".some) { serverUri =>
      val uri = serverUri.resolve(redirectPath)
      (for {
        connection <- Connection.toHttpConnection(uri)
        _ = connection.httpUrlConnection.setInstanceFollowRedirects(false)
        lastConnection <- Redirect.follow(uri, connection, Request.Method.get, Request.Headers.empty)
        response       <- Response.fromConnectionToResponse(lastConnection)
      } yield response.status.status) ==== Right(302)
    }

}
