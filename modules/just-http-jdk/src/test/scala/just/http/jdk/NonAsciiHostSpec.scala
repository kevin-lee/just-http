package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.{Body, Request}

import java.io.IOException
import java.net.{HttpURLConnection, InetSocketAddress, Proxy, ProxySelector, SocketAddress, URI, URISyntaxException}
import java.nio.charset.{Charset, StandardCharsets}
import java.util.concurrent.atomic.AtomicInteger
import java.util.{Collections, List => JList}

/** These tests use a local server as the proxy for the hosts in .example, so they need no name lookup,
  * and the request line that the server gets has the host.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
object NonAsciiHostSpec extends Properties {

  override def tests: List[Test] = List(
    example("test that each method sends the same request as for the host in Punycode", testSameRequest),
    example("test that each method sends the request to the same host as browsers", testSameHostAsBrowsers),
    example("test that nothing is sent when the host is invalid", testInvalidHost),
    example("test that a redirect sends the same request as for the host in Punycode", testRedirectSameRequest),
    example("test a redirect to a host with a user info before it", testRedirectUserInfo),
    property("test that a redirect to any host works as a request to the host", testRedirectAnyHost),
    example("test that a redirect to the same host keeps the credentials", testRedirectCredentials),
    example("test that a redirect to an invalid host is not followed", testRedirectInvalidHost),
    example("test that a redirect to an invalid host closes the connection", testRedirectInvalidHostDisconnect),
    example("test that the message of a redirect to an invalid host has no secrets", testRedirectInvalidHostSecrets),
    example("test a redirect to an invalid host with a different protocol", testRedirectOtherProtocol),
  )

  private val allMethods: List[Request.Method] =
    List(Request.Method.get, Request.Method.head, Request.Method.post, Request.Method.put, Request.Method.delete)

  private val downloadMethods: List[Request.Method] = List(Request.Method.get, Request.Method.post)

  /** The request that the server got is in the headers of the response, so that HEAD can have it too. */
  private[jdk] def echoResponse(head: String): Array[Byte] =
    s"HTTP/1.1 200 Test\r\n${head.linesIterator.filter(_.nonEmpty).map(line => s"X-Got: $line\r\n").mkString}Connection: close\r\nContent-Length: 0\r\n\r\n"
      .getBytes(charsets.Utf8)

  private def sentLines(headers: Response.Headers): List[String] =
    Response.Headers.find("X-Got", headers).fold(List.empty[String])(_.sorted)

  /** Any other host uses the proxy selector that was there before. */
  private final class ExampleProxySelector(proxyUri: URI, other: ProxySelector) extends ProxySelector {
    private val proxy: Proxy =
      new Proxy(Proxy.Type.HTTP, InetSocketAddress.createUnresolved(proxyUri.getHost, proxyUri.getPort))

    override def select(uri: URI): JList[Proxy] =
      if (uri.toString.contains(".example")) Collections.singletonList(proxy) else other.select(uri)

    override def connectFailed(uri: URI, address: SocketAddress, error: IOException): Unit =
      other.connectFailed(uri, address, error)
  }

  private[jdk] def withExampleProxy[A](handler: String => Array[Byte])(f: => A): A =
    TestServer.withRawHandler(handler) { proxyUri =>
      val other = ProxySelector.getDefault
      ProxySelector.setDefault(new ExampleProxySelector(proxyUri, other))
      try f
      finally ProxySelector.setDefault(other)
    }

  private def requestTo(uri: String, method: Request.Method): Request =
    Request(URI.create(uri), method, Request.Headers.empty, Request.Params.empty, Body.empty)

  /** Send a request in each way, and return the lines that the server got. */
  private[jdk] def sendAll(uri: String): List[(Request.Method, Either[HttpError, List[String]])] =
    allMethods.map(method =>
      method -> Http.request(requestTo(uri, method)).map(response => sentLines(response.headers))
    ) ++
      downloadMethods.map { method =>
        method -> Http.download(requestTo(uri, method))((_, headers, _) => sentLines(headers))
      }

  def testSameRequest: Result = withExampleProxy(echoResponse) {
    val punycodeUri = "http://xn--bj0bj06e.example/path?q=1"
    val expected    = sendAll(punycodeUri)
    Result.all(
      (sendAll("http://한글.example/path?q=1") ==== expected) ::
        expected.map {
          case (method, actual) =>
            val name = Request.Method.render(method)
            actual.map(
              _.filter(line => line.startsWith("Host: ") || line.endsWith(" HTTP/1.1"))
            ) ==== Right(List(s"$name $punycodeUri HTTP/1.1", "Host: xn--bj0bj06e.example").sorted)
        }
    )
  }

  /** With java.net.IDN, the host is fass.example. */
  def testSameHostAsBrowsers: Result = withExampleProxy(echoResponse) {
    Result.all(
      sendAll("http://faß.example/path").map {
        case (method, actual) =>
          actual.map(requestLineAndHost) ==== Right(
            List(
              s"${Request.Method.render(method)} http://xn--fa-hia.example/path HTTP/1.1",
              "Host: xn--fa-hia.example"
            ).sorted
          )
      }
    )
  }

  def testInvalidHost: Result = {
    val requestCount = new AtomicInteger(0)
    withExampleProxy { head =>
      requestCount.incrementAndGet()
      echoResponse(head)
    } {
      // The conversion changes the fullwidth slash to a slash, so the host would be a.
      val uri      = "http://a\uff0fb.example/"
      val expected = HttpError.malformedUrl(URI.create(uri), "Invalid host")
      Result.all(
        sendAll(uri).map { case (_, actual) => actual ==== Left(expected) } ++
          List(
            Http.get(uri, Request.Params.empty).leftMap(HttpError.render) ====
              Left(s"Invalid host. URL: $uri"),
            requestCount.get ==== 0,
          )
      )
    }
  }

  private[jdk] val redirectUri: String = "http://start.example/redirect"

  /** The server sends, and Java reads, one character for each byte in this charset. */
  private val oneBytePerChar: Charset = StandardCharsets.ISO_8859_1

  /** The text as Java reads it when a server sends it in UTF-8. */
  private def utf8(text: String): String = new String(text.getBytes(charsets.Utf8), oneBytePerChar)

  /** The server redirects each request for /redirect to the location, which has one character for each byte,
    * and returns any other request.
    */
  private[jdk] def withRedirect[A](location: String)(f: => A): A =
    withExampleProxy { head =>
      if (head.takeWhile(_ =!= '\r').contains("/redirect ")) {
        s"HTTP/1.1 302 Test\r\nLocation: $location\r\nConnection: close\r\nContent-Length: 0\r\n\r\n"
          .getBytes(oneBytePerChar)
      } else {
        echoResponse(head)
      }
    }(f)

  /** Send a request in each way that follows a redirect, and return the lines that the server got. */
  private[jdk] def followAll(uri: String): List[(Request.Method, Either[HttpError, List[String]])] =
    List(Request.Method.get, Request.Method.head).map(method =>
      method -> Http.request(requestTo(uri, method)).map(response => sentLines(response.headers))
    ) ++ List(
      Request.Method.get ->
        Http.download(requestTo(uri, Request.Method.get))((_, headers, _) => sentLines(headers))
    )

  private[jdk] def requestLineAndHost(lines: List[String]): List[String] =
    lines.filter(line => line.startsWith("Host: ") || line.endsWith(" HTTP/1.1"))

  def testRedirectSameRequest: Result =
    Result.all(
      List(
        (utf8("http://한글.example/path?q=1"), "http://xn--bj0bj06e.example/path?q=1", "xn--bj0bj06e.example"),
        (utf8("//한글.example/path?q=1"), "http://xn--bj0bj06e.example/path?q=1", "xn--bj0bj06e.example"),
        (utf8("http://faß.example/path"), "http://xn--fa-hia.example/path", "xn--fa-hia.example"),
        (utf8("HTTP://한글.example/"), "http://xn--bj0bj06e.example/", "xn--bj0bj06e.example"),
        (
          utf8("http://www.한글.example:8001/값"),
          "http://www.xn--bj0bj06e.example:8001/%EA%B0%92",
          "www.xn--bj0bj06e.example:8001"
        ),
        ("http://xn--bj0bj06e.example/path?q=1", "http://xn--bj0bj06e.example/path?q=1", "xn--bj0bj06e.example"),
        // Only the host has to be UTF-8. The path keeps its bytes.
        (s"${utf8("http://한글.example/")}\u00e9", "http://xn--bj0bj06e.example/%E9", "xn--bj0bj06e.example"),
      )
        .map {
          case (location, expectedUri, expectedHost) =>
            withRedirect(location) {
              Result.all(
                followAll(redirectUri).map {
                  case (method, actual) =>
                    (actual.map(requestLineAndHost) ==== Right(
                      List(s"${Request.Method.render(method)} $expectedUri HTTP/1.1", s"Host: $expectedHost").sorted
                    )).log(location)
                }
              )
            }
        }
    )

  def testRedirectUserInfo: Result =
    withRedirect(utf8("http://é:a@한글.example/path")) {
      Result.all(
        followAll(redirectUri).map {
          case (method, actual) =>
            actual.map(requestLineAndHost) ==== Right(
              List(
                s"${Request.Method.render(method)} http://xn--bj0bj06e.example/path HTTP/1.1",
                "Host: xn--bj0bj06e.example"
              ).sorted
            )
        }
      )
    }

  def testRedirectAnyHost: Property =
    for {
      name <- Gen
                .string(
                  Gen.frequency1(
                    3 -> Gen.elementUnsafe(
                      "aB1.-_한é\u00df\u3002\u200b\uff0f\uff20\uff1a\uff1f\uff03\uff05\u2100".toList
                    ),
                    1 -> Gen.unicode.filter(_ >= '\u0080')
                  ),
                  Range.linear(0, 10)
                )
                .log("name")
    } yield {
      val uri = s"http://${name}한.example/path"
      // URI does not accept each host from the generator, and that is not what this tests.
      Either.catchOnly[URISyntaxException](new URI(uri)).toOption match {
        case None =>
          Result.success
        case Some(_) =>
          withRedirect(utf8(uri)) {
            val expected = followAll(uri)
            val actual   = followAll(redirectUri)
            Result.all(
              expected.zip(actual).map {
                case ((_, Right(expectedLines)), (_, actualLines)) =>
                  actualLines ==== Right(expectedLines)
                case ((_, Left(error)), (_, actualError)) =>
                  Result.all(
                    List(
                      error ==== HttpError.malformedUrl(URI.create(uri), "Invalid host"),
                      actualError ==== Left(
                        HttpError.malformedUrl(URI.create(redirectUri), s"Invalid host in the redirect to $uri")
                      ),
                    )
                  )
              }
            )
          }
      }
    }

  def testRedirectCredentials: Result =
    withRedirect(utf8("http://한글.example/path")) {
      Result.all(
        List(
          "http://한글.example/redirect"           -> 1,
          "http://xn--bj0bj06e.example/redirect" -> 1,
          "http://other.example/redirect"        -> 0,
        ).map {
          case (uri, expectedCount) =>
            val headers = Request.Headers(List(Request.Header("Authorization" -> "secret")))
            Http
              .request(Request(URI.create(uri), Request.Method.get, headers, Request.Params.empty, Body.empty))
              .map(response => sentLines(response.headers).count(_.endsWith(": secret"))) ==== Right(expectedCount)
        }
      )
    }

  def testRedirectInvalidHost: Result =
    Result.all(
      List(
        // The conversion changes the fullwidth slash to a slash, so the host would be a.
        utf8("http://a\uff0fb.example/") -> "http://a\uff0fb.example/",
        utf8("http://한..example/")       -> "http://한..example/",
        utf8("//한..example/")            -> "http://한..example/",
        // Java 25 does not accept this host in a URL, and older ones do.
        utf8("http://한<b.example/")      -> "http://한<b.example/",
        // The host is in ISO-8859-1 and not in UTF-8.
        "http://\u00e9.example/"         -> "http://\ufffd.example/",
      ).map {
        case (location, expectedLocation) =>
          val expected =
            HttpError.malformedUrl(URI.create(redirectUri), s"Invalid host in the redirect to $expectedLocation")
          withRedirect(location) {
            Result.all(followAll(redirectUri).map { case (_, actual) => (actual ==== Left(expected)).log(location) })
          }
      }
    )

  /** It has the response of a redirect without a server, and counts the calls of disconnect. */
  private final class RedirectConnection(uri: URI, location: String, disconnectCount: AtomicInteger)
      extends HttpURLConnection(uri.toURL) {
    override def connect(): Unit                      = ()
    override def usingProxy(): Boolean                = false
    override def getResponseCode: Int                 = 302
    override def getHeaderField(name: String): String = location
    override def disconnect(): Unit                   = {
      disconnectCount.incrementAndGet()
      ()
    }
  }

  def testRedirectInvalidHostDisconnect: Result = {
    val disconnectCount = new AtomicInteger(0)
    val uri             = URI.create(redirectUri)
    val connection      =
      Connection.httpConnection(new RedirectConnection(uri, utf8("http://한..example/"), disconnectCount))
    Result.all(
      List(
        Redirect.follow(uri, connection, Request.Method.get, Request.Headers.empty).void ====
          Left(HttpError.malformedUrl(uri, "Invalid host in the redirect to http://한..example/")),
        disconnectCount.get ==== 1,
      )
    )
  }

  def testRedirectInvalidHostSecrets: Result =
    Result.all(
      List("http://user:password@한..example/a?token=1", "//user:password@한..example/a?token=1").map { location =>
        withRedirect(utf8(location)) {
          Http.get(redirectUri, Request.Params.empty).leftMap(HttpError.render) ====
            Left(s"Invalid host in the redirect to http://***@한..example/a?***. URL: $redirectUri")
        }
      }
    )

  /** A redirect to a different protocol is not followed, so its host does not matter. */
  def testRedirectOtherProtocol: Result = {
    val location = utf8("https://한..example/")
    Result.all(
      List(
        withRedirect(location) {
          Http
            .request(requestTo(redirectUri, Request.Method.get))
            .map(response =>
              (response.status.status, Response.Headers.find("Location", response.headers).flatMap(_.headOption))
            ) ==== Right((302, Some(location)))
        },
        withRedirect(utf8("unknown://한..example/")) {
          Http.request(requestTo(redirectUri, Request.Method.get)) match {
            case Left(HttpError.IoError(error)) =>
              error.getMessage ==== "The Location of the redirect is not a valid URL: unknown protocol: unknown"
            case actual @ (Left(_) | Right(_)) =>
              Result.failure.log(s"IoError was expected but got: ${actual.fold(HttpError.render, _ => "a response")}")
          }
        },
      )
    )
  }

}
