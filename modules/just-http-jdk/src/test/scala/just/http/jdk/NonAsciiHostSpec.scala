package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.{Body, Request}

import java.io.IOException
import java.net.{InetSocketAddress, Proxy, ProxySelector, SocketAddress, URI}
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
    example("test that nothing is sent when the host is invalid", testInvalidHost),
  )

  private val allMethods: List[Request.Method] =
    List(Request.Method.get, Request.Method.head, Request.Method.post, Request.Method.put, Request.Method.delete)

  private val downloadMethods: List[Request.Method] = List(Request.Method.get, Request.Method.post)

  /** The request that the server got is in the headers of the response, so that HEAD can have it too. */
  private def echoResponse(head: String): Array[Byte] =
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

  private def withExampleProxy[A](handler: String => Array[Byte])(f: => A): A =
    TestServer.withRawHandler(handler) { proxyUri =>
      val other = ProxySelector.getDefault
      ProxySelector.setDefault(new ExampleProxySelector(proxyUri, other))
      try f
      finally ProxySelector.setDefault(other)
    }

  private def requestTo(uri: String, method: Request.Method): Request =
    Request(URI.create(uri), method, Request.Headers.empty, Request.Params.empty, Body.empty)

  /** Send a request in each way, and return the lines that the server got. */
  private def sendAll(uri: String): List[(Request.Method, Either[HttpError, List[String]])] =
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

  def testInvalidHost: Result = {
    val requestCount = new AtomicInteger(0)
    withExampleProxy { head =>
      requestCount.incrementAndGet()
      echoResponse(head)
    } {
      // Java converts the fullwidth slash to a slash, so the host would be a.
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

}
