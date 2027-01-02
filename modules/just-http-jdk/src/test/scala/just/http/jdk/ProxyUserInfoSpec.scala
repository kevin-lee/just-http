package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.Request
import just.http.jdk.NonAsciiHostSpec.{
  echoResponse,
  followAll,
  redirectUri,
  requestLineAndHost,
  sendAll,
  withExampleProxy,
  withRedirect
}

import java.util.concurrent.atomic.AtomicReference

/** These tests use a local server as the proxy for the hosts in .example, and check that it does not get the user info
  * of a URI.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
object ProxyUserInfoSpec extends Properties {

  override def tests: List[Test] = List(
    example("test that each method sends no user info to a proxy", testEachMethod),
    property("test that a proxy gets the same request with any user info", testAnyUserInfo),
    example("test that a redirect sends no user info to a proxy", testRedirect),
    example("test that an https request sends no user info to a proxy", testHttps),
  )

  def testEachMethod: Result = withExampleProxy(echoResponse) {
    val actual = sendAll("http://user:p%40ss@a.example/x?q=1#f")
    Result.all(
      (actual ==== sendAll("http://a.example/x?q=1#f")) ::
        actual.map {
          case (method, lines) =>
            lines.map(requestLineAndHost) ==== Right(
              List(s"${Request.Method.render(method)} http://a.example/x?q=1 HTTP/1.1", "Host: a.example").sorted
            )
        }
    )
  }

  private def genUserInfoPart: Gen[String] =
    Gen
      .list(
        Gen.frequency1(
          3 -> Gen.alphaNum.map(_.toString),
          1 -> Gen.element1(
            "%40",
            "%3A",
            "%2F",
            "%25",
            "-",
            ".",
            "_",
            "~",
            "!",
            "$",
            "&",
            "'",
            "(",
            ")",
            "*",
            "+",
            ",",
            ";",
            "=",
            "한"
          )
        ),
        Range.linear(0, 10)
      )
      .map(_.mkString)

  def testAnyUserInfo: Property =
    for {
      user      <- genUserInfoPart.log("user")
      separator <- Gen.element1("", ":").log("separator")
      password  <- genUserInfoPart.log("password")
    } yield withExampleProxy(echoResponse) {
      sendAll(s"http://$user$separator$password@a.example/x") ==== sendAll("http://a.example/x")
    }

  /** A relative location is resolved with the URL of the request before it. */
  def testRedirect: Result =
    Result.all(
      for {
        startUri                <- List(redirectUri, redirectUri.replace("://", "://user:password@"))
        (location, expectedUri) <- List(
                                     "http://user:password@a.example/x" -> "http://a.example/x",
                                     "//user:password@a.example/x"      -> "http://a.example/x",
                                     "http://user:pass word@a.example/" -> "http://a.example/",
                                     "/x?q=1"                           -> "http://start.example/x?q=1",
                                   )
      } yield withRedirect(location) {
        Result
          .all(
            followAll(startUri).map {
              case (method, actual) =>
                actual.map(requestLineAndHost) ==== Right(
                  List(
                    s"${Request.Method.render(method)} $expectedUri HTTP/1.1",
                    s"Host: ${expectedUri.drop("http://".length).takeWhile(_ =!= '/')}"
                  ).sorted
                )
            }
          )
          .log(s"$startUri $location")
      }
    )

  /** The proxy refuses the tunnel, so it gets only the CONNECT requests. */
  def testHttps: Result = {
    val heads = new AtomicReference(List.empty[String])
    withExampleProxy { head =>
      val _ = heads.updateAndGet(head :: _)
      "HTTP/1.1 403 Test\r\nConnection: close\r\nContent-Length: 0\r\n\r\n".getBytes(charsets.Utf8)
    } {
      val requestCount = sendAll("https://user:password@a.example/x").length
      val actual       = heads.get
      Result.all(
        (actual.length ==== requestCount) ::
          actual.map { head =>
            Result.all(
              List(
                head.takeWhile(_ =!= '\r') ==== "CONNECT a.example:443 HTTP/1.1",
                Result.diff(head, "password")(!_.contains(_)),
              )
            )
          }
      )
    }
  }

}
