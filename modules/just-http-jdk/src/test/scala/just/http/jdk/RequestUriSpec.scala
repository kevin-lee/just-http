package just.http.jdk

import hedgehog._
import hedgehog.runner._
import just.http.core.Gens.ListRange
import just.http.core.{Body, Gens, Request}

import java.net.URI

/** These tests use a local server to see the URI as the client sent it, before anything decodes it.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
object RequestUriSpec extends Properties {

  override def tests: List[Test] = List(
    example("test the URI that the server gets without params", testWithoutParams),
    example("test the URI that the server gets with params", testWithParams),
    example("test the URI that the server gets with user info", testWithUserInfo),
    property("test the URI that the server gets with any percent-encoded character", testAnyPercentEncoded),
  )

  private val requestUriHeader: String = "X-Request-Uri"

  private def findRequestUri(headers: Response.Headers): Option[String] =
    Response.Headers.find(requestUriHeader, headers).flatMap(_.headOption)

  /** Send a request with each way that puts the params in the URI, and return the URIs that the server got. */
  private def sentUris(
    userInfo: String,
    pathAndQuery: String,
    params: List[(String, String)]
  ): List[(String, Either[HttpError, Option[String]])] =
    TestServer.withServer { exchange =>
      exchange.getResponseHeaders.add(requestUriHeader, exchange.getRequestURI.toString)
      exchange.sendResponseHeaders(200, -1L)
    } { serverUri =>
      def request(method: Request.Method): Request =
        Request(
          URI.create(s"http://$userInfo${serverUri.getRawAuthority}$pathAndQuery"),
          method,
          Request.Headers.empty,
          Request.Params(params.map(Request.Param(_))),
          Body.empty
        )
      List(
        "GET"      -> Http.request(request(Request.Method.get)).map(response => findRequestUri(response.headers)),
        "HEAD"     -> Http.request(request(Request.Method.head)).map(response => findRequestUri(response.headers)),
        "download" -> Http.download(request(Request.Method.get))((_, headers, _) => findRequestUri(headers)),
      )
    }

  private def assertSentUri(
    userInfo: String,
    pathAndQuery: String,
    params: List[(String, String)],
    expected: String
  ): Result =
    Result.all(
      sentUris(userInfo, pathAndQuery, params).map {
        case (name, actual) => (actual ==== Right(Some(expected))).log(s"$name $pathAndQuery")
      }
    )

  def testWithoutParams: Result = Result.all(
    List(
      ""                                    -> "/",
      "/get"                                -> "/get",
      "/get?q=1"                            -> "/get?q=1",
      "/get?q=1#fragment"                   -> "/get?q=1",
      "/a%2Fb%25c%26d?q=a%26b%3Dc%25%2Bd+e" -> "/a%2Fb%25c%26d?q=a%26b%3Dc%25%2Bd+e",
    ).map { case (pathAndQuery, expected) => assertSentUri("", pathAndQuery, List.empty, expected) }
  )

  def testWithParams: Result = {
    val params  = List("k" -> "v w", "" -> "ignored", "a&b" -> "c=d%2F+e")
    val encoded = "k=v%20w&a%26b=c%3Dd%252F%2Be"
    Result.all(
      List(
        ""                             -> s"/?$encoded",
        "/get"                         -> s"/get?$encoded",
        "/get?q=1"                     -> s"/get?q=1&$encoded",
        "/get?q=1#fragment"            -> s"/get?q=1&$encoded",
        "/a%2Fb%25c?q=a%26b%25%2F#%25" -> s"/a%2Fb%25c?q=a%26b%25%2F&$encoded",
      ).map { case (pathAndQuery, expected) => assertSentUri("", pathAndQuery, params, expected) }
    )
  }

  // The host is wrong when %40 in the user info is decoded to @.
  def testWithUserInfo: Result =
    assertSentUri("user:p%40ss@", "/get?q=1", List("k" -> "v w"), "/get?q=1&k=v%20w")

  def testAnyPercentEncoded: Property =
    for {
      pathByte  <- Gen.int(Range.linear(0, 255)).map(byte => f"%%$byte%02X").log("pathByte")
      queryByte <- Gen.int(Range.linear(0, 255)).map(byte => f"%%$byte%02X").log("queryByte")
      params    <- Gens.genUniqueAlphaNumStringPairs(5, 5, ListRange((0, 5))).log("params")
    } yield {
      val pathAndQuery = s"/a${pathByte}b?q=c${queryByte}d"
      val expected     = (pathAndQuery :: params.map { case (name, value) => s"$name=$value" }).mkString("&")
      assertSentUri("", pathAndQuery, params, expected)
    }

}
