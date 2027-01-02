package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.CrossVersion.JavaConverters._
import just.http.core.Gens.ListRange
import just.http.core.{Gens, Request}

import java.net.{HttpURLConnection, URI, URISyntaxException, URLDecoder}
import java.util.Locale
import javax.net.ssl.HttpsURLConnection

/** None of these tests open a network connection.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
object ConnectionSpec extends Properties {

  override def tests: List[Test] = List(
    property("test uri with a valid URI", testUri),
    example("test uri with each form of a valid URI", testUriValidForms),
    property("test uri with an invalid URI should return UriSyntaxError", testUriInvalid),
    example("test uri with each form of an invalid URI", testUriInvalidForms),
    property("test uri should accept the same URIs as URI.create", testUriSameAsUriCreate).withTests(1000),
    example("test urlEncodeWithUtf8", testUrlEncodeWithUtf8),
    property("test buildParams", testBuildParams),
    example("test buildParams should ignore params without a name", testBuildParamsWithoutName),
    example("test buildParams with empty params", testBuildParamsEmpty),
    property("test uriWithParams", testUriWithParams),
    example("test uriWithParams should add the params to each form of a URI", testUriWithParamsForms),
    example("test uriWithParams should return the same URI without params", testUriWithParamsNoParams),
    property("test uriWithParams should add params that decode to the given values", testUriWithParamsRoundTrip),
    property("test toUrl with an absolute URI", testToUrl),
    property("test toUrl with a relative URI", testToUrlRelative),
    example("test toUrl should percent-encode the non-ASCII characters after the authority", testToUrlNonAscii),
    example("test toUrl should convert a non-ASCII host to Punycode", testToUrlNonAsciiHost),
    example("test toUrl should convert a non-ASCII host to the same host as browsers", testToUrlSameHostAsBrowsers),
    example("test toUrl should not change an ASCII host", testToUrlAsciiHost),
    example("test toUrl with each form of an invalid non-ASCII host", testToUrlInvalidHostForms),
    property("test toUrl should never move a part of the host to another part of the URL", testToUrlAnyHost)
      .withTests(1000),
    example("test toUrl with each character that ends or splits the host", testToUrlHostDelimiters),
    example("test toUrl should not change the URI in the error", testToUrlNonAsciiErrors),
    property("test toUrl should encode any Unicode character so that it decodes to itself", testToUrlUnicode),
    example("test toUrl with an unknown protocol", testToUrlUnknownProtocol),
    example("test openConnection should return IoError when it fails", testOpenConnectionFailure),
    example("test toHttpConnection with http", testToHttpConnectionHttp),
    example("test toHttpConnection with https", testToHttpConnectionHttps),
    example("test toHttpConnection with an unsupported connection", testToHttpConnectionUnsupported),
    example("test toHttpConnection should return the errors of toUrl and openConnection", testToHttpConnectionErrors),
    example("test toHttpConnection should accept each form of a valid host and port", testToHttpConnectionValidForms),
    example("test toHttpConnection should not keep the user info in the URL", testToHttpConnectionWithoutUserInfo),
    property("test toHttpConnection with a port that is in range", testToHttpConnectionPortInRange),
    property("test toHttpConnection with a port that is out of range", testToHttpConnectionPortOutOfRange),
    example(
      "test toHttpConnection with each form of a port that is out of range",
      testToHttpConnectionInvalidPortForms
    ),
    example("test toHttpConnection with each form of a URI without a host", testToHttpConnectionNoHostForms),
    example("test setMethod", testSetMethod),
    property("test setRequestHeaders", testSetRequestHeaders),
    example("test setRequestHeaders should ignore headers without a name", testSetRequestHeadersWithoutName),
  )

  private def params(pairs: List[(String, String)]): Request.Params =
    Request.Params(pairs.map(Request.Param(_)))

  private def unexpected[A](actual: Either[HttpError, A], expected: String): Result =
    Result
      .failure
      .log(s"$expected was expected")
      .log(actual.fold(error => s"Left(${HttpError.render(error)})", value => s"Right(${String.valueOf(value)})"))

  private def withHttpConnection(uri: String)(f: HttpURLConnection => Result): Result =
    Connection.toHttpConnection(URI.create(uri)) match {
      case Right(Connection.HttpConnection(connection)) => f(connection)
      case actual @ Left(_) => unexpected(actual, "Right(HttpConnection)")
    }

  def testUri: Property = for {
    path <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
  } yield {
    val uri = s"http://localhost:8000/$path?a=b"
    Connection.uri(uri) ==== Right(URI.create(uri))
  }

  def testUriValidForms: Result = Result.all(
    List(
      "",
      "/path",
      "?a=b",
      "//localhost/path",
      "http://localhost",
      "HTTP://LOCALHOST:8000/",
      "https://user:password@localhost:8443/path;p=1?a=b&c=d#fragment",
      "http://127.0.0.1:8000/",
      "http://[::1]:8000/",
      "http://host_name/path",
      "http://localhost/a%20b?c=%ED%95%9C",
      "http://localhost/한글?é=값",
      "http:///path",
      "mailto:user@localhost",
      "file:/tmp",
    ).map(uri => Connection.uri(uri) ==== Right(URI.create(uri)))
  )

  /** It compares the cause with the exception that Java throws for the same URI. getInput is not always the whole URI,
    * because Java 25 removes the spaces at the start and the end, and replaces repeated spaces with one space.
    */
  private def assertUriSyntaxException(actual: URISyntaxException, uri: String): Result =
    Either.catchOnly[URISyntaxException](new URI(uri)) match {
      case Left(expected) =>
        Result.all(
          List(
            actual.getInput ==== expected.getInput,
            actual.getReason ==== expected.getReason,
            actual.getIndex ==== expected.getIndex,
          )
        )
      case Right(validUri) =>
        Result.failure.log(s"URISyntaxException was expected but got: ${validUri.toString}")
    }

  def testUriInvalid: Property = for {
    before  <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("before")
    illegal <- Gen.elementUnsafe(" \"<>\\^`{|}".toList).log("illegal")
    after   <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("after")
  } yield {
    val validPart = s"http://localhost:8000/$before"
    val uri       = s"$validPart${illegal.toString}$after"
    Connection.uri(uri) match {
      case Left(HttpError.UriSyntaxError(invalidUri, cause)) =>
        Result.all(
          List(
            invalidUri ==== uri,
            assertUriSyntaxException(cause, uri),
            cause.getIndex ==== validPart.length,
          )
        )
      case actual => unexpected(actual, "Left(UriSyntaxError)")
    }
  }

  def testUriInvalidForms: Result = Result.all(
    List(
      "http://a b",
      "http://",
      "http:",
      ":",
      "1http://localhost",
      "http://localhost/%z",
      "http://[::1",
      "http://localhost/ ",
      " http://localhost/",
      "http://localhost/a  b",
      " ",
    ).map { uri =>
      Connection.uri(uri) match {
        case Left(HttpError.UriSyntaxError(invalidUri, cause)) =>
          Result.all(List(invalidUri ==== uri, assertUriSyntaxException(cause, uri)))
        case actual => unexpected(actual, "Left(UriSyntaxError)")
      }
    }
  )

  def testUriSameAsUriCreate: Property =
    for {
      uri <- Gen.string(Gen.elementUnsafe("ab01:/?#[]@%.- ^한".toList), Range.linear(0, 10)).log("uri")
    } yield Connection.uri(uri).toOption ====
      Either.catchOnly[IllegalArgumentException](URI.create(uri)).toOption

  def testUrlEncodeWithUtf8: Result =
    Connection.urlEncodeWithUtf8(
      List("a b" -> "c d", "a+b" -> "c&d=e", "한글" -> "é", "" -> "").map(Request.Param(_))
    ) ==== List(
      "a%20b"              -> "c%20d",
      "a%2Bb"              -> "c%26d%3De",
      "%ED%95%9C%EA%B8%80" -> "%C3%A9",
      ""                   -> "",
    )

  def testBuildParams: Property =
    for {
      pairs <- Gens.genUniqueAlphaNumStringPairs(10, 10, ListRange((0, 10))).log("pairs")
    } yield Connection.buildParams(params(pairs)) ====
      pairs.map { case (name, value) => s"$name=$value" }.mkString("&")

  def testBuildParamsWithoutName: Result =
    Connection.buildParams(params(List("a" -> "1", "" -> "2", "b" -> "", "c d" -> "3 4"))) ====
      "a=1&b=&c%20d=3%204"

  def testBuildParamsEmpty: Result =
    Connection.buildParams(Request.Params.empty) ==== ""

  def testUriWithParams: Property = for {
    path  <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
    pairs <- Gens.genUniqueAlphaNumStringPairs(10, 10, ListRange((1, 10))).log("pairs")
  } yield {
    val query = pairs.map { case (name, value) => s"$name=$value" }.mkString("&")
    Connection.uriWithParams(URI.create(s"https://user@localhost:8443/$path"), params(pairs)) ====
      Right(URI.create(s"https://user@localhost:8443/$path?$query"))
  }

  def testUriWithParamsForms: Result = {
    val someParams = params(List("k" -> "v w", "" -> "ignored", "e" -> ""))
    val encoded    = "k=v%20w&e="
    Result.all(
      List(
        ""                                      -> s"?$encoded",
        "/path"                                 -> s"/path?$encoded",
        "http://localhost"                      -> s"http://localhost?$encoded",
        "http://localhost/path"                 -> s"http://localhost/path?$encoded",
        "http://localhost/path?"                -> s"http://localhost/path?$encoded",
        "http://localhost/path?q=1"             -> s"http://localhost/path?q=1&$encoded",
        "http://localhost/path?k=1"             -> s"http://localhost/path?k=1&$encoded",
        "http://localhost/path?q"               -> s"http://localhost/path?q&$encoded",
        "http://localhost/path#a?b"             -> s"http://localhost/path?$encoded#a?b",
        "http://localhost/path?#a"              -> s"http://localhost/path?$encoded#a",
        "http://localhost/path?q=1/?#"          -> s"http://localhost/path?q=1/?&$encoded#",
        "https://u:p%40@[::1]:8443/a;b?q=1#c"   -> s"https://u:p%40@[::1]:8443/a;b?q=1&$encoded#c",
        "http://localhost/%2F%25?%26%3D%25#%25" -> s"http://localhost/%2F%25?%26%3D%25&$encoded#%25",
        "http://localhost/한글?é=값"               -> s"http://localhost/한글?é=값&$encoded",
        "http://%5Ba:b%5D/path"                 -> s"http://%5Ba:b%5D/path?$encoded",
      ).map {
        case (uri, expected) =>
          Connection.uriWithParams(URI.create(uri), someParams).map(_.toString) ==== Right(expected)
      }
    )
  }

  def testUriWithParamsNoParams: Result = Result.all(
    for {
      uri      <- List(
                    "",
                    "http://localhost",
                    "http://localhost/path",
                    "http://localhost/path?",
                    "https://u:p%40@localhost:8443/%2F%25?q=%26%25+1#%23",
                  )
      noParams <- List(List.empty[(String, String)], List("" -> "ignored"))
    } yield Connection.uriWithParams(URI.create(uri), params(noParams)).map(_.toString) ==== Right(uri)
  )

  def testUriWithParamsRoundTrip: Property =
    for {
      pairs <- Gens.genUniqueUnicodeStringPairs(5, 10, ListRange((1, 5))).log("pairs")
    } yield Connection.uriWithParams(URI.create("http://localhost/path?q=1"), params(pairs)).map { uri =>
      uri.getRawQuery.split("&").toList.map(_.split("=", 2).toList.map(URLDecoder.decode(_, "UTF-8")))
    } ==== Right(List("q", "1") :: pairs.map { case (name, value) => List(name, value) })

  def testToUrl: Property = for {
    path <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
  } yield {
    val uri = s"http://localhost:8000/$path"
    Connection.toUrl(URI.create(uri)).map(_.toExternalForm) ==== Right(uri)
  }

  def testToUrlRelative: Property = for {
    path <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
  } yield {
    val uri = URI.create(s"/$path")
    Connection.toUrl(uri) ==== Left(HttpError.NonAbsoluteUri(uri))
  }

  def testToUrlNonAscii: Result = Result.all(
    List(
      "http://localhost/한글?é=값"                     -> "http://localhost/%ED%95%9C%EA%B8%80?%C3%A9=%EA%B0%92",
      "http://localhost/a%20한%2F?q=%ED+값%25"        -> "http://localhost/a%20%ED%95%9C%2F?q=%ED+%EA%B0%92%25",
      "http://localhost?값"                          -> "http://localhost?%EA%B0%92",
      "http://localhost/a#값"                        -> "http://localhost/a#%EA%B0%92",
      // A character outside the Basic Multilingual Plane has two chars.
      "http://localhost/\ud83d\ude00"               -> "http://localhost/%F0%9F%98%80",
      // The composed and the decomposed forms of a character can name different resources.
      "http://localhost/\u00e9"                     -> "http://localhost/%C3%A9",
      "http://localhost/e\u0301"                    -> "http://localhost/e%CC%81",
      // URI accepts half of a surrogate pair, which UTF-8 cannot encode, so it is sent as an encoded question mark.
      s"http://localhost/${0xd800.toChar.toString}" -> "http://localhost/%3F",
      // The user info is not sent as it is, so it does not change.
      "http://한글@[::1]:8000/한"                      -> "http://한글@[::1]:8000/%ED%95%9C",
      "http://a_b/../한/./b//c?/../?"                -> "http://a_b/../%ED%95%9C/./b//c?/../?",
      "file:/한"                                     -> "file:/%ED%95%9C",
    ).map {
      case (uri, expected) =>
        Connection.toUrl(URI.create(uri)).map(_.toExternalForm) ==== Right(expected)
    }
  )

  private def assertUrl(uri: String, expected: String): Result =
    (Connection.toUrl(URI.create(uri)).map(_.toExternalForm) ==== Right(expected)).log(uri)

  def testToUrlNonAsciiHost: Result = Result.all(
    List(
      "http://한글.example/"                 -> "http://xn--bj0bj06e.example/",
      "https://한글.example"                 -> "https://xn--bj0bj06e.example",
      "HTTP://WWW.한글.example./"            -> "http://www.xn--bj0bj06e.example./",
      "http://한글:8000/한?글#é"               -> "http://xn--bj0bj06e:8000/%ED%95%9C?%EA%B8%80#%C3%A9",
      "http://user:p%40@한글.example:80/a@한" -> "http://user:p%40@xn--bj0bj06e.example:80/a@%ED%95%9C",
      "http://é@한글.example?a@b"            -> "http://é@xn--bj0bj06e.example?a@b",
      "http://a_b.한글/"                     -> "http://a_b.xn--bj0bj06e/",
      // The ideographic full stop is a dot too.
      "http://한글\u3002example/"            -> "http://xn--bj0bj06e.example/",
      // The composed, the decomposed and the upper case forms are the same host.
      "http://\u00e9.example/"             -> "http://xn--9ca.example/",
      "http://e\u0301.example/"            -> "http://xn--9ca.example/",
      "http://\u00c9.example/"             -> "http://xn--9ca.example/",
      "http://\ud83d\ude00.example/"       -> "http://xn--e28h.example/",
      // A hyphen can be at each place of a label.
      "http://-한-.example/"                -> "http://xn-----1p7k.example/",
      "http://ab--한.example/"              -> "http://xn--ab---yo6t.example/",
      // A label that is already in Punycode does not change.
      "http://한.xn--fa-hia.example/"       -> "http://xn--6q8b.xn--fa-hia.example/",
    ).map { case (uri, expected) => assertUrl(uri, expected) }
  )

  /** The expected hosts are the ones of the WHATWG URL class in Node.js. java.net.IDN gives a different host for each. */
  def testToUrlSameHostAsBrowsers: Result = Result.all(
    List(
      "http://faß.de/"                                         -> "http://xn--fa-hia.de/",
      "http://FA\u1e9e.de/"                                    -> "http://xn--fa-hia.de/",
      "http://βόλος.com/"                                      -> "http://xn--nxasmm1c.com/",
      // The zero width joiner.
      "http://\u0dc1\u0dca\u200d\u0dbb\u0dd3.com/"             -> "http://xn--10cl1a0b660p.com/",
      // The zero width non-joiner.
      "http://\u0646\u0627\u0645\u0647\u200c\u0627\u06cc.com/" -> "http://xn--mgba3gch31f060k.com/",
      // The lower case form of this character is newer than Unicode 3.2.
      "http://\u023a.example/"                                 -> "http://xn--cgj.example/",
    ).map { case (uri, expected) => assertUrl(uri, expected) }
  )

  // The conversion does not accept an empty label or a label with more than 63 characters.
  def testToUrlAsciiHost: Result = Result.all(
    List(
      "http://Example.COM:80/",
      "http://xn--bj0bj06e.example/",
      "http://a_b.example/",
      "http://a..b/",
      s"http://${"a" * 64}.example/",
      "http://user@[::1]:8000/",
      "http://a%20b/",
    ).map(uri => assertUrl(uri, uri))
  )

  def testToUrlInvalidHostForms: Result = Result.all(
    List(
      // The conversion changes these characters to / @ : ? # % and a/c, which would make a different URL.
      "http://a\uff0fb.example/",
      "http://a\uff20b.example/",
      "http://a\uff1a80/",
      "http://a\uff1fb/",
      "http://a\uff03b/",
      "http://\uff0541.example/",
      "http://\u2100.example/",
      "http://한%41/",
      // The conversion does not accept these.
      "http://한..example/",
      "http://\u00ad/",
      s"http://${"한" * 64}.example/",
      s"http://${0xd800.toChar.toString}.example/",
      s"http://${"한." * 50}example/",
      // Browsers do not accept these: a joiner at a wrong place, a character that is not in Unicode, a label that
      // starts with a combining mark, a label with both text directions, and a label that is not valid Punycode.
      "http://한\u200d.example/",
      "http://한\u0378.example/",
      "http://\u0301한.example/",
      "http://\u05d0a.example/",
      "http://xn--a.한/",
    ).map { uri =>
      (Connection.toUrl(URI.create(uri)) ==== Left(HttpError.MalformedUrl(URI.create(uri), "Invalid host"))).log(uri)
    }
  )

  /** The characters that end the host (/ ? #) or split the authority (: @), so the text next to them is correctly not
    * in the host. testToUrlHostDelimiters has them.
    */
  private def isHostDelimiter(char: Char): Boolean = "/?#:@".exists(_ === char)

  def testToUrlAnyHost: Property =
    for {
      host <-
        Gen
          .string(
            Gen.frequency1(
              3 -> Gen.elementUnsafe(
                "aB1.-_한é\u00df\u03c2\u200c\u200d\u3002\u200b\uff0f\uff20\uff1a\uff1f\uff03\uff05\u2100".toList
              ),
              1 -> Gen.unicode.filter(!isHostDelimiter(_))
            ),
            Range.linear(1, 10)
          )
          .log("host")
    } yield {
      // URI does not accept each host from the generator, and that is not what this tests.
      Either.catchOnly[URISyntaxException](new URI(s"http://${host}한:80/path")).toOption.map(Connection.toUrl) match {
        case None | Some(Left(HttpError.MalformedUrl(_, "Invalid host"))) =>
          Result.success
        case Some(Right(url)) =>
          Result.all(
            List(
              url.toExternalForm ==== s"http://${url.getHost}:80/path",
              Result
                .assert(url.getHost.matches("[A-Za-z0-9._-]*xn--[A-Za-z0-9._-]+"))
                .log(url.getHost),
            )
          )
        case Some(actual @ Left(_)) =>
          unexpected(actual, "Right(URL) or Left(MalformedUrl)")
      }
    }

  def testToUrlHostDelimiters: Result = {
    val invalidPortUri = URI.create("http://a:한:80/path")
    Result.all(
      List(
        assertUrl("http://a/한:80/path", "http://a/%ED%95%9C:80/path"),
        assertUrl("http://a?한:80/path", "http://a?%ED%95%9C:80/path"),
        assertUrl("http://a#한:80/path", "http://a#%ED%95%9C:80/path"),
        assertUrl("http://a@한:80/path", "http://a@xn--6q8b:80/path"),
        // The text after the first colon is the port. The reason is the text from Java.
        Connection.toUrl(invalidPortUri) match {
          case Left(HttpError.MalformedUrl(uri, _)) =>
            uri ==== invalidPortUri
          case actual @ (Left(_) | Right(_)) =>
            unexpected(actual, "Left(MalformedUrl)")
        },
      )
    )
  }

  def testToUrlNonAsciiErrors: Result = {
    val relativeUri = URI.create("/한글?é=값")
    val unknownUri  = URI.create("unknown://localhost/한글")
    Result.all(
      List(
        Connection.toUrl(relativeUri) ==== Left(HttpError.NonAbsoluteUri(relativeUri)),
        Connection.toUrl(unknownUri) ==== Left(HttpError.MalformedUrl(unknownUri, "unknown protocol: unknown")),
      )
    )
  }

  // The constructor of URI encodes the other characters that are not legal in a path, for example spaces.
  def testToUrlUnicode: Property =
    for {
      name <- Gen.string(Gen.unicode, Range.linear(1, 20)).log("name")
    } yield {
      val uri = new URI("http", "localhost", s"/$name", "")
      Connection.toUrl(uri).map { url =>
        (url.toExternalForm.forall(_ < 128), URLDecoder.decode(url.getPath.replace("+", "%2B"), "UTF-8"))
      } ==== Right((true, s"/$name"))
    }

  def testToUrlUnknownProtocol: Result = {
    val uri = URI.create("unknown://localhost")
    Connection.toUrl(uri) ==== Left(HttpError.MalformedUrl(uri, "unknown protocol: unknown"))
  }

  // The jrt protocol handler of the JDK throws MalformedURLException, which is an IOException,
  // from openConnection when the path does not start with a slash.
  private val failingUri: URI = URI.create("jrt:no-slash")

  def testOpenConnectionFailure: Result =
    Connection.openConnection(failingUri.toURL) match {
      case Left(HttpError.IoError(_)) => Result.success
      case actual => unexpected(actual, "Left(IoError)")
    }

  def testToHttpConnectionHttp: Result =
    withHttpConnection("http://localhost:8000/get") { connection =>
      Result.all(
        List(
          Result.assert(!classOf[HttpsURLConnection].isInstance(connection)).log("It should not be HTTPS"),
          connection.getURL.toExternalForm ==== "http://localhost:8000/get",
        )
      )
    }

  def testToHttpConnectionHttps: Result =
    withHttpConnection("https://localhost:8443/get") { connection =>
      Result.all(
        List(
          Result.assert(classOf[HttpsURLConnection].isInstance(connection)).log("It should be HTTPS"),
          connection.getURL.toExternalForm ==== "https://localhost:8443/get",
        )
      )
    }

  def testToHttpConnectionUnsupported: Result =
    Connection.toHttpConnection(URI.create("file:///tmp")) match {
      case Left(HttpError.UnsupportedUrlConnection(urlConnection)) =>
        urlConnection.getURL.getProtocol ==== "file"
      case actual => unexpected(actual, "Left(UnsupportedUrlConnection)")
    }

  def testToHttpConnectionErrors: Result = {
    val relativeUri = URI.create("/get")
    Result.all(
      List(
        Connection.toHttpConnection(relativeUri) ==== Left(HttpError.NonAbsoluteUri(relativeUri)),
        Connection.toHttpConnection(failingUri) match {
          case Left(HttpError.IoError(_)) => Result.success
          case actual => unexpected(actual, "Left(IoError)")
        },
      )
    )
  }

  // URI.getHost is null for some of these hosts, but HttpURLConnection accepts them.
  def testToHttpConnectionValidForms: Result = Result.all(
    List(
      "http://localhost",
      "http://localhost:",
      "http://localhost:0/",
      "https://localhost:65535/",
      "http://127.0.0.1:8000/",
      "http://[::1]:8000/",
      "http://a_b:8000/",
    ).map(uri => withHttpConnection(uri)(_.getURL.toExternalForm ==== uri))
  )

  /** HttpURLConnection sends the authority of its URL to a proxy, so the URL must not have a user info. */
  def testToHttpConnectionWithoutUserInfo: Result = Result.all(
    List(
      "http://user:password@localhost:8000/"     -> "http://localhost:8000/",
      "https://user:password@localhost:8443/a"   -> "https://localhost:8443/a",
      "HTTP://user:password@LOCALHOST/"          -> "http://LOCALHOST/",
      "http://user@localhost"                    -> "http://localhost",
      "http://@localhost/"                       -> "http://localhost/",
      "http://:password@localhost/"              -> "http://localhost/",
      "http://user:p%40ss@[::1]:8000/a%2Fb"      -> "http://[::1]:8000/a%2Fb",
      "http://user:password@a_b:8000/"           -> "http://a_b:8000/",
      "http://한:글@한글.example/"                   -> "http://xn--bj0bj06e.example/",
      "http://user:password@localhost?q=a@b/c#f" -> "http://localhost?q=a@b/c#f",
      // The @ is not in the authority.
      "http://localhost/a@b?c=//d@e#//f@g"       -> "http://localhost/a@b?c=//d@e#//f@g",
      "http://localhost?q=//a@b"                 -> "http://localhost?q=//a@b",
    ).map {
      case (uri, expected) =>
        withHttpConnection(uri) { connection =>
          Result.all(
            List(
              connection.getURL.toExternalForm ==== expected,
              Option(connection.getURL.getUserInfo) ==== None,
            )
          )
        }.log(uri)
    }
  )

  def testToHttpConnectionPortInRange: Property =
    for {
      port <- Gen.int(Range.linear(0, 65535)).log("port")
    } yield withHttpConnection(s"http://localhost:${port.toString}/")(_.getURL.getPort ==== port)

  private def assertMalformedUrl(uri: String, message: String): Result =
    Connection.toHttpConnection(URI.create(uri)) ==== Left(HttpError.MalformedUrl(URI.create(uri), message))

  def testToHttpConnectionPortOutOfRange: Property =
    for {
      port <- Gen.int(Range.linear(65536, 1000000)).log("port")
    } yield assertMalformedUrl(
      s"http://localhost:${port.toString}/",
      s"Port out of range: ${port.toString}"
    )

  def testToHttpConnectionInvalidPortForms: Result = Result.all(
    List(
      "http://localhost:65536"                -> "65536",
      "https://localhost:99999/한글?q=1#f"      -> "99999",
      "http://localhost:2147483647/"          -> "2147483647",
      "http://user:password@localhost:99999/" -> "99999",
      "http://[::1]:99999/"                   -> "99999",
      "http://a_b:99999/"                     -> "99999",
      "http://한글:99999/"                      -> "99999",
    ).map { case (uri, port) => assertMalformedUrl(uri, s"Port out of range: $port") }
  )

  def testToHttpConnectionNoHostForms: Result = Result.all(
    List(
      "http:///foo",
      "https:///foo",
      "http:/foo",
      "http:foo",
      "http://?q=1",
      "http://#f",
      // Java connects to the local computer for these.
      "http://:8000/",
      "http://user@/",
      "http://user@:8000/",
      // URL has no host when the authority has more than one @. Without the user info, it has one.
      "http://a@b@localhost/",
      // It has no host and an invalid port.
      "http://:99999/",
    ).map(assertMalformedUrl(_, "No host"))
  )

  def testSetMethod: Result = Result.all(
    List(
      Request.Method.get    -> "GET",
      Request.Method.post   -> "POST",
      Request.Method.put    -> "PUT",
      Request.Method.delete -> "DELETE",
      Request.Method.head   -> "HEAD",
    ).map {
      case (method, expected) =>
        withHttpConnection("http://localhost:8000") { connection =>
          Connection.setMethod(Connection.httpConnection(connection), method)
          connection.getRequestMethod ==== expected
        }
    }
  )

  def testSetRequestHeaders: Property =
    for {
      headers <- Gens.genHeaders(5, 5, ListRange((0, 10))).log("headers")
    } yield withHttpConnection("http://localhost:8000") { connection =>
      Connection.setRequestHeaders(
        Connection.httpConnection(connection),
        Request.Headers(headers.map(Request.Header(_)))
      )
      connection
        .getRequestProperties
        .asScala
        .toList
        .map { case (name, values) => (name, values.asScala.toList) }
        .sortBy {
          case (name, _) => name
        } ==== headers.map { case (name, value) => (name.toLowerCase(Locale.ENGLISH), List(value)) }.sortBy {
        case (name, _) => name
      }
    }

  def testSetRequestHeadersWithoutName: Result =
    withHttpConnection("http://localhost:8000") { connection =>
      Connection.setRequestHeaders(
        Connection.httpConnection(connection),
        Request.Headers(List("" -> "ignored", "a" -> "1").map(Request.Header(_)))
      )
      connection.getRequestProperties.asScala.toList.map {
        case (name, values) => (name, values.asScala.toList)
      } ==== List("a" -> List("1"))
    }
}
