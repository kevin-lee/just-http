package just.http.core

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._

/** @author Kevin Lee
  * @since 2027-01-02
  */
object UriSecretsSpec extends Properties {

  override def tests: List[Test] = List(
    property("test hide should hide a password that is not percent-encoded", testPasswordNotEncoded),
    property("test hide should hide a password in a URI without a scheme", testPasswordWithoutScheme),
    example("test hide should hide each form of a misplaced user info", testMisplacedUserInfo),
    example("test hide should not change a URI without a user info and a query", testUriWithoutSecrets),
    property("test hide should not change an at sign after a valid host and port", testAtSignAfterHostAndPort),
    example("test hideInText should hide a misplaced user info of a URL inside the text", testText),
    example("test hideInText should not need much time for a long text with many URLs", testLongText),
    example("test hideInMessage should hide the given URI, another URL and a query", testMessage),
    example("test hideInMessage should not change a message without secrets", testMessageWithoutSecrets),
    example("test hideInMessage should hide the host and the port that can be a part of the password", testMisreadHost),
    example("test hasMisplacedUserInfo", testHasMisplacedUserInfo),
  )

  private def genText: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(1, 20))

  /** Each part of the password has the text secret. Between the parts, there is a character that ends the authority. */
  private def genPassword: Gen[String] =
    for {
      first     <- genText
      delimiter <- Gen.element1("/", "#", "?", "@/", "/@", ":/", "?@", "#/?")
      second    <- genText
    } yield s"secret-$first${delimiter}secret-$second"

  private def genUser: Gen[String] =
    Gen.choice1(genText, genText.map(name => s"$name@example.com"))

  private def assertNoSecret(uri: String): Result =
    Result.diff(UriSecrets.hide(uri), "secret-")(!_.contains(_)).log(s"uri: $uri")

  def testPasswordNotEncoded: Property = for {
    scheme   <- Gen.element1("http", "https", "HTTP", "ftp", "jar:http").log("scheme")
    user     <- genUser.log("user")
    password <- genPassword.log("password")
  } yield assertNoSecret(s"$scheme://$user:$password@localhost:8000/put")

  def testPasswordWithoutScheme: Property = for {
    user     <- genUser.log("user")
    password <- Gen.choice1(genPassword, genText.map(text => s"secret-$text")).log("password")
  } yield assertNoSecret(s"$user:$password@localhost:8000/put")

  private def assertEach(hide: String => String)(cases: List[(String, String)]): Result =
    Result.all(cases.map { case (text, expected) => (hide(text) ==== expected).log(s"text: $text") })

  def testMisplacedUserInfo: Result =
    assertEach(UriSecrets.hide)(
      List(
        "user:password@localhost:8000/put"                -> "***@localhost:8000/put",
        "user:password@localhost:8000/put?token=secret"   -> "***@localhost:8000/put?***",
        "user:pass/word@localhost/put"                    -> "***@localhost/put",
        "me@example.com:password@localhost/put"           -> "***@localhost/put",
        "token@localhost/put"                             -> "***@localhost/put",
        "http://user:pass/word@localhost:8000/put"        -> "http://***@localhost:8000/put",
        "http://user:pass#word@localhost:8000/put"        -> "http://***@localhost:8000/put",
        "http://user:/password@localhost/put"             -> "http://***@localhost/put",
        "http://user:pa/ss@wo/rd@localhost/put"           -> "http://***@localhost/put",
        "http://user:p@ss/word@localhost/put"             -> "http://***@localhost/put",
        "user:p@ss/word@localhost/put"                    -> "***@localhost/put",
        "http://user:password@localhost/put?a=b@c"        -> "http://***@localhost/put?***",
        // It has the same form as the one with the password p@ss/word.
        "http://user:password@localhost/users/@me"        -> "http://***@me",
        "http://user:pass\n/word@localhost/put"           -> "http://***@localhost/put",
        "http://user:123456/word@localhost/put"           -> "http://***@localhost/put",
        "http://user:12a/word@localhost/put"              -> "http://***@localhost/put",
        "http://me@example.com:pass/word@localhost/put"   -> "http://***@localhost/put",
        "http://user:pass/word@localhost/put?token=a"     -> "http://***@localhost/put?***",
        "http://user:pass/word@[::1]:8000/put"            -> "http://***@[::1]:8000/put",
        "//user:pass/word@localhost/put"                  -> "//***@localhost/put",
        "jar:http://user:pass/word@localhost/a.jar!/"     -> "jar:http://***@localhost/a.jar!/",
        // The text after the at sign can be the end of a secret in the query.
        "http://user:pass?word@localhost:8000/put"        -> "http://***",
        "http://user:pass?wo\nrd@localhost/put"           -> "http://***",
        "http://user:pass/word@localhost/?token=a@secret" -> "http://***",
        "http://localhost:80a/?token=a@secret"            -> "http://***",
        // The number of slashes after the scheme is wrong.
        "http:user:password@localhost/put"                -> "http:***@localhost/put",
        "http:/user:password@localhost/put"               -> "http:/***@localhost/put",
        "https:///user:pass/word@localhost/put"           -> "https:///***@localhost/put",
      )
    )

  private val urisWithoutSecrets: List[String] = List(
    "http://localhost/users/@me",
    "http://localhost:8000/users/@me",
    "http://localhost:65535/a:b@c",
    "http://localhost/a:b@c#top",
    "http://localhost/a//b:c@d",
    "http://localhost#a:b@c",
    "http://[::1]/users/@me",
    "http://[::1]:8000/users/@me",
    "http://한글.example/값/@me",
    "http:///users/@me",
    "localhost/users/@me",
    "localhost:8000/users/@me",
    "/users/a:b@c",
    "//localhost/users/@me",
    "@me",
    "mailto:user@localhost",
    "MAILTO:user@localhost",
    "jar:file:/home/@me/a.jar!/b",
    "file:/home/a:b@c",
    "file:///home/a:b@c",
    "http://user:pass/word",
    "user:password",
    "",
  )

  def testUriWithoutSecrets: Result =
    assertEach(UriSecrets.hide)(urisWithoutSecrets.map(uri => uri -> uri))

  def testAtSignAfterHostAndPort: Property =
    for {
      host <- genText.log("host")
      port <- Gen.int(Range.linear(0, 65535)).log("port")
      path <- genText.log("path")
    } yield assertEach(UriSecrets.hide)(
      List(
        s"http://$host:${port.toString}/$path:@$path",
        s"http://$host/$path:@$path",
        s"$host:${port.toString}/@$path",
      ).map(uri => uri -> uri)
    )

  def testText: Result =
    assertEach(UriSecrets.hideInText)(
      List(
        "Connection:http://user:pass/word@localhost/a"  -> "Connection:http://***@localhost/a",
        "Connection:http://user:password@localhost/?a"  -> "Connection:http://***@localhost/?***",
        "Connection:mailto:user@localhost"              -> "Connection:mailto:user@localhost",
        "Connection:jar:file:/home/@me/a.jar!/"         -> "Connection:jar:file:/home/@me/a.jar!/",
        "invalid url: foo://user:pass#word@localhost/a" -> "invalid url: foo://***@localhost/a",
        "No user@localhost"                             -> "No user@localhost",
      )
    )

  /** Each text needs about a minute when the time is not proportional to the length of the text. */
  def testLongText: Result = {
    val urls = "http://localhost " * 50000
    Result.all(
      List(
        urls                     -> urls,
        s"user@localhost $urls"  -> s"user@localhost $urls",
        s"${urls}user@localhost" -> "http://***@localhost",
      ).map {
        case (text, expected) =>
          val start   = System.nanoTime()
          val actual  = UriSecrets.hideInText(text)
          val seconds = (System.nanoTime() - start) / 1000000000L
          Result.all(
            List(
              Result.assert(actual === expected).log(s"The result for ${text.take(40)} is wrong"),
              Result.diff(seconds, 10L)(_ < _),
            )
          )
      }
    )
  }

  def testMessage: Result =
    Result.all(
      List(
        ("no protocol: token@localhost/put", "token@localhost/put", "no protocol: ***@localhost/put"),
        ("http://user:password@localhost/a (Not found)", "", "http://***@localhost/a (Not found)"),
        ("URL: http://localhost/?token=secret", "http://localhost/", "URL: http://localhost/?***"),
        ("URL: http://localhost/? token=secret", "http://localhost/", "URL: http://localhost/?***"),
        ("no protocol: /put?token=secret", "/get", "no protocol: /put?***"),
        ("no protocol: /put??token=secret#top", "/get", "no protocol: /put??***#top"),
      ).map {
        case (message, uri, expected) =>
          (UriSecrets.hideInMessage(message, uri) ==== expected).log(s"message: $message")
      }
    )

  def testMessageWithoutSecrets: Result =
    Result.all(
      for {
        message <- List("", "Connection refused", "What? See user@localhost", "Really??", "Get http://localhost/@me")
        uri     <- List("", "/", "http://user:password@localhost/?token=secret")
      } yield (UriSecrets.hideInMessage(message, uri) ==== message).log(s"message: $message, uri: $uri")
    )

  def testMisreadHost: Result =
    Result.all(
      List(
        ("ss", "http://user:p@ss/word@localhost/", "***"),
        ("SS: unknown error", "http://user:p@ss/word@localhost/", "***: unknown error"),
        ("No class for ssl", "http://user:p@ss/word@localhost/", "No class for ssl"),
        ("s.s is unknown, sxs is not", "http://user:p@s.s/word@localhost/", "*** is unknown, sxs is not"),
        ("ss", "http://user:p@ss#word@localhost/", "***"),
        ("ss:123 or ss or 123 or 1234", "http://user:p@ss:123/word@localhost/", "***:*** or *** or *** or 1234"),
        ("[::1] is unreachable", "http://user:p@[::1]:80/word@localhost/", "*** is unreachable"),
        ("Port 80 is closed", "http://user:p@:80/word@localhost/", "Port *** is closed"),
        ("localhost:80", "http://user:password@localhost:80/", "localhost:80"),
        ("localhost:80", "http://localhost:80/users/@me", "localhost:80"),
        ("localhost:80", "http://user:password@localhost:80/?email=user@example.com", "localhost:80"),
      ).map {
        case (message, uri, expected) =>
          (UriSecrets.hideInMessage(message, uri) ==== expected).log(s"message: $message, uri: $uri")
      }
    )

  def testHasMisplacedUserInfo: Result =
    Result.all(
      List(
        "user:password@localhost/",
        "http://user:pass/word@localhost/",
        "http://user:pass?word@localhost/",
        "http:/user:password@localhost/",
      ).map(uri => (UriSecrets.hasMisplacedUserInfo(uri) ==== true).log(s"uri: $uri")) ++
        ("http://user:password@localhost:99999/?a=b" :: "http://user:p@ss/word@localhost/" :: urisWithoutSecrets)
          .map(uri => (UriSecrets.hasMisplacedUserInfo(uri) ==== false).log(s"uri: $uri"))
    )
}
