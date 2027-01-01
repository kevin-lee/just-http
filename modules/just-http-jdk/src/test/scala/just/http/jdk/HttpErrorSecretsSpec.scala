package just.http.jdk

import hedgehog._
import hedgehog.runner._
import just.http.core.{Body, Request}

import java.io.{PrintWriter, StringWriter}
import java.net.{URI, URISyntaxException}

/** None of these tests open a network connection.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
object HttpErrorSecretsSpec extends Properties {

  override def tests: List[Test] = List(
    property("test the message should hide the user info of the URI", testMessageWithoutUserInfo),
    property("test the message should hide the query of the URI", testMessageWithoutQuery),
    property("test the message and the stack trace should have no secrets for any error", testNoSecretsInStackTrace),
    example("test the message should hide the user info in each form of a URI", testUserInfoForms),
    example("test the message should not change a URI without a user info and a query", testUriWithoutSecrets),
    property("test UriSyntaxError should keep the given exception in its field", testUriSyntaxErrorCause),
    example(
      "test the message of MalformedUrl should hide the secrets in the message from Java",
      testNestedMalformedUrl
    ),
    property("test Http should not show the params in the message of MalformedUrl", testParamsInMalformedUrl),
  )

  private def genText: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(1, 20))

  private def requestTo(uri: URI, method: Request.Method): Request =
    Request(uri, method, Request.Headers.empty, Request.Params.empty, Body.empty)

  private def genSecret: Gen[String] = genText.map(text => s"secret-$text")

  private def syntaxError(uri: String, index: Int): URISyntaxException =
    new URISyntaxException(uri, "Illegal character", index)

  /** Each error that has a URI, with its expected message. */
  private def errorsWithUri(uri: String, expected: String): List[(HttpError, String)] = {
    val theUri        = URI.create(uri)
    val urlConnection = theUri.toURL.openConnection()
    List(
      HttpError.unsupportedUrlConnection(urlConnection)                       ->
        s"URLConnection is not supported. URLConnection: ${urlConnection.getClass.getName}:$expected",
      HttpError.uriSyntaxError(uri, syntaxError(uri, 7))                      ->
        s"URI syntax error: URI: $expected - Illegal character at index 7: $expected",
      HttpError.nonAbsoluteUri(theUri)                                        ->
        s"URI is not absolute. URI: $expected",
      HttpError.malformedUrl(theUri, "No host")                               ->
        s"No host. URL: $expected",
      HttpError.unsupportedMethod(requestTo(theUri, Request.Method.put))      ->
        s"PUT method is unsupported for this request: $expected",
      HttpError.unsupportedRequestBody(requestTo(theUri, Request.Method.get)) ->
        s"GET request cannot have a body. URI: $expected",
    )
  }

  private def assertMessages(uri: String, expected: String): Result =
    Result.all(
      errorsWithUri(uri, expected).flatMap {
        case (error, message) =>
          List(
            HttpError.render(error) ==== message,
            error.getMessage ==== message,
          )
      }
    )

  def testMessageWithoutUserInfo: Property = for {
    user     <- genText.log("user")
    password <- genSecret.log("password")
    path     <- genText.log("path")
  } yield assertMessages(s"http://$user:$password@localhost:8000/$path", s"http://***@localhost:8000/$path")

  def testMessageWithoutQuery: Property = for {
    token <- genSecret.log("token")
    path  <- genText.log("path")
  } yield assertMessages(s"http://localhost:8000/$path?token=$token#top", s"http://localhost:8000/$path?***#top")

  private def stackTraceOf(error: HttpError): String = {
    val writer = new StringWriter()
    error.printStackTrace(new PrintWriter(writer, true))
    writer.toString
  }

  def testNoSecretsInStackTrace: Property = for {
    password <- genSecret.log("password")
    token    <- genSecret.log("token")
  } yield {
    val uri = s"http://user:$password@localhost:8000/get?token=$token"
    Result.all(
      errorsWithUri(uri, "http://***@localhost:8000/get?***").map {
        case (error, message) =>
          val stackTrace = stackTraceOf(error)
          Result.all(
            List(
              Result.assert(stackTrace.startsWith(s"${error.getClass.getName}: $message")),
              Result.diff(stackTrace, "secret-")(!_.contains(_)),
            )
          )
      }
    )
  }

  def testUserInfoForms: Result = {
    def render(uri: String): String = HttpError.render(HttpError.malformedUrl(URI.create(uri), "test"))

    def renderInvalid(uri: String): String = HttpError.render(HttpError.uriSyntaxError(uri, syntaxError(uri, -1)))

    Result.all(
      List(
        "http://token@localhost/"                    -> "http://***@localhost/",
        "http://user:p%40ss@localhost"               -> "http://***@localhost",
        "http://us@er:password@localhost/"           -> "http://***@localhost/",
        "http://user:password@/a"                    -> "http://***@/a",
        "http://user:password@a_b:8000/"             -> "http://***@a_b:8000/",
        "http://user:password@[::1]:8000/"           -> "http://***@[::1]:8000/",
        "//user:password@localhost/a"                -> "//***@localhost/a",
        "jar:http://user:password@localhost/a.jar!/" -> "jar:http://***@localhost/a.jar!/",
        "http://user:password@localhost?a@b"         -> "http://***@localhost?***",
        "http://localhost?next=http://u:p@host"      -> "http://localhost?***",
      ).map { case (uri, expected) => render(uri) ==== s"test. URL: $expected" } ++
        List(
          "http://user:pass^word@localhost/" -> "http://***@localhost/",
          "http://user:pass word@localhost/" -> "http://***@localhost/",
          "http://localhost/?token=a b\nc"   -> "http://localhost/?***",
        ).map {
          case (uri, expected) =>
            renderInvalid(uri) ==== s"URI syntax error: URI: $expected - Illegal character: $expected"
        }
    )
  }

  def testUriWithoutSecrets: Result =
    Result.all(
      List(
        "http://localhost:8000/get",
        "http://localhost/users/@me",
        "http://localhost/a//b@c",
        "http://localhost/a:b@c#top",
        "http://localhost/?",
        "mailto:user@localhost",
        "",
      ).map { uri =>
        HttpError.render(HttpError.nonAbsoluteUri(URI.create(uri))) ==== s"URI is not absolute. URI: $uri"
      }
    )

  def testUriSyntaxErrorCause: Property = for {
    password <- genSecret.log("password")
    index    <- Gen.int(Range.linear(-1, 20)).log("index")
  } yield {
    val uri   = s"http://user:$password@local host/"
    val cause = syntaxError(uri, index)
    val error = HttpError.uriSyntaxError(uri, cause)
    Result.all(
      List(
        error ==== HttpError.UriSyntaxError(uri, cause),
        cause.getInput ==== uri,
        error.getCause match {
          case ex: URISyntaxException =>
            Result.all(
              List(
                ex.getInput ==== "http://***@local host/",
                ex.getReason ==== cause.getReason,
                ex.getIndex ==== cause.getIndex,
                ex.getStackTrace.toList ==== cause.getStackTrace.toList,
              )
            )
          case other =>
            Result.failure.log(s"URISyntaxException was expected but got: ${String.valueOf(other)}")
        },
      )
    )
  }

  /** The message of Java has the nested URL only for some URLs, for example for an unknown protocol in a jar URL. */
  def testNestedMalformedUrl: Result =
    Connection.toUrl(URI.create("jar:foo://user:password@localhost/a.jar!/")) match {
      case Left(error) =>
        val message = HttpError.render(error)
        Result.all(
          List(
            Result.diff(message, "password")(!_.contains(_)),
            Result.diff(message, "foo://***@localhost/a.jar!/")(_.contains(_)),
          )
        )
      case Right(url) =>
        Result.failure.log(s"MalformedUrl was expected but got: ${String.valueOf(url)}")
    }

  def testParamsInMalformedUrl: Property =
    for {
      token <- genSecret.log("token")
    } yield Http
      .get("http://user:password@localhost:99999/", Request.Params(List(Request.Param("token" -> token))))
      .fold(HttpError.render, String.valueOf(_)) ====
      "Port out of range: 99999. URL: http://***@localhost:99999/?***"
}
