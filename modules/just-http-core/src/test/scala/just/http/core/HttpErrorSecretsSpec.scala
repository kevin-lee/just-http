package just.http.core

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._

import java.io.{FileNotFoundException, IOException, PrintWriter, StringWriter}
import java.net.{MalformedURLException, URI, URISyntaxException, UnknownHostException}

/** @author Kevin Lee
  * @since 2027-01-02
  */
object HttpErrorSecretsSpec extends Properties {

  override def tests: List[Test] = List(
    property("test the message should hide the user info of the URI", testMessageWithoutUserInfo),
    property("test the message should hide the query of the URI", testMessageWithoutQuery),
    example("test the message should hide the secrets in each form of a URI", testUriForms),
    example("test the message should not change a URI without a user info and a query", testUriWithoutSecrets),
    property("test the message and the stack trace should have no secrets for any error", testNoSecretsInStackTrace),
    property("test the fields should keep the given request and cause", testFields),
    property("test getCause should differ from the given URISyntaxException only in the secrets", testHiddenCause),
    property("test getCause should be the given URISyntaxException when it has no secrets", testCauseWithoutSecrets),
    example("test the stack trace should hide the URL in the message of each cause", testMessagesOfCauses),
    property("test the stack trace should have no secrets for a cause of any type", testNoSecretsForAnyCause),
    property("test getCause should differ from the given cause only in the secrets", testHiddenCauseOfAnyType),
    property("test getCause should be the given cause when no message has secrets", testAnyCauseWithoutSecrets),
    property("test the stack trace should hide the secrets at any depth of the causes", testNestedCauses),
    example(
      "test getCause should keep the exceptions without secrets below a cause with secrets",
      testCleanNestedCause
    ),
    example("test the stack trace should hide the secrets in the suppressed exceptions", testSuppressed),
    example("test the stack trace should hide the secrets when the causes are a cycle", testCyclicCauses),
    example("test a hidden URISyntaxException should keep its cause and suppressed exceptions", testUriSyntaxCause),
    example("test the stack trace should hide the secrets in toString of a cause", testCauseWithToString),
    example("test the cause without a message", testCauseWithoutMessage),
    example(
      "test the stack trace should not show a part of a misplaced user info in an exception of Java",
      testMisplacedUserInfoInJavaException
    ),
    property(
      "test the stack trace should not show a part of a misplaced user info for any cause",
      testMisplacedUserInfoForAnyCause
    ),
    property("test getCause should differ only in the text for a misplaced user info", testCauseForMisplacedUserInfo),
    example("test getCause should be the given cause without a text for a misplaced user info", testCauseWithoutText),
    example("test the stack trace should hide toString of a cause for a misplaced user info", testMisplacedInToString),
    example("test the stack trace should hide the host and the port that are a part of the password", testMisreadHost),
  )

  private def genText: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(1, 20))

  private def genSecret: Gen[String] = genText.map(text => s"secret-$text")

  private def requestTo(uri: String): Request =
    Request(URI.create(uri), Request.Method.put, Request.Headers.empty, Request.Params.empty, Body.empty)

  private def syntaxError(uri: String): URISyntaxException = new URISyntaxException(uri, "Illegal character", 7)

  private def errorsWithCause(request: Request, cause: Exception): List[HttpError] =
    List(
      HttpError.connectionError(request, cause),
      HttpError.timeoutError(request, cause),
      HttpError.responseError(request, cause),
      HttpError.decodingError(request, cause),
    )

  private def allErrors(request: Request, cause: Exception): List[HttpError] =
    HttpError.unexpectedStatus(request, Status(500), none[String]) :: errorsWithCause(request, cause)

  private def assertMessages(uri: String, expected: String): Result =
    Result.all(
      allErrors(requestTo(uri), new RuntimeException("test")).map { error =>
        (error.getMessage ==== s"Error when sending: Put $expected").log(s"uri: $uri")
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

  def testUriForms: Result =
    Result.all(
      List(
        "http://user:password@localhost:8000/put?token=secret" -> "http://***@localhost:8000/put?***",
        "http://token@localhost/"                              -> "http://***@localhost/",
        "http://user:p%40ss@localhost"                         -> "http://***@localhost",
        "http://user:password@[::1]:8000/"                     -> "http://***@[::1]:8000/",
        "//user:password@localhost/"                           -> "//***@localhost/",
        "jar:http://user:password@localhost/a.jar!/"           -> "jar:http://***@localhost/a.jar!/",
        "http://localhost/?a=b?c=d"                            -> "http://localhost/?***",
        "/put?token=secret"                                    -> "/put?***",
        "user:password@localhost:8000/put"                     -> "***@localhost:8000/put",
        "http://user:pass/word@localhost:8000/put"             -> "http://***@localhost:8000/put",
      ).map { case (uri, expected) => assertMessages(uri, expected) }
    )

  def testUriWithoutSecrets: Result =
    Result.all(
      List(
        "http://localhost:8000/put",
        "http://localhost/users/@me",
        "http://localhost/put?",
        "http://localhost/put#user@top",
        "http://한글.example/값",
        "mailto:user@localhost",
        "/put",
        "",
      ).map(uri => assertMessages(uri, uri))
    )

  private def stackTraceOf(error: HttpError): String = {
    val writer = new StringWriter()
    error.printStackTrace(new PrintWriter(writer, true))
    writer.toString
  }

  def testNoSecretsInStackTrace: Property = for {
    password <- genSecret.log("password")
    token    <- genSecret.log("token")
  } yield {
    val uri = s"http://user:$password@localhost:8000/put?token=$token"
    Result.all(
      allErrors(requestTo(uri), syntaxError(uri)).map { error =>
        val stackTrace = stackTraceOf(error)
        Result.all(
          List(
            Result.diff(
              stackTrace,
              s"${error.getClass.getName}: Error when sending: Put http://***@localhost:8000/put?***"
            )(_.startsWith(_)),
            Result.diff(stackTrace, "secret-")(!_.contains(_)),
          )
        )
      }
    )
  }

  def testFields: Property = for {
    password <- genSecret.log("password")
    token    <- genSecret.log("token")
  } yield {
    val uri     = s"http://user:$password@localhost:8000/put?token=$token"
    val request = requestTo(uri)
    val cause   = syntaxError(uri)
    Result.all(
      List(
        HttpError.otherHttpException(request, cause) ==== Some(HttpError.ConnectionError(request, cause)),
        HttpError.timeoutError(request, cause) ==== HttpError.TimeoutError(request, cause),
        HttpError.responseError(request, cause) ==== HttpError.ResponseError(request, cause),
        HttpError.decodingError(request, cause) ==== HttpError.DecodingError(request, cause),
        request.uri.toString ==== uri,
        cause.getInput ==== uri,
      )
    )
  }

  def testHiddenCause: Property = for {
    password <- genSecret.log("password")
    token    <- genSecret.log("token")
  } yield {
    val uri   = s"http://user:$password@localhost:8000/put?token=$token"
    val cause = syntaxError(uri)
    Result.all(
      errorsWithCause(requestTo(uri), cause).map { error =>
        error.getCause match {
          case actual: URISyntaxException =>
            Result.all(
              List(
                actual.getInput ==== "http://***@localhost:8000/put?***",
                actual.getReason ==== cause.getReason,
                actual.getIndex ==== cause.getIndex,
                actual.getStackTrace.toList ==== cause.getStackTrace.toList,
              )
            )
          case actual =>
            Result.failure.log(s"Expected URISyntaxException but got ${String.valueOf(actual)}")
        }
      }
    )
  }

  def testCauseWithoutSecrets: Property = for {
    path <- genText.log("path")
  } yield {
    val uri   = s"http://localhost:8000/$path"
    val cause = syntaxError(uri)
    Result.all(
      errorsWithCause(requestTo(uri), cause).map(error => Option(error.getCause) ==== Some(cause))
    )
  }

  /** It gets the message of the cause as it is in the stack trace, which also has the class of the cause. */
  private def assertCauseInStackTrace(error: HttpError, expected: String): Result =
    Result.diff(stackTraceOf(error), s"Caused by: $expected${System.lineSeparator}")(_.contains(_))

  private val textForMisplacedUserInfo: String =
    "The URL is written wrongly, for example without a scheme or with a character in the user info " +
      "that is not percent-encoded"

  private val uriWithSecrets: String = "http://user:password@localhost:8000/status/404?token=secret"

  /** Each text is a message of Java for the URI of the request or for a different URL. */
  def testMessagesOfCauses: Result =
    Result.all(
      List(
        (
          uriWithSecrets,
          new FileNotFoundException(uriWithSecrets),
          "java.io.FileNotFoundException: http://***@localhost:8000/status/404?***",
        ),
        (
          uriWithSecrets,
          new IOException(s"Server returned HTTP response code: 500 for URL: $uriWithSecrets"),
          "java.io.IOException: Server returned HTTP response code: 500 for URL: " +
            "http://***@localhost:8000/status/404?***",
        ),
        (
          "jar:foo://user:password@localhost/a.jar!/",
          new MalformedURLException("invalid url: foo://user:password@localhost/a.jar!/"),
          "java.net.MalformedURLException: invalid url: foo://***@localhost/a.jar!/",
        ),
        (
          "http://localhost/",
          new FileNotFoundException("http://user:password@example.com/redirected"),
          "java.io.FileNotFoundException: http://***@example.com/redirected",
        ),
        (
          "token@localhost/put",
          new MalformedURLException("no protocol: token@localhost/put"),
          s"java.net.MalformedURLException: $textForMisplacedUserInfo",
        ),
        (
          "//user:password@localhost/put",
          new MalformedURLException("no protocol: //user:password@localhost/put"),
          "java.net.MalformedURLException: no protocol: //***@localhost/put",
        ),
        (
          "http://localhost/",
          new IOException("//user:password@localhost/put"),
          "java.io.IOException: //***@localhost/put",
        ),
        (
          "http://localhost/",
          new MalformedURLException("no protocol: /put?token=secret"),
          "java.net.MalformedURLException: no protocol: /put?***",
        ),
        (
          "http://localhost/",
          new IOException("Cannot read http://localhost/put? token=secret"),
          "java.io.IOException: Cannot read http://localhost/put?***",
        ),
      ).flatMap {
        case (uri, cause, expected) =>
          errorsWithCause(requestTo(uri), cause).map(assertCauseInStackTrace(_, expected).log(s"uri: $uri"))
      }
    )

  private def genCause: Gen[String => Exception] =
    Gen.element1(
      new FileNotFoundException(_),
      new IOException(_),
      new MalformedURLException(_),
      new IllegalArgumentException(_),
      new RuntimeException(_),
    )

  private def genCauseWithUriSyntax: Gen[String => Exception] =
    Gen.choice1(genCause, Gen.constant(new URISyntaxException(_, "Illegal character", 1)))

  private def genUriWithSecrets: Gen[String] = for {
    password <- genSecret
    token    <- genSecret
  } yield s"http://user:$password@localhost:8000/put?token=$token"

  def testNoSecretsForAnyCause: Property = for {
    newCause <- genCause.log("newCause")
    prefix   <- Gen.element1("", "invalid url: ", "Server returned HTTP response code: 500 for URL: ").log("prefix")
    uri      <- genUriWithSecrets.log("uri")
  } yield {
    val cause = newCause(s"$prefix$uri")
    Result.all(
      errorsWithCause(requestTo(uri), cause).flatMap { error =>
        List(
          Result.diff(stackTraceOf(error), "secret-")(!_.contains(_)),
          assertCauseInStackTrace(error, s"${cause.getClass.getName}: ${prefix}http://***@localhost:8000/put?***"),
        )
      }
    )
  }

  def testHiddenCauseOfAnyType: Property = for {
    newCause <- genCause.log("newCause")
    uri      <- genUriWithSecrets.log("uri")
  } yield {
    val request = requestTo(uri)
    val cause   = newCause(uri)
    Result.all(
      List(
        HttpError.decodingError(request, cause) ==== HttpError.DecodingError(request, cause),
        cause.getMessage ==== uri,
      ) ++ errorsWithCause(request, cause).flatMap { error =>
        val expected = s"${cause.getClass.getName}: http://***@localhost:8000/put?***"
        List(
          error.getCause.getMessage ==== expected,
          error.getCause.toString ==== expected,
          error.getCause.getStackTrace.toList ==== cause.getStackTrace.toList,
          Option(error.getCause.getCause) ==== None,
        )
      }
    )
  }

  /** Two exceptions are equal only when they are the same object. */
  private def assertSame(actual: Throwable, expected: Throwable): Result =
    Option(actual) ==== Some(expected)

  def testAnyCauseWithoutSecrets: Property = for {
    newCause <- genCause.log("newCause")
    message  <- Gen
                  .element1(
                    "http://localhost:8000/put",
                    "http://localhost/users/@me",
                    "Connection refused",
                    "What happened? See the log of user@localhost",
                    "Is it down?",
                    "",
                  )
                  .log("message")
    uri      <- Gen.element1("", "/", "http://user:password@localhost:8000/put?token=secret").log("uri")
  } yield {
    val nested = newCause(message)
    val cause  = new RuntimeException("test", nested)
    nested.addSuppressed(newCause(message))
    Result.all(errorsWithCause(requestTo(uri), cause).map(error => assertSame(error.getCause, cause)))
  }

  def testNestedCauses: Property = for {
    depth <- Gen.int(Range.linear(1, 10)).log("depth")
    uri   <- genUriWithSecrets.log("uri")
  } yield {
    val innermost = new IllegalArgumentException(s"Illegal character at index 7: $uri", syntaxError(uri))
    val cause     =
      List.fill(depth)("nested").foldLeft[Exception](innermost)((inner, message) => new Exception(message, inner))
    Result.all(
      errorsWithCause(requestTo(uri), cause).flatMap { error =>
        List(
          Result.diff(stackTraceOf(error), "secret-")(!_.contains(_)),
          assertCauseInStackTrace(error, "java.lang.Exception: nested"),
          assertCauseInStackTrace(
            error,
            "java.lang.IllegalArgumentException: Illegal character at index 7: http://***@localhost:8000/put?***"
          ),
          assertCauseInStackTrace(
            error,
            "java.net.URISyntaxException: Illegal character at index 7: http://***@localhost:8000/put?***"
          ),
        )
      }
    )
  }

  def testCleanNestedCause: Result = {
    val nested     = new java.net.ConnectException("refused")
    val suppressed = new IOException("closed")
    val cause      = new IOException(uriWithSecrets, nested)
    cause.addSuppressed(suppressed)
    Result.all(
      errorsWithCause(requestTo(uriWithSecrets), cause).flatMap { error =>
        assertSame(error.getCause.getCause, nested) ::
          (error.getCause.getSuppressed.length ==== 1) ::
          error.getCause.getSuppressed.toList.map(assertSame(_, suppressed))
      }
    )
  }

  def testSuppressed: Result = {
    val cause = new IOException("test")
    cause.addSuppressed(new FileNotFoundException(uriWithSecrets))
    Result.all(
      errorsWithCause(requestTo(uriWithSecrets), cause).flatMap { error =>
        val stackTrace = stackTraceOf(error)
        List(
          Result.diff(stackTrace, "password")(!_.contains(_)),
          Result.diff(stackTrace, "Caused by: java.io.IOException: test")(_.contains(_)),
          Result.diff(
            stackTrace,
            "Suppressed: java.io.FileNotFoundException: http://***@localhost:8000/status/404?***"
          )(_.contains(_)),
        )
      }
    )
  }

  def testCyclicCauses: Result = {
    val first  = new IOException(uriWithSecrets)
    val second = new IOException("second", first)
    first.initCause(second)
    Result.all(
      List(first, second).flatMap(errorsWithCause(requestTo(uriWithSecrets), _)).flatMap { error =>
        List(
          Result.diff(stackTraceOf(error), "password")(!_.contains(_)),
          assertCauseInStackTrace(error, "java.io.IOException: second"),
          assertCauseInStackTrace(error, "java.io.IOException: http://***@localhost:8000/status/404?***"),
        )
      }
    )
  }

  def testUriSyntaxCause: Result = {
    val cause      = syntaxError(uriWithSecrets)
    val nested     = new IOException("nested")
    val suppressed = new IOException("suppressed")
    cause.initCause(nested)
    cause.addSuppressed(suppressed)
    Result.all(
      errorsWithCause(requestTo(uriWithSecrets), cause).flatMap { error =>
        List(
          error.getCause.getClass.getName ==== "java.net.URISyntaxException",
          assertSame(error.getCause.getCause, nested),
          error.getCause.getSuppressed.toList.map(_.getMessage) ==== List("suppressed"),
        )
      }
    )
  }

  def testCauseWithToString: Result = {
    val cause = new RuntimeException("test") {
      override def toString: String = s"Failed: $uriWithSecrets"
    }
    Result.all(
      errorsWithCause(requestTo("http://localhost/"), cause)
        .map(assertCauseInStackTrace(_, "Failed: http://***@localhost:8000/status/404?***"))
    )
  }

  def testCauseWithoutMessage: Result = {
    val cause = new IOException()
    cause.initCause(new IOException(uriWithSecrets))
    Result.all(
      errorsWithCause(requestTo(uriWithSecrets), cause).flatMap { error =>
        List(
          assertCauseInStackTrace(error, "java.io.IOException"),
          assertCauseInStackTrace(error, "java.io.IOException: http://***@localhost:8000/status/404?***"),
        )
      }
    )
  }

  /** It uses the exception of Java, because its message is the reason for the fixed text. */
  def testMisplacedUserInfoInJavaException: Result =
    Result.all(
      List(
        "http://alice:secret1/word@localhost/put" -> List("MalformedURLException", "NumberFormatException"),
        "http://alice:secret1#word@localhost/put" -> List("MalformedURLException", "NumberFormatException"),
        "http://alice:-98765/word@localhost/put"  -> List("MalformedURLException"),
        "alice:secret1@localhost/put"             -> List("MalformedURLException"),
      ).map {
        case (uri, causes) =>
          val request = requestTo(uri)
          Either.catchOnly[MalformedURLException](request.uri.toURL) match {
            case Left(cause) =>
              Result
                .all(
                  errorsWithCause(request, cause).flatMap { error =>
                    val stackTrace = stackTraceOf(error)
                    List("alice", "secret1", "98765", "word@").map(Result.diff(stackTrace, _)(!_.contains(_))) ++
                      causes.map(name => Result.diff(stackTrace, s".$name: $textForMisplacedUserInfo")(_.contains(_)))
                  }
                )
                .log(s"uri: $uri")
            case Right(url) =>
              Result.failure.log(s"MalformedURLException was expected but got: ${url.toString}")
          }
      }
    )

  /** Each message is one that Java or another library can make from a part of the URI, and not from the whole URI. */
  def testMisplacedUserInfoForAnyCause: Property = for {
    newCause  <- genCauseWithUriSyntax.log("newCause")
    first     <- genSecret.log("first")
    delimiter <- Gen.element1("/", "#", "?", ":/").log("delimiter")
    second    <- genSecret.log("second")
    message   <- Gen
                   .element1(
                     s"""Error at index 0 in: "$first"""",
                     first,
                     s"alice:$first",
                     s"/$second@localhost",
                     s"port out of range:$first",
                   )
                   .log("message")
  } yield {
    val nested = newCause(message)
    val cause  = new IOException(message, nested)
    cause.addSuppressed(newCause(message))
    val text   = s"${nested.getClass.getName}: $textForMisplacedUserInfo"
    Result.all(
      errorsWithCause(requestTo(s"http://alice:$first$delimiter$second@localhost/put"), cause).flatMap { error =>
        List(
          Result.diff(stackTraceOf(error), "secret-")(!_.contains(_)),
          Result.diff(stackTraceOf(error), "alice")(!_.contains(_)),
          assertCauseInStackTrace(error, s"java.io.IOException: $textForMisplacedUserInfo"),
          assertCauseInStackTrace(error, text),
          Result.diff(stackTraceOf(error), s"Suppressed: $text")(_.contains(_)),
        )
      }
    )
  }

  def testCauseForMisplacedUserInfo: Property = for {
    newCause <- genCause.log("newCause")
    message  <- genSecret.log("message")
  } yield {
    val request = requestTo(s"http://user:$message/word@localhost/put")
    val cause   = newCause(message)
    Result.all(
      List(
        HttpError.decodingError(request, cause) ==== HttpError.DecodingError(request, cause),
        cause.getMessage ==== message,
      ) ++ errorsWithCause(request, cause).flatMap { error =>
        val expected = s"${cause.getClass.getName}: $textForMisplacedUserInfo"
        List(
          error.getCause.getMessage ==== expected,
          error.getCause.toString ==== expected,
          error.getCause.getStackTrace.toList ==== cause.getStackTrace.toList,
        )
      }
    )
  }

  def testCauseWithoutText: Result = {
    val cause = new IOException()
    Result.all(
      errorsWithCause(requestTo("http://user:/password@localhost/put"), cause)
        .map(error => assertSame(error.getCause, cause))
    )
  }

  def testMisplacedInToString: Result = {
    val withToString = new RuntimeException() {
      override def toString: String = "Failed: alice"
    }
    val withMessage  = new RuntimeException("alice") {
      override def toString: String = getClass.getName
    }
    Result.all(
      List(withToString, withMessage).flatMap { cause =>
        errorsWithCause(requestTo("http://alice:/password@localhost/put"), cause).flatMap { error =>
          List(
            assertCauseInStackTrace(error, s"${cause.getClass.getName}: $textForMisplacedUserInfo"),
            Result.diff(String.valueOf(error.getCause.getMessage), "alice")(!_.contains(_)),
          )
        }
      }
    )
  }

  /** Java reads the text after the first at sign as the host and the port. */
  def testMisreadHost: Result =
    Result.all(
      List(
        (
          "http://user:p@ss/word@localhost/put",
          new UnknownHostException("ss"),
          "java.net.UnknownHostException: ***",
        ),
        (
          "http://user:p@ss:98765/word@localhost/put",
          new IllegalArgumentException("port out of range:98765"),
          "java.lang.IllegalArgumentException: port out of range:***",
        ),
        (
          "http://user:password@localhost/users/@me",
          new java.net.ConnectException("Connection refused"),
          "java.net.ConnectException: Connection refused",
        ),
      ).flatMap {
        case (uri, cause, expected) =>
          errorsWithCause(requestTo(uri), cause).map(assertCauseInStackTrace(_, expected).log(s"uri: $uri"))
      }
    )
}
