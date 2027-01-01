package just.http.core

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._

import java.io.{PrintWriter, StringWriter}
import java.net.{URI, URISyntaxException}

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
}
