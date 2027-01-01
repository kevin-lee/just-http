package just.http.core

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.Request.ToRequest

import java.net.URI

/** @author Kevin Lee
  * @since 2027-01-01
  */
object HttpSpec extends Properties {

  override def tests: List[Test] = List(
    property("test Http.run should send the request and handle the response", testRun),
    property("test Http.run should return the error from the response handler", testRunWithHandlerError),
    example("test Http.run should not call the response handler when the client fails", testRunWithClientFailure),
  )

  final case class Path(path: String)
  object Path {
    implicit val pathToRequest: ToRequest[Path] = new ToRequest[Path] {
      override def toRequest(a: Path): Request =
        Request(
          URI.create(s"http://localhost:8000/${a.path}"),
          Request.Method.get,
          Request.Headers.empty,
          Request.Params.empty,
          Body.empty
        )
    }
  }

  /** It returns the path of the request URI as the response body. */
  private val echoClient: Client[Option] = new Client[Option] {
    override def run(request: Request): Option[Response] =
      Response(Status(200), Response.Headers.empty, Body(request.uri.getPath.getBytes(Constants.charsets.Utf8))).some
  }

  private val failingClient: Client[Option] = new Client[Option] {
    override def run(request: Request): Option[Response] = none[Response]
  }

  private def bodyToString(response: Response): String =
    new String(response.body.bytes, Constants.charsets.Utf8)

  def testRun: Property = for {
    path <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
  } yield {
    implicit val client: Client[Option] = echoClient

    val actual = Http.run[Option, Path, (Status, String)](Path(path)) { response =>
      (response.status, bodyToString(response)).asRight[HttpError]
    }
    actual ==== Some(Right((Status(200), s"/$path")))
  }

  def testRunWithHandlerError: Property = for {
    path <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
  } yield {
    implicit val client: Client[Option] = echoClient

    val error = HttpError.unexpectedStatus(ToRequest[Path].toRequest(Path(path)), Status(200), path.some)
    Http.run[Option, Path, String](Path(path))(_ => error.asLeft[String]) ==== Some(Left(error))
  }

  def testRunWithClientFailure: Result = {
    implicit val client: Client[Option] = failingClient

    Http.run[Option, Path, String](Path("get"))(bodyToString(_).asRight[HttpError]) ==== None
  }
}
