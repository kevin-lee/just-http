package just.http.jdk

import cats.effect.IO
import cats.syntax.all._
import effectie.instances.ce2.fx.ioFx
import hedgehog._
import hedgehog.runner._
import just.http.core.Gens.ListRange
import just.http.core.{Body, Gens, Request}

import java.net.URI
import java.util.concurrent.ConcurrentLinkedQueue

/** These tests use a local server to see which requests the client sent.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
object UnsupportedRequestBodySpec extends Properties {

  override def tests: List[Test] = List(
    property("test that GET and HEAD with a body return UnsupportedRequestBody and send nothing", testWithBody),
    property("test that GET and HEAD without a body are sent", testWithoutBody),
    property("test that download with an unsupported method and a body returns UnsupportedMethod", testDownloadMethod),
    example("test that the URI error is returned when the URI is invalid and there is a body", testInvalidUri),
  )

  private final case class Send(name: String, method: Request.Method, run: Request => Either[Throwable, Unit])

  private val sends: List[Send] = List(
    Send("request GET", Request.Method.get, Http.request(_).void),
    Send("request HEAD", Request.Method.head, Http.request(_).void),
    Send("download GET", Request.Method.get, Http.download(_)((_, _, _) => ())),
    Send("JdkClient.run GET", Request.Method.get, runClient),
    Send("JdkClient.run HEAD", Request.Method.head, runClient),
    Send("JdkClient.download GET", Request.Method.get, downloadClient),
  )

  private def runClient(request: Request): Either[Throwable, Unit] =
    JdkClient[IO].run(request).void.attempt.unsafeRunSync()

  private def downloadClient(request: Request): Either[Throwable, Unit] =
    JdkClient[IO].download(request)((_, _, _) => ()).attempt.unsafeRunSync()

  /** Run f with the URI of a local server, and return its result and the method and the query of each request
    * that the server got.
    */
  private def withRecorder[A](f: URI => A): (A, List[String]) = {
    val received = new ConcurrentLinkedQueue[String]
    val result   = TestServer.withServer { exchange =>
      val query = Option(exchange.getRequestURI.getRawQuery).getOrElse("")
      received.add(s"${exchange.getRequestMethod}?$query")
      exchange.sendResponseHeaders(200, -1L)
    }(f)
    (result, received.toArray(Array.empty[String]).toList)
  }

  private def genBody: Gen[List[Byte]] =
    Gen.byte(Range.linearFrom(0.toByte, Byte.MinValue, Byte.MaxValue)).list(Range.linear(1, 200))

  private def genPairs: Gen[List[(String, String)]] = Gens.genUniqueAlphaNumStringPairs(5, 5, ListRange((0, 5)))

  private def genHeaders: Gen[List[(String, String)]] = Gens.genHeaders(5, 5, ListRange((0, 5)))

  private def toRequest(
    uri: URI,
    method: Request.Method,
    headers: List[(String, String)],
    params: List[(String, String)],
    body: List[Byte]
  ): Request =
    Request(
      uri,
      method,
      Request.Headers(headers.map(Request.Header(_))),
      Request.Params(params.map(Request.Param(_))),
      Body(body.toArray)
    )

  def testWithBody: Property =
    for {
      headers <- genHeaders.log("headers")
      params  <- genPairs.log("params")
      body    <- genBody.log("body")
    } yield Result.all(
      sends.map { send =>
        val ((actual, expected), received) = withRecorder { uri =>
          val request = toRequest(uri, send.method, headers, params, body)
          (send.run(request), HttpError.unsupportedRequestBody(request))
        }
        Result.all(List(actual ==== Left(expected), received ==== List.empty)).log(send.name)
      }
    )

  def testWithoutBody: Property =
    for {
      headers <- genHeaders.log("headers")
      params  <- genPairs.log("params")
    } yield {
      val query = params.map { case (name, value) => s"$name=$value" }.mkString("&")
      Result.all(
        sends.map { send =>
          val (actual, received) = withRecorder { uri =>
            send.run(toRequest(uri, send.method, headers, params, List.empty))
          }
          Result
            .all(List(actual ==== Right(()), received ==== List(s"${Request.Method.render(send.method)}?$query")))
            .log(send.name)
        }
      )
    }

  def testDownloadMethod: Property =
    for {
      method <- Gen.element1(Request.Method.head, Request.Method.put, Request.Method.delete).log("method")
      body   <- genBody.log("body")
    } yield {
      val ((actual, expected), received) = withRecorder { uri =>
        val request = toRequest(uri, method, List.empty, List.empty, body)
        (Http.download(request)((_, _, _) => ()), HttpError.unsupportedMethod(request))
      }
      Result.all(List(actual ==== Left(expected), received ==== List.empty))
    }

  def testInvalidUri: Result = {
    val relative = URI.create("/path")
    val noHost   = URI.create("http:///path")
    Result.all(
      for {
        send            <- sends
        (uri, expected) <- List(
                             relative -> HttpError.nonAbsoluteUri(relative),
                             noHost   -> HttpError.malformedUrl(noHost, "No host"),
                           )
      } yield (send.run(toRequest(uri, send.method, List.empty, List.empty, List[Byte](1))) ==== Left(expected))
        .log(s"${send.name} ${uri.toString}")
    )
  }

}
