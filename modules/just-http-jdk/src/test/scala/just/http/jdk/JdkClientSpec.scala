package just.http.jdk

import cats.effect.IO
import cats.syntax.all._
import effectie.instances.ce2.fx.ioFx
import effectie.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.Gens.ListRange
import just.http.core._

import java.io.File
import java.net.{URI, URLEncoder}
import java.util.Locale
import scala.concurrent.ExecutionContext

/** @author Kevin Lee
  * @since 2023-09-30
  */
object JdkClientSpec extends Properties {
  @SuppressWarnings(Array("org.wartremover.warts.GlobalExecutionContext"))
  implicit val executionContext: ExecutionContext = scala.concurrent.ExecutionContext.Implicits.global

  val nTimes: Int = 100

  val hostname: String = sys.env.getOrElse("TEST_HOSTNAME", "localhost")

  def tests: List[Test] = List(
    example("test JdkClient.get", testJdkClientGet),
    property("test JdkClient.get with params", testJdkClientGetWithParams).withTests(nTimes).noShrinking,
    property("test JdkClient.getWithHeaders", testJdkClientGetWithHeaders).withTests(nTimes).noShrinking,
    property("test JdkClient.getWithHeaders with params", testJdkClientGetWithHeadersAndParams)
      .withTests(nTimes)
      .noShrinking,
    property("test JdkClient.get with basic auth", testJdkClientGetWithBasicAuth).withTests(nTimes).noShrinking,
    property("test download JdkClient.get", testDownloadHttpGet),
    example("test JdkClient.post", testJdkClientPost),
    property("test JdkClient.post with params", testJdkClientPostWithParams).withTests(nTimes).noShrinking,
    property("test JdkClient.postWithHeaders", testPostWithHeaders).withTests(nTimes).noShrinking,
    property("test JdkClient.postWithHeaders with params", testPostWithHeadersAndParams).withTests(nTimes).noShrinking,
    example("test JdkClient.put", testJdkClientPut),
    property("test JdkClient.put with params", testJdkClientPutWithParams).withTests(nTimes).noShrinking,
    property("test JdkClient.putWithHeaders", testJdkClientPutWithHeaders).withTests(nTimes).noShrinking,
    property("test JdkClient.putWithHeaders with params", testJdkClientPutWithHeadersAndParams)
      .withTests(nTimes)
      .noShrinking,
    example("test JdkClient.delete", testJdkClientDelete),
    property("test JdkClient.delete with params", testJdkClientDeleteWithParams).withTests(nTimes).noShrinking,
    property("test JdkClient.deleteWithHeaders", testJdkClientDeleteWithHeaders).withTests(nTimes).noShrinking,
    property("test JdkClient.deleteWithHeaders with params", testJdkClientDeleteWithHeadersAndParams)
      .withTests(nTimes)
      .noShrinking,
    example("test JdkClient.head", testJdkClientHead),
    property("test JdkClient.head with params", testJdkClientHeadWithParams).withTests(nTimes).noShrinking,
    property("test JdkClient.headWithHeaders", testJdkClientHeadWithHeaders).withTests(nTimes).noShrinking,
    property("test JdkClient.headWithHeaders with params", testJdkClientHeadWithHeadersAndParams)
      .withTests(nTimes)
      .noShrinking,
    example("test JdkClient.run should raise the HttpError in the effect", testJdkClientRunError),
    example("test JdkClient.download should raise the HttpError in the effect", testJdkClientDownloadError),
    example("test JdkClient.run should return the Response for an error status", testJdkClientRunErrorStatus),
    example("test JdkClient.download should raise UnexpectedStatus in the effect", testJdkClientDownloadErrorStatus)
  )

  def testJdkClientGet: Result = {
    val jdkClient = JdkClient[IO]
    val request   =
      Request(
        URI.create(s"http://$hostname:8000/get"),
        Request.Method.get,
        Request.Headers.empty,
        Request.Params.empty,
        Body.empty
      )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(res.body, Json.Response(Json.Query.empty, Json.Params.empty, None))
          )
        )

      }
      .unsafeRunSync()
  }

  def testJdkClientGetWithParams: Property = for {
    params <- Gens
                .genUniqueUnicodeStringPairs(5, 10, ListRange((0, 10)))
                .map(_.map(Request.Param(_)))
                .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val query     = params.map(_.value)
    val request   = Request(
      URI.create(s"http://$hostname:8000/get"),
      Request.Method.get,
      Request.Headers.empty,
      Request.Params(params),
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(res.body, Json.Response(Json.Query(query), Json.Params.empty, None))
          )
        )

      }
      .unsafeRunSync()
  }

  def testJdkClientGetWithHeaders: Property = for {
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/get"),
      Request.Method.get,
      Request.Headers(headers),
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results
              .assertResponse(
                res.body,
                Json.Response(Json.Query.empty, Json.Params.empty, Json.Headers(headers.map(_.value)).some)
              )
          )
        )

      }
      .unsafeRunSync()
  }

  def testJdkClientGetWithHeadersAndParams: Property = for {
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
    params  <- Gens
                 .genUniqueUnicodeStringPairs(5, 10, ListRange((0, 10)))
                 .map(_.map(Request.Param(_)))
                 .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val query     = params.map(_.value)
    val request   = Request(
      URI.create(s"http://$hostname:8000/get"),
      Request.Method.get,
      Request.Headers(headers),
      Request.Params(params),
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results
              .assertResponse(
                res.body,
                Json.Response(Json.Query(query), Json.Params.empty, Json.Headers(headers.map(_.value)).some)
              )
          )
        )

      }
      .unsafeRunSync()
  }

  def testJdkClientGetWithBasicAuth: Property = for {
    username <- Gen.string(Gen.alphaNum, Range.linear(5, 10)).log("username")
    password <- Gen.string(Gen.alphaNum, Range.linear(6, 26)).log("password")
  } yield {
    val jdkClient = JdkClient[IO]
    val url       = URI.create(s"http://$hostname:8000/basic-auth/$username/$password")
    val request   = Request(
      url,
      Request.Method.get,
      Request.Headers(List(Auth.toHeader(Auth.toBasic(username, password)))),
      Request.Params.empty,
      Body.empty
    )

    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponseA(res.body, Json.Auth(authenticated = true, username))
          )
        )

      }
      .unsafeRunSync()

  }

  def testDownloadHttpGet: Property =
    for {
      n        <- Gen.int(Range.linear(1, 256)).log("n")
      filename <- Gen.string(Gen.alphaNum, Range.linear(5, 10)).log("filename")
    } yield FileUtil.runWithCleanUp("just-http-download-") { tmpDir =>
      val jdkClient = JdkClient[IO]
      (for {
        uri <- pureOrError(URI.create(s"http://$hostname:8000/bytes/${n.toString}"))
        request = Request(uri, Request.Method.get, Request.Headers.empty, Request.Params.empty, Body.empty)
        response <- jdkClient.download(request) { (uri, headers, input) =>
                      Download.download(Download.FileDownload(tmpDir, filename.some), uri, headers, 32)(input)
                    }
      } yield response)
        .map { res =>
          val actual   = FileUtil.loadFileToByteArray(res)
          val expected = FileUtil.loadFileToByteArray(new File(tmpDir, filename))
          Result.all(
            List(
              Result.diffNamed(s"Response Array[Byte].length ==== ${n.toString}", actual.length, n)(_ === _),
              Result.diffNamed("actual ==== expected", actual, expected)(_.sameElements(_))
            )
          )

        }
        .unsafeRunSync()
    }

  def testJdkClientPost: Result = {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/post"),
      Request.Method.post,
      Request.Headers.empty,
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(res.body, Json.Response(Json.Query.empty, Json.Params.empty, None))
          )
        )

      }
      .unsafeRunSync()
  }

  def testJdkClientPostWithParams: Property = for {
    query  <- Gens
                .genUniqueUnicodeStringPairs(8, 10, ListRange((0, 5)))
                .log("query")
    params <- Gens
                .genUniqueUnicodeStringPairs(10, 20, ListRange((0, 10)))
                .map(_.map(Request.Param(_)))
                .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/post${toQueryString(query)}"),
      Request.Method.post,
      Request.Headers.empty,
      Request.Params(params),
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(res.body, Json.Response(Json.Query(query), Json.Params(params.map(_.value)), None))
          )
        )
      }
      .unsafeRunSync()

  }

  def testPostWithHeaders: Property = for {
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/post"),
      Request.Method.post,
      Request.Headers(headers),
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results
              .assertResponse(
                res.body,
                Json.Response(Json.Query.empty, Json.Params.empty, Json.Headers(headers.map(_.value)).some)
              )
          )
        )

      }
      .unsafeRunSync()
  }

  def testPostWithHeadersAndParams: Property = for {
    query   <- Gens
                 .genUniqueUnicodeStringPairs(8, 10, ListRange((0, 5)))
                 .log("query")
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
    params  <- Gens
                 .genUniqueUnicodeStringPairs(10, 10, ListRange((0, 10)))
                 .map(_.map(Request.Param(_)))
                 .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/post${toQueryString(query)}"),
      Request.Method.post,
      Request.Headers(headers),
      Request.Params(params),
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(
              res.body,
              Json
                .Response(Json.Query(query), Json.Params(params.map(_.value)), Json.Headers(headers.map(_.value)).some)
            )
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientPut: Result = {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/put"),
      Request.Method.put,
      Request.Headers.empty,
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(res.body, Json.Response(Json.Query.empty, Json.Params.empty, None))
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientPutWithParams: Property = for {
    query  <- Gens
                .genUniqueUnicodeStringPairs(8, 10, ListRange((0, 5)))
                .log("query")
    params <- Gens
                .genUniqueUnicodeStringPairs(10, 10, ListRange((0, 10)))
                .map(_.map(Request.Param(_)))
                .log("params")
  } yield {

    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/put${toQueryString(query)}"),
      Request.Method.put,
      Request.Headers.empty,
      Request.Params(params),
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(res.body, Json.Response(Json.Query(query), Json.Params(params.map(_.value)), None))
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientPutWithHeaders: Property = for {
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/put"),
      Request.Method.put,
      Request.Headers(headers),
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results
              .assertResponse(
                res.body,
                Json.Response(Json.Query.empty, Json.Params.empty, Json.Headers(headers.map(_.value)).some)
              )
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientPutWithHeadersAndParams: Property = for {
    query   <- Gens
                 .genUniqueUnicodeStringPairs(8, 10, ListRange((0, 5)))
                 .log("query")
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
    params  <- Gens
                 .genUniqueUnicodeStringPairs(10, 10, ListRange((0, 10)))
                 .map(_.map(Request.Param(_)))
                 .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/put${toQueryString(query)}"),
      Request.Method.put,
      Request.Headers(headers),
      Request.Params(params),
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(
              res.body,
              Json
                .Response(Json.Query(query), Json.Params(params.map(_.value)), Json.Headers(headers.map(_.value)).some)
            )
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientDelete: Result = {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/delete"),
      Request.Method.delete,
      Request.Headers.empty,
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(res.body, Json.Response(Json.Query.empty, Json.Params.empty, None))
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientDeleteWithParams: Property = for {
    query  <- Gens
                .genUniqueUnicodeStringPairs(8, 10, ListRange((0, 5)))
                .log("query")
    params <- Gens
                .genUniqueUnicodeStringPairs(10, 10, ListRange((0, 10)))
                .map(_.map(Request.Param(_)))
                .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   =
      Request(
        URI.create(s"http://$hostname:8000/delete${toQueryString(query)}"),
        Request.Method.delete,
        Request.Headers.empty,
        Request.Params(params),
        Body.empty
      )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(res.body, Json.Response(Json.Query(query), Json.Params(params.map(_.value)), None))
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientDeleteWithHeaders: Property = for {
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/delete"),
      Request.Method.delete,
      Request.Headers(headers),
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results
              .assertResponse(
                res.body,
                Json.Response(Json.Query.empty, Json.Params.empty, Json.Headers(headers.map(_.value)).some)
              )
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientDeleteWithHeadersAndParams: Property = for {
    query   <- Gens
                 .genUniqueUnicodeStringPairs(8, 10, ListRange((0, 5)))
                 .log("query")
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
    params  <- Gens
                 .genUniqueUnicodeStringPairs(10, 10, ListRange((0, 10)))
                 .map(_.map(Request.Param(_)))
                 .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/delete${toQueryString(query)}"),
      Request.Method.delete,
      Request.Headers(headers),
      Request.Params(params),
      Body.empty,
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Results.assertResponse(
              res.body,
              Json
                .Response(Json.Query(query), Json.Params(params.map(_.value)), Json.Headers(headers.map(_.value)).some)
            )
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientHead: Result = {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/get"),
      Request.Method.head,
      Request.Headers.empty,
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Result.assert(res.body.bytes.isEmpty),
            Result.assert(res.headers.headers.nonEmpty).log("headers are empty")
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientHeadWithParams: Property = for {
    params <- Gens
                .genUniqueUnicodeStringPairs(5, 5, ListRange((0, 10)))
                .map(_.map(Request.Param(_)))
                .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/get"),
      Request.Method.head,
      Request.Headers.empty,
      Request.Params(params),
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        Result.all(
          List(
            (res.status ==== Status(200)).log("status ==== 200"),
            Result.assert(res.body.bytes.isEmpty),
            Result.assert(res.headers.headers.nonEmpty).log("headers are empty")
          )
        )
      }
      .unsafeRunSync()
  }

  def testJdkClientHeadWithHeaders: Property = for {
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/get"),
      Request.Method.head,
      Request.Headers(headers),
      Request.Params.empty,
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        (res.status ==== Status(200)).log("status ==== 200")
      }
      .unsafeRunSync()
  }

  def testJdkClientHeadWithHeadersAndParams: Property = for {
    query   <- Gens
                 .genUniqueUnicodeStringPairs(8, 10, ListRange((0, 5)))
                 .log("query")
    headers <- Gens
                 .genHeaders(5, 5, ListRange((0, 10)))
                 .map(_.map(Request.Header(_)))
                 .log("headers")
    params  <- Gens
                 .genUniqueUnicodeStringPairs(10, 10, ListRange((0, 5)))
                 .map(_.map(Request.Param(_)))
                 .log("params")
  } yield {
    val jdkClient = JdkClient[IO]
    val request   = Request(
      URI.create(s"http://$hostname:8000/get${toQueryString(query)}"),
      Request.Method.head,
      Request.Headers(headers),
      Request.Params(params),
      Body.empty
    )
    jdkClient
      .run(request)
      .map { res =>
        (res.status ==== Status(200)).log("status ==== 200")
      }
      .unsafeRunSync()
  }

  def testJdkClientRunError: Result = {
    val uri     = URI.create("/path")
    val request = Request(uri, Request.Method.post, Request.Headers.empty, Request.Params.empty, Body.empty)
    JdkClient[IO]
      .run(request)
      .attempt
      .map {
        case Left(error) =>
          Result.all(
            List(
              error ==== just.http.jdk.HttpError.nonAbsoluteUri(uri),
              error.getMessage ==== "URI is not absolute. URI: /path",
              // The first line of the stack trace
              error.toString ==== "just.http.jdk.HttpError$NonAbsoluteUri: URI is not absolute. URI: /path",
            )
          )
        case Right(response) =>
          Result.failure.log(s"An error was expected but got status ${response.status.status.toString}")
      }
      .unsafeRunSync()
  }

  def testJdkClientDownloadError: Result = {
    val request = Request(
      URI.create(s"http://$hostname:8000/put"),
      Request.Method.put,
      Request.Headers.empty,
      Request.Params.empty,
      Body.empty
    )
    JdkClient[IO]
      .download(request)((_, _, _) => "downloaded")
      .attempt
      .map(_ ==== Left(just.http.jdk.HttpError.unsupportedMethod(request)))
      .unsafeRunSync()
  }

  def testJdkClientRunErrorStatus: Result = {
    val request = Request(
      URI.create(s"http://$hostname:8000/status/404"),
      Request.Method.get,
      Request.Headers.empty,
      Request.Params.empty,
      Body.empty
    )

    implicit val client: Client[IO]                           = JdkClient[IO]
    implicit val requestToRequest: Request.ToRequest[Request] = new Request.ToRequest[Request] {
      override def toRequest(a: Request): Request = a
    }

    just
      .http
      .core
      .Http
      .run[IO, Request, Status](request) { response =>
        just.http.core.HttpError.unexpectedStatus(request, response.status, none[String]).asLeft[Status]
      }
      .map(_ ==== Left(just.http.core.HttpError.unexpectedStatus(request, Status(404), none[String])))
      .unsafeRunSync()
  }

  def testJdkClientDownloadErrorStatus: Result = {
    val request = Request(
      URI.create(s"http://$hostname:8000/status/404"),
      Request.Method.get,
      Request.Headers.empty,
      Request.Params.empty,
      Body.empty
    )
    JdkClient[IO]
      .download(request)((_, _, _) => "downloaded")
      .attempt
      .map {
        case Left(error @ just.http.jdk.HttpError.UnexpectedStatus(status, _, _)) =>
          Result.all(
            List(
              status ==== Status(404),
              error.getMessage ==== "Unexpected status: 404",
            )
          )
        case Left(error) =>
          Result.failure.log(s"UnexpectedStatus was expected but got: ${String.valueOf(error.getMessage)}")
        case Right(result) =>
          Result.failure.log(s"An error was expected but got: $result")
      }
      .unsafeRunSync()
  }

  private def toQueryString(query: List[(String, String)]): String = {
    val queryString = (for {
      (name, value) <- query
      if name.nonEmpty
      encodedName  = URLEncoder.encode(name, "UTF-8").replace("+", "%20")
      encodedValue = URLEncoder.encode(value, "UTF-8").replace("+", "%20")
    } yield s"$encodedName=$encodedValue").mkString("&")
    if (queryString.isEmpty) "" else s"?$queryString"
  }

  def assertHead(res: Response, expected: List[(String, List[String])]): List[Result] = {
    @SuppressWarnings(Array("org.wartremover.warts.Null"))
    val theNull: String = null

    val normalizedHeaders = res.headers.headers.map {
      case Response.Header(`theNull`, vs) =>
        (theNull, vs)
      case Response.Header(k, vs) =>
        (k.toLowerCase(Locale.ENGLISH), vs.sorted)
    }

    val expectedNormalizedHeaders = expected.map { case (k, vs) => (k.toLowerCase(Locale.ENGLISH), vs.sorted) }

    List(
      (res.status ==== Status(200)).log("status ==== 200"),
      (res.body.bytes.length ==== 0).log(s"body length ==== 0"),
      Result.diffNamed(
        "actual contains all expected",
        normalizedHeaders,
        expectedNormalizedHeaders
      )((actual, expectedHeaders) => expectedHeaders.forall(actual.contains))
    )
  }

}
