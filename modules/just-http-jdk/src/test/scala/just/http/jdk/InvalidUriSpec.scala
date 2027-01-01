package just.http.jdk

import cats.effect.IO
import cats.syntax.all._
import effectie.instances.ce2.fx.ioFx
import hedgehog._
import hedgehog.runner._
import just.http.core.{Body, Request}

import java.net.URI

/** None of these tests open a network connection, because the URI has no host or has an invalid port.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
object InvalidUriSpec extends Properties {

  override def tests: List[Test] = List(
    example("test Http.request should return MalformedUrl for an invalid host or port", testRequest),
    example("test Http.request with a body should return MalformedUrl for an invalid host or port", testRequestBody),
    example("test Http.download should return MalformedUrl for an invalid host or port", testDownload),
    example("test Http.get and the others should return MalformedUrl for an invalid host or port", testUrlMethods),
    example("test JdkClient.run should raise MalformedUrl in the effect", testJdkClientRun),
    example("test JdkClient.download should raise MalformedUrl in the effect", testJdkClientDownload),
    example("test render should describe the invalid host or port", testRender),
  )

  private val invalidUris: List[(String, String)] = List(
    "http:///foo"              -> "No host",
    "https:///foo"             -> "No host",
    "http://user@/"            -> "No host",
    "http://localhost:99999/"  -> "Port out of range: 99999",
    "https://localhost:65536/" -> "Port out of range: 65536",
  )

  private val allMethods: List[Request.Method] =
    List(Request.Method.get, Request.Method.head, Request.Method.post, Request.Method.put, Request.Method.delete)

  private val downloadMethods: List[Request.Method] = List(Request.Method.get, Request.Method.post)

  private def requestTo(uri: String, method: Request.Method, body: Body): Request =
    Request(URI.create(uri), method, Request.Headers.empty, Request.Params.empty, body)

  private def malformedUrl(uri: String, message: String): HttpError =
    HttpError.malformedUrl(URI.create(uri), message)

  private def testEach(methods: List[Request.Method])(f: (String, Request.Method, HttpError) => Result): Result =
    Result.all(
      for {
        (uri, message) <- invalidUris
        method         <- methods
      } yield f(uri, method, malformedUrl(uri, message))
        .log(s"${Request.Method.render(method)} $uri")
    )

  def testRequest: Result =
    testEach(allMethods) { (uri, method, expected) =>
      Http.request(requestTo(uri, method, Body.empty)) ==== Left(expected)
    }

  def testRequestBody: Result =
    testEach(allMethods) { (uri, method, expected) =>
      Http.request(requestTo(uri, method, Body(Array[Byte](1, 2, 3)))) ==== Left(expected)
    }

  def testDownload: Result =
    testEach(downloadMethods) { (uri, method, expected) =>
      Http.download(requestTo(uri, method, Body.empty))((_, _, _) => "downloaded") ==== Left(expected)
    }

  def testUrlMethods: Result = {
    val params = Request.Params.empty
    Result.all(
      for {
        (uri, message) <- invalidUris
        actual         <- List(
                            Http.get(uri, params),
                            Http.head(uri, params),
                            Http.post(uri, params),
                            Http.put(uri, params),
                            Http.delete(uri, params),
                          )
      } yield actual ==== Left(malformedUrl(uri, message))
    )
  }

  def testJdkClientRun: Result =
    testEach(allMethods) { (uri, method, expected) =>
      JdkClient[IO].run(requestTo(uri, method, Body.empty)).attempt.unsafeRunSync() ==== Left(expected)
    }

  def testJdkClientDownload: Result =
    testEach(downloadMethods) { (uri, method, expected) =>
      JdkClient[IO]
        .download(requestTo(uri, method, Body.empty))((_, _, _) => "downloaded")
        .attempt
        .unsafeRunSync() ==== Left(expected)
    }

  def testRender: Result = {
    val params = Request.Params.empty
    Result.all(
      List(
        Http.get("http:///foo", params).leftMap(HttpError.render) ====
          Left("No host. URL: http:///foo"),
        Http.get("http://localhost:99999/", params).leftMap(HttpError.render) ====
          Left("Port out of range: 99999. URL: http://localhost:99999/"),
      )
    )
  }

}
