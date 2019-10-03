package just.http

import java.net.URLEncoder
import java.nio.charset.{Charset, StandardCharsets}

import TestServer.serverStartAndResponse
import hedgehog._
import hedgehog.runner._
import just.http.Request.Params

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
object HttpSpec extends Properties {
  def tests: List[Test] = List(
    property("test Http.get", testHttpGet).withTests(5).noShrinking
  , property("test Http.get with params", testHttpGetWithParams).withTests(5).noShrinking
  , property("test Http.post", testHttpPost).withTests(5).noShrinking
  , property("test Http.post with params", testHttpPostWithParams).withTests(5).noShrinking
  , property("test Http.put", testHttpPut).withTests(5).noShrinking
  , property("test Http.put with params", testHttpPutWithParams).withTests(5).noShrinking
  , property("test Http.delete", testHttpDelete).withTests(5).noShrinking
  , property("test Http.delete with params", testHttpDeleteWithParams).withTests(5).noShrinking
  , property("test Http.head", testHttpHead).withTests(10).withTests(5).noShrinking
  , property("test Http.head with params", testHttpHeadWithParams).withTests(5).noShrinking
  )

  val utf8: Charset = StandardCharsets.UTF_8

  def testHttpGet: Property = for {
    message <- Gens.genUnicodeStringWithCharset(utf8).log("message")
  } yield {
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpGetHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.get("http://localhost:8000/test", Params.empty))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (new String(res.body.bytes) ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpGetWithParams: Property = for {
    message <- Gens.genUnicodeStringWithCharset(utf8).log("message")
    params <- Gens.genPair(Gens.genUnicodeStringWithCharset(utf8), Gens.genUnicodeStringWithCharset(utf8))
        .list(Range.linear(0, 10))
        .map(Params.apply)
        .log("params")
  } yield {
    val query = params.params.map { case (name, value) =>
      s"${URLEncoder.encode(name, "UTF-8")}=${URLEncoder.encode(value, "UTF-8")}"
    }.mkString("&")
    val expected = if (query.isEmpty) message else s"$message - $query"
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpGetHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.get("http://localhost:8000/test", params))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (new String(res.body.bytes) ==== expected).log(s"body ==== $expected")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpPost: Property = for {
    message <- Gens.genUnicodeStringWithCharset(utf8).log("message")
  } yield {
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpPostHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.post("http://localhost:8000/test", Params.empty))
    val result = serverStartAndResponse(serverFuture, response)

    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (new String(res.body.bytes) ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpPostWithParams: Property = for {
    message <- Gens.genUnicodeStringWithCharset(utf8).log("message")
    params <- Gens.genPair(Gens.genUnicodeStringWithCharset(utf8), Gens.genUnicodeStringWithCharset(utf8))
      .list(Range.linear(0, 10))
      .map(Params.apply)
      .log("params")
  } yield {
    val query = params.params.map { case (name, value) =>
      s"${URLEncoder.encode(name, "UTF-8")}=${URLEncoder.encode(value, "UTF-8")}"
    }.mkString("&")
    val expected = if (query.isEmpty) message else s"$message - $query"

    val server = TestServer.newServer(
      8000
      , Map(
        "/test" -> TestServer.httpPostHandler(message)
      )
    )

    val serverFuture = Future(server)
    val response = Future(Http.post("http://localhost:8000/test", params))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (new String(res.body.bytes) ==== expected)
            .log(s"body ==== $expected")
      ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }

  }

  def testHttpPut: Property = for {
    message <- Gens.genUnicodeStringWithCharset(utf8).log("message")
  } yield {
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpPostHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.put("http://localhost:8000/test", Params.empty))
    val result = serverStartAndResponse(serverFuture, response)

    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (new String(res.body.bytes) ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpPutWithParams: Property = for {
    message <- Gens.genUnicodeStringWithCharset(utf8).log("message")
    params <- Gens.genPair(Gens.genUnicodeStringWithCharset(utf8), Gens.genUnicodeStringWithCharset(utf8))
      .list(Range.linear(0, 10)).log("params")
      .map(Params.apply)
  } yield {
    val query = params.params.map { case (name, value) =>
      s"${URLEncoder.encode(name, "UTF-8")}=${URLEncoder.encode(value, "UTF-8")}"
    }.mkString("&")
    val expected = if (query.isEmpty) message else s"$message - $query"

    val server = TestServer.newServer(
      8000
      , Map(
        "/test" -> TestServer.httpPostHandler(message)
      )
    )

    val serverFuture = Future(server)
    val response = Future(Http.put("http://localhost:8000/test", params))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (new String(res.body.bytes) ==== expected)
            .log(s"body ==== $expected")
      ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }
  }

  def testHttpDelete: Property = for {
    message <- Gens.genUnicodeStringWithCharset(utf8).log("message")
  } yield {
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpPostHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.delete("http://localhost:8000/test", Params.empty))
    val result = serverStartAndResponse(serverFuture, response)

    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (new String(res.body.bytes) ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpDeleteWithParams: Property = for {
    message <- Gens.genUnicodeStringWithCharset(utf8).log("message")
    params <- Gens.genPair(Gens.genUnicodeStringWithCharset(utf8), Gens.genUnicodeStringWithCharset(utf8))
      .list(Range.linear(0, 10)).log("params")
      .map(Params.apply)
  } yield {
    val query = params.params.map { case (name, value) =>
      s"${URLEncoder.encode(name, "UTF-8")}=${URLEncoder.encode(value, "UTF-8")}"
    }.mkString("&")
    val expected = if (query.isEmpty) message else s"$message - $query"

    val server = TestServer.newServer(
      8000
      , Map(
        "/test" -> TestServer.httpPostHandler(message)
      )
    )

    val serverFuture = Future(server)
    val response = Future(Http.delete("http://localhost:8000/test", params))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("Not 200")
        , (new String(res.body.bytes) ==== expected)
            .log(s"body != $expected")
      ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }
  }


  def testHttpHead: Property = for {
    headersMap <- Gens.genAlphaNumStringPair.list(Range.linear(0, 10))
        .map(_.groupBy(_._1)).log("headersMap")
  } yield {
    val headers = CompatUtil.mapValues(headersMap)(v => v.map(_._2)).toList
    val server = TestServer.newServer(
      8000
      , Map(
        "/test" -> TestServer.httpHeadHandler(headers)
      )
    )
    val serverFuture = Future(server)
    val response = Future(Http.head("http://localhost:8000/test", Params.empty))
    val result = serverStartAndResponse(serverFuture, response)
    val expected = headers :+ ("Query" -> List(""))
    result match {
      case Right(res) =>
        Result.all(assertHead(res, expected))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpHeadWithParams: Property = for {
    headersMap <- Gens.genAlphaNumStringPair.list(Range.linear(0, 10))
      .map(_.groupBy(_._1)).log("headersMap")
  } yield {
    val headers = CompatUtil.mapValues(headersMap)(v => v.map(_._2)).toList
    val params = Params(List("id" -> "999", "name" -> "Kevin"))
    val query = params.params.map { case (name, value) =>
      s"${URLEncoder.encode(name, "UTF-8")}=${URLEncoder.encode(value, "UTF-8")}"
    }.mkString("&")
    val server = TestServer.newServer(
      8000
      , Map(
        "/test" -> TestServer.httpHeadHandler(headers)
      )
    )
    val expected = headers :+ ("Query" -> List(query))
    val serverFuture = Future(server)
    val response = Future(Http.head("http://localhost:8000/test", params))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(assertHead(res, expected))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  private def assertHead(res: Response, expected: List[(String, List[String])]): List[Result] = {
    @SuppressWarnings(Array("org.wartremover.warts.Null"))
    val theNull: String = null
    List(
        (res.status ==== Status(200)).log("status ==== 200")
      , (res.body.bytes.length ==== 0).log(s"body length ==== 0")
      , Result.diffNamed(
        "actual contains all expected"
        , res.headers.headers.map {
          case (`theNull`, vs) =>
            (theNull, vs)
          case (k, vs) =>
            (k.toLowerCase(), vs.sorted)
        }
        , expected.map { case (k, vs) => (k.toLowerCase(), vs.sorted) }
      )(
        (actual, expectedHeaders) =>
          expectedHeaders.forall(actual.contains)
      )
    )
  }

}
