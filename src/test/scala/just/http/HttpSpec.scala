package just.http

import java.net.URLEncoder
import java.nio.charset.{Charset, StandardCharsets}

import hedgehog._
import hedgehog.runner._

import just.http.Request.Params

import scala.concurrent.ExecutionContext.Implicits.global

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
object HttpSpec extends Properties {
  val nTimes: Int = 100

  def tests: List[Test] = List(
    example("test Http.get", testHttpGet)
  , property("test Http.get with params", testHttpGetWithParams).withTests(nTimes).noShrinking
  , example("test Http.post", testHttpPost)
  , property("test Http.post with params", testHttpPostWithParams).withTests(nTimes).noShrinking
  , example("test Http.put", testHttpPut)
  , property("test Http.put with params", testHttpPutWithParams).withTests(nTimes).noShrinking
  , example("test Http.delete", testHttpDelete)
  , property("test Http.delete with params", testHttpDeleteWithParams).withTests(nTimes).noShrinking
  , example("test Http.head", testHttpHead)
  , property("test Http.head with params", testHttpHeadWithParams).withTests(nTimes).noShrinking
  )

  val utf8: Charset = StandardCharsets.UTF_8

  def testHttpGet: Result = {
    val result = TestUtil.getResponse(Http.get("http://web:8000/get", Params.empty))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Results.assertResponse(res.body, Json.Response(Json.Query.empty, Json.Params.empty, None))
          ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpGetWithParams: Property = for {
    params <- Gens.genUnicodeStringPair(5, 10)
        .list(Range.linear(0, 10))
        .log("params")
  } yield {
    val query = params.map { case (name, value) =>
      (URLEncoder.encode(name, "UTF-8"), URLEncoder.encode(value, "UTF-8"))
    }
    val result = TestUtil.getResponse(Http.get("http://web:8000/get", Params(params)))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Results.assertResponse(res.body, Json.Response(Json.Query(query), Json.Params.empty, None))
          ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpPost: Result = {
    val result = TestUtil.getResponse(Http.post("http://web:8000/post", Params.empty))

    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Results.assertResponse(res.body, Json.Response(Json.Query.empty, Json.Params.empty, None))
          ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpPostWithParams: Property = for {
    query <- Gens.genUnicodeStringPair(10, 20)
      .list(Range.linear(0, 10))
      .log("query")
    params <- Gens.genUnicodeStringPair(10, 20)
      .list(Range.linear(0, 10))
      .log("params")
  } yield {
    val result = TestUtil.getResponse(Http.post(s"http://web:8000/post${toQueryString(query)}", Params(params)))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Results.assertResponse(res.body, Json.Response(Json.Query(query), Json.Params(params), None))
          ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }

  }

  def testHttpPut: Result = {
    val result = TestUtil.getResponse(Http.put("http://web:8000/put", Params.empty))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Results.assertResponse(res.body, Json.Response(Json.Query.empty, Json.Params.empty, None))
          ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpPutWithParams: Property = for {
    query <- Gens.genUnicodeStringPair(10, 20)
      .list(Range.linear(0, 10))
      .log("query")
    params <- Gens.genUnicodeStringPair(10, 20)
      .list(Range.linear(0, 10))
      .log("params")
  } yield {

    val result = TestUtil.getResponse(Http.put(s"http://web:8000/put${toQueryString(query)}", Params(params)))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Results.assertResponse(res.body, Json.Response(Json.Query(query), Json.Params(params), None))
          ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }
  }

  def testHttpDelete: Result = {
    val result = TestUtil.getResponse(Http.delete("http://web:8000/delete", Params.empty))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Results.assertResponse(res.body, Json.Response(Json.Query.empty, Json.Params.empty, None))
          ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpDeleteWithParams: Property = for {
    query <- Gens.genUnicodeStringPair(10, 20)
      .list(Range.linear(0, 10))
      .log("query")
    params <- Gens.genUnicodeStringPair(10, 20)
      .list(Range.linear(0, 10))
      .log("params")
  } yield {
    val result = TestUtil.getResponse(Http.delete(s"http://web:8000/delete${toQueryString(query)}", Params(params)))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Results.assertResponse(res.body, Json.Response(Json.Query(query), Json.Params(params), None))
          ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }
  }


  def testHttpHead: Result = {
    val result = TestUtil.getResponse(Http.head("http://web:8000/get", Params.empty))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Result.assert(res.body.bytes.isEmpty)
          , Results.assertHeaderNonEmpty(res)
          ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  @SuppressWarnings(Array("org.wartremover.warts.ToString"))
  def testHttpHeadWithParams: Property = for {
    params <- Gens.genUnicodeStringPair(10, 20)
      .list(Range.linear(0, 10))
      .log("params")
  } yield {
    val result = TestUtil.getResponse(Http.head(s"http://web:8000/get", Params(params)))
    result match {
      case Right(res) =>
        Result.all(List(
            (res.status ==== Status(200)).log("status ==== 200")
          , Result.assert(res.body.bytes.isEmpty)
          , Results.assertHeaderNonEmpty(res)
          ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  private def toQueryString(query: List[(String, String)]): String = {
    val queryString = (for {
      (name, value) <- query
      if name.nonEmpty
      encodedName = URLEncoder.encode(name, "UTF-8")
      encodedValue = URLEncoder.encode(value, "UTF-8")
    } yield s"$encodedName=$encodedValue").mkString("&")
    if (queryString.isEmpty) "" else s"?$queryString"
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
