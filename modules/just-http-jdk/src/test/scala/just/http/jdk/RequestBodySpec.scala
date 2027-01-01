package just.http.jdk

import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.Gens.ListRange
import just.http.core.{Body, Gens, IoUtil, Request}

import java.io.{ByteArrayOutputStream, InputStream}
import java.net.URI

/** These tests use a local server to see the query, the headers and the body as the client sent them.
  *
  * @author Kevin Lee
  * @since 2027-01-01
  */
object RequestBodySpec extends Properties {

  override def tests: List[Test] = List(
    property("test that the body and the Content-Type are sent", testBodyAndContentType),
    property("test that the params are sent in the query when there is a body", testBodyAndParams),
    example("test that the params are added to the query of the URI when there is a body", testBodyAndParamsWithQuery),
    property("test that a body without a Content-Type is sent as application/octet-stream", testBodyWithoutContentType),
    example("test that the last Content-Type is sent in any case of the name", testBodyAndLastContentType),
    example("test that params without a valid name do not change the body", testBodyAndParamsWithoutName),
    property("test that the params are sent as a form when there is no body", testParamsWithoutBody),
    property("test that the Content-Type is sent when there are no params and no body", testContentTypeOnly),
    example("test that the form Content-Type is sent when there is nothing else", testNothing),
    property("test that a charset header of the caller is sent as it is", testCharsetHeader),
  )

  private val formContentType: String = "application/x-www-form-urlencoded"

  /** What the server got. The body is a list, because an array has no structural equality. */
  private final case class Sent(
    method: String,
    query: Option[String],
    contentType: Option[String],
    contentLength: Option[String],
    charset: Option[String],
    body: List[Byte]
  )

  private def readAll(input: InputStream): List[Byte] =
    IoUtil.tryWith(new ByteArrayOutputStream) { output =>
      IoUtil.transfer(1024, input, output)
      output.toByteArray.toList
    }

  private val sentHeaderPrefix: String = "X-Sent-"

  /** Send the request with each way that can have a body, and return what the server got. */
  private def send(
    query: String,
    headers: List[(String, String)],
    params: List[(String, String)],
    body: List[Byte]
  ): List[(String, String, Either[HttpError, Sent])] =
    TestServer.withServer { exchange =>
      val bytes                                              = readAll(exchange.getRequestBody)
      val responseHeaders                                    = exchange.getResponseHeaders
      def addSent(name: String, value: Option[String]): Unit =
        value.foreach(responseHeaders.add(s"$sentHeaderPrefix$name", _))

      addSent("Method", Option(exchange.getRequestMethod))
      addSent("Query", Option(exchange.getRequestURI.getRawQuery))
      List("Content-Type", "Content-Length", "charset").foreach { name =>
        addSent(name, Option(exchange.getRequestHeaders.getFirst(name)))
      }
      if (bytes.isEmpty) {
        exchange.sendResponseHeaders(200, -1L)
      } else {
        exchange.sendResponseHeaders(200, bytes.length.toLong)
        exchange.getResponseBody.write(bytes.toArray)
      }
    } { serverUri =>
      def request(method: Request.Method): Request =
        Request(
          URI.create(s"${serverUri.toString}$query"),
          method,
          Request.Headers(headers.map(Request.Header(_))),
          Request.Params(params.map(Request.Param(_))),
          Body(body.toArray)
        )

      def toSent(responseHeaders: Response.Headers, sentBody: List[Byte]): Sent = {
        def find(name: String): Option[String] =
          Response.Headers.find(s"$sentHeaderPrefix$name", responseHeaders).flatMap(_.headOption)
        Sent(
          find("Method").getOrElse(""),
          find("Query"),
          find("Content-Type"),
          find("Content-Length"),
          find("charset"),
          sentBody
        )
      }

      List(Request.Method.post, Request.Method.put, Request.Method.delete).map { method =>
        val name = Request.Method.render(method)
        (
          s"request $name",
          name,
          Http.request(request(method)).map(response => toSent(response.headers, response.body.bytes.toList))
        )
      } ++ List(
        (
          "download POST",
          "POST",
          Http.download(request(Request.Method.post))((_, headers, input) => toSent(headers, readAll(input)))
        )
      )
    }

  private def assertSent(
    query: String,
    headers: List[(String, String)],
    params: List[(String, String)],
    body: List[Byte]
  )(
    expectedQuery: Option[String],
    expectedContentType: String,
    expectedCharset: Option[String],
    expectedBody: List[Byte]
  ): Result =
    Result.all(
      send(query, headers, params, body).map {
        case (name, method, actual) =>
          (actual ==== Right(
            Sent(
              method,
              expectedQuery,
              Some(expectedContentType),
              Some(expectedBody.length.toString),
              expectedCharset,
              expectedBody
            )
          )).log(name)
      }
    )

  private def toBytes(text: String): List[Byte] = text.getBytes(charsets.Utf8).toList

  private def genBody: Gen[List[Byte]] =
    Gen.byte(Range.linearFrom(0.toByte, Byte.MinValue, Byte.MaxValue)).list(Range.linear(1, 200))

  private def genContentType: Gen[String] =
    Gen.element1("application/json", "text/plain; charset=UTF-16", "application/xml", formContentType)

  private def genContentTypeName: Gen[String] =
    Gen.element1("Content-Type", "content-type", "CONTENT-TYPE", "cOnTeNt-tYpE")

  private def genContentTypeHeader: Gen[(String, String)] = Gens.genPair(genContentTypeName, genContentType)

  private def genParams(min: Int): Gen[List[(String, String)]] =
    Gens.genUniqueAlphaNumStringPairs(5, 5, ListRange((min, 5)))

  private def toForm(params: List[(String, String)]): String =
    params.map { case (name, value) => s"$name=$value" }.mkString("&")

  def testBodyAndContentType: Property =
    for {
      name        <- genContentTypeName.log("name")
      contentType <- genContentType.log("contentType")
      body        <- genBody.log("body")
    } yield assertSent("", List(name -> contentType), List.empty, body)(None, contentType, None, body)

  def testBodyAndParams: Property =
    for {
      contentType <- genContentType.log("contentType")
      params      <- genParams(1).log("params")
      body        <- genBody.log("body")
    } yield assertSent("", List("Content-Type" -> contentType), params, body)(
      Some(toForm(params)),
      contentType,
      None,
      body
    )

  def testBodyAndParamsWithQuery: Result = {
    val body = toBytes("""{"a":1}""")
    assertSent("?q=a%26b", List("Content-Type" -> "application/json"), List("a&b" -> "c d"), body)(
      Some("q=a%26b&a%26b=c%20d"),
      "application/json",
      None,
      body
    )
  }

  def testBodyWithoutContentType: Property =
    for {
      headers <- Gens.genHeaders(5, 5, ListRange((0, 5))).log("headers")
      body    <- genBody.log("body")
    } yield assertSent("", headers, List.empty, body)(None, "application/octet-stream", None, body)

  def testBodyAndLastContentType: Result = {
    val body = toBytes("<a/>")
    assertSent("", List("content-type" -> "text/plain", "Content-Type" -> "application/xml"), List.empty, body)(
      None,
      "application/xml",
      None,
      body
    )
  }

  def testBodyAndParamsWithoutName: Result = {
    val body = toBytes("a")
    assertSent("", List("Content-Type" -> "text/plain"), List("" -> "ignored"), body)(None, "text/plain", None, body)
  }

  def testParamsWithoutBody: Property =
    for {
      contentType <- genContentTypeHeader.log("contentType")
      params      <- genParams(1).log("params")
    } yield Result.all(
      List(List.empty, List(contentType)).map { headers =>
        assertSent("?q=1", headers, params, List.empty)(
          Some("q=1"),
          formContentType,
          None,
          toBytes(toForm(params))
        )
      }
    )

  def testContentTypeOnly: Property =
    for {
      name        <- genContentTypeName.log("name")
      contentType <- genContentType.log("contentType")
    } yield assertSent("", List(name -> contentType), List.empty, List.empty)(
      None,
      contentType,
      None,
      List.empty
    )

  def testNothing: Result =
    assertSent("", List.empty, List.empty, List.empty)(None, formContentType, None, List.empty)

  /** charset is not a standard header, so the client must not add, change or remove it. */
  def testCharsetHeader: Property =
    for {
      name    <- Gen.element1("charset", "Charset", "CHARSET").log("name")
      charset <- Gen.element1("UTF-8", "UTF-16", "ISO-8859-1").log("charset")
      params  <- genParams(1).log("params")
      body    <- genBody.log("body")
    } yield {
      val headers = List(name -> charset)
      Result.all(
        List(
          assertSent("", headers, List.empty, List.empty)(None, formContentType, Some(charset), List.empty),
          assertSent("", headers, params, List.empty)(None, formContentType, Some(charset), toBytes(toForm(params))),
          assertSent("", headers, List.empty, body)(None, "application/octet-stream", Some(charset), body)
        )
      )
    }

}
