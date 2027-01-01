package just.http.core

import hedgehog._
import hedgehog.runner._

import java.util.Locale

/** @author Kevin Lee
  * @since 2027-01-01
  */
object ResponseSpec extends Properties {

  override def tests: List[Test] = List(
    property("test Header value and pattern matching", testHeader),
    example("test Headers.empty", testHeadersEmpty),
    property("test Headers.find should ignore the case of the name", testFindIgnoreCase),
    property("test Headers.find should return the first match", testFindFirst),
    property("test Headers.find without a match", testFindNone),
    example("test Headers.find with the header names in Constants", testFindConstants),
    property("test Headers.find with the null name that the JDK uses for the status line", testFindNullName),
    property("test Response.Error constructors", testErrorConstructors),
  )

  private def genName: Gen[String] = Gen.string(Gen.alpha, Range.linear(1, 10))

  private def genValues: Gen[List[String]] =
    Gen.string(Gen.alphaNum, Range.linear(0, 10)).list(Range.linear(0, 5))

  def testHeader: Property = for {
    name   <- genName.log("name")
    values <- genValues.log("values")
  } yield {
    val header = Response.Header(name -> values)
    header match {
      case Response.Header(actualName, actualValues) =>
        Result.all(
          List(
            header.value ==== (name -> values),
            actualName ==== name,
            actualValues ==== values,
          )
        )
    }
  }

  def testHeadersEmpty: Result =
    Response.Headers.empty ==== Response.Headers(List.empty)

  def testFindIgnoreCase: Property = for {
    name   <- genName.log("name")
    values <- genValues.log("values")
  } yield {
    val lower = name.toLowerCase(Locale.ENGLISH)
    val upper = name.toUpperCase(Locale.ENGLISH)

    def find(nameToFind: String, nameInHeaders: String): Option[List[String]] =
      Response
        .Headers
        .find(
          nameToFind,
          Response.Headers(
            List(Response.Header("another-name" -> List("another")), Response.Header(nameInHeaders -> values))
          )
        )

    Result.all(
      List(
        find(name, name) ==== Some(values),
        find(lower, upper) ==== Some(values),
        find(upper, lower) ==== Some(values),
      )
    )
  }

  def testFindFirst: Property =
    for {
      name    <- genName.log("name")
      values1 <- genValues.log("values1")
      values2 <- genValues.log("values2")
    } yield Response
      .Headers
      .find(
        name,
        Response.Headers(List(Response.Header(name -> values1), Response.Header(name -> values2)))
      ) ==== Some(values1)

  def testFindNone: Property =
    for {
      name   <- genName.log("name")
      values <- genValues.log("values")
    } yield Result.all(
      List(
        Response.Headers.find(name, Response.Headers.empty) ==== None,
        Response.Headers.find(name, Response.Headers(List(Response.Header(s"$name-2" -> values)))) ==== None,
      )
    )

  def testFindConstants: Result = {
    val headers = Response.Headers(
      List(
        Response.Header("Content-Disposition" -> List("inline")),
        Response.Header("Content-Type"        -> List("application/json")),
        Response.Header("Content-Length"      -> List("10")),
      )
    )
    Result.all(
      List(
        Response.Headers.find(Constants.Headers.ContentDisposition, headers) ==== Some(List("inline")),
        Response.Headers.find(Constants.Headers.ContentType, headers) ==== Some(List("application/json")),
        Response.Headers.find(Constants.Headers.ContentLength, headers) ==== Some(List("10")),
      )
    )
  }

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def testFindNullName: Property = for {
    name   <- genName.log("name")
    values <- genValues.log("values")
  } yield {
    val theNull: String = null
    val headers         =
      Response.Headers(List(Response.Header(theNull -> List("HTTP/1.1 200 OK")), Response.Header(name -> values)))
    Result.all(
      List(
        Response.Headers.find(name, headers) ==== Some(values),
        Response.Headers.find(theNull, headers) ==== Some(List("HTTP/1.1 200 OK")),
      )
    )
  }

  def testErrorConstructors: Property = for {
    statusCode <- Gen.int(Range.linear(100, 599)).log("statusCode")
    message    <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("message")
  } yield {
    val body   = Body(message.getBytes(Constants.charsets.Utf8))
    val status = Status(statusCode)

    val decodingFailure = Response.Error.decodingFailure(body, message) match {
      case Response.Error.DecodingFailure(actualBody, actualMessage) =>
        Result.all(List(actualBody.bytes.toList ==== body.bytes.toList, actualMessage ==== message))
      case Response.Error.HttpError(_, _, _) =>
        Result.failure.log("DecodingFailure was expected but got HttpError")
    }
    val httpError       = Response.Error.httpError(status, body, message) match {
      case Response.Error.HttpError(actualStatus, actualBody, actualMessage) =>
        Result.all(
          List(
            actualStatus ==== status,
            actualBody.bytes.toList ==== body.bytes.toList,
            actualMessage ==== message,
          )
        )
      case Response.Error.DecodingFailure(_, _) =>
        Result.failure.log("HttpError was expected but got DecodingFailure")
    }
    Result.all(List(decodingFailure, httpError))
  }
}
