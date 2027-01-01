package just.http.core

import hedgehog._
import hedgehog.runner._

import java.net.URI

/** @author Kevin Lee
  * @since 2027-01-01
  */
object BodySpec extends Properties {

  override def tests: List[Test] = List(
    example("test Body.empty", testEmpty),
    example("test two Body.empty values should be equal and have the same hashCode", testEmptyEquality),
    property("test Body with the same bytes should be equal and have the same hashCode", testSameBytes),
    property("test Body with the same length and one different byte should not be equal", testOneDifferentByte),
    property("test Body with different bytes should not be equal", testDifferentBytes),
    property("test Body should not be equal to a value of another type", testDifferentType),
    property("test Body should not be equal to Array[Byte]", testArray),
    property("test Request with the same Body bytes should be equal and have the same hashCode", testRequest),
    property("test Response with the same Body bytes should be equal and have the same hashCode", testResponse),
    example("test Body.empty.toString", testEmptyToString),
    property("test Body.toString should show only the number of bytes", testToString),
    property("test toString of the types with a Body should show only the number of bytes", testToStringWithBody),
  )

  def testEmpty: Result =
    Body.empty.bytes.toList ==== List.empty[Byte]

  private def genBytes: Gen[Array[Byte]] = Gen.bytes(Range.linear(0, 50))

  private def assertSame[A](a: A, b: A): Result =
    Result.all(
      List(
        a ==== b,
        b ==== a,
        a.hashCode ==== b.hashCode,
      )
    )

  def testEmptyEquality: Result = assertSame(Body.empty, Body.empty)

  def testSameBytes: Property = for {
    bytes <- genBytes.log("bytes")
  } yield assertSame(Body(bytes), Body(bytes.clone()))

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testOneDifferentByte: Property =
    for {
      before <- genBytes.log("before")
      byte   <- Gen.byte(Range.constantFrom(0.toByte, Byte.MinValue, Byte.MaxValue)).log("byte")
      after  <- genBytes.log("after")
    } yield Result.diff(
      Body(before ++ Array(byte) ++ after),
      Body(before ++ Array((byte ^ 1).toByte) ++ after)
    )(!_.equals(_))

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testDifferentBytes: Property = for {
    bytes <- Gen.bytes(Range.linear(0, 50)).log("bytes")
    extra <- Gen.byte(Range.constantFrom(0.toByte, Byte.MinValue, Byte.MaxValue)).log("extra")
  } yield Result.diff(Body(bytes), Body(bytes ++ Array(extra)))(!_.equals(_))

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testDifferentType: Property = for {
    s <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("s")
  } yield Result.diff(Body(s.getBytes(Constants.charsets.Utf8)), s)(!_.equals(_))

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testArray: Property = for {
    bytes <- genBytes.log("bytes")
  } yield Result.diff(Body(bytes), bytes)(!_.equals(_))

  def testRequest: Property = for {
    bytes <- genBytes.log("bytes")
  } yield {
    def request(body: Body): Request =
      Request(
        URI.create("http://localhost:8000/post"),
        Request.Method.post,
        Request.Headers.empty,
        Request.Params.empty,
        body
      )
    assertSame(request(Body(bytes)), request(Body(bytes.clone())))
  }

  def testResponse: Property = for {
    bytes <- genBytes.log("bytes")
  } yield {
    def response(body: Body): Response = Response(Status(200), Response.Headers.empty, body)
    assertSame(response(Body(bytes)), response(Body(bytes.clone())))
  }

  def testEmptyToString: Result = String.valueOf(Body.empty) ==== "Body(bytes.length=0)"

  def testToString: Property = for {
    bytes <- genBytes.log("bytes")
  } yield {
    val expected = s"Body(bytes.length=${bytes.length.toString})"
    Result.all(
      List(
        String.valueOf(Body(bytes)) ==== expected,
        String.valueOf(Body(bytes.clone())) ==== expected,
      )
    )
  }

  def testToStringWithBody: Property = for {
    bytes <- genBytes.log("bytes")
  } yield {
    val body     = Body(bytes)
    val expected = s"Body(bytes.length=${bytes.length.toString})"
    val request  = Request(
      URI.create("http://localhost:8000/post"),
      Request.Method.post,
      Request.Headers.empty,
      Request.Params.empty,
      body
    )
    Result.all(
      List(
        String.valueOf(request) ====
          s"Request(http://localhost:8000/post,Post,Headers(List()),Params(List()),$expected)",
        String.valueOf(Response(Status(200), Response.Headers.empty, body)) ====
          s"Response(Status(200),Headers(List()),$expected)",
        String.valueOf(Response.Error.decodingFailure(body, "error")) ==== s"DecodingFailure($expected,error)",
        String.valueOf(Response.Error.httpError(Status(500), body, "error")) ====
          s"HttpError(Status(500),$expected,error)",
      )
    )
  }
}
