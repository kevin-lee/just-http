package just.http.core

import hedgehog._
import hedgehog.runner._

/** @author Kevin Lee
  * @since 2027-01-01
  */
object BodySpec extends Properties {

  override def tests: List[Test] = List(
    example("test Body.empty", testEmpty),
    property("test Body with different bytes should not be equal", testDifferentBytes),
    property("test Body should not be equal to a value of another type", testDifferentType),
  )

  def testEmpty: Result =
    Body.empty.bytes.toList ==== List.empty[Byte]

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testDifferentBytes: Property = for {
    bytes <- Gen.bytes(Range.linear(0, 50)).log("bytes")
    extra <- Gen.byte(Range.constantFrom(0.toByte, Byte.MinValue, Byte.MaxValue)).log("extra")
  } yield Result.diff(Body(bytes), Body(bytes ++ Array(extra)))(!_.equals(_))

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testDifferentType: Property = for {
    s <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("s")
  } yield Result.diff(Body(s.getBytes(Constants.charsets.Utf8)), s)(!_.equals(_))
}
