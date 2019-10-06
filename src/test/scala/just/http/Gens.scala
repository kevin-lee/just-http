package just.http

import java.nio.charset.{Charset, StandardCharsets}

import hedgehog._

import just.fp.syntax._

/**
 * @author Kevin Lee
 * @since 2019-09-16
 */
object Gens {

  val Utf8: Charset = StandardCharsets.UTF_8

  final case class ListLength(listLength: (Int, Int)) extends AnyVal

  def genPair[A, B](genA: Gen[A], genB: Gen[B]): Gen[(A, B)] = for {
    a <- genA
    b <- genB
  } yield (a, b)

  def genUnicodeString: Gen[String] =
    Gen.string(Gen.unicodeAll, Range.linear(0, 100))

  def genUnicodeStringWithCharset(charset: Charset, min: Int, max: Int): Gen[String] =
    Gen.string(Gen.unicodeAll, Range.linear(min, max)).map(s => new String(s.getBytes(charset)))

  def genDifferentStringPair: Gen[(String, String)] = for {
    x <- genUnicodeString
    y <- genUnicodeString.map(z => if (x === z) "a" + z else z)
  } yield {
    (x, y)
  }

  def genUnicodeStringPair(length1: Int, length2: Int): Gen[(String, String)] =
    Gens.genPair(
        Gens.genUnicodeStringWithCharset(Utf8, 1, length1)
      , Gens.genUnicodeStringWithCharset(Utf8, 0, length2)
      )

  def genUniqueUnicodeStringPairs(
      length1: Int
    , length2: Int
    , listLength: ListLength
    ): Gen[List[(String, String)]] =
    Gens.genPair(
        Gens.genUnicodeStringWithCharset(Utf8, 1, length1)
      , Gens.genUnicodeStringWithCharset(Utf8, 0, length2)
      )
      .list(Range.linear(listLength.listLength._1, listLength.listLength._2))
      .map(_.zipWithIndex.map { case ((k, v), index) => (s"${k}_${index.toString}", v) })

  def genAlphaNumStringPair: Gen[(String, String)] = for {
    k <- Gen.string(Gen.alphaNum, Range.linear(1, 10))
    v <- Gen.string(Gen.alphaNum, Range.linear(1, 20))
  } yield (k, v)

}
