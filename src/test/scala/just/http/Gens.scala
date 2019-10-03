package just.http

import java.nio.charset.Charset

import hedgehog._

import just.fp.syntax._

/**
 * @author Kevin Lee
 * @since 2019-09-16
 */
object Gens {

  def genPair[A, B](genA: Gen[A], genB: Gen[B]): Gen[(A, B)] = for {
    a <- genA
    b <- genB
  } yield (a, b)

  def genUnicodeString: Gen[String] =
    Gen.string(Gen.unicodeAll, Range.linear(0, 100))

  def genUnicodeStringWithCharset(charset: Charset): Gen[String] =
    Gen.string(Gen.unicodeAll, Range.linear(0, 100)).map(s => new String(s.getBytes(charset)))

  def genDifferentStringPair: Gen[(String, String)] = for {
    x <- genUnicodeString
    y <- genUnicodeString.map(z => if (x === z) "a" + z else z)
  } yield {
    (x, y)
  }

  def genAlphaNumStringPair: Gen[(String, String)] = for {
    k <- Gen.string(Gen.alphaNum, Range.linear(1, 10))
    v <- Gen.string(Gen.alphaNum, Range.linear(1, 20))
  } yield (k, v)

}
