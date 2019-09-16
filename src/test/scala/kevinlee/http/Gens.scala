package kevinlee.http

import hedgehog._

/**
 * @author Kevin Lee
 * @since 2019-09-16
 */
object Gens {

  def genAlphaNumStringPair: Gen[(String, String)] = for {
    k <- Gen.string(Gen.alphaNum, Range.linear(1, 10))
    v <- Gen.string(Gen.alphaNum, Range.linear(1, 20))
  } yield (k, v)

}
