package just.http.core

import hedgehog.runner._
import hedgehog._
import just.http.core.Constants.charsets

import java.util.Base64

/** @author Kevin Lee
  * @since 2019-10-28
  */
object AuthSpec extends Properties {

  override def tests: List[Test] = List(
    property("test auth toBasic", testAuthToBasic),
    property("test auth toHeader", testAuthToHeader),
    property("test auth equality with the same credentials", testAuthEqual),
    property("test auth equality with different credentials", testAuthNotEqual),
    property("test auth toString should not show the credentials", testAuthToString)
  )

  def testAuthToBasic: Property = for {
    username <- Gen.string(Gen.alphaNum, Range.linear(5, 10)).log("username")
    password <- Gen.string(Gen.alphaNum, Range.linear(6, 26)).log("password")
  } yield {
    val auth = Auth.toBasic(username, password)
    auth match {
      case Auth.Basic(credentials) =>
        new String(Base64.getDecoder.decode(credentials), charsets.Utf8) ==== s"$username:$password"
    }
  }

  def testAuthToHeader: Property = for {
    username <- Gen.string(Gen.alphaNum, Range.linear(5, 10)).log("username")
    password <- Gen.string(Gen.alphaNum, Range.linear(6, 26)).log("password")
  } yield {
    val auth = Auth.toBasic(username, password)
    auth match {
      case Auth.Basic(credentials) =>
        Auth.toHeader(auth) match {
          case Request.Header(name, value) =>
            name ==== "Authorization" and value ==== s"Basic $credentials"
        }
    }
  }

  def testAuthEqual: Property = for {
    credentials <- Gen.string(Gen.alphaNum, Range.linear(1, 30)).log("credentials")
  } yield {
    val auth1 = Auth.basic(credentials)
    val auth2 = Auth.basic(credentials)
    Result.all(
      List(
        auth1 ==== auth2,
        auth1.hashCode ==== auth2.hashCode
      )
    )
  }

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testAuthNotEqual: Property = for {
    credentials <- Gen.string(Gen.alphaNum, Range.linear(1, 30)).log("credentials")
    extra       <- Gen.alphaNum.log("extra")
  } yield {
    val auth = Auth.basic(credentials)
    Result.all(
      List(
        Result.diff(auth, Auth.basic(s"$credentials${extra.toString}"))(!_.equals(_)),
        Result.diff(auth, credentials)(!_.equals(_))
      )
    )
  }

  def testAuthToString: Property = for {
    username <- Gen.string(Gen.alphaNum, Range.linear(5, 10)).log("username")
    password <- Gen.string(Gen.alphaNum, Range.linear(6, 26)).log("password")
  } yield String.valueOf(Auth.toBasic(username, password)) ==== "Auth.Basic(**PROTECTED**)"
}
