package just.http.core

import cats.syntax.all._
import just.http.core.Constants.charsets

import java.nio.charset.StandardCharsets
import java.util.Base64

/** @author Kevin Lee
  * @since 2019-10-26
  */
sealed trait Auth

object Auth {
  final class Basic private[Auth] (private val credentials: String) extends Auth {
    override def hashCode(): Int = credentials.##

    override def equals(that: Any): Boolean = that match {
      case Auth.Basic(thatCredentials) =>
        credentials === thatCredentials
      case _ =>
        false
    }

    override def toString: String = "Auth.Basic(**PROTECTED**)"
  }
  object Basic {
    def unapply(basic: Basic): Some[String] =
      Some(basic.credentials)
  }

  def basic(credentials: String): Auth = new Basic(credentials)

  def toBasic(username: String, password: String): Auth =
    basic(
      new String(
        Base64.getEncoder.encode(s"$username:$password".getBytes(StandardCharsets.UTF_8)),
        charsets.Utf8
      )
    )

  def toHeader(auth: Auth): Request.Header = auth match {
    case Basic(credentials) =>
      Request.Header("Authorization" -> s"Basic $credentials")
  }
}
