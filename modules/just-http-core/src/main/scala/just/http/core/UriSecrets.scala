package just.http.core

import cats.syntax.all._

import java.net.URISyntaxException
import java.util.regex.Pattern
import scala.util.matching.Regex

/** It shows the user info and the query of a URI as ***, because they can have a password or a token.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
private[http] object UriSecrets {

  /** The authority of a URL inside a text starts with two slashes after the scheme, or at the start of the text. */
  private val authorityInText: String = "((?:^|:)//)"

  /** It also has the start of the authority in a URI that is written wrongly:
    *   - after http or https with the wrong number of slashes
    *   - at the start of a URI without a scheme, for example user:password@localhost
    *
    * mailto:user@localhost has the same form as user:password@localhost, and the at sign in a jar URI is in a path.
    * So a URI with one of these schemes is not a URI without a scheme. A scheme with a slash after it is a scheme.
    */
  private val authorityInUri: String = "(^https?:/*+|^(?!(?:mailto|jar):|[^/?#:]*:/|@)|(?:^|:)//)"

  /** The whole authority when it is valid. The port must have a number here, because the text after the colon
    * is more likely the password in http://user:/password@localhost.
    */
  private val validAuthority: String =
    "(?:[^/?#]*@)?(?:\\[[^\\]/?#]*\\]|[^/?#:\\[\\]@]*)(?::[0-9]{1,5})?(?:[/?#]|\\z)"

  /** The password in http://user:p@ss/word@localhost has an at sign before the slash, so the authority is valid
    * without the end of the password. http://user:password@localhost/users/@me has the same form. So the user info
    * ends at the last at sign before the query in both, to hide too much and not too little.
    */
  private val userInfoBeforeQuery: String = "[^/?#]*@(?:[^?]*@)?"

  /** It is in the place of the message of an exception for a URI for which hasMisplacedUserInfo is true. */
  val misplacedUserInfoReason: String =
    "The URL is written wrongly, for example without a scheme or with a character in the user info " +
      "that is not percent-encoded"

  /** It hides the user info of each authority that starts with the given regular expression.
    *
    * The authority ends at the first slash, question mark or hash. When the text before that is not a valid
    * authority and there is an at sign after it, the password has one of these characters, so the user info ends
    * at the last at sign. When the user info has a question mark, the text after the at sign can also be a part of
    * the query, so it is hidden too.
    *
    * It cannot find a password that has a valid port before the first of these characters, because
    * http://user:12/word@localhost is a valid URI with the port 12.
    */
  private def hideUserInfo(authorityStart: String): String => String = {
    val invalidAuthority = s"(?i)$authorityStart(?!$validAuthority)".r
    val userInfo         = s"(?i)$authorityStart$userInfoBeforeQuery".r

    text => {
      // It looks only for the first invalid authority, because its user info ends at the last at sign of the text. A
      // regular expression for the whole user info needs minutes for a long text with many URLs.
      val lastAtSign       = text.lastIndexOf("@")
      val withoutMisplaced =
        invalidAuthority.findFirstMatchIn(text).map(_.end).filter(_ <= lastAtSign).fold(text) { start =>
          val beforeUserInfo = text.take(start)
          if (text.slice(start, lastAtSign).contains("?")) {
            s"$beforeUserInfo***"
          } else {
            s"$beforeUserInfo***${text.drop(lastAtSign)}"
          }
        }
      userInfo.replaceAllIn(withoutMisplaced, "$1***@")
    }
  }

  private val hideUserInfoInText: String => String = hideUserInfo(authorityInText)

  private val hideUserInfoInUri: String => String = hideUserInfo(authorityInUri)

  private val userInfoInAuthority: Regex = s"$authorityInText$userInfoBeforeQuery".r

  private val query: Regex = "\\?[^#]+".r

  private def hideQuery(text: String): String = query.replaceAllIn(text, "?***")

  /** The text must be a whole URI. It can be written wrongly, so it can have a user info that is not in the authority,
    * for example in http://user:pass/word@localhost.
    *
    * It uses the text and not the parts of a URI, because an invalid URI has no parts, and a URL can be inside
    * another one.
    */
  def hide(uri: String): String = hideQuery(hideUserInfoInUri(uri))

  /** The text can have a URL inside it, for example a message of Java. */
  def hideInText(text: String): String = hideQuery(hideUserInfoInText(text))

  /** A question mark with a space or another question mark after it ends a question. */
  private val queryWithoutAuthority: Regex = "\\?(?![\\s?])[^#]+".r

  /** The host and the port of a URI that has one more at sign before the query, for example ss in
    * http://user:p@ss/word@localhost. Java reads the end of the password as the host there.
    */
  private val hostBeforeLastAtSign: Regex =
    s"$authorityInText[^/?#]*@(\\[[^\\]/?#]*\\]|[^/?#:@]*)(?::([0-9]+))?[/#][^?]*@".r

  private def hideMisreadHost(message: String, uri: String): String =
    hostBeforeLastAtSign
      .findFirstMatchIn(uri)
      .toList
      .flatMap(found => List(found.group(2), found.group(3)).filter(Option(_).exists(_.nonEmpty)))
      .foldLeft(message) { (text, hostOrPort) =>
        // A part of a longer word is not the host, for example ss in class.
        s"(?i)(?<![a-z0-9])${Pattern.quote(hostOrPort)}(?![a-z0-9])".r.replaceAllIn(text, "***")
      }

  /** The message can be of any exception, so it can have the given URI, another URL or no URL.
    *
    * The given URI is hidden first, because hideInText cannot find a user info without two slashes before it.
    * A message without two slashes can still have a query, for example no protocol: /put?token=secret
    *
    * For a URI such as http://user:p@ss/word@localhost, the host and the port in the message can be a part of the
    * password, so they are hidden too. When hasMisplacedUserInfo is true, the message can have any other part of the
    * password, and this cannot find it. Then use misplacedUserInfoReason and not the message.
    */
  def hideInMessage(message: String, uri: String): String = {
    val withoutUri  = message.replace(uri, hide(uri))
    val withoutUrls =
      if (withoutUri.contains("//")) {
        hideInText(withoutUri)
      } else {
        queryWithoutAuthority.replaceAllIn(withoutUri, "?***")
      }
    hideMisreadHost(withoutUrls, uri)
  }

  /** It is true when the URI has a user info that is not in the authority by the rules of RFC 3986. A message of Java
    * about such a URI can have a part of the password.
    */
  def hasMisplacedUserInfo(uri: String): Boolean =
    hideUserInfoInUri(uri) =!= userInfoInAuthority.replaceAllIn(uri, "$1***@")

  /** It returns the given exception when its text has nothing to hide. The index still refers to the given text. */
  def hideInUriSyntaxException(exception: URISyntaxException): URISyntaxException = {
    val input = hide(exception.getInput)
    if (input === exception.getInput) {
      exception
    } else {
      val withoutSecrets = new URISyntaxException(input, exception.getReason, exception.getIndex)
      withoutSecrets.setStackTrace(exception.getStackTrace)
      withoutSecrets
    }
  }
}
