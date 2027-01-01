package just.http.core

import cats.syntax.all._

import java.net.URISyntaxException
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
    val invalidAuthority         = s"(?is)$authorityStart(?!$validAuthority)"
    val userInfo                 = s"(?i)$authorityStart$userInfoBeforeQuery".r
    val misplacedWithoutQuestion = s"$invalidAuthority[^?]*@".r
    val misplacedWithQuestion    = s"$invalidAuthority[^?]*\\?.*@.*".r

    text => {
      val withoutQuestion = misplacedWithQuestion.replaceAllIn(text, "$1***")
      val withoutInvalid  = misplacedWithoutQuestion.replaceAllIn(withoutQuestion, "$1***@")
      userInfo.replaceAllIn(withoutInvalid, "$1***@")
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
