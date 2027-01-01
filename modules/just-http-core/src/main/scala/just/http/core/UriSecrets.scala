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

  /** The user info is in the authority, which starts with two slashes after the scheme, or at the start of the text
    * when there is no scheme. It ends at the last at sign of the authority.
    */
  private val userInfo: Regex = "(^|:)//[^/?#]*@".r

  private val query: Regex = "\\?[^#]+".r

  /** It uses the text and not the parts of a URI, because an invalid URI has no parts, and a URL can be inside
    * another one or inside a message of Java.
    */
  def hide(text: String): String =
    query.replaceAllIn(userInfo.replaceAllIn(text, "$1//***@"), "?***")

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
