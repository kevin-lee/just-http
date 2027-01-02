package just.http.core

import cats.syntax.all._

import java.net.URISyntaxException
import scala.annotation.tailrec

/** It is in the place of an exception that has secrets of a URL in its text, because an exception of any type cannot
  * be copied with a different message. The text has the class name of that exception, so a stack trace looks the same
  * but without the secrets.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
private[http] final class CauseWithoutSecrets private (text: String) extends Exception(text) {
  override def toString: String = text
}

private[http] object CauseWithoutSecrets {

  /** A stack trace shows the text of the cause, of its causes and of the suppressed exceptions. So each of these that
    * has secrets, in its own text or in an exception below it, is replaced. Each other exception stays the same object.
    *
    * A URISyntaxException with secrets in its own text stays a URISyntaxException.
    *
    * When the URI has a misplaced user info, each exception with a text, also a URISyntaxException, is replaced by one
    * with a fixed text. Java reads parts of such a user info as the host, the port or the scheme, so any message can
    * have a part of the password.
    *
    * @param uri the URI of the request. A message of Java can have it in a form that only looks like a URL when
    *            the URI is known, for example no protocol: token@localhost/put
    */
  def hide(cause: Throwable, uri: String): Throwable =
    if (UriSecrets.hasMisplacedUserInfo(uri)) {
      hide(cause, replaceText(_), List.empty)
    } else {
      hide(cause, hideText(_, uri), List.empty)
    }

  /** The causes of an exception can be a cycle, so an exception that is above itself is left out.
    *
    * @param copyWithoutSecrets it returns None for an exception without secrets in its own text. A copy has no cause and
    *                           no suppressed exceptions yet.
    * @param above the exceptions that have the given one as a cause or as a suppressed exception
    */
  @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
  private def hide(
    throwable: Throwable,
    copyWithoutSecrets: Throwable => Option[Throwable],
    above: List[Throwable]
  ): Throwable =
    if (collectAll(List(throwable), List.empty).exists(copyWithoutSecrets(_).isDefined)) {
      val aboveNext = throwable :: above

      def hideEach(throwables: List[Throwable]): List[Throwable] =
        throwables.filterNot(contains(aboveNext, _)).map(hide(_, copyWithoutSecrets, aboveNext))

      val withoutSecrets = copyWithoutSecrets(throwable).getOrElse(copyWithText(throwable, throwable.toString))
      hideEach(Option(throwable.getCause).toList).foreach(withoutSecrets.initCause)
      hideEach(throwable.getSuppressed.toList).foreach(withoutSecrets.addSuppressed)
      withoutSecrets
    } else {
      throwable
    }

  /** It hides the secrets in the text and keeps the other parts of the text. */
  private def hideText(throwable: Throwable, uri: String): Option[Throwable] =
    throwable match {
      case uriSyntaxException: URISyntaxException =>
        Option(UriSecrets.hideInUriSyntaxException(uriSyntaxException)).filterNot(isSame(_, uriSyntaxException))
      case _ =>
        if (textsOf(throwable).exists(text => UriSecrets.hideInMessage(text, uri) =!= text)) {
          // The message is hidden on its own first, because a URL at its start is not at the start of toString.
          val text = Option(throwable.getMessage).fold(throwable.toString) { message =>
            throwable.toString.replace(message, UriSecrets.hideInMessage(message, uri))
          }
          copyWithText(throwable, UriSecrets.hideInMessage(text, uri)).some
        } else {
          none
        }
    }

  /** It replaces the whole text after the class name. An exception without a text has only the class name. */
  private def replaceText(throwable: Throwable): Option[Throwable] = {
    val className = throwable.getClass.getName
    if (textsOf(throwable).exists(_ =!= className)) {
      copyWithText(throwable, s"$className: ${UriSecrets.misplacedUserInfoReason}").some
    } else {
      none
    }
  }

  private def textsOf(throwable: Throwable): List[String] =
    throwable.toString :: Option(throwable.getMessage).toList

  private def copyWithText(throwable: Throwable, text: String): Throwable = {
    val withText = new CauseWithoutSecrets(text)
    withText.setStackTrace(throwable.getStackTrace)
    withText
  }

  /** It returns the given exceptions and each exception that a stack trace shows below them. */
  @tailrec
  private def collectAll(remaining: List[Throwable], found: List[Throwable]): List[Throwable] =
    remaining match {
      case Nil => found
      case throwable :: rest =>
        if (contains(found, throwable)) {
          collectAll(rest, found)
        } else {
          val below = Option(throwable.getCause).toList ++ throwable.getSuppressed.toList
          collectAll(below ++ rest, throwable :: found)
        }
    }

  private def contains(throwables: List[Throwable], throwable: Throwable): Boolean =
    throwables.exists(isSame(_, throwable))

  /** An exception can have its own equals, for example a case class, so it compares the references. */
  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  private def isSame(a: Throwable, b: Throwable): Boolean = a eq b
}
