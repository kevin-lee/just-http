package just.http.core

import cats.syntax.all._

import java.net.URISyntaxException
import scala.annotation.tailrec

/** It is in the place of an exception that has the user info or the query of a URL in its text, because an exception
  * of any type cannot be copied with a different message. The text has the class name of that exception, so a stack
  * trace looks the same but without the secrets.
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
    * @param uri the URI of the request. A message of Java can have it in a form that only looks like a URL when
    *            the URI is known, for example no protocol: token@localhost/put
    */
  def hide(cause: Throwable, uri: String): Throwable =
    hide(cause, UriSecrets.hideInMessage(_, uri), List.empty)

  /** The causes of an exception can be a cycle, so an exception that is above itself is left out.
    *
    * @param above the exceptions that have the given one as a cause or as a suppressed exception
    */
  @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
  private def hide(throwable: Throwable, hideText: String => String, above: List[Throwable]): Throwable =
    if (collectAll(List(throwable), List.empty).exists(hasSecrets(_, hideText))) {
      val aboveNext = throwable :: above

      def hideEach(throwables: List[Throwable]): List[Throwable] =
        throwables.filterNot(contains(aboveNext, _)).map(hide(_, hideText, aboveNext))

      val withoutSecrets = copyWithoutSecrets(throwable, hideText)
      hideEach(Option(throwable.getCause).toList).foreach(withoutSecrets.initCause)
      hideEach(throwable.getSuppressed.toList).foreach(withoutSecrets.addSuppressed)
      withoutSecrets
    } else {
      throwable
    }

  /** The copy has no cause and no suppressed exceptions yet. */
  private def copyWithoutSecrets(throwable: Throwable, hideText: String => String): Throwable =
    throwable match {
      case uriSyntaxException: URISyntaxException if hasSecrets(uriSyntaxException, hideText) =>
        UriSecrets.hideInUriSyntaxException(uriSyntaxException)
      case _ =>
        // The message is hidden on its own first, because a URL at its start is not at the start of toString.
        val text           = Option(throwable.getMessage).fold(throwable.toString) { message =>
          throwable.toString.replace(message, hideText(message))
        }
        val withoutSecrets = new CauseWithoutSecrets(hideText(text))
        withoutSecrets.setStackTrace(throwable.getStackTrace)
        withoutSecrets
    }

  private def hasSecrets(throwable: Throwable, hideText: String => String): Boolean =
    throwable match {
      case uriSyntaxException: URISyntaxException =>
        !isSame(UriSecrets.hideInUriSyntaxException(uriSyntaxException), uriSyntaxException)
      case _ =>
        (throwable.toString :: Option(throwable.getMessage).toList).exists(text => hideText(text) =!= text)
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
