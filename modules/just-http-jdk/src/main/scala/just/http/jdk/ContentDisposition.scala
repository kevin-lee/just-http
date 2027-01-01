package just.http.jdk

import cats.syntax.all._

import scala.annotation.tailrec

/** It reads the filename from the value of the Content-Disposition header.
  *
  * @see [[https://www.rfc-editor.org/rfc/rfc6266 RFC 6266]]
  * @author Kevin Lee
  * @since 2027-01-01
  */
private[jdk] object ContentDisposition {

  /** It returns the value of the filename parameter without the directories,
    * so the server cannot choose a file outside the download directory.
    * It returns None when the value has no filename or the filename has no usable name, for example "..".
    */
  def findFilename(value: String): Option[String] =
    findParameter("filename", value.toList).map(removeDirectories).filter(isUsable)

  /** The disposition type, for example "attachment", is skipped like a parameter without a value. */
  @tailrec
  private def findParameter(name: String, input: List[Char]): Option[String] = {
    val (parameterName, rest) = input.span(c => c =!= ';' && c =!= '=')
    rest match {
      case '=' :: afterEquals =>
        val (value, afterValue) = readValue(afterEquals.dropWhile(_.isWhitespace))
        if (parameterName.mkString.trim.equalsIgnoreCase(name))
          value.some
        else
          findParameter(name, afterValue.dropWhile(_ =!= ';').drop(1))

      case _ :: afterSemicolon =>
        findParameter(name, afterSemicolon)

      case Nil =>
        none[String]
    }
  }

  private def readValue(input: List[Char]): (String, List[Char]) = input match {
    case '"' :: quoted =>
      readQuoted(quoted, List.empty)

    case _ =>
      val (value, rest) = input.span(_ =!= ';')
      (value.mkString.trim, rest)
  }

  /** The value can have any character, and a backslash escapes the next character. */
  @tailrec
  private def readQuoted(input: List[Char], reversed: List[Char]): (String, List[Char]) = input match {
    case '\\' :: c :: rest => readQuoted(rest, c :: reversed)
    case Nil | '\\' :: Nil => (reversed.reverse.mkString, List.empty)
    case '"' :: rest => (reversed.reverse.mkString, rest)
    case c :: rest => readQuoted(rest, c :: reversed)
  }

  private def removeDirectories(filename: String): String =
    filename.substring(filename.lastIndexWhere(c => c === '/' || c === '\\') + 1)

  private def isUsable(filename: String): Boolean =
    filename.exists(c => c =!= '.' && !c.isWhitespace)

}
