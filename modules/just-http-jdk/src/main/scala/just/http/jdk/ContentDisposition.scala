package just.http.jdk

import cats.syntax.all._

import java.nio.ByteBuffer
import java.nio.charset.{CharacterCodingException, Charset, StandardCharsets}
import scala.annotation.tailrec

/** It reads the filename from the value of the Content-Disposition header.
  *
  * @see [[https://www.rfc-editor.org/rfc/rfc6266 RFC 6266]]
  * @see [[https://www.rfc-editor.org/rfc/rfc8187 RFC 8187]]
  * @author Kevin Lee
  * @since 2027-01-01
  */
private[jdk] object ContentDisposition {

  /** It returns the value of the filename* parameter or the filename parameter in this order.
    * It ignores filename* when its value is invalid or has no usable name.
    *
    * The filename has no directories, so the server cannot choose a file outside the download directory.
    * It returns None when the value has no filename or the filename has no usable name, for example "..".
    */
  def findFilename(value: String): Option[String] = {
    val input = value.toList
    findParameter("filename*", input)
      .flatMap(decodeExtendedValue)
      .flatMap(toUsableFilename)
      .orElse(findParameter("filename", input).flatMap(toUsableFilename))
  }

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

  /** It decodes the value in the format of RFC 8187, for example UTF-8'en'%e2%82%ac.txt.
    * A value with a control character is invalid, because the percent-encoding could hide it in the header.
    */
  private def decodeExtendedValue(value: String): Option[String] =
    value.split("'", 3).toList match {
      case charsetName :: _ :: encoded :: Nil =>
        for {
          charset <- supportedCharsets.find(_.name.equalsIgnoreCase(charsetName))
          bytes   <- percentDecode(encoded.toList, List.empty)
          decoded <- decode(bytes, charset).filterNot(_.exists(_.isControl))
        } yield decoded

      case _ =>
        none[String]
    }

  /** RFC 8187 requires UTF-8 and encourages to support ISO-8859-1 for old servers. */
  private val supportedCharsets: List[Charset] = List(StandardCharsets.UTF_8, StandardCharsets.ISO_8859_1)

  /** It returns None for an invalid percent-encoding or a non-ASCII character.
    * It accepts the other ASCII characters that should be percent-encoded, for example a space.
    */
  @tailrec
  private def percentDecode(input: List[Char], reversed: List[Byte]): Option[Array[Byte]] = input match {
    case '%' :: high :: low :: rest if isHexDigit(high) && isHexDigit(low) =>
      percentDecode(rest, Integer.parseInt(s"${high.toString}${low.toString}", 16).toByte :: reversed)
    case c :: rest if c =!= '%' && isAscii(c) => percentDecode(rest, c.toByte :: reversed)
    case _ :: _ => none[Array[Byte]]
    case Nil => reversed.reverse.toArray.some
  }

  private def isAscii(c: Char): Boolean = c < 128

  private def isHexDigit(c: Char): Boolean = isAscii(c) && Character.digit(c, 16) >= 0

  /** A new CharsetDecoder reports invalid bytes, but new String(bytes, charset) replaces them. */
  private def decode(bytes: Array[Byte], charset: Charset): Option[String] =
    Either
      .catchOnly[CharacterCodingException](charset.newDecoder().decode(ByteBuffer.wrap(bytes)).toString)
      .toOption

  /** It removes the directories. It returns None when the rest has only dots and white space, for example "..". */
  def toUsableFilename(filename: String): Option[String] =
    removeDirectories(filename).some.filter(isUsable)

  private def removeDirectories(filename: String): String =
    filename.substring(filename.lastIndexWhere(c => c === '/' || c === '\\') + 1)

  private def isUsable(filename: String): Boolean =
    filename.exists(c => c =!= '.' && !c.isWhitespace)

}
