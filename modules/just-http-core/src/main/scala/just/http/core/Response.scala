package just.http.core

import cats.syntax.all._
import io.estatico.newtype.macros.newtype

import java.util.Locale

/** @author Kevin Lee
  * @since 2022-02-27
  */
final case class Response(status: Status, headers: Response.Headers, body: Body)

object Response {

  @newtype case class Header(value: (String, List[String]))
  object Header {
    def unapply(header: Header): Option[(String, List[String])] =
      header.value.some
  }

  final case class Headers(headers: List[Header]) extends AnyVal

  object Headers {
    def empty: Headers = Headers(List.empty)

    def find(name: String, headers: Headers): Option[List[String]] =
      headers
        .headers
        .find {
          case Header(n, _) =>
            Option(n).map(_.toLowerCase(Locale.ENGLISH)) === Option(name).map(_.toLowerCase(Locale.ENGLISH))
        }
        .map { case Header(_, value) => value }

  }

  sealed trait Error
  object Error {
    final case class DecodingFailure(body: Body, error: String) extends Error
    final case class HttpError(status: Status, body: Body, message: String) extends Error

    def decodingFailure(body: Body, error: String): Error             = DecodingFailure(body, error)
    def httpError(status: Status, body: Body, message: String): Error = HttpError(status, body, message)
  }

}
