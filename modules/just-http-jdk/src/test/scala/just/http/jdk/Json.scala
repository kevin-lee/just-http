package just.http.jdk

import io.circe._
import io.circe.{Json => CirceJson}
import io.circe.parser._
import io.circe.syntax._
import cats.syntax.all._
import just.http.core.Body
import just.http.core.Constants._

/** @author Kevin Lee
  * @since 2019-10-04
  */
object Json {
  final case class Query(query: List[(String, String)]) extends AnyVal
  object Query {
    def empty: Query = Query(List.empty)
  }

  final case class Params(params: List[(String, String)]) extends AnyVal
  object Params {
    def empty: Params = Params(List.empty)
  }

  final case class Headers(headers: List[(String, String)]) extends AnyVal
  object Headers {
    def empty: Headers = Headers(List.empty)
  }

  final case class Auth(authenticated: Boolean, user: String)
  object Auth {
    implicit val authCodec: Codec[Auth] = io.circe.generic.semiauto.deriveCodec
  }

  final case class Response(query: Query, params: Params, headers: Option[Headers])
  object Response {
    implicit val responseCodec: Codec[Response] = Codec.from(
      Decoder(c =>
        for {
          args    <- c.downField("args").as[Map[String, String]]
          form    <- c.downField("form").as[Option[Map[String, String]]]
          headers <- c.downField("headers").as[Map[String, String]]
        } yield Response(Query(args.toList), Params(form.toList.flatMap(_.toList)), Headers(headers.toList).some)
      ),
      Encoder.instance { response =>
        CirceJson.obj(
          "args"    -> response.query.query.asJson,
          "form"    -> response.params.params.asJson,
          "headers" -> response.headers.fold(List.empty[(String, String)])(_.headers).asJson
        )
      }
    )
  }

  def decodeBody[A](body: Body, decoder: Decoder[A]): Either[Error, A] = {
    decode[A](new String(body.bytes, charsets.Utf8))(decoder)
  }

  def decodeResponse(json: String): Either[Error, Response] =
    decode[Response](json)

}
