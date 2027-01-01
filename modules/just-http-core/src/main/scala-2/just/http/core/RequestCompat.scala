package just.http.core

import io.estatico.newtype.macros.newtype

/** @author Kevin Lee
  * @since 2027-01-01
  */
trait RequestCompat {
  type Header = RequestCompat.Header
  val Header: RequestCompat.Header.type = RequestCompat.Header

  type Param = RequestCompat.Param
  val Param: RequestCompat.Param.type = RequestCompat.Param
}
object RequestCompat {

  @newtype case class Header(value: (String, String))
  object Header {
    def unapply(header: Header): Some[(String, String)] = Some(header.value)
  }

  @newtype case class Param(value: (String, String))
  object Param {
    def unapply(param: Param): Some[(String, String)] = Some(param.value)
  }

}
