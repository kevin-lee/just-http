package just.http.core

import io.estatico.newtype.macros.newtype

/** @author Kevin Lee
  * @since 2027-01-01
  */
trait ResponseCompat {

  type Header = ResponseCompat.Header
  val Header: ResponseCompat.Header.type = ResponseCompat.Header

}
object ResponseCompat {

  @newtype case class Header(value: (String, List[String]))
  object Header {
    def unapply(header: Header): Some[(String, List[String])] =
      Some(header.value)
  }

}
