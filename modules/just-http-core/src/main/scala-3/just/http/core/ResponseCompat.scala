package just.http.core

import refined4s.*

/** @author Kevin Lee
  * @since 2027-01-01
  */
trait ResponseCompat {

  type Header = ResponseCompat.Header
  val Header: ResponseCompat.Header.type = ResponseCompat.Header

}
object ResponseCompat {

  type Header = Header.Type
  object Header extends Newtype[(String, List[String])]

}
