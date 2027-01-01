package just.http.core

import refined4s.*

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

  type Header = Header.Type
  object Header extends Newtype[(String, String)]

  type Param = Param.Type
  object Param extends Newtype[(String, String)]

}
