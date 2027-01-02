package just.http.core

/** @author Kevin Lee
  * @since 2027-01-01
  */
trait RequestCompat {
  type Header = RequestCompat.Header
  val Header: RequestCompat.Header.type = RequestCompat.Header

  type Param = RequestCompat.Param
  val Param: RequestCompat.Param.type = RequestCompat.Param
}

/** Header and Param are not newtypes, because a newtype has the toString of its value, which shows the secret. They are
  * not case classes, because Scala 2.12 then ignores unapply and does not compile the pattern Header(name, value).
  */
object RequestCompat {

  final class Header private (val value: (String, String)) extends AnyVal with Serializable {

    /** It hides the credentials and the secrets of a URI in the value. See HeaderSecrets. */
    override def toString: String = {
      val (name, headerValue) = value
      s"($name,${HeaderSecrets.hide(name, headerValue)})"
    }
  }
  object Header {
    def apply(value: (String, String)): Header = new Header(value)

    def unapply(header: Header): Some[(String, String)] = Some(header.value)
  }

  final class Param private (val value: (String, String)) extends AnyVal with Serializable {

    /** It shows only the name, because the value of any param can be a secret. */
    override def toString: String = {
      val (name, _) = value
      s"($name,${HeaderSecrets.hiddenValue})"
    }
  }
  object Param {
    def apply(value: (String, String)): Param = new Param(value)

    def unapply(param: Param): Some[(String, String)] = Some(param.value)
  }

}
