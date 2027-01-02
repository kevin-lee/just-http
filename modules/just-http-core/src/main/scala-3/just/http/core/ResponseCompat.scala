package just.http.core

/** @author Kevin Lee
  * @since 2027-01-01
  */
trait ResponseCompat {

  type Header = ResponseCompat.Header
  val Header: ResponseCompat.Header.type = ResponseCompat.Header

}

/** Header is not a newtype, because a newtype has the toString of its value, which shows the secret. It is not a case
  * class, because Scala 2.12 then ignores unapply and does not compile the pattern Header(name, values).
  */
object ResponseCompat {

  final class Header private (val value: (String, List[String])) extends AnyVal with Serializable {

    /** It hides the credentials and the secrets of a URI in the values. See HeaderSecrets. */
    override def toString: String = {
      val (name, values) = value
      s"($name,${HeaderSecrets.hideAll(name, values)})"
    }
  }
  object Header {
    def apply(value: (String, List[String])): Header = new Header(value)

    def unapply(header: Header): Some[(String, List[String])] = Some(header.value)
  }

}
