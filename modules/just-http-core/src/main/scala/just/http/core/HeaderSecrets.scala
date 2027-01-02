package just.http.core

/** It shows the values of the standard headers that hold credentials as ***. In Location and Referer, it shows only the
  * user info and the query of the URI as ***. It shows the values of all other headers, also of a custom header with
  * a secret, for example X-Api-Key.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
private[http] object HeaderSecrets {

  /** toString shows this text instead of a value that can be a secret. */
  val hiddenValue: String = "***"

  private val credentialHeaderNames: List[String] =
    List("Authorization", "Proxy-Authorization", "Cookie", "Set-Cookie")

  /** The value of each of these headers is one URI. */
  private val uriHeaderNames: List[String] = List("Location", "Referer")

  /** The name can be null, because Java uses a null name for the status line of a response. */
  private def isIn(names: List[String], name: String): Boolean = names.exists(_.equalsIgnoreCase(name))

  def hide(name: String, value: String): String =
    if (isIn(credentialHeaderNames, name)) {
      hiddenValue
    } else if (isIn(uriHeaderNames, name)) {
      UriSecrets.hide(String.valueOf(value))
    } else {
      value
    }

  /** It hides each value on its own, because the query of a URI in the text of the whole list has no end. */
  def hideAll(name: String, values: List[String]): String =
    if (isIn(credentialHeaderNames, name)) {
      hiddenValue
    } else {
      Option(values).fold("null")(each => String.valueOf(each.map(hide(name, _))))
    }
}
