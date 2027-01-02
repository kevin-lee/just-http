package just.http.core

/** It shows the values of the standard headers that hold credentials as ***. It shows the values of all other headers,
  * also of a custom header with a secret, for example X-Api-Key.
  *
  * @author Kevin Lee
  * @since 2027-01-02
  */
private[http] object HeaderSecrets {

  /** toString shows this text instead of a value that can be a secret. */
  val hiddenValue: String = "***"

  private val credentialHeaderNames: List[String] =
    List("Authorization", "Proxy-Authorization", "Cookie", "Set-Cookie")

  /** The name can be null, because Java uses a null name for the status line of a response. */
  def hide(name: String, value: String): String =
    if (credentialHeaderNames.exists(_.equalsIgnoreCase(name))) hiddenValue else value
}
