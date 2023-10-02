package just.http.core

import java.nio.charset.{Charset, StandardCharsets}

/** @author Kevin Lee
  * @since 2019-12-06
  */
object Constants {
  object Headers {
    val ContentDisposition: String = "Content-Disposition"
    val ContentType: String        = "content-type"
    val ContentLength: String      = "content-length"
  }

  object charsets {
    val Utf8: Charset = StandardCharsets.UTF_8
  }
}
