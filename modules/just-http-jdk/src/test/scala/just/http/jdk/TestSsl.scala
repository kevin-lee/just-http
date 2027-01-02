package just.http.jdk

import just.http.core.{FileUtil, IoUtil}
import just.http.jdk.Connection.HttpConnection

import java.io.{File, FileInputStream}
import java.security.KeyStore
import javax.net.ssl.{HttpsURLConnection, KeyManagerFactory, SSLContext, SSLSocketFactory, TrustManagerFactory}
import scala.sys.process._

/** @author Kevin Lee
  * @since 2027-01-02
  */
object TestSsl {

  private val password: String = "password"

  /** A context for a server and its clients with a new certificate for 127.0.0.1, which only this context trusts.
    * The keytool of Java makes the certificate, because Java has no public method for it.
    */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def createContext(): SSLContext =
    FileUtil.runWithCleanUp("just-http-test-ssl") { dir =>
      val keyStore    = loadNewKeyStore(new File(dir, "test.p12"))
      val keyManagers = KeyManagerFactory.getInstance(KeyManagerFactory.getDefaultAlgorithm)
      keyManagers.init(keyStore, password.toCharArray)

      val trustManagers = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
      trustManagers.init(keyStore)

      val sslContext = SSLContext.getInstance("TLS")
      sslContext.init(keyManagers.getKeyManagers, trustManagers.getTrustManagers, null)
      sslContext
    }

  private def loadNewKeyStore(file: File): KeyStore = {
    val keytool = List(sys.props("java.home"), "bin", "keytool").mkString(File.separator)
    val options = "-genkeypair -alias test -keyalg RSA -keysize 2048 -dname CN=test -ext san=ip:127.0.0.1 -validity 2"
    val store   = List("-storetype", "PKCS12", "-storepass", password, "-keystore", file.getPath)
    val _       = ((keytool :: options.split(" ").toList) ++ store).!!(ProcessLogger(_ => ()))

    val keyStore = KeyStore.getInstance("PKCS12")
    IoUtil.tryWith(new FileInputStream(file))(keyStore.load(_, password.toCharArray))
    keyStore
  }

  /** It does nothing for a connection that is not https. */
  def setSocketFactory(connection: HttpConnection, socketFactory: SSLSocketFactory): Unit =
    connection.httpUrlConnection match {
      case httpsUrlConnection: HttpsURLConnection =>
        httpsUrlConnection.setSSLSocketFactory(socketFactory)
      case _ =>
        ()
    }

}
