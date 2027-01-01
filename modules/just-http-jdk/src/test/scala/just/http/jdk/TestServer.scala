package just.http.jdk

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}

import java.net.{InetAddress, InetSocketAddress, URI}

/** @author Kevin Lee
  * @since 2027-01-01
  */
object TestServer {

  /** Run f with the URI of a local server that handles each request with the given function. */
  def withServer[A](handler: HttpExchange => Unit)(f: URI => A): A = {
    val server = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0)
    server.createContext(
      "/",
      new HttpHandler {
        override def handle(exchange: HttpExchange): Unit =
          try handler(exchange)
          finally exchange.close()
      }
    )
    server.start()
    try f(URI.create(s"http://${InetAddress.getLoopbackAddress.getHostAddress}:${server.getAddress.getPort.toString}/"))
    finally server.stop(0)
  }

}
