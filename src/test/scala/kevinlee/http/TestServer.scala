package kevinlee.http

import java.net.InetSocketAddress

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}

/**
 * @author Kevin Lee
 * @since 2019-05-26
 */
object TestServer {

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def newServer(port: Int, contextMap: Map[String, HttpHandler]): HttpServer = {
    val server = HttpServer.create(new InetSocketAddress(port), 0)
    contextMap.foreach { case (path, handler) =>
      server.createContext(path, handler)
    }
    server.setExecutor(null)
    server
  }

  def httpHandler(responseBody: String): HttpHandler = new HttpHandler {
    override def handle(exchange: HttpExchange): Unit = {
      val out = exchange.getResponseBody
      val query = exchange.getRequestURI.getRawQuery
      val response = if (query.isEmpty) responseBody else s"$responseBody - $query"
      exchange.sendResponseHeaders(200, response.length.toLong)
      out.write(response.getBytes)
      out.flush()
    }
  }

}
