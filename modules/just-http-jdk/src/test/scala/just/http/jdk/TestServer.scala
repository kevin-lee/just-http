package just.http.jdk

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}

import just.http.core.Constants.charsets
import just.http.core.IoUtil

import java.net.{InetAddress, InetSocketAddress, ServerSocket, Socket, SocketException, URI}
import scala.annotation.tailrec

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

  /** Run f with the URI of a local server that sends the given text as it is and closes the connection.
    * So the response can be invalid, cut or empty.
    */
  def withRawServer[A](response: String)(f: URI => A): A =
    withRawHandler(_ => response.getBytes(charsets.Utf8))(f)

  /** Run f with the URI of a local server that sends the bytes from the handler as they are and closes the connection.
    * The handler gets the request line and the headers as the client sent them, with one character for each byte.
    */
  def withRawHandler[A](handler: String => Array[Byte])(f: URI => A): A =
    IoUtil.tryWith(new ServerSocket(0, 50, InetAddress.getLoopbackAddress)) { server =>
      val thread = new Thread(new Runnable {
        override def run(): Unit = serve(server, handler)
      })
      thread.setDaemon(true)
      thread.start()
      f(URI.create(s"http://${InetAddress.getLoopbackAddress.getHostAddress}:${server.getLocalPort.toString}/"))
    }

  /** It stops when the server socket is closed, because accept throws SocketException then. */
  @tailrec
  private def serve(server: ServerSocket, handler: String => Array[Byte]): Unit = {
    val accepted =
      try Option(server.accept())
      catch { case _: SocketException => None }
    accepted match {
      case Some(socket) =>
        try IoUtil.tryWith(socket)(respond(_, handler))
        catch { case _: SocketException => () }
        serve(server, handler)
      case None => ()
    }
  }

  /** It reads the request up to the empty line after the headers, so the request must have no body. */
  private def respond(socket: Socket, handler: String => Array[Byte]): Unit = {
    val input = socket.getInputStream
    Iterator
      .continually(input.read())
      .takeWhile(_ >= 0)
      .map(_.toChar)
      .scanLeft("")((head, char) => s"$head${char.toString}")
      .find(_.endsWith("\r\n\r\n"))
      .foreach(head => socket.getOutputStream.write(handler(head)))
  }

}
