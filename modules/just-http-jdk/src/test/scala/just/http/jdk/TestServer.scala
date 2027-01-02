package just.http.jdk

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}

import just.http.core.Constants.charsets
import just.http.core.IoUtil

import java.io.{IOException, InputStream}
import java.net.{InetAddress, InetSocketAddress, ServerSocket, Socket, SocketException, URI}
import java.util.Locale
import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.{CountDownLatch, TimeUnit}
import javax.net.ssl.SSLContext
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

  /** The request must have no body. */
  private def respond(socket: Socket, handler: String => Array[Byte]): Unit =
    readHead(socket.getInputStream).foreach(head => socket.getOutputStream.write(handler(head)))

  /** It reads the request up to the empty line after the headers. */
  private def readHead(input: InputStream): Option[String] =
    Iterator
      .continually(input.read())
      .takeWhile(_ >= 0)
      .map(_.toChar)
      .scanLeft("")((head, char) => s"$head${char.toString}")
      .find(_.endsWith("\r\n\r\n"))

  /** A response, and the bytes that the server sends 30 ms after it on the same connection. */
  final case class KeptAliveResponse(response: String, extra: String)

  /** What a server that keeps its connections open got. */
  final class KeptAliveConnections {

    /** The last request of each connection is the first one in its list. */
    private val requests: AtomicReference[Map[Int, List[String]]] = new AtomicReference(Map.empty)

    private val closed: CountDownLatch = new CountDownLatch(1)

    private[TestServer] def addRequest(connectionId: Int, head: String): Unit = {
      val _ = requests.updateAndGet(all => all.updated(connectionId, head :: all.getOrElse(connectionId, List.empty)))
    }

    private[TestServer] def addClosed(): Unit = closed.countDown()

    /** The heads of the requests on each connection that got a request, in the order of the connections. */
    def requestsOfConnections: List[List[String]] =
      requests.get.toList.sortBy { case (connectionId, _) => connectionId }.map { case (_, heads) => heads.reverse }

    /** It waits until the client closes a connection, and is false when that does not occur in the given time. */
    def isOneClosedIn(milliseconds: Long): Boolean = closed.await(milliseconds, TimeUnit.MILLISECONDS)
  }

  /** Run f with the URI of a local server that keeps each connection open until the client closes it, also when
    * the client asks the server to close it. The handler gets the request line and the headers.
    */
  def withKeptAliveServer[A](handler: String => KeptAliveResponse)(f: (URI, KeptAliveConnections) => A): A =
    withKeptAliveSocket("http", new ServerSocket(0, 50, InetAddress.getLoopbackAddress), handler)(f)

  /** The same as withKeptAliveServer, but for https. */
  def withKeptAliveHttpsServer[A](sslContext: SSLContext)(handler: String => KeptAliveResponse)(
    f: (URI, KeptAliveConnections) => A
  ): A =
    withKeptAliveSocket(
      "https",
      sslContext.getServerSocketFactory.createServerSocket(0, 50, InetAddress.getLoopbackAddress),
      handler
    )(f)

  private def withKeptAliveSocket[A](
    scheme: String,
    serverSocket: => ServerSocket,
    handler: String => KeptAliveResponse
  )(f: (URI, KeptAliveConnections) => A): A =
    IoUtil.tryWith(serverSocket) { server =>
      val connections = new KeptAliveConnections
      startDaemon {
        Iterator
          .from(0)
          .map(connectionId => (connectionId, acceptOrStop(server)))
          .takeWhile { case (_, socket) => socket.isDefined }
          .foreach {
            case (connectionId, socket) =>
              socket.foreach(accepted =>
                startDaemon(IoUtil.tryWith(accepted)(keepAlive(_, connectionId, connections, handler)))
              )
          }
      }
      f(
        URI.create(s"$scheme://${InetAddress.getLoopbackAddress.getHostAddress}:${server.getLocalPort.toString}/"),
        connections
      )
    }

  private def startDaemon(run: => Unit): Unit = {
    val runnable: Runnable = () => run
    val thread             = new Thread(runnable)
    thread.setDaemon(true)
    thread.start()
  }

  /** It is None when the server socket is closed. */
  private def acceptOrStop(server: ServerSocket): Option[Socket] =
    try Option(server.accept())
    catch { case _: SocketException => None }

  private def keepAlive(
    socket: Socket,
    connectionId: Int,
    connections: KeptAliveConnections,
    handler: String => KeptAliveResponse
  ): Unit =
    try {
      val input = socket.getInputStream
      Iterator
        .continually(readHead(input))
        .takeWhile(_.isDefined)
        .flatMap(_.toList)
        .foreach { head =>
          connections.addRequest(connectionId, head)
          (0 until contentLengthOf(head)).foreach(_ => input.read())
          val KeptAliveResponse(response, extra) = handler(head)
          socket.getOutputStream.write(response.getBytes(charsets.Utf8))
          if (extra.nonEmpty) {
            TimeUnit.MILLISECONDS.sleep(30L)
            socket.getOutputStream.write(extra.getBytes(charsets.Utf8))
          } else {
            ()
          }
        }
    } catch {
      // The client can close the connection before the server sends the extra bytes.
      case _: IOException => ()
    } finally {
      connections.addClosed()
    }

  private def contentLengthOf(head: String): Int =
    head
      .split("\r\n")
      .map(_.toLowerCase(Locale.ENGLISH))
      .collectFirst { case header if header.startsWith("content-length:") => header.drop(15).trim.toInt }
      .getOrElse(0)

}
