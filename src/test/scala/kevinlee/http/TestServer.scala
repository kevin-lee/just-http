package kevinlee.http

import java.net.InetSocketAddress

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}
import kevinlee.fp.JustSyntax._
import kevinlee.fp._

import scala.concurrent.duration.FiniteDuration
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration._
import scala.util.control.NonFatal

/**
 * @author Kevin Lee
 * @since 2019-05-26
 */
object TestServer {

  private val atMost: FiniteDuration = 2.seconds

  @SuppressWarnings(Array("org.wartremover.warts.ImplicitParameter"))
  def serverStartAndResponse[A](
    server: => Future[HttpServer]
  , response: => Future[Either[HttpError, A]]
  )(implicit ec: ExecutionContext): Either[HttpError, A] =
    Await.result(
      (for {
        _ <- EitherT(
            server.map(s => try s.start().right catch { case NonFatal(ex) => ex.left })
          ).leftMap(HttpError.serverError)
        r <- EitherT(response)
        _ = response.onComplete(_ => server.map(_.stop(1)))
      } yield r).run
    , atMost
    )

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def newServer(port: Int, contextMap: Map[String, HttpHandler]): HttpServer = {
    val server = HttpServer.create(new InetSocketAddress(port), 0)
    contextMap.foreach { case (path, handler) =>
      server.createContext(path, handler)
    }
    server.setExecutor(null)
    server
  }

  def httpHeadHandler(expectedHeaders: List[(String, List[String])]): HttpHandler = new HttpHandler {
    override def handle(exchange: HttpExchange): Unit = {
      val query = exchange.getRequestURI.getRawQuery
      val headers = exchange.getResponseHeaders

      expectedHeaders.foreach { case (k, vs) =>
        vs.foreach(headers.add(k, _))
      }
      headers.add("query", query)
      exchange.sendResponseHeaders(200, -1)
    }
  }

  def httpGetHandler(responseBody: String): HttpHandler = new HttpHandler {
    override def handle(exchange: HttpExchange): Unit = {
      val out = exchange.getResponseBody
      val query = exchange.getRequestURI.getRawQuery
      val response = if (query.isEmpty) responseBody else s"$responseBody - $query"
      val responseBytes = response.getBytes("UTF-8")
      exchange.sendResponseHeaders(200, responseBytes.length.toLong)
      out.write(responseBytes)
      out.flush()
    }
  }

  def httpPostHandler(responseBody: String): HttpHandler = new HttpHandler {
    override def handle(exchange: HttpExchange): Unit = {
//      val query = Option(exchange.getRequestURI.getRawQuery)
      val length = exchange.getRequestHeaders.getFirst("Content-length").toInt
      val inputBody =  if (length > 0) {
          val inputBytes = Array.ofDim[Byte](length)
          exchange.getRequestBody.read(inputBytes)
          s" - ${new String(inputBytes)}"
        } else {
          ""
        }
      val response = s"$responseBody$inputBody"
      val responseBytes = response.getBytes("UTF-8")
      val out = exchange.getResponseBody
      exchange.sendResponseHeaders(200, responseBytes.length.toLong)
      out.write(responseBytes)
      out.flush()
    }
  }

}
