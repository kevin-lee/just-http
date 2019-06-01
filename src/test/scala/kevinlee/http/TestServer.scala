package kevinlee.http

import java.net.InetSocketAddress

import com.sun.net.httpserver.{HttpExchange, HttpHandler, HttpServer}
import kevinlee.fp.{EitherT, Monad}
import kevinlee.fp.Implicits._

import scala.concurrent.{ExecutionContext, Future}
import scala.util.control.NonFatal

/**
 * @author Kevin Lee
 * @since 2019-05-26
 */
object TestServer {

  //TODO: Move this to the just-fp project
  @SuppressWarnings(Array("org.wartremover.warts.ImplicitParameter"))
  implicit def futureMonad(implicit ec: ExecutionContext): Monad[Future] = new Monad[Future] {
    override def flatMap[A, B](ma: Future[A])(f: A => Future[B]): Future[B] =
      ma.flatMap(f)

    override def pure[A](a: => A): Future[A] =
      Future(a)
  }

  @SuppressWarnings(Array("org.wartremover.warts.ImplicitParameter"))
  def serverStartAndResponse[A](
    server: => Future[HttpServer]
  , response: => Future[Either[HttpError, A]]
  )(implicit ec: ExecutionContext): Future[Either[HttpError, A]] = (for {
    _ <- EitherT.eitherT(
        server.map(s => try s.start().right catch { case NonFatal(ex) => ex.left })
      ).leftMap(HttpError.serverError)
    r <- EitherT.eitherT(response)
  } yield r).run

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def newServer(port: Int, contextMap: Map[String, HttpHandler]): HttpServer = {
    val server = HttpServer.create(new InetSocketAddress(port), 0)
    contextMap.foreach { case (path, handler) =>
      server.createContext(path, handler)
    }
    server.setExecutor(null)
    server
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
