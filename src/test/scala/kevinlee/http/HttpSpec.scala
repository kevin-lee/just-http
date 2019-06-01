package kevinlee.http

import java.net.URLEncoder

import TestServer.serverStartAndResponse

import hedgehog._
import hedgehog.runner._

import kevinlee.http.Request.Params

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._
import scala.concurrent.{Await, Future}

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
object HttpSpec extends Properties {
  def tests: List[Test] = List(
    example("test Http.get", testHttpGet)
  , example("test Http.get with params", testHttpGetWithParams)
  , example("test Http.post", testHttpPost)
  , example("test Http.post with params", testHttpPostWithParams)
  )

  def testHttpGet: Result = {
    val message = "Test response"
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpGetHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.get("http://localhost:8000/test", Params.empty))
    val result = Await.result(serverStartAndResponse(serverFuture, response), 1.second)
    server.stop(1)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: $error")
    }
  }

  def testHttpGetWithParams: Result = {
    val message = "Test response"
    val params = Params(List("id" -> "999", "name" -> "Kevin"))
    val query = params.params.map { case (name, value) =>
      s"${URLEncoder.encode(name, "UTF-8")}=${URLEncoder.encode(value, "UTF-8")}"
    }.mkString("&")
    val expected = s"$message - $query"
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpGetHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.get("http://localhost:8000/test", params))
    val result = Await.result(serverStartAndResponse(serverFuture, response), 1.second)
    server.stop(1)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== expected).log(s"body ==== $expected")
        ))

      case Left(error) =>
        Result.failure.log(s"error: $error")
    }
  }
  def testHttpPost: Result = {
    val message = "Test response"
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpPostHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.post("http://localhost:8000/test", Params.empty))
    val result = Await.result(serverStartAndResponse(serverFuture, response), 1.second)
    server.stop(1)

    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: $error")
    }
  }

  @SuppressWarnings(Array("org.wartremover.warts.ExplicitImplicitTypes"))
  def testHttpPostWithParams: Result = {
    val message = "Test response"
    val params = Params(List("id" -> "999", "name" -> "Kevin"))
    val query = params.params.map { case (name, value) =>
      s"${URLEncoder.encode(name, "UTF-8")}=${URLEncoder.encode(value, "UTF-8")}"
    }.mkString("&")
    val expected = s"$message - $query"

    val server = TestServer.newServer(
      8000
      , Map(
        "/test" -> TestServer.httpPostHandler(message)
      )
    )

    val serverFuture = Future(server)
    val response = Future(Http.post("http://localhost:8000/test", params))
    val result = Await.result(serverStartAndResponse(serverFuture, response), 1.second)
    server.stop(1)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== expected)
            .log(s"body ==== $expected")
      ))
      case Left(error) =>
        Result.failure.log(s"Left(error: $error)")
    }

  }

}
