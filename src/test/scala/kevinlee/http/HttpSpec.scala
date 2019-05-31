package kevinlee.http

import java.net.URLEncoder

import hedgehog._
import hedgehog.runner._

import kevinlee.http.Request.Params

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
          "/test" -> TestServer.httpHandler(message)
        )
      )
    server.start()
    val result = Http.get("http://localhost:8000/test", Params.empty)
    server.stop(1)
    result match {
      case Right(response) =>
        Result.all(List(
          (response.status ==== Status(200)).log("status ==== 200")
        , (response.body.bytes.map(_.toChar).mkString ==== message).log(s"body ==== $message")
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
          "/test" -> TestServer.httpHandler(message)
        )
      )
    server.start()
    val result = Http.get("http://localhost:8000/test", params)
    server.stop(1)
    result match {
      case Right(response) =>
        Result.all(List(
          (response.status ==== Status(200)).log("status ==== 200")
        , (response.body.bytes.map(_.toChar).mkString ==== expected).log(s"body ==== $expected")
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
          "/test" -> TestServer.httpHandlerPost(message)
        )
      )
    server.start()
    val result = Http.post("http://localhost:8000/test", Params.empty)
    server.stop(1)

    result match {
      case Right(response) =>
        Result.all(List(
          (response.status ==== Status(200)).log("status ==== 200")
        , (response.body.bytes.map(_.toChar).mkString ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: $error")
    }
  }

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
          "/test" -> TestServer.httpHandlerPost(message)
        )
      )
    server.start()
    val result = Http.post("http://localhost:8000/test", params)
    server.stop(1)
    result match {
      case Right(response) =>
        Result.all(List(
          (response.status ==== Status(200)).log("status ==== 200")
        , (response.body.bytes.map(_.toChar).mkString ==== expected).log(s"body ==== $expected")
        ))

      case Left(error) =>
        Result.failure.log(s"error: $error")
    }
  }

}
