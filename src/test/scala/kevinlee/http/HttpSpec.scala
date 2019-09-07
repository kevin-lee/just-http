package kevinlee.http

import java.net.URLEncoder

import TestServer.serverStartAndResponse

import hedgehog._
import hedgehog.runner._

import kevinlee.http.Request.Params

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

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
  , example("test Http.put", testHttpPut)
  , example("test Http.put with params", testHttpPutWithParams)
  , example("test Http.delete", testHttpDelete)
  , example("test Http.delete with params", testHttpDeleteWithParams)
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
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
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
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== expected).log(s"body ==== $expected")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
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
    val result = serverStartAndResponse(serverFuture, response)

    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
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
        "/test" -> TestServer.httpPostHandler(message)
      )
    )

    val serverFuture = Future(server)
    val response = Future(Http.post("http://localhost:8000/test", params))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== expected)
            .log(s"body ==== $expected")
      ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }

  }

  def testHttpPut: Result = {
    val message = "Test response"
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpPostHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.put("http://localhost:8000/test", Params.empty))
    val result = serverStartAndResponse(serverFuture, response)

    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpPutWithParams: Result = {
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
    val response = Future(Http.put("http://localhost:8000/test", params))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== expected)
            .log(s"body ==== $expected")
      ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }
  }

  def testHttpDelete: Result = {
    val message = "Test response"
    val server = TestServer.newServer(
        8000
      , Map(
          "/test" -> TestServer.httpPostHandler(message)
        )
      )
    val serverFuture = Future(server)
    val response = Future(Http.delete("http://localhost:8000/test", Params.empty))
    val result = serverStartAndResponse(serverFuture, response)

    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("status ==== 200")
        , (res.body.bytes.map(_.toChar).mkString ==== message).log(s"body ==== $message")
        ))

      case Left(error) =>
        Result.failure.log(s"error: ${HttpError.render(error)}")
    }
  }

  def testHttpDeleteWithParams: Result = {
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
    val response = Future(Http.delete("http://localhost:8000/test", params))
    val result = serverStartAndResponse(serverFuture, response)
    result match {
      case Right(res) =>
        Result.all(List(
          (res.status ==== Status(200)).log("Not 200")
        , (res.body.bytes.map(_.toChar).mkString ==== expected)
            .log(s"body != $expected")
      ))
      case Left(error) =>
        Result.failure.log(s"Left(error: ${HttpError.render(error)})")
    }
  }

}
