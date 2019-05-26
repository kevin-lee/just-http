package kevinlee.http

import hedgehog._
import hedgehog.runner._

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
object HttpSpec extends Properties {
  def tests: List[Test] = List(
    example("test Http.get", testHttpGet)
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
    val result = Http.get("http://localhost:8000/test")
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
}
