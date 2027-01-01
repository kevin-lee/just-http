package just.http.core

import cats.Eq
import cats.syntax.all._
import extras.render.Render
import hedgehog._
import hedgehog.runner._
import just.http.core.Request.ToRequest

import java.net.URI

/** @author Kevin Lee
  * @since 2027-01-01
  */
object RequestSpec extends Properties {

  override def tests: List[Test] = List(
    example("test Method.render", testMethodRender),
    example("test Method Show", testMethodShow),
    example("test Method Eq", testMethodEq),
    property("test Header value and pattern matching", testHeader),
    property("test Param value and pattern matching", testParam),
    example("test Headers.empty", testHeadersEmpty),
    property("test Headers +: and :+", testHeadersAdd),
    example("test Params.empty", testParamsEmpty),
    property("test Params +: and :+", testParamsAdd),
    property("test ToRequest", testToRequest),
  )

  private val methodsAndNames: List[(Request.Method, String, String)] = List(
    (Request.Method.get, "GET", "Get"),
    (Request.Method.post, "POST", "Post"),
    (Request.Method.put, "PUT", "Put"),
    (Request.Method.delete, "DELETE", "Delete"),
    (Request.Method.head, "HEAD", "Head"),
  )

  private def genPairs: Gen[List[(String, String)]] =
    Gens.genAlphaNumStringPair(10, 10).list(Range.linear(0, 10))

  def testMethodRender: Result = Result.all(
    methodsAndNames.flatMap {
      case (method, rendered, _) =>
        List(
          Request.Method.render(method) ==== rendered,
          Render[Request.Method].render(method) ==== rendered,
        )
    }
  )

  def testMethodShow: Result = Result.all(
    methodsAndNames.map { case (method, _, shown) => method.show ==== shown }
  )

  def testMethodEq: Result = Result.all(
    for {
      (method1, name1, _) <- methodsAndNames
      (method2, name2, _) <- methodsAndNames
    } yield (Eq[Request.Method].eqv(method1, method2) ==== (name1 === name2)).log(s"$name1 and $name2")
  )

  def testHeader: Property = for {
    pair <- Gens.genAlphaNumStringPair(10, 10).log("pair")
  } yield {
    val header = Request.Header(pair)
    header match {
      case Request.Header(name, value) =>
        Result.all(List(header.value ==== pair, (name, value) ==== pair))
    }
  }

  def testParam: Property = for {
    pair <- Gens.genAlphaNumStringPair(10, 10).log("pair")
  } yield {
    val param = Request.Param(pair)
    param match {
      case Request.Param(name, value) =>
        Result.all(List(param.value ==== pair, (name, value) ==== pair))
    }
  }

  def testHeadersEmpty: Result =
    Request.Headers.empty ==== Request.Headers(List.empty)

  def testHeadersAdd: Property = for {
    pairs <- genPairs.log("pairs")
    pair  <- Gens.genAlphaNumStringPair(10, 10).log("pair")
  } yield {
    val headers = Request.Headers(pairs.map(Request.Header(_)))
    val header  = Request.Header(pair)
    Result.all(
      List(
        (header +: headers).headers.map(_.value) ==== (pair :: pairs),
        (headers :+ header).headers.map(_.value) ==== (pairs ++ List(pair)),
      )
    )
  }

  def testParamsEmpty: Result =
    Request.Params.empty ==== Request.Params(List.empty)

  def testParamsAdd: Property = for {
    pairs <- genPairs.log("pairs")
    pair  <- Gens.genAlphaNumStringPair(10, 10).log("pair")
  } yield {
    val params = Request.Params(pairs.map(Request.Param(_)))
    val param  = Request.Param(pair)
    Result.all(
      List(
        (param +: params).params.map(_.value) ==== (pair :: pairs),
        (params :+ param).params.map(_.value) ==== (pairs ++ List(pair)),
      )
    )
  }

  final case class Search(keyword: String)
  object Search {
    implicit val searchToRequest: ToRequest[Search] = new ToRequest[Search] {
      override def toRequest(a: Search): Request =
        Request(
          URI.create("http://localhost:8000/get"),
          Request.Method.get,
          Request.Headers.empty,
          Request.Params(List(Request.Param("keyword" -> a.keyword))),
          Body.empty
        )
    }
  }

  def testToRequest: Property = for {
    keyword <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("keyword")
  } yield ToRequest[Search].toRequest(Search(keyword)).params.params.map(_.value) ==== List("keyword" -> keyword)
}
