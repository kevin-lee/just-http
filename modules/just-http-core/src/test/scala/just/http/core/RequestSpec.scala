package just.http.core

import cats.Eq
import cats.syntax.all._
import extras.render.Render
import hedgehog._
import hedgehog.runner._
import just.http.core.Request.ToRequest

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, ObjectInputStream, ObjectOutputStream}
import java.net.URI
import java.util.Locale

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
    property("test Headers.toString should show the headers without credentials", testHeadersToString),
    property("test Headers.toString should hide the credentials", testHeadersToStringWithCredentials),
    property("test Params.toString should show only the names", testParamsToString),
    example("test toString of Headers.empty and Params.empty", testEmptyToString),
    property("test Header.toString should show a header without credentials", testHeaderToString),
    property("test Header.toString should hide the credentials", testHeaderToStringWithCredentials),
    property("test Header.toString should hide the credentials from Auth.toHeader", testAuthHeaderToString),
    property("test Param.toString should show only the name", testParamToString),
    property("test toString of a List of Header and Param should hide the secrets", testListToString),
    property("test Header and Param equality", testHeaderAndParamEquality),
    property("test that Header and Param are serializable", testHeaderAndParamSerializable),
    example("test toString of Header and Param with a null name or value", testHeaderAndParamToStringWithNull),
    property("test Request.toString should hide the credentials and the params", testRequestToString),
    property("test Request.toString should hide the user info and the query", testRequestToStringSecrets),
    example("test Request.toString should hide the secrets in each form of a URI", testRequestToStringUriForms),
    example("test Request.toString should not change a URI without secrets", testRequestToStringUriWithoutSecrets),
    example("test Request.toString should show null for a null field", testRequestToStringWithNull),
    property("test toString should hide the user info and the query of a URI in a header", testUriHeaderToString),
    example("test Header.toString should not change a URI without secrets", testUriHeaderToStringWithoutSecrets),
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

  private def genCredentialHeaderName: Gen[String] = for {
    name     <- Gen.element1("Authorization", "Proxy-Authorization", "Cookie", "Set-Cookie")
    caseName <- Gen.element1(name, name.toLowerCase(Locale.ENGLISH), name.toUpperCase(Locale.ENGLISH))
  } yield caseName

  def testHeadersToString: Property = for {
    pairs <- Gens.genHeaders(10, 10, Gens.ListRange((0, 10))).log("pairs")
  } yield String.valueOf(Request.Headers(pairs.map(Request.Header(_)))) ==== s"Headers(${String.valueOf(pairs)})"

  def testHeadersToStringWithCredentials: Property = for {
    name   <- genCredentialHeaderName.log("name")
    value  <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("value")
    before <- Gens.genHeaders(10, 10, Gens.ListRange((0, 3))).log("before")
    after  <- Gens.genHeaders(10, 10, Gens.ListRange((0, 3))).log("after")
  } yield {
    val headers = Request.Headers((before ++ List(name -> value) ++ after).map(Request.Header(_)))
    String.valueOf(headers) ==== s"Headers(${String.valueOf(before ++ List(name -> "***") ++ after)})"
  }

  def testParamsToString: Property = for {
    pairs <- genPairs.log("pairs")
  } yield {
    val namesOnly = pairs.map { case (name, _) => name -> "***" }
    String.valueOf(Request.Params(pairs.map(Request.Param(_)))) ==== s"Params(${String.valueOf(namesOnly)})"
  }

  def testEmptyToString: Result = Result.all(
    List(
      String.valueOf(Request.Headers.empty) ==== "Headers(List())",
      String.valueOf(Request.Params.empty) ==== "Params(List())",
    )
  )

  def testHeaderToString: Property = for {
    pair <- Gens.genAlphaNumStringPair(10, 10).log("pair")
  } yield String.valueOf(Request.Header(pair)) ==== String.valueOf(pair)

  def testHeaderToStringWithCredentials: Property = for {
    name  <- genCredentialHeaderName.log("name")
    value <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("value")
  } yield {
    val header = Request.Header(name -> value)
    Result.all(
      List(
        String.valueOf(header) ==== s"($name,***)",
        header.value ==== (name -> value),
      )
    )
  }

  def testAuthHeaderToString: Property = for {
    username <- Gen.string(Gen.alphaNum, Range.linear(5, 10)).log("username")
    password <- Gen.string(Gen.alphaNum, Range.linear(6, 26)).log("password")
  } yield String.valueOf(Auth.toHeader(Auth.toBasic(username, password))) ==== "(Authorization,***)"

  def testParamToString: Property = for {
    pair <- Gens.genAlphaNumStringPair(10, 10).log("pair")
  } yield {
    val (name, _) = pair
    val param     = Request.Param(pair)
    Result.all(
      List(
        String.valueOf(param) ==== s"($name,***)",
        param.value ==== pair,
      )
    )
  }

  def testListToString: Property = for {
    name  <- genCredentialHeaderName.log("name")
    value <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("value")
  } yield {
    val headers = Request.Headers(List(Request.Header(name -> value), Request.Header("Accept" -> "text/plain")))
    val params  = Request.Params(List(Request.Param("token" -> value)))
    Result.all(
      List(
        String.valueOf(headers.headers) ==== s"List(($name,***), (Accept,text/plain))",
        String.valueOf(params.params) ==== "List((token,***))",
      )
    )
  }

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testHeaderAndParamEquality: Property =
    for {
      name  <- genCredentialHeaderName.log("name")
      value <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("value")
    } yield Result.all(
      List(
        Request.Header(name -> value) ==== Request.Header(name -> value),
        Request.Header(name -> value).## ==== Request.Header(name -> value).##,
        Result.diff(Request.Header(name -> value), Request.Header(name -> s"$value!"))(_ != _),
        Request.Param(name -> value) ==== Request.Param(name -> value),
        Request.Param(name -> value).## ==== Request.Param(name -> value).##,
        Result.diff(Request.Param(name -> value), Request.Param(name -> s"$value!"))(_ != _),
      )
    )

  private def serializeAndDeserialize(value: java.io.Serializable): AnyRef = {
    val bytes = new ByteArrayOutputStream()
    IoUtil.tryWith(new ObjectOutputStream(bytes))(_.writeObject(value))
    IoUtil.tryWith(new ObjectInputStream(new ByteArrayInputStream(bytes.toByteArray)))(_.readObject())
  }

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testHeaderAndParamSerializable: Property = for {
    pair <- Gens.genAlphaNumStringPair(10, 10).log("pair")
  } yield {
    val header = Request.Header(pair)
    val param  = Request.Param(pair)
    Result.all(
      List(
        Result.assert(serializeAndDeserialize(header).equals(header)),
        Result.assert(serializeAndDeserialize(param).equals(param)),
      )
    )
  }

  /** A log of a header or a param must not throw an exception. */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def testHeaderAndParamToStringWithNull: Result = {
    val theNull: String = null
    Result.all(
      List(
        String.valueOf(Request.Header(theNull -> "value")) ==== "(null,value)",
        String.valueOf(Request.Header("Accept" -> theNull)) ==== "(Accept,null)",
        String.valueOf(Request.Header("Authorization" -> theNull)) ==== "(Authorization,***)",
        String.valueOf(Request.Header("Referer" -> theNull)) ==== "(Referer,null)",
        String.valueOf(Request.Param(theNull -> theNull)) ==== "(null,***)",
      )
    )
  }

  def testRequestToString: Property = for {
    username <- Gen.string(Gen.alphaNum, Range.linear(5, 10)).log("username")
    password <- Gen.string(Gen.alphaNum, Range.linear(6, 26)).log("password")
    token    <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("token")
  } yield {
    val request = Request(
      URI.create("http://localhost:8000/get"),
      Request.Method.get,
      Request.Headers(
        List(Auth.toHeader(Auth.toBasic(username, password)), Request.Header("Accept" -> "application/json"))
      ),
      Request.Params(List(Request.Param("token" -> token))),
      Body.empty
    )
    String.valueOf(request) ====
      "Request(http://localhost:8000/get,Get,Headers(List((Authorization,***), (Accept,application/json)))," +
      "Params(List((token,***))),Body(bytes.length=0))"
  }

  private def requestTo(uri: String): Request =
    Request(URI.create(uri), Request.Method.get, Request.Headers.empty, Request.Params.empty, Body.empty)

  private def assertRequestToString(uri: String, expected: String): Result = {
    val request = requestTo(uri)
    val shown   = s"Request($expected,Get,Headers(List()),Params(List()),Body(bytes.length=0))"
    Result
      .all(
        List(
          String.valueOf(request) ==== shown,
          request.uri.toString ==== uri,
        )
      )
      .log(s"uri: $uri")
  }

  def testRequestToStringSecrets: Property = for {
    user     <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("user")
    password <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("password")
    token    <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("token")
    path     <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
  } yield {
    val uri = s"http://$user:$password@localhost:8000/$path?token=$token#top"
    assertRequestToString(uri, s"http://***@localhost:8000/$path?***#top")
  }

  def testRequestToStringUriForms: Result = Result.all(
    List(
      "http://user:password@localhost:8000/get?token=secret" -> "http://***@localhost:8000/get?***",
      "http://user:password@localhost:8000/get"              -> "http://***@localhost:8000/get",
      "http://localhost:8000/get?token=secret"               -> "http://localhost:8000/get?***",
      "http://token@localhost/"                              -> "http://***@localhost/",
      "http://user:password@[::1]:8000/"                     -> "http://***@[::1]:8000/",
      "/get?token=secret"                                    -> "/get?***",
      "user:password@localhost:8000/get"                     -> "***@localhost:8000/get",
      "http://user:pass/word@localhost:8000/get"             -> "http://***@localhost:8000/get",
    ).map { case (uri, expected) => assertRequestToString(uri, expected) }
  )

  def testRequestToStringUriWithoutSecrets: Result = Result.all(
    List(
      "http://localhost:8000/get",
      "http://localhost/users/@me",
      "http://localhost/get?",
      "http://localhost/get#top",
      "http://한글.example/값",
      "mailto:user@localhost",
      "/get",
      "",
    ).map(uri => assertRequestToString(uri, uri))
  )

  /** A log of a Request must not throw an exception. */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def testRequestToStringWithNull: Result =
    String.valueOf(Request(null, null, null, null, null)) ==== "Request(null,null,null,null,null)"

  def testUriHeaderToString: Property = for {
    name     <- Gen.element1("Referer", "Location").log("name")
    caseName <- Gen.element1(name, name.toLowerCase(Locale.ENGLISH), name.toUpperCase(Locale.ENGLISH)).log("caseName")
    user     <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("user")
    password <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("password")
    token    <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("token")
  } yield {
    val uri      = s"http://$user:$password@localhost/a?token=$token#top"
    val header   = Request.Header(caseName -> uri)
    val headers  = Request.Headers(List(header, Request.Header("Accept" -> "text/plain")))
    val expected = s"($caseName,http://***@localhost/a?***#top)"
    Result.all(
      List(
        String.valueOf(header) ==== expected,
        String.valueOf(headers) ==== s"Headers(List($expected, (Accept,text/plain)))",
        String.valueOf(requestTo("/get").copy(headers = headers)) ====
          s"Request(/get,Get,Headers(List($expected, (Accept,text/plain))),Params(List()),Body(bytes.length=0))",
        header.value ==== (caseName -> uri),
      )
    )
  }

  def testUriHeaderToStringWithoutSecrets: Result = Result.all(
    List("http://localhost/a#top", "http://localhost/users/@me", "about:blank", "").map(uri =>
      String.valueOf(Request.Header("Referer" -> uri)) ==== s"(Referer,$uri)"
    )
  )
}
