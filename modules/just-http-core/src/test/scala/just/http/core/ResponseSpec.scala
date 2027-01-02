package just.http.core

import hedgehog._
import hedgehog.runner._

import java.util.Locale

/** @author Kevin Lee
  * @since 2027-01-01
  */
object ResponseSpec extends Properties {

  override def tests: List[Test] = List(
    property("test Header value and pattern matching", testHeader),
    example("test Headers.empty", testHeadersEmpty),
    property("test Headers.find should ignore the case of the name", testFindIgnoreCase),
    property("test Headers.find should return the first match", testFindFirst),
    property("test Headers.find without a match", testFindNone),
    example("test Headers.find with the header names in Constants", testFindConstants),
    property("test Headers.find with the null name that the JDK uses for the status line", testFindNullName),
    property("test Response.Error constructors", testErrorConstructors),
    property("test Headers.toString should show the headers without credentials", testHeadersToString),
    example("test Headers.toString of Headers.empty", testEmptyHeadersToString),
    property("test Headers.toString with the null name of the status line", testHeadersToStringNullName),
    property("test Headers.toString should hide the credentials", testHeadersToStringWithCredentials),
    property("test Response.toString should hide the value of Set-Cookie", testResponseToString),
    property("test Headers.toString should hide the user info and the query of a URI", testHeadersToStringWithUri),
    example("test Headers.toString should hide the secrets in each form of a URI", testHeadersToStringUriForms),
    example("test Headers.toString should not change a URI without secrets", testHeadersToStringUriWithoutSecrets),
    example("test Headers.toString with null values", testHeadersToStringNullValues),
    example("test Response.toString should hide the secrets in Location", testResponseToStringWithLocation),
    property("test Header.toString should show a header without credentials", testHeaderToString),
    property("test Header.toString should hide the credentials", testHeaderToStringWithCredentials),
    property("test Header.toString should hide the user info and the query of a URI", testHeaderToStringWithUri),
    property("test toString of a List of Header should hide the secrets", testHeaderListToString),
    example("test Header.toString with a null name or null values", testHeaderToStringWithNull),
    property("test Header equality", testHeaderEquality),
    property("test that Header is serializable", testHeaderSerializable),
  )

  private def genName: Gen[String] = Gen.string(Gen.alpha, Range.linear(1, 10))

  private def genValues: Gen[List[String]] =
    Gen.string(Gen.alphaNum, Range.linear(0, 10)).list(Range.linear(0, 5))

  def testHeader: Property = for {
    name   <- genName.log("name")
    values <- genValues.log("values")
  } yield {
    val header = Response.Header(name -> values)
    header match {
      case Response.Header(actualName, actualValues) =>
        Result.all(
          List(
            header.value ==== (name -> values),
            actualName ==== name,
            actualValues ==== values,
          )
        )
    }
  }

  def testHeadersEmpty: Result =
    Response.Headers.empty ==== Response.Headers(List.empty)

  def testFindIgnoreCase: Property = for {
    name   <- genName.log("name")
    values <- genValues.log("values")
  } yield {
    val lower = name.toLowerCase(Locale.ENGLISH)
    val upper = name.toUpperCase(Locale.ENGLISH)

    def find(nameToFind: String, nameInHeaders: String): Option[List[String]] =
      Response
        .Headers
        .find(
          nameToFind,
          Response.Headers(
            List(Response.Header("another-name" -> List("another")), Response.Header(nameInHeaders -> values))
          )
        )

    Result.all(
      List(
        find(name, name) ==== Some(values),
        find(lower, upper) ==== Some(values),
        find(upper, lower) ==== Some(values),
      )
    )
  }

  def testFindFirst: Property =
    for {
      name    <- genName.log("name")
      values1 <- genValues.log("values1")
      values2 <- genValues.log("values2")
    } yield Response
      .Headers
      .find(
        name,
        Response.Headers(List(Response.Header(name -> values1), Response.Header(name -> values2)))
      ) ==== Some(values1)

  def testFindNone: Property =
    for {
      name   <- genName.log("name")
      values <- genValues.log("values")
    } yield Result.all(
      List(
        Response.Headers.find(name, Response.Headers.empty) ==== None,
        Response.Headers.find(name, Response.Headers(List(Response.Header(s"$name-2" -> values)))) ==== None,
      )
    )

  def testFindConstants: Result = {
    val headers = Response.Headers(
      List(
        Response.Header("Content-Disposition" -> List("inline")),
        Response.Header("Content-Type"        -> List("application/json")),
        Response.Header("Content-Length"      -> List("10")),
      )
    )
    Result.all(
      List(
        Response.Headers.find(Constants.Headers.ContentDisposition, headers) ==== Some(List("inline")),
        Response.Headers.find(Constants.Headers.ContentType, headers) ==== Some(List("application/json")),
        Response.Headers.find(Constants.Headers.ContentLength, headers) ==== Some(List("10")),
      )
    )
  }

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def testFindNullName: Property = for {
    name   <- genName.log("name")
    values <- genValues.log("values")
  } yield {
    val theNull: String = null
    val headers         =
      Response.Headers(List(Response.Header(theNull -> List("HTTP/1.1 200 OK")), Response.Header(name -> values)))
    Result.all(
      List(
        Response.Headers.find(name, headers) ==== Some(values),
        Response.Headers.find(theNull, headers) ==== Some(List("HTTP/1.1 200 OK")),
      )
    )
  }

  def testErrorConstructors: Property = for {
    statusCode <- Gen.int(Range.linear(100, 599)).log("statusCode")
    message    <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("message")
  } yield {
    val body   = Body(message.getBytes(Constants.charsets.Utf8))
    val status = Status(statusCode)

    val decodingFailure = Response.Error.decodingFailure(body, message) match {
      case Response.Error.DecodingFailure(actualBody, actualMessage) =>
        Result.all(List(actualBody.bytes.toList ==== body.bytes.toList, actualMessage ==== message))
      case Response.Error.HttpError(_, _, _) =>
        Result.failure.log("DecodingFailure was expected but got HttpError")
    }
    val httpError       = Response.Error.httpError(status, body, message) match {
      case Response.Error.HttpError(actualStatus, actualBody, actualMessage) =>
        Result.all(
          List(
            actualStatus ==== status,
            actualBody.bytes.toList ==== body.bytes.toList,
            actualMessage ==== message,
          )
        )
      case Response.Error.DecodingFailure(_, _) =>
        Result.failure.log("HttpError was expected but got DecodingFailure")
    }
    Result.all(List(decodingFailure, httpError))
  }

  private def genCredentialHeaderName: Gen[String] = for {
    name     <- Gen.element1("Set-Cookie", "Authorization", "Proxy-Authorization", "Cookie")
    caseName <- Gen.element1(name, name.toLowerCase(Locale.ENGLISH), name.toUpperCase(Locale.ENGLISH))
  } yield caseName

  /** The prefix makes sure that the name is not the name of a header with credentials. */
  private def genHeadersWithoutCredentials: Gen[List[(String, List[String])]] =
    Gens.genPair(genName.map(name => s"X-$name"), genValues).list(Range.linear(0, 3))

  private def toHeaders(pairs: List[(String, List[String])]): Response.Headers =
    Response.Headers(pairs.map(Response.Header(_)))

  def testHeadersToString: Property = for {
    pairs <- genHeadersWithoutCredentials.log("pairs")
  } yield String.valueOf(toHeaders(pairs)) ==== s"Headers(${String.valueOf(pairs)})"

  def testEmptyHeadersToString: Result =
    String.valueOf(Response.Headers.empty) ==== "Headers(List())"

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def testHeadersToStringNullName: Property = for {
    pairs <- genHeadersWithoutCredentials.log("pairs")
  } yield {
    val theNull: String = null
    val all             = (theNull -> List("HTTP/1.1 200 OK")) :: pairs
    String.valueOf(toHeaders(all)) ==== s"Headers(${String.valueOf(all)})"
  }

  def testHeadersToStringWithCredentials: Property = for {
    name   <- genCredentialHeaderName.log("name")
    values <- genValues.log("values")
    before <- genHeadersWithoutCredentials.log("before")
    after  <- genHeadersWithoutCredentials.log("after")
  } yield {
    val headers       = toHeaders(before ++ List(name -> values) ++ after)
    val expectedTexts =
      before.map(pair => String.valueOf(pair)) ++ List(s"($name,***)") ++ after.map(pair => String.valueOf(pair))
    Result.all(
      List(
        String.valueOf(headers) ==== s"Headers(List(${expectedTexts.mkString(", ")}))",
        Response.Headers.find(name, headers) ==== Some(values),
      )
    )
  }

  def testResponseToString: Property = for {
    session <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("session")
    token   <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("token")
  } yield {
    val response = Response(
      Status(200),
      toHeaders(
        List(
          "Set-Cookie"   -> List(s"session=$session; HttpOnly", s"token=$token"),
          "Content-Type" -> List("application/json"),
        )
      ),
      Body.empty
    )
    String.valueOf(response) ====
      "Response(Status(200),Headers(List((Set-Cookie,***), (Content-Type,List(application/json)))),Body(bytes.length=0))"
  }

  private def genUriHeaderName: Gen[String] = for {
    name     <- Gen.element1("Location", "Referer")
    caseName <- Gen.element1(name, name.toLowerCase(Locale.ENGLISH), name.toUpperCase(Locale.ENGLISH))
  } yield caseName

  def testHeadersToStringWithUri: Property = for {
    name     <- genUriHeaderName.log("name")
    user     <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("user")
    password <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("password")
    code     <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("code")
    before   <- genHeadersWithoutCredentials.log("before")
    after    <- genHeadersWithoutCredentials.log("after")
  } yield {
    val values   = List(s"http://$user:$password@localhost/callback?code=$code#top")
    val headers  = toHeaders(before ++ List(name -> values) ++ after)
    val expected = before ++ List(name -> List("http://***@localhost/callback?***#top")) ++ after
    Result.all(
      List(
        String.valueOf(headers) ==== s"Headers(${String.valueOf(expected)})",
        Response.Headers.find(name, headers) ==== Some(values),
      )
    )
  }

  private def assertLocationToString(values: List[String], expected: String): Result =
    (String.valueOf(toHeaders(List("Location" -> values))) ==== s"Headers(List((Location,$expected)))")
      .log(s"values: ${String.valueOf(values)}")

  def testHeadersToStringUriForms: Result = Result.all(
    List(
      List("http://localhost/callback?code=secret")     -> "List(http://localhost/callback?***)",
      List("http://user:password@localhost/")           -> "List(http://***@localhost/)",
      List("/callback?code=secret")                     -> "List(/callback?***)",
      List("//user:password@localhost/")                -> "List(//***@localhost/)",
      List("http://user:pass/word@localhost/")          -> "List(http://***@localhost/)",
      List("http://localhost/a b?code=secret")          -> "List(http://localhost/a b?***)",
      // Each value is hidden on its own, so a query does not hide the next value.
      List("/a?code=secret", "http://token@localhost/") -> "List(/a?***, http://***@localhost/)",
    ).map { case (values, expected) => assertLocationToString(values, expected) }
  )

  def testHeadersToStringUriWithoutSecrets: Result = Result.all(
    List(
      List("http://localhost/a#top"),
      List("http://localhost/users/@me"),
      List("/a", "/b"),
      List(""),
      List.empty[String],
    ).map(values => assertLocationToString(values, String.valueOf(values)))
  )

  /** A log of the headers must not throw an exception. */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def testHeadersToStringNullValues: Result = {
    val theNull: String          = null
    val nullValues: List[String] = null
    Result.all(
      List("Location", "Content-Type").flatMap { name =>
        List(
          String.valueOf(toHeaders(List(name -> nullValues))) ==== s"Headers(List(($name,null)))",
          String.valueOf(toHeaders(List(name -> List(theNull)))) ==== s"Headers(List(($name,List(null))))",
        )
      }
    )
  }

  def testResponseToStringWithLocation: Result = {
    val response = Response(
      Status(302),
      toHeaders(List("Location" -> List("http://user:password@localhost/callback?code=secret"))),
      Body.empty
    )
    String.valueOf(response) ====
      "Response(Status(302),Headers(List((Location,List(http://***@localhost/callback?***)))),Body(bytes.length=0))"
  }

  def testHeaderToString: Property = for {
    name   <- genName.map(name => s"X-$name").log("name")
    values <- genValues.log("values")
  } yield String.valueOf(Response.Header(name -> values)) ==== s"($name,${String.valueOf(values)})"

  def testHeaderToStringWithCredentials: Property = for {
    name   <- genCredentialHeaderName.log("name")
    values <- genValues.log("values")
  } yield {
    val header = Response.Header(name -> values)
    Result.all(
      List(
        String.valueOf(header) ==== s"($name,***)",
        header.value ==== (name -> values),
      )
    )
  }

  def testHeaderToStringWithUri: Property = for {
    name     <- genUriHeaderName.log("name")
    user     <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("user")
    password <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("password")
    code     <- Gen.string(Gen.alphaNum, Range.linear(1, 20)).log("code")
  } yield {
    val values = List(s"/callback?code=$code", s"http://$user:$password@localhost/callback?code=$code#top")
    val header = Response.Header(name -> values)
    Result.all(
      List(
        String.valueOf(header) ==== s"($name,List(/callback?***, http://***@localhost/callback?***#top))",
        header.value ==== (name -> values),
      )
    )
  }

  def testHeaderListToString: Property = for {
    name   <- genCredentialHeaderName.log("name")
    values <- genValues.log("values")
  } yield {
    val headers = toHeaders(
      List(
        name           -> values,
        "Location"     -> List("http://user:password@localhost/callback?code=secret"),
        "Content-Type" -> List("text/plain"),
      )
    )
    String.valueOf(headers.headers) ====
      s"List(($name,***), (Location,List(http://***@localhost/callback?***)), (Content-Type,List(text/plain)))"
  }

  /** A log of a header must not throw an exception. */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def testHeaderToStringWithNull: Result = {
    val theNull: String          = null
    val nullValues: List[String] = null
    Result.all(
      List(
        String.valueOf(Response.Header(theNull -> List("HTTP/1.1 200 OK"))) ==== "(null,List(HTTP/1.1 200 OK))",
        String.valueOf(Response.Header("Content-Type" -> nullValues)) ==== "(Content-Type,null)",
        String.valueOf(Response.Header("Location" -> nullValues)) ==== "(Location,null)",
        String.valueOf(Response.Header("Location" -> List(theNull))) ==== "(Location,List(null))",
        String.valueOf(Response.Header("Set-Cookie" -> nullValues)) ==== "(Set-Cookie,***)",
      )
    )
  }

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testHeaderEquality: Property =
    for {
      name   <- genCredentialHeaderName.log("name")
      values <- genValues.log("values")
    } yield Result.all(
      List(
        Response.Header(name -> values) ==== Response.Header(name -> values),
        Response.Header(name -> values).## ==== Response.Header(name -> values).##,
        Result.diff(Response.Header(name -> values), Response.Header(name -> ("another" :: values)))(_ != _),
      )
    )

  @SuppressWarnings(Array("org.wartremover.warts.Equals"))
  def testHeaderSerializable: Property = for {
    name   <- genName.log("name")
    values <- genValues.log("values")
  } yield {
    val header = Response.Header(name -> values)
    Result.assert(SerializationUtil.serializeAndDeserialize(header).equals(header))
  }
}
