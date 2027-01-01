package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.{Body, FileUtil, Request}

import java.io.{ByteArrayInputStream, File}
import java.net.URI

/** @author Kevin Lee
  * @since 2027-01-01
  */
object DownloadSpec extends Properties {

  override def tests: List[Test] = List(
    property("test getFilename should use the given filename first", testGivenFilename),
    property("test getFilename should use the Content-Disposition header", testContentDisposition),
    property("test getFilename should use the first Content-Disposition value with a filename", testFirstFilename),
    property("test getFilename should use the last part of the path without the header", testPath),
    property("test getFilename should use the last part of the path without a filename in the header", testNoFilename),
    property("test getFilename should find the filename in any valid header format", testValidFormats),
    property("test getFilename should find the filename among other parameters", testOtherParameters),
    property("test getFilename should unescape the quoted filename", testQuotedFilename),
    example("test getFilename should use only the parameter named filename", testOtherParameterNames),
    example("test getFilename should handle invalid header values", testInvalidValues),
    example("test getFilename should handle a long header value", testLongValue),
    property("test getFilename should remove the directories from the header filename", testDirectories),
    example("test getFilename should ignore the header filename without a usable name", testUnusableFilename),
    property("test download should write all the bytes to the file", testDownload),
    property("test Http.download should save the file in the given directory", testHttpDownload),
  )

  private def genFilename: Gen[String] = for {
    name      <- Gen.string(Gen.alphaNum, Range.linear(1, 10))
    extension <- Gen.string(Gen.alphaNum, Range.linear(1, 3))
  } yield s"$name.$extension"

  private def contentDisposition(values: List[String]): Response.Headers =
    Response.Headers(List(Response.Header("content-disposition" -> values)))

  private val uri: URI = URI.create("http://localhost:8000/files/from-path.txt")

  def testGivenFilename: Property =
    for {
      filename <- genFilename.log("filename")
    } yield Download.getFilename(
      filename.some,
      uri,
      contentDisposition(List("filename=\"from-header.txt\""))
    ) ==== filename

  def testContentDisposition: Property = for {
    filename <- genFilename.log("filename")
  } yield Download.getFilename(none, uri, contentDisposition(List(s"""filename="$filename""""))) ==== filename

  def testFirstFilename: Property =
    for {
      filename <- genFilename.log("filename")
    } yield Download.getFilename(
      none,
      uri,
      contentDisposition(List("inline", s"""filename="$filename"""", "filename=\"another.txt\""))
    ) ==== filename

  def testPath: Property = for {
    filename <- genFilename.log("filename")
    parents  <- Gen.string(Gen.alphaNum, Range.linear(1, 5)).list(Range.linear(0, 3)).log("parents")
  } yield {
    val path = (parents ++ List(filename)).mkString("/")
    Download.getFilename(none, URI.create(s"http://localhost:8000/$path?a=b"), Response.Headers.empty) ==== filename
  }

  def testNoFilename: Property =
    for {
      filename <- genFilename.log("filename")
    } yield Download.getFilename(
      none,
      URI.create(s"http://localhost:8000/$filename"),
      contentDisposition(List("inline", "attachment"))
    ) ==== filename

  private def filenameFromHeader(values: String*): String =
    Download.getFilename(none, uri, contentDisposition(values.toList))

  private def quote(value: String): String =
    "\"" + value.flatMap {
      case c @ ('"' | '\\') => s"\\${c.toString}"
      case c => c.toString
    } + "\""

  private def genSpaces: Gen[String] = Gen.string(Gen.element1(' ', '\t'), Range.linear(0, 2))

  def testValidFormats: Property =
    for {
      filename        <- genFilename.log("filename")
      dispositionType <-
        Gen.element1("", "attachment;", "attachment ;", "inline;", "ATTACHMENT;").log("dispositionType")
      parameterName   <- Gen.element1("filename", "FILENAME", "Filename", "fileName").log("parameterName")
      beforeName      <- genSpaces.log("beforeName")
      beforeEquals    <- genSpaces.log("beforeEquals")
      afterEquals     <- genSpaces.log("afterEquals")
      afterValue      <- genSpaces.log("afterValue")
      value           <- Gen.element1(filename, quote(filename)).log("value")
    } yield filenameFromHeader(
      s"$dispositionType$beforeName$parameterName$beforeEquals=$afterEquals$value$afterValue"
    ) ==== filename

  def testOtherParameters: Property = {
    val genParameter = Gen.element1(
      "size=123",
      "name=field",
      "name=\"field\"",
      "name=\"; filename=wrong.txt\"",
      "name=\"\\\"; filename=wrong.txt\"",
      "my-filename=wrong.txt",
      "filename*=UTF-8''wrong.txt",
    )
    for {
      filename <- genFilename.log("filename")
      value    <- Gen.element1(filename, quote(filename)).log("value")
      before   <- genParameter.list(Range.linear(0, 3)).log("before")
      after    <- genParameter.list(Range.linear(0, 3)).log("after")
    } yield filenameFromHeader(
      (List("attachment") ++ before ++ List(s"filename=$value") ++ after).mkString("; ")
    ) ==== filename
  }

  def testQuotedFilename: Property =
    for {
      name <- Gen
                .string(
                  Gen.choice1(Gen.alphaNum, Gen.element1(' ', ';', '=', '"', '\'', ',')),
                  Range.linear(0, 10)
                )
                .log("name")
      filename = s"a$name.txt"
    } yield filenameFromHeader(s"attachment; filename=${quote(filename)}; size=1") ==== filename

  def testOtherParameterNames: Result =
    Result.all(
      List(
        "attachment; my-filename=wrong.txt",
        "attachment; filename*=UTF-8''wrong.txt",
        "attachment; name=\"filename=wrong.txt\"",
        "attachment; name=\"a; filename=wrong.txt\"",
        "filename",
        "",
      ).map(value => (filenameFromHeader(value) ==== "from-path.txt").log(s"value: $value"))
    )

  def testInvalidValues: Result =
    Result.all(
      List(
        "attachment; filename=\"a.txt"         -> "a.txt",
        "attachment; filename=\"a.txt\\"       -> "a.txt",
        "attachment; filename=my file.txt"     -> "my file.txt",
        "attachment; filename=\"a.txt\"b; c=d" -> "a.txt",
        "attachment;; filename=a.txt;"         -> "a.txt",
      ).map {
        case (value, expected) =>
          (filenameFromHeader(value) ==== expected).log(s"value: $value")
      }
    )

  def testLongValue: Result = {
    val parameters = List.fill(20000)("a=\"\\\";\"").mkString("; ")
    val name       = "a\"" * 20000
    Result.all(
      List(
        filenameFromHeader(s"attachment; $parameters; filename=a.txt") ==== "a.txt",
        // ==== is not used here because it takes too much memory to show the difference of the long names.
        Result
          .assert(filenameFromHeader(s"attachment; filename=${quote(name)}") === name)
          .log("The long name is not the expected one."),
      )
    )
  }

  def testDirectories: Property =
    for {
      filename    <- genFilename.log("filename")
      directories <- Gen
                       .element1("../", "../../", "/", "/etc/", "a/b/", "..\\", "..\\..\\", "C:\\", "a\\b\\", "a/..\\")
                       .log("directories")
      value       <- Gen.element1(s"$directories$filename", quote(s"$directories$filename")).log("value")
    } yield filenameFromHeader(s"attachment; filename=$value") ==== filename

  def testUnusableFilename: Result =
    Result.all(
      List("", ".", "..", "...", ".. ", " ", "/", "../", "../..", "a/", "..\\", "..\\..").map { filename =>
        Result
          .all(
            List(
              filenameFromHeader(s"attachment; filename=${quote(filename)}") ==== "from-path.txt",
              filenameFromHeader(s"attachment; filename=$filename") ==== "from-path.txt",
              filenameFromHeader(s"attachment; filename=${quote(filename)}", "filename=next.txt") ==== "next.txt",
            )
          )
          .log(s"filename: $filename")
      }
    )

  def testDownload: Property =
    for {
      bytes      <- Gen.bytes(Range.linear(0, 300)).log("bytes")
      bufferSize <- Gen.int(Range.linear(1, 400)).log("bufferSize")
      filename   <- genFilename.log("filename")
    } yield FileUtil.runWithCleanUp("just-http-download-") { tmpDir =>
      val actual = Download.download(
        Download.FileDownload(tmpDir, none),
        uri,
        contentDisposition(List(s"""filename="$filename"""")),
        bufferSize
      )(new ByteArrayInputStream(bytes))

      Result.all(
        List(
          actual ==== new File(tmpDir, filename),
          FileUtil.loadFileToByteArray(actual).toList ==== bytes.toList,
        )
      )
    }

  def testHttpDownload: Property =
    for {
      filename    <- genFilename.log("filename")
      directories <- Gen.element1("", "../", "sub/../../").log("directories")
      content     <- Gen.string(Gen.alphaNum, Range.linear(1, 50)).log("content")
    } yield FileUtil.runWithCleanUp("just-http-download-") { tmpDir =>
      val dir = new File(tmpDir, "downloads")
      dir.mkdir()

      val bytes = content.getBytes("UTF-8")

      val actual = TestServer.withServer { exchange =>
        exchange
          .getResponseHeaders
          .add("Content-Disposition", s"""attachment; size=1; filename="$directories$filename"""")
        exchange.sendResponseHeaders(200, bytes.length.toLong)
        exchange.getResponseBody.write(bytes)
      } { serverUri =>
        Http.download(
          Request(serverUri, Request.Method.get, Request.Headers.empty, Request.Params.empty, Body.empty)
        ) { (uri, headers, input) =>
          Download.download(Download.FileDownload(dir, none), uri, headers, 32)(input)
        }
      }

      Result.all(
        List(
          actual ==== Right(new File(dir, filename)),
          Option(tmpDir.list()).map(_.toList) ==== Some(List("downloads")),
          Option(dir.list()).map(_.toList) ==== Some(List(filename)),
          actual.map(FileUtil.loadFileToByteArray(_).toList) ==== Right(bytes.toList),
        )
      )
    }
}
