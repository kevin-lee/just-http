package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.Constants.charsets
import just.http.core.{Body, FileUtil, Request}

import java.io.{ByteArrayInputStream, File}
import java.net.URI
import java.nio.charset.Charset
import java.util.Locale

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
    example("test getFilename should decode the last part of the path", testEncodedPath),
    property("test getFilename should use the default filename without a usable name in the path", testUnusablePath),
    example("test getFilename should use the default filename for a URI without a path", testNoPath),
    property("test getFilename should use the other filenames before the default one", testUnusedDefaultFilename),
    property("test getFilename should find the filename in any valid header format", testValidFormats),
    property("test getFilename should find the filename among other parameters", testOtherParameters),
    property("test getFilename should unescape the quoted filename", testQuotedFilename),
    example("test getFilename should use only the parameter named filename", testOtherParameterNames),
    example("test getFilename should handle invalid header values", testInvalidValues),
    example("test getFilename should handle a long header value", testLongValue),
    property("test getFilename should remove the directories from the header filename", testDirectories),
    example("test getFilename should ignore the header filename without a usable name", testUnusableFilename),
    property("test getFilename should decode filename* and use it before filename", testExtendedFilename),
    example("test getFilename should decode the valid formats of filename*", testValidExtendedFormats),
    example("test getFilename should ignore an invalid filename*", testInvalidExtendedFilename),
    example("test getFilename should handle a long filename*", testLongExtendedFilename),
    property("test getFilename should remove the directories from the decoded filename*", testExtendedDirectories),
    example("test getFilename should ignore filename* without a usable name", testUnusableExtendedFilename),
    property("test download should write all the bytes to the file", testDownload),
    property("test download should write to the default file without a usable name", testDownloadDefaultFilename),
    property("test Http.download should save the file in the given directory", testHttpDownload),
    property("test Http.download should save the file with the name in filename*", testHttpDownloadExtendedFilename),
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

  private def filenameFromPath(path: String): String =
    Download.getFilename(none, URI.create(s"http://localhost:8000$path"), Response.Headers.empty)

  def testEncodedPath: Result =
    Result.all(
      List(
        "/files/my%20file.txt"     -> "my file.txt",
        "/files/%ED%95%9C.txt"     -> "한.txt",
        "/files/100%25.txt"        -> "100%.txt",
        "/files/a+b.txt"           -> "a+b.txt",
        "/files/.hidden"           -> ".hidden",
        "/files/..a"               -> "..a",
        "/files/a%2Fb.txt"         -> "b.txt",
        "/files/..%2F..%2Fb.txt"   -> "b.txt",
        "/files/a%5Cb.txt"         -> "b.txt",
        "/files/..%5C..%5Cb.txt"   -> "b.txt",
        "/files%0A/%00/../b.txt"   -> "b.txt",
        "/files/b.txt?name=/a/..#" -> "b.txt",
      ).map {
        case (path, expected) =>
          (filenameFromPath(path) ==== expected).log(s"path: $path")
      }
    )

  /** The last part of each path is empty, a directory or a name that cannot be a file. */
  private def genUnusablePath: Gen[String] =
    for {
      parents <- Gen.string(Gen.alphaNum, Range.linear(1, 5)).list(Range.linear(0, 3))
      name    <- Gen.element1(
                   "",
                   ".",
                   "..",
                   "...",
                   "%2e%2E",
                   "%20",
                   "..%20",
                   "a%2F",
                   "a%2F..",
                   "a%5C",
                   "..%5C..",
                   "%00",
                   "a%00.txt",
                   "a%0D%0A.txt",
                   "a%7F.txt",
                 )
      query   <- Gen.element1("", "?a=b", "?name=/wrong.txt", "#wrong.txt")
    } yield s"${(parents ++ List(name)).map(part => s"/$part").mkString}$query"

  def testUnusablePath: Property =
    for {
      path <- genUnusablePath.log("path")
    } yield filenameFromPath(path) ==== "download"

  def testNoPath: Result =
    Result.all(
      List("http://localhost:8000", "http://localhost:8000?a=b", "", "?a=b", "mailto:user").map { value =>
        (Download.getFilename(none, URI.create(value), Response.Headers.empty) ==== "download").log(s"URI: $value")
      }
    )

  def testUnusedDefaultFilename: Property =
    for {
      filename <- genFilename.log("filename")
      path     <- genUnusablePath.log("path")
    } yield {
      val uriWithoutFilename = URI.create(s"http://localhost:8000$path")
      Result.all(
        List(
          Download.getFilename(filename.some, uriWithoutFilename, Response.Headers.empty) ==== filename,
          Download.getFilename(
            none,
            uriWithoutFilename,
            contentDisposition(List(s"filename=$filename"))
          ) ==== filename,
          Download.getFilename(none, uriWithoutFilename, contentDisposition(List("filename=.."))) ==== "download",
        )
      )
    }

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
      "my-filename*=UTF-8''wrong.txt",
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
        "attachment; my-filename*=UTF-8''wrong.txt",
        "attachment; name=\"filename*=UTF-8''wrong.txt\"",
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

  private def percentEncode(value: String, charset: Charset): String =
    value.getBytes(charset).map(byte => "%%%02x".format(byte)).mkString

  def testExtendedFilename: Property =
    for {
      name <- Gen
                .element1("a", "Z", "0", " ", "+", "%", "'", "\"", ";", "=", "*", "é", "€", "한", "글", "\ud83d\ude00")
                .list(Range.linear(0, 10))
                .map(_.mkString)
                .log("name")
      filename  = s"a$name.txt"
      lowerCase = percentEncode(filename, charsets.Utf8)
      encoded       <- Gen.element1(lowerCase, lowerCase.toUpperCase(Locale.ENGLISH)).log("encoded")
      parameterName <- Gen.element1("filename*", "FILENAME*", "Filename*").log("parameterName")
      charset       <- Gen.element1("UTF-8", "utf-8").log("charset")
      language      <- Gen.element1("", "en", "ko-KR").log("language")
      extended = s"$parameterName=$charset'$language'$encoded"
      parameters <- Gen
                      .element1(
                        List(extended),
                        List("filename=wrong.txt", extended),
                        List(extended, "filename=\"wrong.txt\""),
                        List("size=1", extended, "name=field"),
                      )
                      .log("parameters")
    } yield filenameFromHeader(("attachment" :: parameters).mkString("; ")) ==== filename

  def testValidExtendedFormats: Result =
    Result.all(
      List(
        "attachment; filename*=UTF-8''%e2%82%ac.txt"                         -> "€.txt",
        "attachment; filename=\"euro.txt\"; filename*=UTF-8''%e2%82%ac.txt"  -> "€.txt",
        "filename*=UTF-8''a.txt"                                             -> "a.txt",
        "attachment;filename* = UTF-8''a.txt ;size=1"                        -> "a.txt",
        "attachment; filename*=UTF-8''a+b.txt"                               -> "a+b.txt",
        "attachment; filename*=UTF-8''100%25%20a.txt"                        -> "100% a.txt",
        "attachment; filename*=UTF-8''%2541.txt"                             -> "%41.txt",
        "attachment; filename*=ISO-8859-1''%e9.txt"                          -> "é.txt",
        "attachment; filename*=iso-8859-1'en'%A3.txt"                        -> "£.txt",
        // These values are not valid, but the name is clear.
        "attachment; filename*=\"UTF-8''%e2%82%ac.txt\"; filename=wrong.txt" -> "€.txt",
        "attachment; filename*=UTF-8''my file (1).txt; filename=wrong.txt"   -> "my file (1).txt",
        "attachment; filename*=UTF-8''it's.txt; filename=wrong.txt"          -> "it's.txt",
      ).map {
        case (value, expected) =>
          (filenameFromHeader(value) ==== expected).log(s"value: $value")
      }
    )

  def testInvalidExtendedFilename: Result =
    Result.all(
      List(
        "",
        "wrong.txt",
        "UTF-8'wrong.txt",
        "''wrong.txt",
        "UTF-16''wrong.txt",
        "unknown''wrong.txt",
        "UTF-8''wrong%",
        "UTF-8''wrong%4",
        "UTF-8''wrong%4g.txt",
        "UTF-8''wrong%g4.txt",
        "UTF-8''wrong%+4.txt",
        "UTF-8''wrong%\uff14\uff11.txt",
        "UTF-8''wrong€.txt",
        // The last byte of this character is the ASCII character B.
        "UTF-8''wrongł.txt",
        "UTF-8''wrong%e2%82.txt",
        "UTF-8''wrong%e9.txt",
        "UTF-8''wrong%c0%af.txt",
        "UTF-8''wrong%ed%a0%80.txt",
        "UTF-8''wrong%00.txt",
        "UTF-8''wrong%0d%0a.txt",
        "UTF-8''wrong%7f.txt",
        "ISO-8859-1''wrong%80.txt",
      ).map(assertIgnoredExtendedFilename)
    )

  /** It checks that the filename comes from the next source: filename, the next header value or the path. */
  private def assertIgnoredExtendedFilename(value: String): Result =
    Result
      .all(
        List(
          filenameFromHeader(s"attachment; filename*=$value; filename=a.txt") ==== "a.txt",
          filenameFromHeader(s"attachment; filename=a.txt; filename*=$value") ==== "a.txt",
          filenameFromHeader(s"attachment; filename*=$value", "filename=next.txt") ==== "next.txt",
          filenameFromHeader(s"attachment; filename*=$value") ==== "from-path.txt",
        )
      )
      .log(s"value: $value")

  def testLongExtendedFilename: Result = {
    val name = "€" * 40000
    // ==== is not used here because it takes too much memory to show the difference of the long names.
    Result
      .assert(filenameFromHeader(s"attachment; filename*=UTF-8''${percentEncode(name, charsets.Utf8)}") === name)
      .log("The long name is not the expected one.")
  }

  def testExtendedDirectories: Property =
    for {
      filename    <- genFilename.log("filename")
      directories <- Gen
                       .element1(
                         "..%2F",
                         "..%2f..%2f",
                         "%2Fetc%2F",
                         "%2e%2e%2f",
                         "../",
                         "..%5C",
                         "C:%5c",
                         "%E2%82%AC%2F",
                         "a%2F..%5C",
                       )
                       .log("directories")
    } yield filenameFromHeader(s"attachment; filename*=UTF-8''$directories$filename") ==== filename

  def testUnusableExtendedFilename: Result =
    Result.all(
      List("", ".", "..", "%2e%2E", "%20", "%2F", "..%2F", "..%2F..", "a%2F", "..%5C..").map { encoded =>
        assertIgnoredExtendedFilename(s"UTF-8''$encoded")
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

  def testDownloadDefaultFilename: Property =
    for {
      path    <- genUnusablePath.log("path")
      content <- Gen.string(Gen.alphaNum, Range.linear(1, 50)).log("content")
    } yield FileUtil.runWithCleanUp("just-http-download-") { tmpDir =>
      val dir = new File(tmpDir, "downloads")
      dir.mkdir()

      val bytes = content.getBytes(charsets.Utf8)

      val actual = TestServer.withServer { exchange =>
        exchange.sendResponseHeaders(200, bytes.length.toLong)
        exchange.getResponseBody.write(bytes)
      } { serverUri =>
        Http.download(
          Request(
            URI.create(s"${serverUri.toString.stripSuffix("/")}$path"),
            Request.Method.get,
            Request.Headers.empty,
            Request.Params.empty,
            Body.empty
          )
        ) { (uri, headers, input) =>
          Download.download(Download.FileDownload(dir, none), uri, headers, 32)(input)
        }
      }

      Result.all(
        List(
          actual ==== Right(new File(dir, "download")),
          Option(tmpDir.list()).map(_.toList) ==== Some(List("downloads")),
          Option(dir.list()).map(_.toList) ==== Some(List("download")),
          actual.map(FileUtil.loadFileToByteArray(_).toList) ==== Right(bytes.toList),
        )
      )
    }

  def testHttpDownload: Property =
    for {
      filename    <- genFilename.log("filename")
      directories <- Gen.element1("", "../", "sub/../../").log("directories")
      content     <- Gen.string(Gen.alphaNum, Range.linear(1, 50)).log("content")
    } yield assertHttpDownload(s"""attachment; size=1; filename="$directories$filename"""", filename, content)

  /** The name has only ASCII characters, because the file system can have an encoding without the other ones. */
  def testHttpDownloadExtendedFilename: Property =
    for {
      filename    <- genFilename.log("filename")
      directories <- Gen.element1("", "../", "sub/../../").log("directories")
      content     <- Gen.string(Gen.alphaNum, Range.linear(1, 50)).log("content")
    } yield assertHttpDownload(
      s"attachment; filename=wrong.txt; filename*=UTF-8''${percentEncode(s"$directories$filename", charsets.Utf8)}",
      filename,
      content
    )

  private def assertHttpDownload(contentDisposition: String, filename: String, content: String): Result =
    FileUtil.runWithCleanUp("just-http-download-") { tmpDir =>
      val dir = new File(tmpDir, "downloads")
      dir.mkdir()

      val bytes = content.getBytes("UTF-8")

      val actual = TestServer.withServer { exchange =>
        exchange.getResponseHeaders.add("Content-Disposition", contentDisposition)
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
