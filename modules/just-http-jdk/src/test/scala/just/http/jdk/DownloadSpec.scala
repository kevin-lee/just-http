package just.http.jdk

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.core.FileUtil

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
    property("test download should write all the bytes to the file", testDownload),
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
}
