package just.http.jdk

import cats.syntax.all._
import just.http.core.{Constants, IoUtil}

import java.io.{File, FileOutputStream, InputStream}
import java.net.URI

/** @author Kevin Lee
  * @since 2019-10-28
  */
object Download {

  final case class FileDownload(dir: File, filename: Option[String])

  def download(
    download: FileDownload,
    uri: URI,
    headers: Response.Headers,
    bufferSize: Int
  ): InputStream => File = { input =>
    val file = new File(
      download.dir,
      Download.getFilename(download.filename, uri, headers)
    )
    IoUtil.tryWith(new FileOutputStream(file)) { output =>
      IoUtil.transfer(bufferSize, input, output)
      file
    }
  }

  /** It uses the given filename, the filename in the Content-Disposition header or the last part of the path
    * in this order. The filename from the header has no directories, but the given filename is used as it is.
    * The filename* parameter in the header has priority over the filename parameter.
    */
  def getFilename(
    filename: Option[String],
    uri: URI,
    headers: Response.Headers
  ): String =
    filename
      .orElse(
        Response
          .Headers
          .find(Constants.Headers.ContentDisposition, headers)
          .flatMap(_.collectFirstSome(ContentDisposition.findFilename))
      )
      .getOrElse {
        val path = uri.getPath
        path.substring(path.lastIndexOf("/") + 1)
      }

}
