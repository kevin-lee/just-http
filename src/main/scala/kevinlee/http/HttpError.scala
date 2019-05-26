package kevinlee.http

import java.io.IOException
import java.net.URLConnection

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
sealed trait HttpError

object HttpError {
  final case class UnsupportedUrlConnection(urlConnection: URLConnection) extends HttpError
  final case class MalformedUrl(url: String, message: String) extends HttpError
  final case class IoError(ioException: IOException) extends HttpError

  def unsupportedUrlConnection(urlConnection: URLConnection): HttpError =
    UnsupportedUrlConnection(urlConnection)

  def malformedUrl(url: String, message: String): HttpError =
    MalformedUrl(url, message)

  def ioError(ioException: IOException): HttpError =
    IoError(ioException)
}