package kevinlee.http

/**
  * @author Kevin Lee
  * @since 2019-04-17
  */
sealed trait HttpMethod

object HttpMethod {
  final case object Get extends HttpMethod
  final case object Post extends HttpMethod
  final case object Put extends HttpMethod
  final case object Delete extends HttpMethod
  final case object Head extends HttpMethod

  def get: HttpMethod = Get
  def post:HttpMethod = Post
  def put: HttpMethod = Put
  def delete: HttpMethod = Delete
  def head: HttpMethod = Head
}