package kevinlee.http

/**
  * @author Kevin Lee
  * @since 2019-05-26
  */
trait CanClose[A] {
  def close(a: A): Unit
}

object CanClose {
  implicit def canCloseAutoCloseable[A <: AutoCloseable]: CanClose[A] = _.close()
}
