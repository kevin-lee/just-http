package just.http.core

import java.util.Arrays

/** @author Kevin Lee
  * @since 2019-05-25
  */
final case class Body(bytes: Array[Byte]) {
  override def equals(that: Any): Boolean = that match {
    case Body(thatBytes) =>
      Arrays.equals(bytes, thatBytes)
    case _ =>
      false
  }

  override def hashCode: Int = Arrays.hashCode(bytes)
}
object Body {
  def empty: Body = Body(Array.empty)
}
