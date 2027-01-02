package just.http.core

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, ObjectInputStream, ObjectOutputStream}

/** @author Kevin Lee
  * @since 2027-01-02
  */
object SerializationUtil {

  def serializeAndDeserialize(value: java.io.Serializable): AnyRef = {
    val bytes = new ByteArrayOutputStream()
    IoUtil.tryWith(new ObjectOutputStream(bytes))(_.writeObject(value))
    IoUtil.tryWith(new ObjectInputStream(new ByteArrayInputStream(bytes.toByteArray)))(_.readObject())
  }
}
