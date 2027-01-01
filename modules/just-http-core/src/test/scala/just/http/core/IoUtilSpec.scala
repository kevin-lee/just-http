package just.http.core

import cats.syntax.all._
import hedgehog._
import hedgehog.runner._
import just.http.CanClose

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.util.concurrent.atomic.AtomicInteger
import scala.util.Try

/** @author Kevin Lee
  * @since 2027-01-01
  */
object IoUtilSpec extends Properties {

  override def tests: List[Test] = List(
    property("test tryWith should return the result and close the resource once", testTryWithSuccess),
    example("test tryWith should close the resource and rethrow when the function fails", testTryWithFunctionFails),
    example("test tryWith should throw the error from close when only close fails", testTryWithCloseFails),
    example("test tryWith should add the error from close as suppressed when both fail", testTryWithBothFail),
    property("test tryWith should use the given CanClose", testTryWithCustomCanClose),
    property("test transfer should copy all the bytes with any buffer size", testTransfer),
  )

  final class TestResource(onClose: () => Unit) extends AutoCloseable {
    val closeCount: AtomicInteger = new AtomicInteger(0)

    override def close(): Unit = {
      closeCount.incrementAndGet()
      onClose()
    }
  }

  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  private def fail(throwable: Throwable): Nothing = throw throwable

  private def failWith[A](actual: Try[A], expected: Throwable): Result =
    actual.toEither match {
      case Left(error) =>
        // Throwable has no equals of its own, so it is the same instance when this passes.
        error ==== expected
      case Right(_) =>
        Result.failure.log("An error was expected but nothing was thrown")
    }

  def testTryWithSuccess: Property = for {
    n <- Gen.int(Range.linear(0, 1000)).log("n")
  } yield {
    val resource         = new TestResource(() => ())
    val closeCountInside = IoUtil.tryWith(resource)(r => (r.closeCount.get, n))
    Result.all(
      List(
        closeCountInside ==== ((0, n)),
        resource.closeCount.get ==== 1,
      )
    )
  }

  def testTryWithFunctionFails: Result = {
    val error    = new RuntimeException("function")
    val resource = new TestResource(() => ())
    val actual   = Try(IoUtil.tryWith(resource)(_ => fail(error)))
    Result.all(
      List(
        failWith(actual, error),
        error.getSuppressed.toList ==== List.empty[Throwable],
        resource.closeCount.get ==== 1,
      )
    )
  }

  def testTryWithCloseFails: Result = {
    val error    = new RuntimeException("close")
    val resource = new TestResource(() => fail(error))
    val actual   = Try(IoUtil.tryWith(resource)(_ => 1))
    Result.all(
      List(
        failWith(actual, error),
        resource.closeCount.get ==== 1,
      )
    )
  }

  def testTryWithBothFail: Result = {
    val error      = new RuntimeException("function")
    val closeError = new RuntimeException("close")
    val resource   = new TestResource(() => fail(closeError))
    val actual     = Try(IoUtil.tryWith(resource)(_ => fail(error)))
    Result.all(
      List(
        failWith(actual, error),
        error.getSuppressed.toList ==== List[Throwable](closeError),
        resource.closeCount.get ==== 1,
      )
    )
  }

  final case class NonAutoCloseable(closeCount: AtomicInteger)
  object NonAutoCloseable {
    implicit val nonAutoCloseableCanClose: CanClose[NonAutoCloseable] = new CanClose[NonAutoCloseable] {
      override def close(a: NonAutoCloseable): Unit = {
        a.closeCount.incrementAndGet()
        ()
      }
    }
  }

  def testTryWithCustomCanClose: Property = for {
    s <- Gen.string(Gen.alphaNum, Range.linear(0, 10)).log("s")
  } yield {
    val resource = NonAutoCloseable(new AtomicInteger(0))
    val actual   = IoUtil.tryWith(resource)(_ => s)
    Result.all(
      List(
        actual ==== s,
        resource.closeCount.get ==== 1,
      )
    )
  }

  def testTransfer: Property = for {
    bytes      <- Gen.bytes(Range.linear(0, 500)).log("bytes")
    bufferSize <- Gen.int(Range.linear(1, 600)).log("bufferSize")
  } yield {
    val output = new ByteArrayOutputStream()
    IoUtil.transfer(bufferSize, new ByteArrayInputStream(bytes), output)
    Result.diffNamed("actual ==== expected", output.toByteArray.toList, bytes.toList)(_ === _)
  }
}
