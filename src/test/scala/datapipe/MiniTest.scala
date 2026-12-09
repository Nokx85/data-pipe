package datapipe.testing

import scala.collection.mutable.ListBuffer
import scala.reflect.ClassTag
import scala.util.control.NonFatal

/** Micro-framework de pruebas sin dependencias externas (para ejecutar solo con scalac). */
final case class Result(suite: String, name: String, error: Option[String])

abstract class Suite {
  private val cases = ListBuffer.empty[(String, () => Unit)]

  protected def test(name: String)(body: => Unit): Unit = cases += ((name, () => body))

  def suiteName: String = getClass.getSimpleName

  def run(): List[Result] = cases.toList.map { case (n, body) =>
    try { body(); Result(suiteName, n, None) }
    catch {
      case e: AssertionError => Result(suiteName, n, Some(e.getMessage))
      case NonFatal(e)       => Result(suiteName, n, Some("excepción inesperada: " + e))
    }
  }

  protected def assertEq[A](actual: A, expected: A, clue: String = ""): Unit =
    if (actual != expected)
      throw new AssertionError(s"$clue\n    esperado: $expected\n    obtenido: $actual")

  protected def assertTrue(cond: Boolean, clue: String = "condición falsa"): Unit =
    if (!cond) throw new AssertionError(clue)

  protected def assertRight[E, A](r: Either[E, A]): A = r match {
    case Right(a) => a
    case Left(e)  => throw new AssertionError(s"se esperaba Right pero fue Left($e)")
  }

  protected def assertLeft[E, A](r: Either[E, A]): E = r match {
    case Left(e)  => e
    case Right(a) => throw new AssertionError(s"se esperaba Left pero fue Right($a)")
  }

  protected def intercept[T <: Throwable](body: => Any)(implicit ct: ClassTag[T]): T =
    try { body; throw new AssertionError(s"se esperaba ${ct.runtimeClass.getSimpleName}") }
    catch { case e: Throwable if ct.runtimeClass.isInstance(e) => e.asInstanceOf[T] }
}
