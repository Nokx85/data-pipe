package datapipe.errors

import datapipe.ast.Value
import datapipe.combinators.ParseError

import scala.util.control.NoStackTrace

/** Errores del dominio. Se exponen como `Either[DslError, _]` en la API publica. */
sealed trait DslError { def message: String }

final case class SyntaxError(err: ParseError) extends DslError {
  def message: String = err.pretty
}

final case class UnknownColumn(name: String, available: Vector[String], suggestion: Option[String]) extends DslError {
  def message: String =
    s"columna inexistente: '$name'" +
      suggestion.map(s => s". ¿Quiso decir '$s'?").getOrElse("") +
      s" (disponibles: ${available.mkString(", ")})"
}

final case class UnknownFunction(name: String, suggestion: Option[String]) extends DslError {
  def message: String =
    s"función desconocida: '$name'" + suggestion.map(s => s". ¿Quiso decir '$s'?").getOrElse("")
}

final case class WrongArity(fn: String, expected: Set[Int], got: Int) extends DslError {
  def message: String =
    s"la función '$fn' espera ${expected.toList.sorted.mkString(" o ")} argumento(s) y recibió $got"
}

final case class TypeMismatch(op: String, args: Vector[Value]) extends DslError {
  def message: String =
    s"no se puede aplicar '$op' a (${args.map(_.typeName).mkString(", ")})"
}

final case class NotBoolean(context: String, found: Value) extends DslError {
  def message: String = s"'$context' requiere una condición booleana pero obtuvo ${found.typeName}"
}

case object DivisionByZero extends DslError {
  def message: String = "división por cero"
}

final case class CsvError(line: Int, msg: String) extends DslError {
  def message: String = s"CSV inválido (línea $line): $msg"
}

final case class IoError(path: String, msg: String) extends DslError {
  def message: String = s"no se pudo leer '$path': $msg"
}

final case class DecodeError(column: String, row: Int, expectedType: String, found: Value) extends DslError {
  def message: String =
    s"columna '$column', fila $row: se esperaba $expectedType y se encontró ${found.typeName}"
}

/** Excepcion interna (sin stack trace) para abortar una evaluacion; se captura en la frontera de la API. */
final case class DslException(error: DslError) extends RuntimeException(error.message) with NoStackTrace
