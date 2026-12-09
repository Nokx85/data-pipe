// E04: la precedencia de operadores en Scala la fija el PRIMER CARACTER del operador, no el DSL.
// Compila sin error, pero el AST resultante no es el que sugiere la lectura visual.
import datapipe.ast._
import datapipe.syntax.Dsl._

object E04 {
  // Operadores alfanumericos propios: todos tienen la MISMA (minima) precedencia y asocian a la izquierda.
  implicit class Logica(val e: Expr) {
    def y(o: Expr): Expr = Binary(And, e, o)
    def o(o: Expr): Expr = Binary(Or, e, o)
  }

  def main(args: Array[String]): Unit = {
    val a = columna("a"); val b = columna("b"); val c = columna("c")

    println("1) simbolicos  a || b && c   = " + (a || b && c))
    println("2) alfanumericos a o b y c   = " + (a o b y c))
    println("   (para la logica booleana estandar se esperaria Or(a, And(b, c)))")

    println("3) !a === true               = " + (!a === true))
    println("   (el ! unario se aplica solo a la columna, no a toda la comparacion)")

    println("4) a + b * 2                 = " + (a + b * 2))
    println("5) a === b > 1               = " + (a === b > 1))
    println("   (> liga mas fuerte que ===: se lee a === (b > 1))")
  }
}
