// E08: contraejemplo. Si en vez de una clase de tipo se acepta `Any`, el mismo programa invalido COMPILA
//      y falla recien en ejecucion.
import datapipe.ast._

object E08 {
  implicit class UnsafeOps(val e: Expr) {
    def >(o: Any): Expr = o match {
      case i: Int    => Binary(Gt, e, Lit(Num(i.toDouble)))
      case d: Double => Binary(Gt, e, Lit(Num(d)))
      case s: String => Binary(Gt, e, Lit(Str(s)))
      case other     => throw new IllegalArgumentException("operando no soportado: " + other)
    }
  }

  def main(args: Array[String]): Unit = {
    println(Col("edad") > 18)
    println(Col("edad") > List(1, 2)) // compila; explota aqui
  }
}
