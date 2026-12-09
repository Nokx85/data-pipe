// E01: la clase de tipo ToExpr rechaza en COMPILACION un operando sin instancia.
import datapipe.syntax.Dsl._

object E01 {
  val x = columna("edad") > List(1, 2)
}
