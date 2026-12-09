// E05: una conversion implicita (implicit def) exige habilitar la caracteristica; las clases implicitas no.
import datapipe.ast._

object E05 {
  implicit def intAExpr(i: Int): Expr = Lit(Num(i.toDouble))
  val e: Expr = 42
}
