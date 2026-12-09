package datapipe.testing

import datapipe.ast._
import datapipe.parser.QueryParser

/** Prueba de propiedades: parse(show(e)) == e para expresiones generadas pseudoaleatoriamente. */
class RoundTripSpec extends Suite {

  /** Generador congruencial lineal determinista (reproducible sin librerías). */
  private final class Rng(var seed: Long) {
    def next(bound: Int): Int = {
      seed = (seed * 6364136223846793005L + 1442695040888963407L)
      (((seed >>> 33).toInt) & Int.MaxValue) % bound
    }
  }

  private val cols  = Vector("edad", "precio", "nombre", "año", "precio neto")
  private val bins  = Vector[BinOp](Add, Sub, Mul, Div, Mod, Eq, Neq, Lt, Le, Gt, Ge, And, Or)
  private val funs  = Vector("mayusculas", "abs", "redondear", "contiene")

  private def gen(r: Rng, depth: Int): Expr =
    if (depth == 0) r.next(4) match {
      case 0 => Lit(Num(r.next(1000).toDouble / (if (r.next(2) == 0) 1 else 8)))
      case 1 => Lit(Str(Vector("hola", "a\"b", "x\\y", "línea\nnueva", "")(r.next(5))))
      case 2 => Col(cols(r.next(cols.size)))
      case _ => Lit(Vector[Value](Bool(true), Bool(false), Nulo)(r.next(3)))
    }
    else r.next(4) match {
      case 0 => Unary(if (r.next(2) == 0) Neg else Not, gen(r, depth - 1))
      case 1 => Call(funs(r.next(funs.size)), List.fill(r.next(3))(gen(r, depth - 1)))
      case _ => Binary(bins(r.next(bins.size)), gen(r, depth - 1), gen(r, depth - 1))
    }

  test("ida y vuelta de 1000 expresiones aleatorias (profundidad 0..5)") {
    val r = new Rng(2026)
    for (i <- 0 until 1000) {
      val e   = gen(r, i % 6)
      val src = Pretty.expr(e)
      assertEq(QueryParser.parseExpr(src), Right(e), s"falló con: $src")
    }
  }

  test("ida y vuelta de pipelines escritos a mano") {
    val srcs = List(
      "filtrar (edad > 18) | limitar 3",
      "transformar `precio neto` = (precio * 1.19) | ordenar `precio neto` desc",
      "seleccionar nombre, edad | resumir contar()",
      "resumir maximo(precio)"
    )
    for (s <- srcs) {
      val p = assertRight(QueryParser.parsePipeline(s))
      assertEq(QueryParser.parsePipeline(Pretty.pipeline(p)), Right(p), s)
    }
  }

  test("el pretty-printer es idempotente tras un ciclo") {
    val r = new Rng(7)
    for (_ <- 0 until 200) {
      val e = gen(r, 4)
      val s1 = Pretty.expr(e)
      val s2 = Pretty.expr(assertRight(QueryParser.parseExpr(s1)))
      assertEq(s2, s1)
    }
  }
}
