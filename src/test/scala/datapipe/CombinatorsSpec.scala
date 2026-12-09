package datapipe.testing

import datapipe.combinators._

/** Pruebas de la biblioteca de combinadores (independiente del dominio). */
class CombinatorsSpec extends Suite {
  object P extends Parsers
  import P._

  private val digit: Parser[String] = regex("\\d".r, "dígito")
  private val num: Parser[Int]      = regex("\\d+".r, "número") ^^ (_.toInt)

  test("literal: casa y avanza") {
    assertEq(assertRight(parseAll("hola", "hola")), "hola")
  }
  test("literal: salta espacios iniciales y finales") {
    assertEq(assertRight(parseAll("hola", "   hola \n ")), "hola")
  }
  test("literal: falla con posición y lo esperado") {
    val e = assertLeft(parseAll("hola", "chao"))
    assertEq(e.column, 1); assertEq(e.expected, List("'hola'"))
  }
  test("secuencia ~ produce un par") {
    assertEq(assertRight(parseAll(num ~ num, "12 34")), new ~(12, 34))
  }
  test("~> y <~ descartan un lado") {
    assertEq(assertRight(parseAll("(" ~> num <~ ")", "( 7 )")), 7)
  }
  test("elección | es ordenada (PEG): gana la primera alternativa") {
    val p = ("a" ^^^ 1) | ("ab" ^^^ 2)
    assertTrue(parseAll(p, "ab").isLeft, "la 1ª casa 'a' y deja 'b' sin consumir")
  }
  test("elección | prueba la segunda si la primera falla") {
    assertEq(assertRight(parseAll(("x" ^^^ 1) | ("y" ^^^ 2), "y")), 2)
  }
  test("rep: cero repeticiones") {
    assertEq(assertRight(parseAll(digit.rep, "")), Nil)
  }
  test("rep: varias repeticiones") {
    assertEq(assertRight(parseAll(digit.rep, "1 2 3")), List("1", "2", "3"))
  }
  test("rep1 exige al menos una") {
    assertTrue(parseAll(digit.rep1, "").isLeft)
  }
  test("rep no se cuelga con un parser que no consume (sin progreso)") {
    val nada: Parser[Int] = success(1)
    assertEq(assertRight(parseAll(nada.rep, "")), Nil)
  }
  test("repsep con separador") {
    assertEq(assertRight(parseAll(num.repsep(","), "1, 2,3")), List(1, 2, 3))
  }
  test("repsep acepta lista vacía") {
    assertEq(assertRight(parseAll(num.repsep(","), "")), Nil)
  }
  test("rep1sep rechaza separador final") {
    assertTrue(parseAll(num.rep1sep(","), "1,2,").isLeft)
  }
  test("opt: presente y ausente") {
    assertEq(assertRight(parseAll(num.opt, "5")), Some(5))
    assertEq(assertRight(parseAll(num.opt, "")), None)
  }
  test("chainl1 es asociativo a la izquierda") {
    val sub: Parser[(Int, Int) => Int] = "-" ^^^ ((a: Int, b: Int) => a - b)
    assertEq(assertRight(parseAll(num.chainl1(sub), "10 - 3 - 2")), 5)
  }
  test("filter rechaza valores que no cumplen") {
    assertTrue(parseAll(num.filter(_ > 10, "mayor que 10"), "5").isLeft)
    assertEq(assertRight(parseAll(num.filter(_ > 10, "mayor que 10"), "50")), 50)
  }
  test("flatMap permite gramáticas dependientes del contexto") {
    val p = num.flatMap(n => digit.rep.filter(_.size == n, "n dígitos"))
    assertEq(assertRight(parseAll(p, "2 1 2")), List("1", "2"))
  }
  test("keyword respeta frontera de palabra") {
    assertTrue(parseAll(keyword("si"), "sino").isLeft)
    assertEq(assertRight(parseAll(keyword("si"), "si")), "si")
  }
  test("eof: falla si sobra entrada") {
    val e = assertLeft(parseAll(num, "12 x"))
    assertEq(e.column, 4); assertEq(e.found, "'x'")
  }
  test("error: se informa el fallo más lejano (no el primero)") {
    val p = (num ~ "+" ~ num) | num
    val e = assertLeft(parseAll(p, "1 +"))
    assertEq(e.column, 4); assertEq(e.found, "fin de la entrada")
    assertTrue(e.expected.contains("número"))
  }
  test("error: líneas y columnas con saltos de línea") {
    val e = assertLeft(parseAll(num.rep1, "1\n2\nx"))
    assertEq(e.line, 3); assertEq(e.column, 1); assertEq(e.lineText, "x")
  }
  test("named reemplaza el detalle interno por una etiqueta") {
    val e = assertLeft(parseAll(named("valor")(num | ("true" ^^^ 1)), "?"))
    assertEq(e.expected, List("valor"))
  }
  test("pretty incluye el caret en la columna correcta") {
    val e = assertLeft(parseAll(num, "ab"))
    assertTrue(e.pretty.endsWith("  ab\n  ^"))
  }
  test("regex no consume si no casa y respeta límites (lookahead)") {
    val p = regex("a(?!b)".r, "a sin b")
    assertTrue(parseAll(p, "ab").isLeft)
    assertEq(assertRight(parseAll(p, "a")), "a")
  }
  test("entrada vacía y solo espacios con eof") {
    assertEq(assertRight(parseAll(success(1), "   ")), 1)
  }
  test("comentarios de línea (si se habilitan) se tratan como espacio") {
    object C extends Parsers { override protected def lineComment = Some('#') }
    import C._
    val n = regex("\\d+".r, "n") ^^ (_.toInt)
    assertEq(assertRight(parseAll(n.rep1, "1 # uno\n2 # dos\n")), List(1, 2))
  }
}
