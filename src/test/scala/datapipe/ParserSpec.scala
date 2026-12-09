package datapipe.testing

import datapipe.ast._
import datapipe.parser.QueryParser._

/** Pruebas de la gramática del DSL textual. */
class ParserSpec extends Suite {
  private def e(s: String): Expr = assertRight(parseExpr(s))
  private def n(d: Double): Expr = Lit(Num(d))

  test("número entero y decimal") {
    assertEq(e("18"), n(18)); assertEq(e("3.5"), n(3.5)); assertEq(e("1e3"), n(1000))
  }
  test("texto con escapes") {
    assertEq(e("\"a\\\"b\\n\""), Lit(Str("a\"b\n")))
  }
  test("literales booleano y nulo") {
    assertEq(e("verdadero"), Lit(Bool(true))); assertEq(e("falso"), Lit(Bool(false))); assertEq(e("nulo"), Lit(Nulo))
  }
  test("columna simple, con tilde y con comillas invertidas") {
    assertEq(e("edad"), Col("edad")); assertEq(e("año"), Col("año")); assertEq(e("`precio neto`"), Col("precio neto"))
  }
  test("precedencia: * sobre +") {
    assertEq(e("1 + 2 * 3"), Binary(Add, n(1), Binary(Mul, n(2), n(3))))
  }
  test("precedencia: paréntesis la alteran") {
    assertEq(e("(1 + 2) * 3"), Binary(Mul, Binary(Add, n(1), n(2)), n(3)))
  }
  test("asociatividad izquierda de - y /") {
    assertEq(e("10 - 3 - 2"), Binary(Sub, Binary(Sub, n(10), n(3)), n(2)))
    assertEq(e("8 / 4 / 2"), Binary(Div, Binary(Div, n(8), n(4)), n(2)))
  }
  test("precedencia: comparación sobre &&, && sobre ||") {
    assertEq(
      e("a > 1 && b < 2 || c == 3"),
      Binary(Or, Binary(And, Binary(Gt, Col("a"), n(1)), Binary(Lt, Col("b"), n(2))), Binary(Eq, Col("c"), n(3)))
    )
  }
  test("negación ! y menos unario") {
    assertEq(e("!a"), Unary(Not, Col("a"))); assertEq(e("-a"), Unary(Neg, Col("a"))); assertEq(e("--a"), Unary(Neg, Unary(Neg, Col("a"))))
  }
  test("! no se confunde con !=") {
    assertEq(e("a != 1"), Binary(Neq, Col("a"), n(1)))
    assertEq(e("!a == b"), Unary(Not, Binary(Eq, Col("a"), Col("b"))))
  }
  test("<= y >= no se parten en < y =") {
    assertEq(e("a <= 1"), Binary(Le, Col("a"), n(1))); assertEq(e("a >= 1"), Binary(Ge, Col("a"), n(1)))
  }
  test("llamadas a función: sin, con uno y varios argumentos") {
    assertEq(e("f()"), Call("f", Nil)); assertEq(e("mayusculas(nombre)"), Call("mayusculas", List(Col("nombre"))))
    assertEq(e("redondear(precio, 2)"), Call("redondear", List(Col("precio"), n(2))))
  }
  test("llamadas anidadas") {
    assertEq(e("f(g(1), h(2, 3))"), Call("f", List(Call("g", List(n(1))), Call("h", List(n(2), n(3))))))
  }
  test("espacios, saltos de línea y comentarios son irrelevantes") {
    assertEq(e("  1 +\n  2 # suma\n"), Binary(Add, n(1), n(2)))
  }
  test("pipeline completo") {
    val p = assertRight(parsePipeline("filtrar edad > 18 | transformar x = edad * 2 | seleccionar nombre, x | ordenar x desc | limitar 3 | resumir contar()"))
    assertEq(p.commands, List(
      Filter(Binary(Gt, Col("edad"), n(18))), Derive("x", Binary(Mul, Col("edad"), n(2))),
      Select(List("nombre", "x")), Sort("x", ascending = false), Limit(3), Summarize(Contar, None)))
  }
  test("ordenar: asc explícito y por defecto") {
    assertEq(assertRight(parsePipeline("ordenar a asc")).commands, List(Sort("a", ascending = true)))
    assertEq(assertRight(parsePipeline("ordenar a")).commands, List(Sort("a", ascending = true)))
  }
  test("resumir con columna") {
    assertEq(assertRight(parsePipeline("resumir promedio(precio)")).commands, List(Summarize(Promedio, Some("precio"))))
  }
  test("pipeline en varias líneas") {
    val src = "filtrar a > 1\n  | limitar 2 # los dos primeros\n"
    assertEq(assertRight(parsePipeline(src)).commands.size, 2)
  }
  test("| no se confunde con || dentro de una expresión") {
    val p = assertRight(parsePipeline("filtrar a || b | limitar 1"))
    assertEq(p.commands.head, Filter(Binary(Or, Col("a"), Col("b"))))
  }
  test("= de transformar no se confunde con ==") {
    assertTrue(parsePipeline("transformar x == 1").isLeft)
    assertTrue(parsePipeline("transformar x = a == 1").isRight)
  }
  test("palabra clave pegada a un identificador no es comando") {
    assertTrue(parsePipeline("filtrarx a > 1").isLeft)
  }
  test("palabras reservadas no son columnas (salvo con comillas invertidas)") {
    assertTrue(parseExpr("verdadero").isRight)
    assertEq(e("`nulo`"), Col("nulo"))
  }
  test("error: expresión incompleta apunta al final") {
    val err = assertLeft(parseExpr("1 +"))
    assertEq(err.column, 4); assertEq(err.found, "fin de la entrada"); assertEq(err.expected, List("expresión"))
  }
  test("error: paréntesis sin cerrar") {
    val err = assertLeft(parseExpr("(1 + 2"))
    assertEq(err.column, 7); assertTrue(err.expected.contains("')'"))
  }
  test("error: operador inesperado") {
    val err = assertLeft(parseExpr("1 + * 2"))
    assertEq(err.column, 5); assertEq(err.found, "'*'")
  }
  test("error: cadena sin cerrar") {
    assertTrue(parseExpr("\"abc").isLeft)
  }
  test("error: lista de columnas con coma doble") {
    val err = assertLeft(parsePipeline("seleccionar a,, b"))
    assertEq(err.column, 15)
  }
  test("error: entrada vacía") {
    val err = assertLeft(parsePipeline(""))
    assertEq(err.found, "fin de la entrada")
  }
  test("error: limitar con número enorme (desborda Int)") {
    assertTrue(parsePipeline("limitar 99999999999999").isLeft)
  }
  test("error: comando desconocido lista los válidos") {
    val err = assertLeft(parsePipeline("borrar x"))
    assertTrue(err.expectedText.contains("filtrar"))
  }
  test("error en segunda línea informa línea 2") {
    val err = assertLeft(parsePipeline("filtrar a > 1\n | limitar"))
    assertEq(err.line, 2)
  }
  test("anidamiento moderado (100 niveles) se analiza correctamente") {
    assertEq(e("(" * 100 + "1" + ")" * 100), n(1))
  }
  test("anidamiento extremo no lanza StackOverflowError: se informa como error de sintaxis") {
    val err = assertLeft(parseExpr("(" * 20000 + "1" + ")" * 20000))
    assertEq(err.found, "anidamiento excesivo")
  }
}
