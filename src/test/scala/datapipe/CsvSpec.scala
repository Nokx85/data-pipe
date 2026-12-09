package datapipe.testing

import datapipe.ast._
import datapipe.errors._
import datapipe.runtime.Csv

class CsvSpec extends Suite {
  private def t(s: String) = assertRight(Csv.parse(s))

  test("encabezado y filas básicas con inferencia de tipos") {
    val tab = t("a,b,c,d\n1,x,true,\n2.5,y,falso,z\n")
    assertEq(tab.columns, Vector("a", "b", "c", "d"))
    assertEq(tab.rows(0), Vector(Num(1), Str("x"), Bool(true), Nulo))
    assertEq(tab.rows(1), Vector(Num(2.5), Str("y"), Bool(false), Str("z")))
  }
  test("sin salto de línea final") { assertEq(t("a\n1").size, 1) }
  test("CRLF") { assertEq(t("a,b\r\n1,2\r\n3,4\r\n").size, 2) }
  test("líneas en blanco se ignoran") { assertEq(t("a\n\n1\n\n2\n").size, 2) }
  test("BOM inicial se descarta") { assertEq(t("\uFEFFa\n1").columns, Vector("a")) }
  test("campo entre comillas con coma") { assertEq(t("a\n\"x,y\"").rows.head, Vector(Str("x,y"))) }
  test("comillas escapadas por duplicación") { assertEq(t("a\n\"di \"\"hola\"\"\"").rows.head, Vector(Str("di \"hola\""))) }
  test("salto de línea dentro de comillas") { assertEq(t("a,b\n\"l1\nl2\",5").rows.head, Vector(Str("l1\nl2"), Num(5))) }
  test("número entre comillas permanece texto") { assertEq(t("a\n\"123\"").rows.head, Vector(Str("123"))) }
  test("coma final produce último campo vacío") { assertEq(t("a,b\n1,").rows.head, Vector(Num(1), Nulo)) }
  test("números negativos y notación científica") {
    assertEq(t("a,b\n-3,1e3").rows.head, Vector(Num(-3), Num(1000)))
  }
  test("solo encabezado: tabla vacía válida") { assertEq(t("a,b\n").size, 0) }
  test("acentos y eñes") { assertEq(t("nombre\nÁlvaro\nñandú").rows.map(_.head), Vector(Str("Álvaro"), Str("ñandú"))) }
  test("error: archivo vacío") { assertTrue(assertLeft(Csv.parse("")).isInstanceOf[CsvError]) }
  test("error: fila con distinto número de columnas informa la línea") {
    val e = assertLeft(Csv.parse("a,b\n1,2\n3\n")).asInstanceOf[CsvError]
    assertEq(e.line, 3)
  }
  test("error: comilla sin cerrar informa línea de inicio") {
    val e = assertLeft(Csv.parse("a\n1\n\"abc")).asInstanceOf[CsvError]
    assertEq(e.line, 3)
  }
  test("error: comilla en campo sin comillas") { assertTrue(Csv.parse("a\nab\"c").isLeft) }
  test("error: texto tras comilla de cierre") { assertTrue(Csv.parse("a\n\"x\"y").isLeft) }
  test("error: encabezado duplicado") { assertTrue(Csv.parse("a,a\n1,2").isLeft) }
  test("error: encabezado con columna vacía") { assertTrue(Csv.parse("a,,b\n1,2,3").isLeft) }
  test("error: archivo inexistente produce IoError") {
    assertTrue(assertLeft(Csv.read("/no/existe.csv")).isInstanceOf[IoError])
  }
  test("render CSV y relectura (ida y vuelta)") {
    val tab = t("a,b\n1,\"x,\"\"y\"\"\"\n,z\n")
    assertEq(t(Csv.render(tab)), tab)
  }
}
