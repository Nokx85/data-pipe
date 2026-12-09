package datapipe.testing

import datapipe.ast._
import datapipe.errors._
import datapipe.parser.QueryParser
import datapipe.syntax._
import datapipe.syntax.Dsl._

/** Pruebas de la capa de sintaxis: clases implícitas, type classes y DSL embebido. */
class SyntaxSpec extends Suite {
  private val csvText = "nombre,edad,precio\nAna,25,100\nBeto,17,200\nCarla,40,\n"
  private val tabla   = assertRight(csvText.comoCsv)

  private def pExpr(s: String): Expr = assertRight(QueryParser.parseExpr(s))

  // ---- el AST del DSL embebido coincide con el del DSL textual ----
  test("comparación con literal Int") { assertEq(columna("edad") > 18, pExpr("edad > 18")) }
  test("comparación con literal Double") { assertEq(columna("p") <= 1.5, pExpr("p <= 1.5")) }
  test("igualdad === con texto") { assertEq(columna("pais") === "CL", pExpr("pais == \"CL\"")) }
  test("desigualdad =!=") { assertEq(columna("a") =!= 3, pExpr("a != 3")) }
  test("aritmética entre columnas y literales") {
    assertEq(columna("a") * 2 + columna("b"), pExpr("a * 2 + b"))
  }
  test("literal numérico a la izquierda") { assertEq(1.15 * columna("precio"), pExpr("1.15 * precio")) }
  test("literal entero a la izquierda (ensanchamiento Int → Double)") { assertEq(2 * columna("x"), pExpr("2 * x")) }
  test("&& y || entre expresiones") {
    assertEq((columna("a") > 1) && (columna("b") < 2) || columna("c") === 3, pExpr("a > 1 && b < 2 || c == 3"))
  }
  test("negación y menos unarios") { assertEq(!columna("a"), pExpr("!a")); assertEq(-columna("a"), pExpr("-a")) }
  test("booleano como operando: columna && true") { assertEq(columna("a") && true, pExpr("a && verdadero")) }
  test("funciones incorporadas") {
    assertEq(fn("mayusculas", columna("n")), pExpr("mayusculas(n)"))
  }
  test("precedencia de operadores de Scala: * sobre +, igual que en el DSL textual") {
    assertEq(columna("a") + columna("b") * 2, pExpr("a + b * 2"))
  }
  test("precedencia de Scala: comparación sobre &&") {
    assertEq(columna("a") > 1 && columna("b") > 2, pExpr("a > 1 && b > 2"))
  }
  test("precedencia de Scala: unario ! se aplica solo a la columna, no a la comparación") {
    assertEq(!columna("a") === true, Binary(Eq, Unary(Not, Col("a")), Lit(Bool(true))))
  }

  // ---- readWith / ejecutar ----
  test("readWith sobre archivo real equivale al DSL textual") {
    val a = "datos/clientes.csv" readWith { implicit p =>
      filtrar(columna("edad") > 18)
      transformar("precio") como (columna("precio") * 1.15)
      seleccionar("nombre", "precio")
      ordenar("precio", asc = false)
      limitar(3)
    }
    val b = "datos/clientes.csv".leerCsv.flatMap(_.consultar("filtrar edad > 18 | transformar precio = precio * 1.15 | seleccionar nombre, precio | ordenar precio desc | limitar 3"))
    assertEq(a, b); assertEq(assertRight(a).size, 3)
  }
  test("readWith: archivo inexistente devuelve Left(IoError)") {
    val r = "no_existe.csv" readWith { implicit p => limitar(1) }
    assertTrue(assertLeft(r).isInstanceOf[IoError])
  }
  test("readWith: error semántico se propaga como Left") {
    val r = "datos/clientes.csv" readWith { implicit p => filtrar(columna("zzz") > 1) }
    assertTrue(assertLeft(r).isInstanceOf[UnknownColumn])
  }
  test("readWith: texto() mezcla ambos DSL") {
    val r = "datos/clientes.csv" readWith { implicit p =>
      texto("filtrar edad > 18")
      limitar(2)
    }
    assertEq(assertRight(r).size, 2)
  }
  test("readWith: texto() con sintaxis inválida devuelve Left(SyntaxError)") {
    val r = "datos/clientes.csv" readWith { implicit p => texto("filtrar >") }
    assertTrue(assertLeft(r).isInstanceOf[SyntaxError])
  }
  test("readWith sin comandos devuelve la tabla completa") {
    val r = "datos/clientes.csv" readWith { _ => () }
    assertEq(assertRight(r).size, 30)
  }
  test("ejecutar sobre una tabla en memoria") {
    val r = tabla.ejecutar { implicit p => filtrar(columna("edad") >= 25); contar() }
    assertEq(assertRight(r).rows.head.head, Num(2))
  }
  test("comoExpr / comoPipeline: extensiones de String") {
    assertEq("a + 1".comoExpr, Right(Binary(Add, Col("a"), Lit(Num(1)))))
    assertTrue("limitar".comoPipeline.isLeft)
  }
  test("consultar: extensión de Table") {
    assertEq(assertRight(tabla.consultar("limitar 1")).size, 1)
  }
  test("minimo / maximo / sumar / promedio vía DSL embebido") {
    val r = tabla.ejecutar { implicit p => sumar("edad") }
    assertEq(assertRight(r).rows.head.head, Num(82))
  }

  // ---- type classes ----
  test("Decoder[Int] extrae columna de enteros") {
    assertEq(assertRight(tabla.valores[Int]("edad")), Vector(25, 17, 40))
  }
  test("Decoder[Double] y Decoder[String]") {
    assertEq(assertRight(tabla.valores[String]("nombre")), Vector("Ana", "Beto", "Carla"))
    assertEq(assertRight(tabla.valores[Double]("edad")), Vector(25.0, 17.0, 40.0))
  }
  test("Decoder[Option[Double]] acepta nulos (instancia derivada)") {
    assertEq(assertRight(tabla.valores[Option[Double]]("precio")), Vector(Some(100.0), Some(200.0), None))
  }
  test("Decoder falla con DecodeError indicando fila y tipo") {
    assertLeft(tabla.valores[Double]("precio")) match {
      case DecodeError("precio", 3, "número", Nulo) => ()
      case other => throw new AssertionError("error inesperado: " + other)
    }
  }
  test("Decoder[Int] rechaza decimales") {
    val t = assertRight("a\n1.5".comoCsv)
    assertTrue(t.valores[Int]("a").isLeft)
  }
  test("valores: columna inexistente sugiere nombre") {
    assertTrue(assertLeft(tabla.valores[Int]("edda")).isInstanceOf[UnknownColumn])
  }
  test("ToExpr: instancias disponibles para Int, Long, Double, String, Boolean") {
    assertEq(ToExpr[Int].toExpr(1), Lit(Num(1))); assertEq(ToExpr[Long].toExpr(2L), Lit(Num(2)))
    assertEq(ToExpr[Double].toExpr(0.5), Lit(Num(0.5))); assertEq(ToExpr[String].toExpr("x"), Lit(Str("x")))
    assertEq(ToExpr[Boolean].toExpr(true), Lit(Bool(true)))
  }
  test("ToExpr: una instancia propia extiende el DSL sin tocar el código existente") {
    implicit val lista: ToExpr[List[Int]] = xs => Call("lista", xs.map(x => Lit(Num(x.toDouble))))
    assertEq(columna("a") === List(1, 2), Binary(Eq, Col("a"), Call("lista", List(Lit(Num(1)), Lit(Num(2))))))
  }
}
