package datapipe.testing

import datapipe.ast._
import datapipe.errors._
import datapipe.runtime._
import datapipe.syntax.Dsl._

/** Semántica: evaluador de expresiones e intérprete de comandos. */
class PipelineSpec extends Suite {
  private val csv =
    """nombre,edad,pais,precio
      |Ana,25,CL,100
      |Beto,17,AR,200
      |Carla,40,CL,
      |Diego,31,PE,50
      |Eva,25,CL,300
      |""".stripMargin
  private val tabla = assertRight(Csv.parse(csv))
  private def q(s: String) = tabla.consultar(s)
  private def col(t: Table, c: String) = t.rows.map(_(t.index(c).get))
  private def err(s: String) = assertLeft(q(s))

  // ---- expresiones ----
  test("aritmética básica") {
    assertEq(col(assertRight(q("transformar x = 2 + 3 * 4 - 1 | seleccionar x | limitar 1")), "x"), Vector[Value](Num(13)))
  }
  test("división y módulo") {
    assertEq(col(assertRight(q("transformar x = 7 / 2 | transformar y = 7 % 4 | seleccionar x, y | limitar 1")), "y"), Vector[Value](Num(3)))
  }
  test("concatenación de textos con +") {
    assertEq(col(assertRight(q("transformar s = nombre + \"!\" | limitar 1")), "s"), Vector[Value](Str("Ana!")))
  }
  test("nulo se propaga en aritmética") {
    assertEq(col(assertRight(q("transformar x = precio * 2")), "x")(2), Nulo)
  }
  test("comparaciones con nulo son falsas (la fila se descarta)") {
    assertEq(assertRight(q("filtrar precio > 0")).size, 4)
    assertEq(assertRight(q("filtrar precio <= 1000")).size, 4)
  }
  test("igualdad entre tipos distintos es falsa, desigualdad verdadera") {
    assertEq(assertRight(q("filtrar edad == \"25\"")).size, 0)
    assertEq(assertRight(q("filtrar edad != \"25\"")).size, 5)
  }
  test("&& y || con cortocircuito de errores de tipo no evaluados") {
    assertEq(assertRight(q("filtrar edad > 18 && pais == \"CL\"")).size, 3)
    assertEq(assertRight(q("filtrar edad < 18 || pais == \"PE\"")).size, 2)
  }
  test("negación") { assertEq(assertRight(q("filtrar !(pais == \"CL\")")).size, 2) }
  test("funciones: mayusculas, largo, contiene, redondear, abs, esnulo") {
    val r = assertRight(q("transformar a = mayusculas(nombre) | transformar b = largo(nombre) | transformar c = contiene(nombre, \"e\") | transformar d = redondear(2.567, 1) | transformar e = abs(-4) | transformar f = esnulo(precio) | limitar 1"))
    assertEq(r.rows.head.takeRight(6), Vector[Value](Str("ANA"), Num(3), Bool(false), Num(2.6), Num(4), Bool(false)))
  }
  test("esnulo detecta celdas vacías") { assertEq(assertRight(q("filtrar esnulo(precio)")).size, 1) }

  // ---- comandos ----
  test("filtrar") { assertEq(col(assertRight(q("filtrar edad >= 31")), "nombre"), Vector[Value](Str("Carla"), Str("Diego"))) }
  test("transformar crea columna nueva") { assertEq(assertRight(q("transformar iva = precio * 0.19")).columns.last, "iva") }
  test("transformar sobrescribe columna existente") {
    val r = assertRight(q("transformar precio = precio + 1"))
    assertEq(r.columns, tabla.columns); assertEq(col(r, "precio").head, Num(101))
  }
  test("seleccionar reordena columnas") { assertEq(assertRight(q("seleccionar precio, nombre")).columns, Vector("precio", "nombre")) }
  test("ordenar ascendente por número") {
    assertEq(col(assertRight(q("ordenar edad")), "edad").take(2), Vector[Value](Num(17), Num(25)))
  }
  test("ordenar es estable (empates conservan orden original)") {
    assertEq(col(assertRight(q("ordenar edad | filtrar edad == 25")), "nombre"), Vector[Value](Str("Ana"), Str("Eva")))
  }
  test("ordenar descendente deja nulos al final") {
    assertEq(col(assertRight(q("ordenar precio desc")), "precio"), Vector[Value](Num(300), Num(200), Num(100), Num(50), Nulo))
  }
  test("ordenar ascendente deja nulos al final") {
    assertEq(col(assertRight(q("ordenar precio")), "precio").last, Nulo)
  }
  test("ordenar por texto") { assertEq(col(assertRight(q("ordenar nombre desc")), "nombre").head, Str("Eva")) }
  test("limitar: 0, menor y mayor que el tamaño") {
    assertEq(assertRight(q("limitar 0")).size, 0); assertEq(assertRight(q("limitar 2")).size, 2); assertEq(assertRight(q("limitar 99")).size, 5)
  }
  test("resumir contar() cuenta filas") { assertEq(assertRight(q("resumir contar()")).rows, Vector(Vector[Value](Num(5)))) }
  test("resumir contar(col) ignora nulos") { assertEq(assertRight(q("resumir contar(precio)")).rows, Vector(Vector[Value](Num(4)))) }
  test("resumir sumar / promedio / minimo / maximo") {
    assertEq(assertRight(q("resumir sumar(precio)")).rows.head.head, Num(650))
    assertEq(assertRight(q("resumir promedio(precio)")).rows.head.head, Num(162.5))
    assertEq(assertRight(q("resumir minimo(precio)")).rows.head.head, Num(50))
    assertEq(assertRight(q("resumir maximo(nombre)")).rows.head.head, Str("Eva"))
  }
  test("promedio de tabla vacía es nulo") { assertEq(assertRight(q("filtrar edad > 99 | resumir promedio(precio)")).rows.head.head, Nulo) }
  test("tabla vacía soporta todos los comandos") {
    assertEq(assertRight(q("filtrar edad > 99 | transformar x = edad + 1 | ordenar x | limitar 3 | seleccionar x")).size, 0)
  }
  test("composición de varios comandos") {
    val r = assertRight(q("filtrar pais == \"CL\" | transformar neto = precio * 0.9 | ordenar neto desc | seleccionar nombre, neto | limitar 1"))
    assertEq(r.rows.head, Vector[Value](Str("Eva"), Num(270)))
  }

  // ---- errores semánticos ----
  test("columna inexistente sugiere la más parecida") {
    err("filtrar edda > 1") match {
      case UnknownColumn("edda", _, Some("edad")) => ()
      case other => throw new AssertionError("error inesperado: " + other)
    }
  }
  test("columna inexistente se detecta incluso con tabla vacía") {
    assertTrue(assertLeft(tabla.copy(rows = Vector.empty).consultar("filtrar zzz > 1")).isInstanceOf[UnknownColumn])
  }
  test("función desconocida sugiere nombre") {
    assertTrue(err("transformar x = mayuscula(nombre)").isInstanceOf[UnknownFunction])
  }
  test("aridad incorrecta") { assertTrue(err("transformar x = largo(nombre, 1)").isInstanceOf[WrongArity]) }
  test("tipos incompatibles en +") { assertTrue(err("transformar x = edad + nombre").isInstanceOf[TypeMismatch]) }
  test("comparar número con texto con < es error de tipos") { assertTrue(err("filtrar edad < nombre").isInstanceOf[TypeMismatch]) }
  test("división por cero") { assertEq(err("transformar x = edad / 0"), DivisionByZero) }
  test("módulo por cero") { assertEq(err("transformar x = edad % 0"), DivisionByZero) }
  test("filtrar con condición no booleana") { assertTrue(err("filtrar edad").isInstanceOf[NotBoolean]) }
  test("&& con operando no booleano") { assertTrue(err("filtrar edad && verdadero").isInstanceOf[TypeMismatch]) }
  test("sumar sobre texto es error de tipos") { assertTrue(err("resumir sumar(nombre)").isInstanceOf[TypeMismatch]) }
  test("seleccionar columna inexistente") { assertTrue(err("seleccionar nombre, nada").isInstanceOf[UnknownColumn]) }
  test("ordenar por columna inexistente") { assertTrue(err("ordenar nada").isInstanceOf[UnknownColumn]) }
  test("error de sintaxis se envuelve como SyntaxError") { assertTrue(err("filtrar").isInstanceOf[SyntaxError]) }
  test("todos los mensajes de error son legibles y no vacíos") {
    for (s <- List("filtrar edda > 1", "filtrar edad", "transformar x = edad / 0", "filtrar"))
      assertTrue(err(s).message.nonEmpty)
  }
}
