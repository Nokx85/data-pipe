package datapipe

import datapipe.errors._
import datapipe.parser.QueryParser
import datapipe.runtime._
import datapipe.syntax.Dsl._
import datapipe.viz.AstDot

object Main {

  private def titulo(s: String): Unit = println("\n=== " + s + " ===")

  private def mostrar(r: Either[DslError, Table]): Unit = r match {
    case Right(t) => println(t.render(12))
    case Left(e)  => println("ERROR: " + e.message)
  }

  def demo(csv: String): Unit = {
    titulo("1. DSL embebido: clases implícitas + type classes (readWith)")
    println(
      """csv readWith { implicit p =>
        |  filtrar(columna("edad") > 18 && columna("pais") === "CL")
        |  transformar("precio") como (columna("precio") * 1.15)
        |  seleccionar("nombre", "edad", "precio")
        |  ordenar("precio", asc = false)
        |  limitar(5)
        |}""".stripMargin
    )
    mostrar(csv readWith { implicit p =>
      filtrar(columna("edad") > 18 && columna("pais") === "CL")
      transformar("precio") como (columna("precio") * 1.15)
      seleccionar("nombre", "edad", "precio")
      ordenar("precio", asc = false)
      limitar(5)
    })

    titulo("2. DSL textual: parser con combinadores")
    val q = "filtrar edad > 18 && pais == \"CL\" | transformar precio = precio * 1.15 | seleccionar nombre, edad, precio | ordenar precio desc | limitar 5"
    println(q)
    mostrar(csv.leerCsv.flatMap(_.consultar(q)))

    titulo("3. Ambos DSL generan el mismo AST")
    val a = QueryParser.parseExpr("edad > 18 && pais == \"CL\"")
    val b = Right(columna("edad") > 18 && columna("pais") === "CL")
    println("textual : " + a)
    println("embebido: " + b)
    println("iguales : " + (a.toOption == b.toOption))

    titulo("4. Agregación")
    mostrar(csv.leerCsv.flatMap(_.consultar("filtrar activo == verdadero | resumir promedio(precio)")))

    titulo("5. Errores con posición (sintaxis)")
    for (bad <- List("filtrar edad >", "filtrar edad > 18 limitar 5", "transformar x == 1", "seleccionar a,, b"))
      println(bad + "\n" + QueryParser.parsePipeline(bad).left.map(_.pretty).swap.getOrElse("(sin error)") + "\n")

    titulo("6. Errores semánticos")
    for (bad <- List("filtrar edda > 18", "filtrar edad + \"x\" > 1", "transformar y = mayusculs(nombre)", "filtrar edad", "transformar z = precio / 0"))
      println(bad + "\n  -> " + csv.leerCsv.flatMap(_.consultar(bad)).fold(_.message, _ => "(sin error)"))

    titulo("7. Type class Decoder: columnas con tipo estático")
    println("valores[Int](\"edad\")     = " + csv.leerCsv.flatMap(_.valores[Int]("edad")).map(_.take(5)))
    println("valores[String](\"edad\")  = " + csv.leerCsv.flatMap(_.valores[String]("edad")).fold(_.message, _ => "ok"))
    println("valores[Option[Double]](\"precio\") = " + csv.leerCsv.flatMap(_.valores[Option[Double]]("precio")).map(_.take(4)))
  }

  def main(args: Array[String]): Unit = args.toList match {
    case Nil                  => demo("datos/clientes.csv")
    case "--dot" :: src :: Nil =>
      QueryParser.parsePipeline(src) match {
        case Right(p) => println(AstDot.pipeline(p))
        case Left(e)  => System.err.println(e.pretty); sys.exit(1)
      }
    case "--dot-expr" :: src :: Nil =>
      QueryParser.parseExpr(src) match {
        case Right(e) => println(AstDot.expr(e))
        case Left(e)  => System.err.println(e.pretty); sys.exit(1)
      }
    case file :: query :: Nil =>
      Csv.read(file).flatMap(t => QueryParser.parsePipeline(query).left.map(SyntaxError).flatMap(Interpreter.run(_, t))) match {
        case Right(t) => println(t.render())
        case Left(e)  => System.err.println("ERROR: " + e.message); sys.exit(1)
      }
    case _ =>
      System.err.println("uso: datapipe [<archivo.csv> \"<pipeline>\" | --dot \"<pipeline>\" | --dot-expr \"<expr>\"]"); sys.exit(2)
  }
}
