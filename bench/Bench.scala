package datapipe.bench

import datapipe.ast._
import datapipe.parser.QueryParser
import datapipe.runtime._
import datapipe.syntax.Dsl._

import java.io.{File, PrintWriter}

/** Mediciones de rendimiento en tiempo de EJECUCION (las de compilacion estan en experimentos/compile_time).
  * Metodologia: calentamiento de la JVM, luego `reps` mediciones; se reporta mediana y rango intercuartil.
  */
object Bench {

  private def time[A](f: => A): Double = { val t = System.nanoTime(); f; (System.nanoTime() - t) / 1e6 }

  private def median(xs: Seq[Double]): Double = xs.sorted.apply(xs.size / 2)
  private def q1(xs: Seq[Double]): Double     = xs.sorted.apply(xs.size / 4)
  private def q3(xs: Seq[Double]): Double     = xs.sorted.apply((xs.size * 3) / 4)

  private def measure(warm: Int, reps: Int)(f: => Any): (Double, Double, Double) = {
    (0 until warm).foreach(_ => f)
    val xs = (0 until reps).map(_ => time(f))
    (median(xs), q1(xs), q3(xs))
  }

  /** Mide varias variantes de forma INTERCALADA (a, b, c, a, b, c, ...) para que deriva y GC afecten a todas por igual. */
  private def measureInterleaved(warm: Int, reps: Int)(fs: Seq[() => Any]): Seq[(Double, Double, Double)] = {
    (0 until warm).foreach(_ => fs.foreach(_()))
    val xs = Array.fill(fs.size)(Vector.newBuilder[Double])
    (0 until reps).foreach { _ => fs.indices.foreach(i => xs(i) += time(fs(i)())) }
    xs.map(_.result()).map(v => (median(v), q1(v), q3(v))).toSeq
  }

  private def writeCsv(dir: String, name: String, header: String, rows: Seq[String]): Unit = {
    new File(dir).mkdirs()
    val w = new PrintWriter(new File(dir, name), "UTF-8")
    try { w.println(header); rows.foreach(w.println) } finally w.close()
    println(s"  -> $dir/$name")
  }

  /** Expresion con n terminos: a0 + a1 * 2 - a2 / 3 + ... (precedencia mixta). */
  private def bigExpr(n: Int): String =
    (0 until n).map { i =>
      val t = if (i % 3 == 0) s"c${i % 5}" else if (i % 3 == 1) s"c${i % 5} * 2" else s"c${i % 5} / 3"
      t
    }.mkString(" + ")

  private def nested(depth: Int): String = "(" * depth + "1" + ")" * depth

  def synthetic(n: Int): Table = {
    val cols = Vector("id", "edad", "pais", "precio", "activo")
    val paises = Vector[Value](Str("CL"), Str("AR"), Str("PE"), Str("MX"), Str("CO"))
    val rows = Vector.tabulate(n) { i =>
      Vector[Value](Num(i.toDouble), Num((15 + (i * 7) % 60).toDouble), paises(i % 5), Num(1000.0 + (i * 13) % 90000), Bool(i % 2 == 0))
    }
    Table(cols, rows)
  }

  private def csvText(n: Int): String = {
    val sb = new StringBuilder("id,edad,pais,precio,activo\n")
    var i  = 0
    while (i < n) { sb.append(i).append(',').append(15 + (i * 7) % 60).append(',').append(Vector("CL", "AR", "PE", "MX", "CO")(i % 5)).append(',').append(1000 + (i * 13) % 90000).append(',').append(i % 2 == 0).append('\n'); i += 1 }
    sb.toString
  }

  /** Calentamiento global: ejercita todos los caminos medidos para que la JIT los compile antes de medir. */
  private def warmup(): Unit = {
    val query = "filtrar edad > 18 && pais == \"CL\" | transformar precio = precio * 1.15 | seleccionar id, precio | ordenar precio desc | limitar 100"
    val t     = synthetic(20000)
    val src   = bigExpr(1000)
    val txt   = csvText(20000)
    val t0    = System.nanoTime()
    while ((System.nanoTime() - t0) < 8e9) {
      QueryParser.parseExpr(src); Csv.parse(txt); t.consultar(query)
      t.ejecutar { implicit p => filtrar(columna("edad") > 18 && columna("pais") === "CL"); limitar(10) }
    }
  }

  def main(args: Array[String]): Unit = {
    val out = if (args.nonEmpty) args(0) else "resultados"
    println("calentando la JVM (8 s)...")
    warmup()
    println(s"JVM ${System.getProperty("java.version")}, procesadores=${Runtime.getRuntime.availableProcessors}, heap max=${Runtime.getRuntime.maxMemory / 1024 / 1024} MB")

    // ---- 1. Parser: tiempo vs tamaño de la entrada ----
    println("1) Parser (combinadores) vs tamaño de la expresión")
    val rows1 = for (n <- Seq(10, 50, 100, 500, 1000, 2000, 4000)) yield {
      val src = bigExpr(n)
      val (m, a, b) = measure(200, 101)(assert(QueryParser.parseExpr(src).isRight))
      println(f"   n=$n%5d chars=${src.length}%7d  mediana=$m%8.3f ms  [Q1=$a%.3f, Q3=$b%.3f]")
      s"$n,${src.length},$m,$a,$b"
    }
    writeCsv(out, "bench_parser.csv", "terminos,caracteres,mediana_ms,q1_ms,q3_ms", rows1)

    // ---- 2. Anidamiento: profundidad maxima soportada ----
    println("2) Anidamiento de parentesis (riesgo de StackOverflowError)")
    val rows2 = for (d <- Seq(10, 50, 100, 200, 400, 800, 1600, 3200)) yield {
      val r = try { if (QueryParser.parseExpr(nested(d)).isRight) "ok" else "error_sintaxis" } catch { case _: StackOverflowError => "stack_overflow" }
      println(f"   profundidad=$d%5d -> $r")
      s"$d,$r"
    }
    writeCsv(out, "bench_anidamiento.csv", "profundidad,resultado", rows2)

    // ---- 3. Lector CSV ----
    println("3) Lector CSV")
    val rows3 = for (n <- Seq(1000, 10000, 100000, 300000)) yield {
      val txt = csvText(n)
      val (m, _, _) = measure(3, 7)(assert(Csv.parse(txt).isRight))
      val mb = txt.length / 1e6
      println(f"   filas=$n%7d  ${mb}%.2f MB  mediana=$m%9.2f ms  (${mb / (m / 1000)}%.1f MB/s)")
      s"$n,$mb,$m,${mb / (m / 1000)}"
    }
    writeCsv(out, "bench_csv.csv", "filas,mb,mediana_ms,mb_por_s", rows3)

    // ---- 4. Ejecucion del pipeline: DSL (interprete con closures) vs codigo Scala escrito a mano ----
    println("4) Ejecucion: DSL vs Scala manual")
    val query = "filtrar edad > 18 && pais == \"CL\" | transformar precio = precio * 1.15 | seleccionar id, precio | ordenar precio desc | limitar 100"
    val rows4 = for (n <- Seq(1000, 10000, 100000, 300000)) yield {
      System.gc()
      val t = synthetic(n)
      val ast = assertRightP(QueryParser.parsePipeline(query))
      val Seq((dsl, _, _), (full, _, _), (emb, _, _), (hand, _, _)) = measureInterleaved(15, 41)(Seq(
        () => assert(Interpreter.run(ast, t).isRight),
        () => assert(t.consultar(query).isRight), // incluye analisis sintactico
        () => assert(t.ejecutar { implicit p =>
          filtrar(columna("edad") > 18 && columna("pais") === "CL")
          transformar("precio") como (columna("precio") * 1.15)
          seleccionar("id", "precio"); ordenar("precio", asc = false); limitar(100)
        }.isRight),
        () => {
          val kept = t.rows.filter { r =>
            (r(1) match { case Num(e) => e > 18; case _ => false }) && r(2) == Str("CL")
          }
          val mapped = kept.map(r => (r(0), r(3) match { case Num(p) => p * 1.15; case _ => 0.0 }))
          mapped.sortBy(-_._2).take(100)
        }
      ))
      println(f"   n=$n%7d  DSL(AST)=$dsl%8.2f ms  DSL(texto+AST)=$full%8.2f ms  DSL(embebido)=$emb%8.2f ms  manual=$hand%8.2f ms  (DSL/manual=${dsl / hand}%.2fx)")
      s"$n,$dsl,$full,$emb,$hand"
    }
    writeCsv(out, "bench_pipeline.csv", "filas,dsl_ast_ms,dsl_texto_ms,dsl_embebido_ms,manual_ms", rows4)

    // ---- 5. Costo fijo de analizar+compilar un pipeline pequeño (amortizacion) ----
    println("5) Costo fijo de analizar una consulta tipica")
    val (m5, a5, b5) = measure(2000, 2001)(assert(QueryParser.parsePipeline(query).isRight))
    println(f"   parsePipeline: mediana=${m5 * 1000}%.1f us [Q1=${a5 * 1000}%.1f, Q3=${b5 * 1000}%.1f]  (${query.length} caracteres)")
    writeCsv(out, "bench_fijo.csv", "caracteres,mediana_us,q1_us,q3_us", Seq(s"${query.length},${m5 * 1000},${a5 * 1000},${b5 * 1000}"))
  }

  private def assertRightP[E, A](r: Either[E, A]): A = r.fold(e => sys.error(e.toString), identity)
}
