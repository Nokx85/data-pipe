package datapipe.testing

/** Ejecuta todas las suites e imprime un resumen; termina con código != 0 si algo falla. */
object RunAll {
  def main(args: Array[String]): Unit = {
    val suites: List[Suite] =
      List(new CombinatorsSpec, new ParserSpec, new RoundTripSpec, new CsvSpec, new PipelineSpec, new SyntaxSpec)
    val t0      = System.nanoTime()
    var total   = 0
    var failed  = List.empty[Result]
    for (s <- suites) {
      val rs = s.run()
      val ok = rs.count(_.error.isEmpty)
      total += rs.size
      failed = failed ++ rs.filter(_.error.isDefined)
      println(f"${s.suiteName}%-16s $ok%3d/${rs.size}%-3d ${if (ok == rs.size) "OK" else "FALLOS"}")
      rs.foreach(r => r.error.foreach(e => println(s"  ✗ ${r.name}\n    $e")))
    }
    val ms = (System.nanoTime() - t0) / 1000000
    println(s"\nTotal: ${total - failed.size}/$total pruebas exitosas en $ms ms")
    if (failed.nonEmpty) sys.exit(1)
  }
}
