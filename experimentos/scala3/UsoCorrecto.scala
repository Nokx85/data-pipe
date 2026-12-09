package demo

// Extension methods (sucesor de las clases implicitas) + given/using (sucesor de los implicit params)
trait ToLit[A]:
  def lit(a: A): String
given ToLit[Int]    = a => a.toString
given ToLit[String] = a => "\"" + a + "\""

extension (col: String)
  def >[A](o: A)(using t: ToLit[A]): String = s"($col > ${t.lit(o)})"

@main def usoCorrecto(): Unit =
  println(colValida("edad") > 18)
  println(colValida("pais") > "CL")
