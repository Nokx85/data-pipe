package demo

trait ToLit2[A]:
  def lit(a: A): String
given ToLit2[Int] = a => a.toString

extension (col: String)
  def >>[A](o: A)(using t: ToLit2[A]): String = s"($col > ${t.lit(o)})"

@main def usoSinInstancia(): Unit =
  println("edad" >> List(1, 2))
