// E03: dos clases implicitas que agregan el mismo metodo a String producen ambiguedad.
object A { implicit class LectorA(val s: String) { def leer: String = "A:" + s } }
object B { implicit class LectorB(val s: String) { def leer: String = "B:" + s } }

object E03 {
  import A._
  import B._
  val x = "datos.csv".leer
}
