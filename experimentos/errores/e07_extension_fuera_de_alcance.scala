// E07: los metodos de extension son LEXICOS: sin importar la clase implicita, el operador no existe.
import datapipe.syntax.Dsl.columna

object E07 {
  val x = columna("edad") > 18
}
