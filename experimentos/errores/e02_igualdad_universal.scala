// E02: `==` no se puede sobrecargar con otro tipo de retorno (es final en Any y devuelve Boolean).
import datapipe.syntax.{Dsl, PipelineBuilder}
import datapipe.syntax.Dsl._

object E02 {
  implicit val pb: PipelineBuilder = new PipelineBuilder
  filtrar(columna("edad") == 18)
}
