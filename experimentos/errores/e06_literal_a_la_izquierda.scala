// E06: literales a la izquierda: con Boolean no hay vista aplicable (error);
//      con String compila silenciosamente como CONCATENACION de texto (trampa).
import datapipe.syntax.Dsl._

object E06 {
  val t: String = "edad: " + columna("edad")   // compila: String.+(Any)
  val y = true && columna("activo")             // no compila
}
