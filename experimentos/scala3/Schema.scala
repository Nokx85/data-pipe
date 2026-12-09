package demo

import scala.compiletime.error

/** "Macro ligera" de Scala 3: `inline` + `inline match` validan el nombre de columna en COMPILACION. */
inline def colValida(inline nombre: String): String =
  inline nombre match
    case "nombre" | "edad" | "pais" | "precio" | "activo" => nombre
    case _ => error("columna inexistente en el esquema: " + nombre)
