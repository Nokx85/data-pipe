package datapipe.runtime

import datapipe.ast._
import datapipe.errors._

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer
import scala.util.control.NonFatal

/** Tabla inmutable: nombres de columna y filas de valores. */
final case class Table(columns: Vector[String], rows: Vector[Vector[Value]]) {
  def index(name: String): Option[Int] = columns.indexOf(name) match {
    case -1 => None
    case k  => Some(k)
  }

  def size: Int = rows.size

  /** Formato de pantalla: los decimales se muestran con hasta 4 cifras (no altera los datos). */
  private def display(v: Value): String = v match {
    case Num(d) if d != d.floor && !d.isInfinite && !d.isNaN =>
      BigDecimal(d).setScale(4, BigDecimal.RoundingMode.HALF_UP).bigDecimal.stripTrailingZeros.toPlainString
    case other => Value.render(other)
  }

  /** Representacion ASCII (numeros a la derecha, texto a la izquierda). */
  def render(maxRows: Int = 50): String = {
    val shown = rows.take(maxRows)
    val cells = shown.map(_.map(display))
    val widths = columns.indices.map { c =>
      (columns(c).length +: cells.map(_(c).length)).max
    }
    val sep = widths.map(w => "-" * (w + 2)).mkString("+", "+", "+")
    def line(parts: Seq[String], numeric: Seq[Boolean]): String =
      parts.indices
        .map { c =>
          val p = parts(c)
          " " + (if (numeric(c)) " " * (widths(c) - p.length) + p else p + " " * (widths(c) - p.length)) + " "
        }
        .mkString("|", "|", "|")
    val left = Seq.fill(columns.size)(false)
    val sb   = new StringBuilder
    sb.append(sep).append('\n').append(line(columns, left)).append('\n').append(sep).append('\n')
    shown.zip(cells).foreach { case (row, cs) =>
      sb.append(line(cs, row.map(_.isInstanceOf[Num]))).append('\n')
    }
    sb.append(sep)
    if (rows.size > maxRows) sb.append(s"\n... (${rows.size - maxRows} filas más)")
    sb.append(s"\n${rows.size} fila(s)")
    sb.toString
  }
}

/** Lector CSV (subconjunto de RFC 4180) con inferencia de tipos por celda. */
object Csv {

  private val numberRe = "^-?\\d+(\\.\\d+)?([eE][+-]?\\d+)?$".r

  private def infer(text: String, quoted: Boolean): Value =
    if (quoted) Str(text)
    else {
      val t = text.trim
      if (t.isEmpty) Nulo
      else if (t.equalsIgnoreCase("true") || t.equalsIgnoreCase("verdadero")) Bool(true)
      else if (t.equalsIgnoreCase("false") || t.equalsIgnoreCase("falso")) Bool(false)
      else if (numberRe.pattern.matcher(t).matches()) Num(t.toDouble)
      else Str(text)
    }

  private final case class Rec(line: Int, fields: Vector[(String, Boolean)])

  /** Separa el texto en registros; cada campo lleva la marca "venia entre comillas". */
  private def records(text: String): Either[CsvError, Vector[Rec]] = {
    val out   = ArrayBuffer.empty[Rec]
    val n     = text.length
    var i     = 0
    var line  = 1
    var error = Option.empty[CsvError]

    /** Lee un campo en la posicion actual y lo agrega a `fields`. */
    def readField(fields: ArrayBuffer[(String, Boolean)]): Unit = {
      if (i < n && text.charAt(i) == '"') {
        val startLine = line
        val sb        = new StringBuilder
        var closed    = false
        i += 1
        while (i < n && !closed) {
          val ch = text.charAt(i)
          if (ch == '"') {
            if (i + 1 < n && text.charAt(i + 1) == '"') { sb.append('"'); i += 2 }
            else { closed = true; i += 1 }
          } else {
            if (ch == '\n') line += 1
            sb.append(ch); i += 1
          }
        }
        if (!closed) error = Some(CsvError(startLine, "comilla sin cerrar"))
        else if (i < n && text.charAt(i) != ',' && text.charAt(i) != '\n' && text.charAt(i) != '\r')
          error = Some(CsvError(line, "carácter inesperado después de la comilla de cierre"))
        else fields += ((sb.toString, true))
      } else {
        val sb = new StringBuilder
        while (i < n && text.charAt(i) != ',' && text.charAt(i) != '\n' && text.charAt(i) != '\r' && error.isEmpty) {
          if (text.charAt(i) == '"') error = Some(CsvError(line, "comilla inesperada en un campo sin comillas"))
          sb.append(text.charAt(i)); i += 1
        }
        if (error.isEmpty) fields += ((sb.toString, false))
      }
    }

    while (i < n && error.isEmpty) {
      val recLine = line
      val fields  = ArrayBuffer.empty[(String, Boolean)]
      var more    = true
      while (more && error.isEmpty) {
        readField(fields)
        if (error.isEmpty) {
          if (i >= n) more = false
          else
            text.charAt(i) match {
              case ',' => i += 1 // siempre sigue otro campo (posiblemente vacio)
              case '\r' =>
                i += 1
                if (i < n && text.charAt(i) == '\n') i += 1
                line += 1; more = false
              case _ => // '\n'
                i += 1; line += 1; more = false
            }
        }
      }
      val blank = fields.size == 1 && fields.head._1.isEmpty && !fields.head._2
      if (error.isEmpty && !blank) out += Rec(recLine, fields.toVector)
    }
    error.toLeft(out.toVector)
  }

  def parse(text0: String): Either[DslError, Table] = {
    val text = if (text0.startsWith("\uFEFF")) text0.substring(1) else text0
    records(text).flatMap { recs =>
      if (recs.isEmpty) Left(CsvError(1, "el archivo está vacío (se requiere una fila de encabezado)"))
      else {
        val header = recs.head.fields.map(_._1.trim)
        val dup    = header.diff(header.distinct).headOption
        if (header.exists(_.isEmpty)) Left(CsvError(recs.head.line, "encabezado con nombre de columna vacío"))
        else if (dup.isDefined) Left(CsvError(recs.head.line, s"columna duplicada en el encabezado: '${dup.get}'"))
        else {
          val bad = recs.tail.find(_.fields.size != header.size)
          bad match {
            case Some(r) =>
              Left(CsvError(r.line, s"se esperaban ${header.size} columnas pero hay ${r.fields.size}"))
            case None =>
              Right(Table(header, recs.tail.map(r => r.fields.map { case (t, q) => infer(t, q) })))
          }
        }
      }
    }
  }

  def read(path: String): Either[DslError, Table] =
    try parse(new String(Files.readAllBytes(Paths.get(path)), StandardCharsets.UTF_8))
    catch { case NonFatal(e) => Left(IoError(path, Option(e.getMessage).getOrElse(e.getClass.getSimpleName))) }

  /** Serializa una tabla a CSV. */
  def render(t: Table): String = {
    def esc(s: String) = if (s.exists(c => c == ',' || c == '"' || c == '\n')) "\"" + s.replace("\"", "\"\"") + "\"" else s
    (t.columns.map(esc) +: t.rows.map(_.map {
      case Nulo => ""
      case v    => esc(Value.render(v))
    })).map(_.mkString(",")).mkString("\n")
  }
}
