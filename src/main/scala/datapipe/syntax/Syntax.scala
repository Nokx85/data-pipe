package datapipe.syntax

import datapipe.ast._
import datapipe.errors._
import datapipe.parser.QueryParser
import datapipe.runtime._

import scala.collection.mutable.ListBuffer

// =====================================================================================
//  Clases de tipo (type classes): sobrecarga segura y extensible
// =====================================================================================

/** "Se puede convertir un A en una expresion del DSL". Reemplaza a una conversion implicita
  * irrestricta `Any => Expr`: solo los tipos con instancia en el alcance implicito compilan.
  */
trait ToExpr[A] { def toExpr(a: A): Expr }

object ToExpr {
  def apply[A](implicit ev: ToExpr[A]): ToExpr[A] = ev

  implicit val intToExpr: ToExpr[Int]         = a => Lit(Num(a.toDouble))
  implicit val longToExpr: ToExpr[Long]       = a => Lit(Num(a.toDouble))
  implicit val doubleToExpr: ToExpr[Double]   = a => Lit(Num(a))
  implicit val stringToExpr: ToExpr[String]   = a => Lit(Str(a))
  implicit val boolToExpr: ToExpr[Boolean]    = a => Lit(Bool(a))
  implicit def exprToExpr[E <: Expr]: ToExpr[E] = a => a
}

/** "Se puede leer un A desde una celda". Permite extraer columnas tipadas de una Table. */
trait Decoder[A] {
  def typeName: String
  def decode(v: Value): Option[A]
}

object Decoder {
  implicit val doubleDecoder: Decoder[Double] = new Decoder[Double] {
    val typeName = "número"
    def decode(v: Value): Option[Double] = v match { case Num(d) => Some(d); case _ => None }
  }
  implicit val intDecoder: Decoder[Int] = new Decoder[Int] {
    val typeName = "entero"
    def decode(v: Value): Option[Int] = v match {
      case Num(d) if d == d.floor && d >= Int.MinValue && d <= Int.MaxValue => Some(d.toInt)
      case _                                                                  => None
    }
  }
  implicit val stringDecoder: Decoder[String] = new Decoder[String] {
    val typeName = "texto"
    def decode(v: Value): Option[String] = v match { case Str(s) => Some(s); case _ => None }
  }
  implicit val boolDecoder: Decoder[Boolean] = new Decoder[Boolean] {
    val typeName = "booleano"
    def decode(v: Value): Option[Boolean] = v match { case Bool(b) => Some(b); case _ => None }
  }

  /** Instancia derivada: Option[A] acepta Nulo (composicion de clases de tipo). */
  implicit def optionDecoder[A](implicit d: Decoder[A]): Decoder[Option[A]] = new Decoder[Option[A]] {
    val typeName = "opcional de " + d.typeName
    def decode(v: Value): Option[Option[A]] = v match {
      case Nulo => Some(None)
      case other => d.decode(other).map(Some(_))
    }
  }
}

// =====================================================================================
//  Constructor de tuberias (el "parser" implicito que se pasa al bloque readWith)
// =====================================================================================

final class PipelineBuilder {
  private val buf = ListBuffer.empty[Command]
  def add(c: Command): Unit = buf += c
  def build: Pipeline        = Pipeline(buf.toList)
}

/** Resultado parcial de `transformar("col")`; se completa con `como(...)`. */
final class TransformarPendiente(name: String, pb: PipelineBuilder) {
  def como[B](e: B)(implicit t: ToExpr[B]): Unit = pb.add(Derive(name, t.toExpr(e)))
}

// =====================================================================================
//  Extensiones sintacticas (clases implicitas y metodos de extension)
// =====================================================================================

/** Importando `datapipe.syntax.Dsl._` se activa todo el azucar sintactico del DSL embebido. */
object Dsl {

  // ---- operadores sobre Expr: el AST permanece "puro", la sintaxis vive aqui ----
  implicit class ExprOps(val e: Expr) extends AnyVal {
    def +[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Add, e, t.toExpr(o))
    def -[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Sub, e, t.toExpr(o))
    def *[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Mul, e, t.toExpr(o))
    def /[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Div, e, t.toExpr(o))
    def %[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Mod, e, t.toExpr(o))
    def <[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Lt, e, t.toExpr(o))
    def <=[B](o: B)(implicit t: ToExpr[B]): Expr  = Binary(Le, e, t.toExpr(o))
    def >[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Gt, e, t.toExpr(o))
    def >=[B](o: B)(implicit t: ToExpr[B]): Expr  = Binary(Ge, e, t.toExpr(o))
    /** `==` y `!=` no se pueden sobrecargar con otro tipo de retorno (son finales en Any): se usan `===` y `=!=`. */
    def ===[B](o: B)(implicit t: ToExpr[B]): Expr = Binary(Eq, e, t.toExpr(o))
    def =!=[B](o: B)(implicit t: ToExpr[B]): Expr = Binary(Neq, e, t.toExpr(o))
    def &&[B](o: B)(implicit t: ToExpr[B]): Expr  = Binary(And, e, t.toExpr(o))
    def ||[B](o: B)(implicit t: ToExpr[B]): Expr  = Binary(Or, e, t.toExpr(o))
    def unary_! : Expr                            = Unary(Not, e)
    def unary_- : Expr                            = Unary(Neg, e)
  }

  /** Literal numerico a la izquierda: `1.15 * columna("precio")`. */
  implicit class NumLeftOps(val n: Double) extends AnyVal {
    def +(o: Expr): Expr = Binary(Add, Lit(Num(n)), o)
    def -(o: Expr): Expr = Binary(Sub, Lit(Num(n)), o)
    def *(o: Expr): Expr = Binary(Mul, Lit(Num(n)), o)
    def /(o: Expr): Expr = Binary(Div, Lit(Num(n)), o)
  }

  /** Funcion incorporada: `fn("mayusculas", columna("nombre"))`. */
  def fn(name: String, args: Expr*): Expr = Call(name, args.toList)

  def columna(nombre: String): Col = Col(nombre)

  // ---- comandos: funciones "libres" que reciben el PipelineBuilder de forma implicita ----
  def filtrar(cond: Expr)(implicit pb: PipelineBuilder): Unit               = pb.add(Filter(cond))
  def transformar(nombre: String)(implicit pb: PipelineBuilder): TransformarPendiente =
    new TransformarPendiente(nombre, pb)
  def seleccionar(cols: String*)(implicit pb: PipelineBuilder): Unit        = pb.add(Select(cols.toList))
  def ordenar(col: String, asc: Boolean = true)(implicit pb: PipelineBuilder): Unit = pb.add(Sort(col, asc))
  def limitar(n: Int)(implicit pb: PipelineBuilder): Unit                   = pb.add(Limit(n))
  def contar()(implicit pb: PipelineBuilder): Unit                          = pb.add(Summarize(Contar, None))
  def sumar(col: String)(implicit pb: PipelineBuilder): Unit                = pb.add(Summarize(Sumar, Some(col)))
  def promedio(col: String)(implicit pb: PipelineBuilder): Unit             = pb.add(Summarize(Promedio, Some(col)))
  def minimo(col: String)(implicit pb: PipelineBuilder): Unit               = pb.add(Summarize(Minimo, Some(col)))
  def maximo(col: String)(implicit pb: PipelineBuilder): Unit               = pb.add(Summarize(Maximo, Some(col)))

  /** Puente entre ambos DSL: inyecta comandos escritos en el DSL textual (analizados con combinadores). */
  def texto(src: String)(implicit pb: PipelineBuilder): Unit =
    QueryParser.parsePipeline(src) match {
      case Right(p)  => p.commands.foreach(pb.add)
      case Left(err) => throw DslException(SyntaxError(err))
    }

  // ---- extensiones sobre String ----
  implicit class PathOps(val path: String) extends AnyVal {

    /** `"datos.csv" readWith { implicit p => filtrar(...); ... }` */
    def readWith(block: PipelineBuilder => Unit): Either[DslError, Table] = {
      val pb = new PipelineBuilder
      try {
        block(pb)
        Csv.read(path).flatMap(t => Interpreter.run(pb.build, t))
      } catch { case DslException(e) => Left(e) }
    }

    def leerCsv: Either[DslError, Table] = Csv.read(path)
  }

  implicit class TextoOps(val src: String) extends AnyVal {
    def comoExpr: Either[DslError, Expr] =
      QueryParser.parseExpr(src).left.map(SyntaxError)
    def comoPipeline: Either[DslError, Pipeline] =
      QueryParser.parsePipeline(src).left.map(SyntaxError)
    /** Interpreta el texto como CSV (util en pruebas y demos). */
    def comoCsv: Either[DslError, Table] = Csv.parse(src)
  }

  // ---- extensiones sobre Table ----
  implicit class TableOps(val t: Table) extends AnyVal {

    /** `tabla consultar "filtrar edad > 18 | limitar 3"` */
    def consultar(src: String): Either[DslError, Table] =
      QueryParser.parsePipeline(src).left.map(SyntaxError).flatMap(Interpreter.run(_, t))

    def ejecutar(block: PipelineBuilder => Unit): Either[DslError, Table] = {
      val pb = new PipelineBuilder
      try { block(pb); Interpreter.run(pb.build, t) }
      catch { case DslException(e) => Left(e) }
    }

    /** Extrae una columna con tipo estatico, gracias a la clase de tipo `Decoder`. */
    def valores[A](col: String)(implicit d: Decoder[A]): Either[DslError, Vector[A]] =
      t.index(col) match {
        case None => Left(UnknownColumn(col, t.columns, Evaluator.suggest(col, t.columns)))
        case Some(k) =>
          val out = Vector.newBuilder[A]
          var i   = 0
          while (i < t.rows.size) {
            val v = t.rows(i)(k)
            d.decode(v) match {
              case Some(a) => out += a
              case None    => return Left(DecodeError(col, i + 1, d.typeName, v))
            }
            i += 1
          }
          Right(out.result())
      }
  }
}
