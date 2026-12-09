package datapipe.ast

/** Valores dinamicos que pueden contener las celdas de una tabla. */
sealed trait Value { def typeName: String }
final case class Num(v: Double) extends Value { val typeName = "número" }
final case class Str(v: String) extends Value { val typeName = "texto" }
final case class Bool(v: Boolean) extends Value { val typeName = "booleano" }
case object Nulo extends Value { val typeName = "nulo" }

object Value {
  private def rank(v: Value): Int = v match {
    case Bool(_) => 0
    case Num(_)  => 1
    case Str(_)  => 2
    case Nulo    => 3
  }

  /** Orden total determinista: por tipo (booleano < número < texto < nulo) y luego por valor. */
  def compare(a: Value, b: Value): Int = (a, b) match {
    case (Num(x), Num(y))   => java.lang.Double.compare(x, y)
    case (Str(x), Str(y))   => x.compareTo(y)
    case (Bool(x), Bool(y)) => java.lang.Boolean.compare(x, y)
    case _                  => Integer.compare(rank(a), rank(b))
  }

  def render(v: Value): String = v match {
    case Num(d)  => Pretty.num(d)
    case Str(s)  => s
    case Bool(b) => if (b) "verdadero" else "falso"
    case Nulo    => "nulo"
  }
}

sealed abstract class UnOp(val symbol: String)
case object Neg extends UnOp("-")
case object Not extends UnOp("!")

sealed abstract class BinOp(val symbol: String)
case object Add extends BinOp("+")
case object Sub extends BinOp("-")
case object Mul extends BinOp("*")
case object Div extends BinOp("/")
case object Mod extends BinOp("%")
case object Eq  extends BinOp("==")
case object Neq extends BinOp("!=")
case object Lt  extends BinOp("<")
case object Le  extends BinOp("<=")
case object Gt  extends BinOp(">")
case object Ge  extends BinOp(">=")
case object And extends BinOp("&&")
case object Or  extends BinOp("||")

/** Expresiones: el nucleo comun al DSL textual (parser) y al DSL embebido (implicits). */
sealed trait Expr
final case class Lit(value: Value)                      extends Expr
final case class Col(name: String)                      extends Expr
final case class Unary(op: UnOp, e: Expr)               extends Expr
final case class Binary(op: BinOp, l: Expr, r: Expr)    extends Expr
final case class Call(fn: String, args: List[Expr])     extends Expr

sealed abstract class AggFn(val name: String)
case object Contar   extends AggFn("contar")
case object Sumar    extends AggFn("sumar")
case object Promedio extends AggFn("promedio")
case object Minimo   extends AggFn("minimo")
case object Maximo   extends AggFn("maximo")

/** Comandos de una tuberia (pipeline) de transformacion. */
sealed trait Command
final case class Filter(cond: Expr)                     extends Command
final case class Derive(name: String, e: Expr)          extends Command
final case class Select(cols: List[String])             extends Command
final case class Sort(col: String, ascending: Boolean)  extends Command
final case class Limit(n: Int)                          extends Command
final case class Summarize(fn: AggFn, col: Option[String]) extends Command

final case class Pipeline(commands: List[Command])

/** Impresion de un AST a sintaxis textual (ida y vuelta con el parser: parse(show(e)) == e). */
object Pretty {
  private val simpleIdent = "^[\\p{L}_][\\p{L}\\p{N}_]*$".r
  val reservedWords: Set[String] = Set("verdadero", "falso", "nulo")

  def num(d: Double): String =
    if (d == d.floor && !d.isInfinite && math.abs(d) < 1e15) d.toLong.toString else d.toString

  def string(s: String): String =
    "\"" + s.flatMap {
      case '"'  => "\\\""
      case '\\' => "\\\\"
      case '\n' => "\\n"
      case '\t' => "\\t"
      case c    => c.toString
    } + "\""

  def ident(n: String): String =
    if (simpleIdent.pattern.matcher(n).matches() && !reservedWords(n)) n else "`" + n + "`"

  def value(v: Value): String = v match {
    case Num(d) if d < 0 => "(" + num(d) + ")"
    case Num(d)          => num(d)
    case Str(s)          => string(s)
    case Bool(b)         => if (b) "verdadero" else "falso"
    case Nulo            => "nulo"
  }

  /** Totalmente parentesizada: no depende de la precedencia al volver a analizarse. */
  def expr(e: Expr): String = e match {
    case Lit(v)           => value(v)
    case Col(n)           => ident(n)
    case Unary(op, x)     => "(" + op.symbol + expr(x) + ")"
    case Binary(op, l, r) => "(" + expr(l) + " " + op.symbol + " " + expr(r) + ")"
    case Call(f, args)    => f + "(" + args.map(expr).mkString(", ") + ")"
  }

  def command(c: Command): String = c match {
    case Filter(e)       => "filtrar " + expr(e)
    case Derive(n, e)    => "transformar " + ident(n) + " = " + expr(e)
    case Select(cols)    => "seleccionar " + cols.map(ident).mkString(", ")
    case Sort(c, asc)    => "ordenar " + ident(c) + (if (asc) "" else " desc")
    case Limit(n)        => "limitar " + n
    case Summarize(f, c) => "resumir " + f.name + "(" + c.map(ident).getOrElse("") + ")"
  }

  def pipeline(p: Pipeline): String = p.commands.map(command).mkString(" | ")
}
