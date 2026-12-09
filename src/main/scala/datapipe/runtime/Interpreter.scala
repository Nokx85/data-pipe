package datapipe.runtime

import datapipe.ast._
import datapipe.errors._

/** Ejecuta una `Pipeline` (AST) sobre una `Table`. Es la unica semantica del lenguaje:
  * tanto el DSL textual como el embebido terminan produciendo el mismo AST.
  */
object Interpreter {

  def run(p: Pipeline, t: Table): Either[DslError, Table] =
    try Right(p.commands.foldLeft(t)(step))
    catch { case DslException(e) => Left(e) }

  private def step(t: Table, c: Command): Table = c match {

    case Filter(cond) =>
      val f = Evaluator.compile(cond, t.columns)
      t.copy(rows = t.rows.filter { row =>
        f(row) match {
          case Bool(b) => b
          case Nulo    => false
          case other   => throw DslException(NotBoolean("filtrar", other))
        }
      })

    case Derive(name, e) =>
      val f = Evaluator.compile(e, t.columns)
      t.index(name) match {
        case Some(k) => t.copy(rows = t.rows.map(r => r.updated(k, f(r))))
        case None    => Table(t.columns :+ name, t.rows.map(r => r :+ f(r)))
      }

    case Select(cols) =>
      val idx = cols.map(Evaluator.columnIndex(_, t.columns)).toVector
      Table(idx.map(t.columns), t.rows.map(r => idx.map(r)))

    case Sort(col, asc) =>
      val k = Evaluator.columnIndex(col, t.columns)
      val cmp: (Vector[Value], Vector[Value]) => Int = (a, b) =>
        (a(k), b(k)) match {
          case (Nulo, Nulo) => 0
          case (Nulo, _)    => 1 // los nulos van siempre al final
          case (_, Nulo)    => -1
          case (x, y)       => val c = Value.compare(x, y); if (asc) c else -c
        }
      t.copy(rows = t.rows.sortWith((a, b) => cmp(a, b) < 0)) // sortWith es estable

    case Limit(n) => t.copy(rows = t.rows.take(n))

    case Summarize(fn, col) => summarize(t, fn, col)
  }

  private def summarize(t: Table, fn: AggFn, col: Option[String]): Table = {
    val name = fn.name + col.map("_" + _).getOrElse("")
    val result: Value = (fn, col) match {
      case (Contar, None) => Num(t.size.toDouble)
      case (_, None)      => throw DslException(UnknownColumn("(ninguna)", t.columns, None))
      case (_, Some(c)) =>
        val k    = Evaluator.columnIndex(c, t.columns)
        val vals = t.rows.map(_(k)).filter(_ != Nulo)
        fn match {
          case Contar => Num(vals.size.toDouble)
          case Sumar | Promedio =>
            val nums = vals.map {
              case Num(d) => d
              case other  => throw DslException(TypeMismatch(fn.name, Vector(other)))
            }
            if (fn == Sumar) Num(nums.sum)
            else if (nums.isEmpty) Nulo
            else Num(nums.sum / nums.size)
          case Minimo | Maximo =>
            if (vals.isEmpty) Nulo
            else if (fn == Minimo) vals.min(Ordering.fromLessThan[Value](Value.compare(_, _) < 0))
            else vals.max(Ordering.fromLessThan[Value](Value.compare(_, _) < 0))
        }
    }
    Table(Vector(name), Vector(Vector(result)))
  }
}
