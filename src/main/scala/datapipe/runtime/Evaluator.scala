package datapipe.runtime

import datapipe.ast._
import datapipe.errors._

/** Funciones incorporadas del lenguaje de expresiones. */
object Functions {
  final case class Builtin(arity: Set[Int], impl: Vector[Value] => Value)

  private def mismatch(name: String, args: Vector[Value]): Nothing =
    throw DslException(TypeMismatch(name, args))

  val all: Map[String, Builtin] = Map(
    "mayusculas" -> Builtin(Set(1), {
      case Vector(Str(s)) => Str(s.toUpperCase)
      case Vector(Nulo)   => Nulo
      case a              => mismatch("mayusculas", a)
    }),
    "minusculas" -> Builtin(Set(1), {
      case Vector(Str(s)) => Str(s.toLowerCase)
      case Vector(Nulo)   => Nulo
      case a              => mismatch("minusculas", a)
    }),
    "largo" -> Builtin(Set(1), {
      case Vector(Str(s)) => Num(s.length.toDouble)
      case Vector(Nulo)   => Nulo
      case a              => mismatch("largo", a)
    }),
    "abs" -> Builtin(Set(1), {
      case Vector(Num(d)) => Num(math.abs(d))
      case Vector(Nulo)   => Nulo
      case a              => mismatch("abs", a)
    }),
    "redondear" -> Builtin(Set(1, 2), {
      case Vector(Num(d))          => Num(BigDecimal(d).setScale(0, BigDecimal.RoundingMode.HALF_UP).toDouble)
      case Vector(Num(d), Num(k))  => Num(BigDecimal(d).setScale(k.toInt, BigDecimal.RoundingMode.HALF_UP).toDouble)
      case Vector(Nulo, _*)        => Nulo
      case a                       => mismatch("redondear", a)
    }),
    "contiene" -> Builtin(Set(2), {
      case Vector(Str(s), Str(sub)) => Bool(s.contains(sub))
      case Vector(Nulo, _)          => Bool(false)
      case a                        => mismatch("contiene", a)
    }),
    "esnulo" -> Builtin(Set(1), a => Bool(a.head == Nulo))
  )
}

/** "Compila" expresiones a closures `fila => valor`: resuelve columnas y funciones una sola vez por tuberia. */
object Evaluator {
  type RowFn = Vector[Value] => Value

  private def levenshtein(a: String, b: String): Int = {
    val d = Array.tabulate(a.length + 1, b.length + 1)((i, j) => if (i == 0) j else if (j == 0) i else 0)
    for (i <- 1 to a.length; j <- 1 to b.length)
      d(i)(j) = math.min(
        math.min(d(i - 1)(j) + 1, d(i)(j - 1) + 1),
        d(i - 1)(j - 1) + (if (a(i - 1).toLower == b(j - 1).toLower) 0 else 1)
      )
    d(a.length)(b.length)
  }

  def suggest(name: String, candidates: Iterable[String]): Option[String] =
    candidates.map(c => c -> levenshtein(name, c)).filter(_._2 <= 2).toList.sortBy(_._2).headOption.map(_._1)

  def columnIndex(name: String, schema: Vector[String]): Int = schema.indexOf(name) match {
    case -1 => throw DslException(UnknownColumn(name, schema, suggest(name, schema)))
    case k  => k
  }

  private def numeric(op: BinOp, l: Value, r: Value)(f: (Double, Double) => Double): Value = (l, r) match {
    case (Num(a), Num(b)) => Num(f(a, b))
    case (Nulo, _) | (_, Nulo) => Nulo
    case _ => throw DslException(TypeMismatch(op.symbol, Vector(l, r)))
  }

  private def compare(op: BinOp, l: Value, r: Value): Value = (l, r) match {
    case (Nulo, _) | (_, Nulo) => Bool(false)
    case (Num(a), Num(b)) =>
      Bool(op match { case Lt => a < b; case Le => a <= b; case Gt => a > b; case _ => a >= b })
    case (Str(a), Str(b)) =>
      val c = a.compareTo(b)
      Bool(op match { case Lt => c < 0; case Le => c <= 0; case Gt => c > 0; case _ => c >= 0 })
    case _ => throw DslException(TypeMismatch(op.symbol, Vector(l, r)))
  }

  def applyBin(op: BinOp, l: Value, r: Value): Value = op match {
    case Add =>
      (l, r) match {
        case (Str(a), Str(b)) => Str(a + b)
        case _                => numeric(op, l, r)(_ + _)
      }
    case Sub => numeric(op, l, r)(_ - _)
    case Mul => numeric(op, l, r)(_ * _)
    case Div =>
      (l, r) match {
        case (Num(_), Num(0.0)) => throw DslException(DivisionByZero)
        case _                  => numeric(op, l, r)(_ / _)
      }
    case Mod =>
      (l, r) match {
        case (Num(_), Num(0.0)) => throw DslException(DivisionByZero)
        case _                  => numeric(op, l, r)(_ % _)
      }
    case Eq  => Bool(l == r)
    case Neq => Bool(l != r)
    case Lt | Le | Gt | Ge => compare(op, l, r)
    case And | Or          => throw new IllegalStateException("And/Or se compilan con cortocircuito")
  }

  private def asBool(op: String, v: Value): Boolean = v match {
    case Bool(b) => b
    case other   => throw DslException(TypeMismatch(op, Vector(other)))
  }

  def compile(e: Expr, schema: Vector[String]): RowFn = e match {
    case Lit(v) => _ => v
    case Col(n) =>
      val k = columnIndex(n, schema)
      row => row(k)
    case Unary(Neg, x) =>
      val f = compile(x, schema)
      row =>
        f(row) match {
          case Num(d) => Num(-d)
          case Nulo   => Nulo
          case v      => throw DslException(TypeMismatch("-", Vector(v)))
        }
    case Unary(Not, x) =>
      val f = compile(x, schema)
      row => Bool(!asBool("!", f(row)))
    case Binary(And, l, r) =>
      val (fl, fr) = (compile(l, schema), compile(r, schema))
      row => Bool(asBool("&&", fl(row)) && asBool("&&", fr(row)))
    case Binary(Or, l, r) =>
      val (fl, fr) = (compile(l, schema), compile(r, schema))
      row => Bool(asBool("||", fl(row)) || asBool("||", fr(row)))
    case Binary(op, l, r) =>
      val (fl, fr) = (compile(l, schema), compile(r, schema))
      row => applyBin(op, fl(row), fr(row))
    case Call(name, args) =>
      val fn = Functions.all.getOrElse(name, throw DslException(UnknownFunction(name, suggest(name, Functions.all.keys))))
      if (!fn.arity.contains(args.size)) throw DslException(WrongArity(name, fn.arity, args.size))
      val fs = args.map(compile(_, schema)).toVector
      row => fn.impl(fs.map(_(row)))
  }
}
