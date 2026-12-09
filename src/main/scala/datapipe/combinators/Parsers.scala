package datapipe.combinators

import scala.collection.mutable.ListBuffer
import scala.language.implicitConversions
import scala.util.matching.Regex

/** Par ordenado producido por el combinador secuencial `~`.
  * Al ser una case class con nombre simbolico, habilita el patron infijo `case a ~ b`.
  */
final case class ~[+A, +B](_1: A, _2: B) {
  override def toString: String = s"(${_1} ~ ${_2})"
}

/** Resultado de aplicar un parser en una posicion de la entrada. */
sealed trait ParseResult[+A]

/** Exito: valor, posicion siguiente y la "pista" de fallo mas lejano visto (para mensajes de error utiles). */
final case class Success[+A](value: A, next: Int, hint: Option[Failure]) extends ParseResult[A]

/** Fallo: posicion mas lejana alcanzada y conjunto de elementos que se esperaban alli. */
final case class Failure(offset: Int, expected: Set[String]) extends ParseResult[Nothing]

object Failure {

  /** Entre dos fallos conserva el que llego mas lejos; si empatan, une lo esperado. */
  def furthest(a: Failure, b: Failure): Failure =
    if (a.offset > b.offset) a
    else if (b.offset > a.offset) b
    else Failure(a.offset, a.expected ++ b.expected)

  def best(a: Option[Failure], b: Option[Failure]): Option[Failure] = (a, b) match {
    case (Some(x), Some(y)) => Some(furthest(x, y))
    case (None, y)          => y
    case (x, None)          => x
  }

  def withHint(h: Option[Failure], f: Failure): Failure = h.fold(f)(furthest(_, f))
}

/** Un parser es una funcion (entrada, posicion) => resultado.
  * La entrada es una cadena inmutable; no se consume, solo se avanza un indice (backtracking gratuito).
  */
abstract class Parser[+A] { self =>

  def parse(src: String, pos: Int): ParseResult[A]

  /** Secuencia: p ~ q */
  def ~[B](q: => Parser[B]): Parser[~[A, B]] = {
    lazy val qq = q
    Parser { (s, i) =>
      self.parse(s, i) match {
        case Success(a, j, h1) =>
          qq.parse(s, j) match {
            case Success(b, k, h2) => Success(new ~(a, b), k, Failure.best(h1, h2))
            case fail: Failure     => Failure.withHint(h1, fail)
          }
        case fail: Failure => fail
      }
    }
  }

  /** Secuencia descartando el resultado izquierdo. */
  def ~>[B](q: => Parser[B]): Parser[B] = (this ~ q) ^^ (_._2)

  /** Secuencia descartando el resultado derecho. */
  def <~[B](q: => Parser[B]): Parser[A] = (this ~ q) ^^ (_._1)

  /** Elección ordenada (estilo PEG): prueba `q` solo si `this` falla. */
  def |[B >: A](q: => Parser[B]): Parser[B] = {
    lazy val qq = q
    Parser { (s, i) =>
      self.parse(s, i) match {
        case ok @ Success(_, _, _) => ok
        case f1: Failure =>
          qq.parse(s, i) match {
            case Success(b, k, h) => Success(b, k, Failure.best(Some(f1), h))
            case f2: Failure      => Failure.furthest(f1, f2)
          }
      }
    }
  }

  /** Transformacion del resultado (accion semantica). */
  def ^^[B](f: A => B): Parser[B] = Parser { (s, i) =>
    self.parse(s, i) match {
      case Success(a, j, h) => Success(f(a), j, h)
      case fail: Failure    => fail
    }
  }

  /** Reemplaza el resultado por un valor constante. */
  def ^^^[B](b: => B): Parser[B] = {
    lazy val bb = b
    this ^^ (_ => bb)
  }

  def flatMap[B](f: A => Parser[B]): Parser[B] = Parser { (s, i) =>
    self.parse(s, i) match {
      case Success(a, j, h1) =>
        f(a).parse(s, j) match {
          case Success(b, k, h2) => Success(b, k, Failure.best(h1, h2))
          case fail: Failure     => Failure.withHint(h1, fail)
        }
      case fail: Failure => fail
    }
  }

  /** Falla (sin consumir) si el valor no cumple el predicado. */
  def filter(pred: A => Boolean, expected: String): Parser[A] = Parser { (s, i) =>
    self.parse(s, i) match {
      case ok @ Success(a, _, _) => if (pred(a)) ok else Failure(i, Set(expected))
      case fail: Failure         => fail
    }
  }

  /** Cero o mas repeticiones. Nunca falla. Se detiene si no hay progreso (evita bucles infinitos). */
  def rep: Parser[List[A]] = Parser { (s, i0) =>
    val buf  = new ListBuffer[A]
    var i    = i0
    var hint = Option.empty[Failure]
    var go   = true
    while (go) {
      self.parse(s, i) match {
        case Success(a, j, h) =>
          hint = Failure.best(hint, h)
          if (j == i) go = false
          else { buf += a; i = j }
        case fail: Failure =>
          hint = Failure.best(hint, Some(fail))
          go = false
      }
    }
    Success(buf.toList, i, hint)
  }

  def rep1: Parser[List[A]] = (this ~ rep) ^^ { case x ~ xs => x :: xs }

  def rep1sep(sep: => Parser[Any]): Parser[List[A]] = {
    lazy val ss = sep
    (this ~ (ss ~> this).rep) ^^ { case x ~ xs => x :: xs }
  }

  def repsep(sep: => Parser[Any]): Parser[List[A]] = rep1sep(sep) | Parser.pure(List.empty[A])

  /** Opcional: nunca falla. */
  def opt: Parser[Option[A]] = Parser { (s, i) =>
    self.parse(s, i) match {
      case Success(a, j, h) => Success(Some(a), j, h)
      case fail: Failure    => Success(None, i, Some(fail))
    }
  }

  /** Cadena asociativa a la izquierda: a (op a)*  — base de la precedencia de operadores. */
  def chainl1[B >: A](op: => Parser[(B, B) => B]): Parser[B] = {
    lazy val oo = op
    (this ~ (oo ~ this).rep) ^^ { case x ~ rest =>
      rest.foldLeft(x: B) { case (acc, f ~ y) => f(acc, y) }
    }
  }
}

object Parser {
  def apply[A](f: (String, Int) => ParseResult[A]): Parser[A] = new Parser[A] {
    def parse(src: String, pos: Int): ParseResult[A] = f(src, pos)
  }

  def pure[A](a: A): Parser[A] = Parser((_, i) => Success(a, i, None))
}

/** Error de sintaxis con posicion legible. */
final case class ParseError(
    offset: Int,
    line: Int,
    column: Int,
    expected: List[String],
    found: String,
    lineText: String
) {
  def expectedText: String = expected match {
    case Nil      => "otra cosa"
    case x :: Nil => x
    case xs       => xs.init.mkString(", ") + " o " + xs.last
  }

  def message: String =
    s"error de sintaxis (línea $line, columna $column): se esperaba $expectedText, pero se encontró $found"

  /** Mensaje con la linea afectada y un caret apuntando a la columna. */
  def pretty: String =
    message + "\n  " + lineText + "\n  " + (" " * (column - 1)) + "^"
}

/** Primitivas de analisis y utilidades. Se mezcla (`extends Parsers`) para definir gramaticas. */
trait Parsers {

  /** Caracter de comentario de linea (opcional). Se trata como espacio en blanco. */
  protected def lineComment: Option[Char] = None

  protected final def skipTrivia(s: String, i: Int): Int = {
    var j  = i
    var go = true
    while (go) {
      while (j < s.length && s.charAt(j).isWhitespace) j += 1
      lineComment match {
        case Some(c) if j < s.length && s.charAt(j) == c =>
          while (j < s.length && s.charAt(j) != '\n') j += 1
        case _ => go = false
      }
    }
    j
  }

  /** Conversion implicita String => Parser: permite escribir `"+" ~ term` en la gramatica. */
  implicit def literal(str: String): Parser[String] = Parser { (s, i) =>
    val j = skipTrivia(s, i)
    if (s.startsWith(str, j)) Success(str, j + str.length, None)
    else Failure(j, Set("'" + str + "'"))
  }

  /** Conversion implicita Regex => Parser. */
  implicit def regexLiteral(r: Regex): Parser[String] = regex(r, "/" + r.regex + "/")

  /** Parser por expresion regular, con un nombre legible para los mensajes de error. */
  def regex(r: Regex, expected: String): Parser[String] = Parser { (s, i) =>
    val j = skipTrivia(s, i)
    val m = r.pattern.matcher(s)
    m.region(j, s.length)
    m.useTransparentBounds(true)
    m.useAnchoringBounds(false)
    if (m.lookingAt()) Success(m.group(), m.end(), None)
    else Failure(j, Set(expected))
  }

  private def isIdentChar(c: Char): Boolean = c.isLetterOrDigit || c == '_'

  /** Palabra clave: el literal debe terminar en frontera de palabra ("filtrar" no casa con "filtrarx"). */
  def keyword(k: String): Parser[String] = Parser { (s, i) =>
    val j   = skipTrivia(s, i)
    val end = j + k.length
    if (s.startsWith(k, j) && (end >= s.length || !isIdentChar(s.charAt(end)))) Success(k, end, None)
    else Failure(j, Set("'" + k + "'"))
  }

  val eof: Parser[Unit] = Parser { (s, i) =>
    val j = skipTrivia(s, i)
    if (j >= s.length) Success((), j, None) else Failure(j, Set("fin de la entrada"))
  }

  def success[A](a: A): Parser[A] = Parser.pure(a)

  /** Si `p` falla sin avanzar, reporta `label` en lugar del detalle interno. */
  def named[A](label: String)(p: => Parser[A]): Parser[A] = {
    lazy val pp = p
    Parser { (s, i) =>
      val j = skipTrivia(s, i)
      pp.parse(s, i) match {
        case f: Failure if f.offset == j => Failure(j, Set(label))
        case other                       => other
      }
    }
  }

  def phrase[A](p: Parser[A]): Parser[A] = p <~ eof

  /** Aplica `p` a toda la entrada. */
  def parseAll[A](p: Parser[A], input: String): Either[ParseError, A] =
    try
      phrase(p).parse(input, 0) match {
        case Success(a, _, _) => Right(a)
        case f: Failure       => Left(toError(input, f))
      }
    catch {
      // Los combinadores son recursivos: un anidamiento extremo agota la pila de la JVM.
      case _: StackOverflowError =>
        Left(ParseError(0, 1, 1, List("una entrada con menos anidamiento"), "anidamiento excesivo",
          input.takeWhile(_ != '\n').take(80)))
    }

  private def toError(input: String, f: Failure): ParseError = {
    val off       = math.min(skipTrivia(input, f.offset), input.length)
    val before    = input.substring(0, off)
    val line      = before.count(_ == '\n') + 1
    val lineStart = before.lastIndexOf('\n') + 1
    val lineEnd   = input.indexOf('\n', off) match { case -1 => input.length; case k => k }
    val found =
      if (off >= input.length) "fin de la entrada"
      else {
        val tok = input.substring(off).takeWhile(!_.isWhitespace).take(12)
        "'" + tok + "'"
      }
    ParseError(off, line, off - lineStart + 1, f.expected.toList.sorted, found, input.substring(lineStart, lineEnd))
  }
}
