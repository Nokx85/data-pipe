package datapipe.parser

import datapipe.ast._
import datapipe.combinators._

/** Gramatica del DSL textual (EBNF en el informe, seccion 5.3).
  *
  * {{{
  * pipeline ::= comando ( '|' comando )*
  * comando  ::= 'filtrar' expr | 'transformar' ident '=' expr | 'seleccionar' ident (',' ident)*
  *            | 'ordenar' ident ['asc'|'desc'] | 'limitar' entero | 'resumir' agg '(' [ident] ')'
  * expr     ::= or ;  or ::= and ('||' and)* ;  and ::= not ('&&' not)*
  * not      ::= '!' not | cmp ;  cmp ::= add [('=='|'!='|'<='|'>='|'<'|'>') add]
  * add      ::= mul (('+'|'-') mul)* ;  mul ::= unary (('*'|'/'|'%') unary)*
  * unary    ::= '-' unary | primary
  * primary  ::= numero | texto | 'verdadero' | 'falso' | 'nulo' | ident '(' [expr (',' expr)*] ')' | ident | '(' expr ')'
  * }}}
  *
  * Cada regla es un `Parser[T]` y las reglas de precedencia se obtienen encadenando `chainl1`.
  */
object QueryParser extends Parsers {

  override protected def lineComment: Option[Char] = Some('#')

  // ---- lexico (el analisis es "scannerless": las primitivas saltan espacios y comentarios) ----

  lazy val ident: Parser[String] =
    regex("[\\p{L}_][\\p{L}\\p{N}_]*".r, "identificador").filter(w => !Pretty.reservedWords(w), "identificador") |
      (regex("`[^`]+`".r, "identificador") ^^ (s => s.substring(1, s.length - 1)))

  private lazy val number: Parser[Expr] =
    regex("\\d+(\\.\\d+)?([eE][+-]?\\d+)?".r, "número") ^^ (s => Lit(Num(s.toDouble)))

  private lazy val stringLit: Parser[Expr] =
    regex("\"(?:[^\"\\\\]|\\\\.)*\"".r, "texto entre comillas") ^^ (s => Lit(Str(unescape(s.substring(1, s.length - 1)))))

  private def unescape(s: String): String = {
    val sb = new StringBuilder
    var i  = 0
    while (i < s.length) {
      if (s.charAt(i) == '\\' && i + 1 < s.length) {
        sb.append(s.charAt(i + 1) match { case 'n' => '\n'; case 't' => '\t'; case c => c })
        i += 2
      } else { sb.append(s.charAt(i)); i += 1 }
    }
    sb.toString
  }

  // ---- expresiones ----

  private type BinFn = (Expr, Expr) => Expr
  private def bin(op: BinOp): BinFn = (l, r) => Binary(op, l, r)
  private def op[B](sym: String, v: B): Parser[B] = literal(sym) ^^^ v

  private lazy val orOp: Parser[BinFn]  = named("operador")(op[BinFn]("||", bin(Or)))
  private lazy val andOp: Parser[BinFn] = named("operador")(op[BinFn]("&&", bin(And)))
  private lazy val addOp: Parser[BinFn] = named("operador")(op[BinFn]("+", bin(Add)) | op[BinFn]("-", bin(Sub)))
  private lazy val mulOp: Parser[BinFn] =
    named("operador")(op[BinFn]("*", bin(Mul)) | op[BinFn]("/", bin(Div)) | op[BinFn]("%", bin(Mod)))
  private lazy val cmpOp: Parser[BinOp] = named("operador")(
    op[BinOp]("<=", Le) | op[BinOp](">=", Ge) | op[BinOp]("==", Eq) | op[BinOp]("!=", Neq) |
      op[BinOp]("<", Lt) | op[BinOp](">", Gt)
  )
  private lazy val bang: Parser[String] = regex("!(?!=)".r, "'!'")

  lazy val expr: Parser[Expr] = orExpr

  private lazy val orExpr: Parser[Expr]  = andExpr.chainl1(orOp)
  private lazy val andExpr: Parser[Expr] = notExpr.chainl1(andOp)
  private lazy val notExpr: Parser[Expr] =
    named("expresión")((bang ~> notExpr ^^ (e => Unary(Not, e): Expr)) | cmpExpr)
  private lazy val cmpExpr: Parser[Expr] =
    addExpr ~ (cmpOp ~ addExpr).opt ^^ {
      case l ~ None            => l
      case l ~ Some(o ~ r)     => Binary(o, l, r)
    }
  private lazy val addExpr: Parser[Expr] = mulExpr.chainl1(addOp)
  private lazy val mulExpr: Parser[Expr] = unaryExpr.chainl1(mulOp)
  private lazy val unaryExpr: Parser[Expr] =
    named("expresión")(("-" ~> unaryExpr ^^ (e => Unary(Neg, e): Expr)) | primary)

  private lazy val primary: Parser[Expr] = named("expresión")(
    number |
      stringLit |
      (keyword("verdadero") ^^^ (Lit(Bool(true)): Expr)) |
      (keyword("falso") ^^^ (Lit(Bool(false)): Expr)) |
      (keyword("nulo") ^^^ (Lit(Nulo): Expr)) |
      call |
      (ident ^^ (n => Col(n): Expr)) |
      ("(" ~> expr <~ ")")
  )

  private lazy val call: Parser[Expr] =
    (ident <~ "(") ~ expr.repsep(",") <~ ")" ^^ { case f ~ args => Call(f, args): Expr }

  // ---- comandos ----

  private lazy val assign: Parser[String] = regex("=(?!=)".r, "'='")
  private lazy val pipe: Parser[String]   = regex("\\|(?!\\|)".r, "'|'")
  private lazy val integer: Parser[Int] =
    regex("\\d+".r, "entero").filter(_.toIntOption.isDefined, "entero") ^^ (_.toInt)

  private lazy val aggFn: Parser[AggFn] =
    keyword("contar") ^^^ (Contar: AggFn) | keyword("sumar") ^^^ (Sumar: AggFn) |
      keyword("promedio") ^^^ (Promedio: AggFn) | keyword("minimo") ^^^ (Minimo: AggFn) |
      keyword("maximo") ^^^ (Maximo: AggFn)

  private lazy val filtrar: Parser[Command] = keyword("filtrar") ~> expr ^^ (e => Filter(e): Command)
  private lazy val transformar: Parser[Command] =
    keyword("transformar") ~> (ident <~ assign) ~ expr ^^ { case n ~ e => Derive(n, e): Command }
  private lazy val seleccionar: Parser[Command] =
    keyword("seleccionar") ~> ident.rep1sep(",") ^^ (cs => Select(cs): Command)
  private lazy val ordenar: Parser[Command] =
    keyword("ordenar") ~> ident ~ (keyword("asc") ^^^ true | keyword("desc") ^^^ false).opt ^^ {
      case c ~ dir => Sort(c, dir.getOrElse(true)): Command
    }
  private lazy val limitar: Parser[Command] = keyword("limitar") ~> integer ^^ (n => Limit(n): Command)
  private lazy val resumir: Parser[Command] =
    keyword("resumir") ~> aggFn ~ ("(" ~> ident.opt <~ ")") ^^ { case f ~ c => Summarize(f, c): Command }

  lazy val command: Parser[Command] =
    named("comando (filtrar, transformar, seleccionar, ordenar, limitar o resumir)")(
      filtrar | transformar | seleccionar | ordenar | limitar | resumir
    )

  lazy val pipeline: Parser[Pipeline] = command.rep1sep(pipe) ^^ (cs => Pipeline(cs))

  // ---- API publica ----

  def parseExpr(src: String): Either[ParseError, Expr]         = parseAll(expr, src)
  def parsePipeline(src: String): Either[ParseError, Pipeline] = parseAll(pipeline, src)
}
