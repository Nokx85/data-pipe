#!/usr/bin/env python3
"""Prueba de mutación manual: aplica un defecto a una copia del código y verifica que la suite falle.
Uso: python3 experimentos/mutacion.py  (requiere scalac/scala en el PATH)"""
import shutil, subprocess, tempfile, os, json, sys
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
MUTANTES = [
 ("Evaluator.scala", 'case Sub => numeric(op, l, r)(_ - _)', 'case Sub => numeric(op, l, r)(_ + _)', "resta se evalúa como suma"),
 ("Evaluator.scala", 'case (Num(_), Num(0.0)) => throw DslException(DivisionByZero)\n        case _                  => numeric(op, l, r)(_ / _)', 'case _                  => numeric(op, l, r)(_ / _)', "se elimina el chequeo de división por cero"),
 ("Evaluator.scala", 'case (Nulo, _) | (_, Nulo) => Bool(false)', 'case (Nulo, _) | (_, Nulo) => Bool(true)', "comparar con nulo da verdadero"),
 ("Evaluator.scala", 'row => Bool(asBool("&&", fl(row)) && asBool("&&", fr(row)))', 'row => Bool(asBool("&&", fl(row)) || asBool("&&", fr(row)))', "&& se evalúa como ||"),
 ("Interpreter.scala", 'case (Nulo, _)    => 1 // los nulos', 'case (Nulo, _)    => -1 // los nulos', "nulos van primero al ordenar"),
 ("Interpreter.scala", 'case Limit(n) => t.copy(rows = t.rows.take(n))', 'case Limit(n) => t.copy(rows = t.rows.take(n + 1))', "limitar devuelve una fila de más"),
 ("QueryParser.scala", 'private lazy val addExpr: Parser[Expr] = mulExpr.chainl1(addOp)', 'private lazy val addExpr: Parser[Expr] = mulExpr.rep1sep(addOp) ^^ (_.head)', "se rompe la cadena aditiva"),
 ("QueryParser.scala", 'op[BinOp]("<=", Le) | op[BinOp](">=", Ge) | op[BinOp]("==", Eq) | op[BinOp]("!=", Neq) |\n      op[BinOp]("<", Lt) | op[BinOp](">", Gt)', 'op[BinOp]("<", Lt) | op[BinOp](">", Gt) | op[BinOp]("<=", Le) | op[BinOp](">=", Ge) | op[BinOp]("==", Eq) | op[BinOp]("!=", Neq)', "orden incorrecto de alternativas: < antes que <="),
 ("QueryParser.scala", 'regex("\\\\|(?!\\\\|)".r', 'regex("\\\\|".r', "separador | casa el inicio de ||"),
 ("Parsers.scala", 'if (j == i) go = false', 'if (false) go = false', "rep sin protección contra falta de progreso"),
 ("Parsers.scala", 'case Success(a, j, h) => Success(Some(a), j, h)', 'case Success(a, j, h) => Success(None, j, h)', "opt descarta el valor"),
 ("Table.scala", "if (i + 1 < n && text.charAt(i + 1) == '\"') { sb.append('\"'); i += 2 }", "if (false) { sb.append('\"'); i += 2 }", "CSV no soporta comillas escapadas"),
 ("Syntax.scala", 'def >[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Gt, e, t.toExpr(o))', 'def >[B](o: B)(implicit t: ToExpr[B]): Expr   = Binary(Ge, e, t.toExpr(o))', "operador > genera >="),
 ("Syntax.scala", 'case Nulo => Some(None)', 'case Nulo => None', "Decoder[Option] rechaza nulo"),
]
def sh(cmd, cwd):
    return subprocess.run(cmd, shell=True, cwd=cwd, capture_output=True, text=True)
res = []
for archivo, a, b, desc in MUTANTES:
    tmp = tempfile.mkdtemp()
    dst = os.path.join(tmp, "p")
    shutil.copytree(ROOT, dst, ignore=shutil.ignore_patterns("target", "docs", ".git"))
    path = None
    for dp, _, fs in os.walk(os.path.join(dst, "src/main")):
        if archivo in fs: path = os.path.join(dp, archivo)
    src = open(path, encoding="utf-8").read()
    if a not in src:
        print("NO SE ENCONTRÓ el patrón para:", desc); res.append((desc, "patrón no encontrado")); continue
    open(path, "w", encoding="utf-8").write(src.replace(a, b, 1))
    r = sh("./run.sh test", dst)
    out = r.stdout + r.stderr
    if "error:" in out and "pruebas exitosas" not in out:
        estado = "no compila"
    elif r.returncode != 0:
        estado = "MATADO"
    else:
        estado = "SOBREVIVIÓ"
    print(f"{estado:12s} {desc}", flush=True)
    res.append((desc, estado))
    shutil.rmtree(tmp)
os.makedirs(os.path.join(ROOT, "resultados"), exist_ok=True)
json.dump(res, open(os.path.join(ROOT, "resultados/mutacion.json"), "w"), ensure_ascii=False, indent=1)
k = sum(1 for _, e in res if e == "MATADO"); v = sum(1 for _, e in res if e in ("MATADO", "SOBREVIVIÓ"))
print(f"\nMutantes matados: {k}/{v}")
