#!/usr/bin/env python3
"""Medicion del impacto de las type classes en la SEGURIDAD DE TIPOS.
Corpus de operandos invalidos (y validos) usados como `columna("x") > <operando>`.
 - enfoque typeclass: el DSL real (ToExpr[B] implicito)   -> se espera rechazo en COMPILACION
 - enfoque any      : operador que acepta Any             -> se espera fallo en EJECUCION
Uso: python3 experimentos/typesafety/run.py  (requiere target/classes)"""
import os, re, subprocess, sys, tempfile, json
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
VALIDOS = [("Int", "18"), ("Long", "18L"), ("Double", "1.5"), ("String", '"CL"'), ("Boolean", "true"), ("Expr", 'columna("y")')]
INVALIDOS = [("List[Int]", "List(1, 2)"), ("Option[Int]", "Some(3)"), ("Map", 'Map("a" -> 1)'), ("Unit", "()"),
             ("Array[Int]", "Array(1)"), ("LocalDate", "java.time.LocalDate.now()"), ("Object", "new Object"),
             ("Null", "null"), ("Float", "1.5f"), ("Char", "'x'"), ("BigDecimal", "BigDecimal(3)"), ("Short", "(3: Short)"), ("Seq[String]", 'Seq("a")')]

def scalac(path, d):
    return subprocess.run(["scalac", "-encoding", "UTF-8", "-cp", os.path.join(ROOT, "target/classes"), "-d", d, path], capture_output=True, text=True)

tmp = tempfile.mkdtemp()
# ---- enfoque typeclass: una linea por caso; los errores se reportan por linea ----
lines = ["import datapipe.syntax.Dsl._", "object TC {"]
meta = []
for kind, lst in (("valido", VALIDOS), ("invalido", INVALIDOS)):
    for nombre, expr in lst:
        lines.append(f'  val v{len(meta)} = columna("x") > {expr}')
        meta.append((kind, nombre, len(lines)))
lines.append("}")
p = os.path.join(tmp, "TC.scala"); open(p, "w", encoding="utf-8").write("\n".join(lines) + "\n")
r = scalac(p, tmp)
err_lines = set(int(m) for m in re.findall(r"TC\.scala:(\d+): error", r.stderr))
res_tc = {}
for kind, nombre, ln in meta:
    res_tc[nombre] = (kind, "error de compilacion" if ln in err_lines else "compila")

# ---- enfoque any ----
body = ['import datapipe.ast._', 'object AN {',
        '  implicit class UnsafeOps(val e: Expr) {',
        '    def >(o: Any): Expr = o match {',
        '      case i: Int => Binary(Gt, e, Lit(Num(i.toDouble)))', '      case l: Long => Binary(Gt, e, Lit(Num(l.toDouble)))',
        '      case d: Double => Binary(Gt, e, Lit(Num(d)))', '      case s: String => Binary(Gt, e, Lit(Str(s)))',
        '      case b: Boolean => Binary(Gt, e, Lit(Bool(b)))', '      case x: Expr => Binary(Gt, e, x)',
        '      case other => throw new IllegalArgumentException("operando no soportado: " + other)', '    }', '  }',
        '  def main(args: Array[String]): Unit = {', '    val x: Expr = Col("x")', '    def probar(n: String)(f: => Any): Unit =',
        '      try { f; println("RES|" + n + "|ok") } catch { case _: IllegalArgumentException => println("RES|" + n + "|excepcion") }']
for nombre, expr in VALIDOS + INVALIDOS:
    e = expr.replace('columna("y")', 'Col("y")')
    body.append(f'    probar("{nombre}")(x > {e})')
body += ["  }", "}"]
p2 = os.path.join(tmp, "AN.scala"); open(p2, "w", encoding="utf-8").write("\n".join(body) + "\n")
r2 = scalac(p2, tmp)
if r2.returncode != 0: print(r2.stderr); sys.exit(1)
run = subprocess.run(["scala", "-cp", tmp + ":" + os.path.join(ROOT, "target/classes"), "AN"], capture_output=True, text=True)
res_any = {}
for l in run.stdout.splitlines():
    if l.startswith("RES|"):
        _, n, o = l.split("|"); res_any[n] = "excepcion en ejecucion" if o == "excepcion" else "compila y ejecuta"
filas = []
for kind, lst in (("valido", VALIDOS), ("invalido", INVALIDOS)):
    for nombre, _ in lst:
        filas.append({"tipo_operando": nombre, "caso": kind, "typeclass": res_tc[nombre][1], "any": res_any.get(nombre, "?")})
inv = [f for f in filas if f["caso"] == "invalido"]
resumen = {"invalidos_total": len(inv),
           "typeclass_rechazados_en_compilacion": sum(f["typeclass"] == "error de compilacion" for f in inv),
           "any_aceptados_en_compilacion": sum(f["any"] != "?" for f in inv),
           "any_fallan_en_ejecucion": sum(f["any"] == "excepcion en ejecucion" for f in inv),
           "validos_total": len(VALIDOS),
           "validos_rechazados_typeclass": sum(f["typeclass"] != "compila" for f in filas if f["caso"] == "valido")}
os.makedirs(os.path.join(ROOT, "resultados"), exist_ok=True)
json.dump({"filas": filas, "resumen": resumen}, open(os.path.join(ROOT, "resultados/typesafety.json"), "w"), ensure_ascii=False, indent=1)
for f in filas: print(f'{f["caso"]:9s} {f["tipo_operando"]:12s} typeclass={f["typeclass"]:22s} any={f["any"]}')
print(json.dumps(resumen, indent=1, ensure_ascii=False))
