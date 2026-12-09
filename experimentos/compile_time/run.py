#!/usr/bin/env python3
"""Impacto de la sobrecarga sintactica en el TIEMPO DE COMPILACION.
Genera N pipelines equivalentes en tres estilos y mide scalac (mediana de R corridas).
  embebido : clases implicitas + type classes (columna("edad") > 18 && ...)
  ast      : construccion directa del AST (Binary(Gt, Col("edad"), Lit(Num(18))) ...)
  texto    : DSL textual analizado en ejecucion (QueryParser.parsePipeline("..."))
Uso: python3 experimentos/compile_time/run.py [R]   (requiere target/classes ya compilado)"""
import os, re, subprocess, sys, tempfile, time, statistics, json
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
R = int(sys.argv[1]) if len(sys.argv) > 1 else 3
SIZES = [0, 25, 50, 100, 200]
OUT = os.path.join(ROOT, "resultados")

def unit(style, i):
    edad, k = 18 + i % 50, 5 + i % 20
    if style == "embebido":
        return f'''  def p{i}(implicit pb: PipelineBuilder): Unit = {{
    filtrar(columna("edad") > {edad} && columna("pais") === "CL")
    transformar("precio") como (columna("precio") * 1.15)
    seleccionar("nombre", "precio")
    ordenar("precio", asc = false)
    limitar({k})
  }}
'''
    if style == "ast":
        return f'''  val p{i}: Pipeline = Pipeline(List(
    Filter(Binary(And, Binary(Gt, Col("edad"), Lit(Num({edad}))), Binary(Eq, Col("pais"), Lit(Str("CL"))))),
    Derive("precio", Binary(Mul, Col("precio"), Lit(Num(1.15)))),
    Select(List("nombre", "precio")),
    Sort("precio", false),
    Limit({k})))
'''
    return f'''  val p{i}: Either[ParseError, Pipeline] = QueryParser.parsePipeline("filtrar edad > {edad} && pais == \\"CL\\" | transformar precio = precio * 1.15 | seleccionar nombre, precio | ordenar precio desc | limitar {k}")
'''

def gen(style, n, path):
    head = "import datapipe.ast._\nimport datapipe.combinators.ParseError\nimport datapipe.parser.QueryParser\nimport datapipe.syntax.PipelineBuilder\nimport datapipe.syntax.Dsl._\n\nobject Gen {\n  val ok = true\n"
    open(path, "w", encoding="utf-8").write(head + "".join(unit(style, i) for i in range(n)) + "}\n")

def compile_time(path):
    d = tempfile.mkdtemp()
    t = time.perf_counter()
    r = subprocess.run(["scalac", "-encoding", "UTF-8", "-cp", os.path.join(ROOT, "target/classes"), "-d", d, path], capture_output=True, text=True)
    dt = time.perf_counter() - t
    if r.returncode != 0:
        print(r.stderr[-800:]); sys.exit(1)
    return dt

rows = []
tmp = tempfile.mkdtemp()
for style in ["embebido", "ast", "texto"]:
    for n in SIZES:
        p = os.path.join(tmp, f"{style}_{n}.scala")
        gen(style, n, p)
        ts = [compile_time(p) for _ in range(R)]
        rows.append((style, n, statistics.median(ts), min(ts), max(ts), os.path.getsize(p)))
        print(f"{style:9s} n={n:4d}  mediana={statistics.median(ts):6.2f} s  [min {min(ts):.2f}, max {max(ts):.2f}]  fuente={os.path.getsize(p)} B", flush=True)

os.makedirs(OUT, exist_ok=True)
with open(os.path.join(OUT, "compile_time.csv"), "w") as f:
    f.write("estilo,n,mediana_s,min_s,max_s,bytes_fuente\n")
    for r in rows: f.write(",".join(str(x) for x in r) + "\n")

# Legibilidad: tamano de UNA definicion equivalente en cada estilo
def tokens(s): return len(re.findall(r"\w+|[^\s\w]", s))
leg = {}
for style in ["embebido", "ast", "texto"]:
    u = unit(style, 0)
    leg[style] = {"caracteres_no_blancos": len(re.sub(r"\s", "", u)), "tokens": tokens(u), "lineas": len(u.strip().splitlines())}
json.dump(leg, open(os.path.join(OUT, "legibilidad.json"), "w"), indent=1)
print(json.dumps(leg, indent=1))
