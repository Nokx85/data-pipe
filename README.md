# DataPipe-DSL — sobrecarga sintáctica en Scala

Taller de *Lenguajes de Programación* (Profesor Paul Leger). Un DSL para consultar y transformar CSV con **dos sintaxis que producen el mismo AST**:

Intergrantes:
Benjamin Bustamante
Joaquin Carrasco
Javier Dinamarca

* **Embebida** (clases implícitas + parámetros implícitos + type class `ToExpr`):
  ```scala
  import datapipe.syntax.Dsl._
  val r = "datos/clientes.csv" readWith { implicit p =>
    filtrar(columna("edad") > 18 && columna("pais") === "CL")
    transformar("precio") como (columna("precio") * 1.15)
    seleccionar("nombre", "edad", "precio"); ordenar("precio", asc = false); limitar(5)
  }   // Either[DslError, Table]
  ```
* **Textual** (parser con *parser combinators* propios):
  `filtrar edad > 18 && pais == "CL" | transformar precio = precio * 1.15 | seleccionar nombre, edad, precio | ordenar precio desc | limitar 5`

El informe se entrega por separado en formato PDF.

## Requisitos
JDK/JRE 11+ y Scala 2.13.x (`scalac`, `scala`) en el `PATH`. **Sin dependencias externas.**

## Uso
```bash
./run.sh test      # compila y ejecuta las 158 pruebas
./run.sh demo      # demostración de ambos DSL
./run.sh query "filtrar edad > 30 | seleccionar nombre, edad | limitar 5"
./run.sh bench     # benchmarks de ejecución -> resultados/*.csv
```
`build.sbt` se incluye por comodidad pero **no fue ejecutado**; la vía verificada es `run.sh`.

## Estructura
| Ruta | Contenido |
|---|---|
| `src/main/scala/datapipe/combinators` | Biblioteca de *parser combinators* (propia) |
| `src/main/scala/datapipe/parser` | Gramática del DSL textual |
| `src/main/scala/datapipe/syntax` | Clases implícitas, type classes `ToExpr`/`Decoder`, DSL embebido |
| `src/main/scala/datapipe/{ast,runtime,errors,viz}` | AST, intérprete, CSV, errores, exportador Graphviz |
| `src/test/scala/datapipe` | Micro-framework de pruebas + 6 suites (158 pruebas) |
| `experimentos/errores` | 8 contratiempos del sistema de tipos reproducibles con `scalac` |
| `experimentos/scala3` | Macros ligeras (`inline`) y `extension`/`given` en Scala 3.3.4 |
| `experimentos/{compile_time,typesafety,mutacion.py}` | Mediciones de compilación, seguridad de tipos y prueba de mutación |
| `bench/Bench.scala` | Benchmarks de ejecución |
| `resultados/` | Salida de benchmarks y experimentos (se crea al ejecutarlos; no se versiona) |

## Resultados principales (detalle y limitaciones en el informe)
* Type class: **12/13** operandos inválidos rechazados al compilar (`null` atraviesa por subtipado); con `Any`: 0/13.
* Compilación: ≈41 ms/pipeline (embebido) vs ≈33 ms (AST directo) vs ≈11 ms (textual).
* Ejecución: 0,94×–2,39× el tiempo de Scala manual (1 000 – 300 000 filas).
* Pruebas de mutación: 13/14 defectos detectados (el restante, probablemente equivalente).
* Mediciones hechas en una máquina de **1 núcleo**: hay ruido de JIT; ver «Amenazas a la validez».

## Alcance y decisión de diseño

El enunciado pide seleccionar una de las extensiones presentadas. Este
prototipo tiene un único dominio (consultas sobre CSV) y un único AST, y
cada técnica cumple un rol distinto dentro de él, sin duplicar funcionalidad:

- **Clases implícitas** (enfoque principal): sintaxis embebida (`readWith`,
  `columna("x") > 18`), que produce el AST.
- **Parser combinators propios**: sintaxis textual que produce el mismo AST.
  El enunciado pide "clases de extensión y un analizador" (Objetivo 3).
- **Type classes** (`ToExpr`, `Decoder`): requeridas por la sección 6 para
  medir la seguridad de tipos (ver `experimentos/typesafety`).
- **Macros ligeras**: sección 6, probadas en Scala 3 (`experimentos/scala3`).

No se implementaron objetos extractores (ejemplo 4), por no ser necesarios
para el dominio. Los operadores sobrecargados y los bloques con funciones de
orden superior son los mecanismos que usan las clases implícitas.
