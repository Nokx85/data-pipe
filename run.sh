#!/usr/bin/env bash
# Uso: ./run.sh [compile|test|demo|bench|clean|query "<pipeline>"]
# Requiere: JDK/JRE 11+ y Scala 2.13.x (scalac, scala) en el PATH.
set -euo pipefail
cd "$(dirname "$0")"
export JAVA_OPTS="${JAVA_OPTS:-} -Dfile.encoding=UTF-8 -Dstdout.encoding=UTF-8 -Dstderr.encoding=UTF-8"
OUT=target/classes
TOUT=target/test-classes
FLAGS="-encoding UTF-8 -deprecation -feature -Xlint:unused -Wconf:cat=unused:w"

compile() {
  mkdir -p "$OUT"
  scalac $FLAGS -d "$OUT" $(find src/main -name '*.scala')
}
compile_tests() {
  mkdir -p "$TOUT"
  scalac $FLAGS -cp "$OUT" -d "$TOUT" $(find src/test -name '*.scala')
}

case "${1:-all}" in
  clean)   rm -rf target ;;
  compile) compile ;;
  test)    compile && compile_tests && scala -cp "$OUT:$TOUT" datapipe.testing.RunAll ;;
  demo)    compile && scala -cp "$OUT" datapipe.Main ;;
  query)   compile && scala -cp "$OUT" datapipe.Main "datos/clientes.csv" "$2" ;;
  bench)   export JAVA_OPTS="$JAVA_OPTS -Xmx2g"; compile && mkdir -p target/bench && scalac $FLAGS -cp "$OUT" -d target/bench bench/Bench.scala && scala -cp "$OUT:target/bench" datapipe.bench.Bench "${2:-resultados}" ;;
  all)     "$0" test && "$0" demo ;;
  *) echo "uso: $0 [compile|test|demo|bench|clean|query \"<pipeline>\"]"; exit 2 ;;
esac
