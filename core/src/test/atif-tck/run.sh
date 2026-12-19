#!/usr/bin/env sh
# Runs zio-evals' ATIF TCK adapter (AtifTckAdapter) on the classpath `./sbta core/atifTckClasspath` wrote:
#   atif-tck --adapter zio-evals=core/src/test/atif-tck/run.sh
#   core/src/test/atif-tck/run.sh roundtrip <file>   (the document as zio-evals writes it back)
HERE=$(cd "$(dirname "$0")" && pwd)
CP="$HERE/../../../target/atif-tck-classpath"
[ -f "$CP" ] || { echo "run ./sbta core/atifTckClasspath first" >&2; exit 2; }
exec java --sun-misc-unsafe-memory-access=allow -cp "$(cat "$CP")" com.jamesward.zio_evals.atif.AtifTckAdapter "$@"
