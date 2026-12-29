#!/bin/sh
# Prints how long the compiler needs for emitsh-core, for each benchmark, and for generated scripts that are long, deeply nested or
# full of operators (NFR-4). Let nothing else run beside it, or the numbers say little.
#
#   ci/compile-times.sh          on Scala 3.3 LTS and on the current Scala 3, about two minutes each
#   ci/compile-times.sh 3.3.9    on one of them
#
# Needs sbt and a JDK. No time is refused: what is too long depends on the machine, so a person has to look.
set -eu
cd "$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd -P)"
if [ "$#" -gt 0 ]; then
  exec sbt --server "++$1" compileTimes/run </dev/null
fi
exec sbt --server +compileTimes/run </dev/null
