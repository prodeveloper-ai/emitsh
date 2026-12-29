#!/bin/sh
# Publishes the core to a repository of its own, as a user would get it, and runs scripts written in a
# single file against it with scala-cli, one for a POSIX shell and one for Bash, on both Scala versions.
#
# Needs sbt, a JDK and scala-cli. Everything it writes is in target/smoke, which git ignores: no artifact
# goes to ~/.ivy2, and no build server is left running.
set -eu
root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd -P)
work=$root/target/smoke
mkdir -p "$work"

cd "$root"
# Published under the version that the script asks for, whatever the tags say.
version=$(sed -n 's|^//> using dep ai.prodeveloper::emitsh-core:||p' examples/single-file/Greet.scala)
# Only the build for Scala 3.3 LTS: Scala 3.9 can read it, and the other way round it does not work.
sbt --server "set ThisBuild / version := \"$version\"" \
  "set emitshCore / publishTo := Some(MavenCache(\"smoke\", file(\"$work/repository\")))" \
  emitshCore/publish </dev/null

# Copies, because scala-cli writes a folder of its own beside the source.
cp examples/single-file/Greet.scala examples/single-file/Logs.scala "$work/"
cd "$work"
mkdir -p logs
: >'logs/a  *.log'
: >logs/b.txt

# compile SCALA NAME: writes the script of NAME.scala to NAME.sh
compile() {
  scala-cli --power run --server=false --suppress-outdated-dependency-warning --scala "$1" \
    --repository "file://$work/repository" "$2.scala" </dev/null >"$2.sh"
  cat "$2.sh"
}

# check SCALA EXPECTED ACTUAL
check() {
  [ "$3" = "$2" ] || {
    printf 'Scala %s: the script printed:\n%s\n' "$1" "$3" >&2
    exit 1
  }
}

for scala in 3.3.9 3.9.0; do
  compile "$scala" Greet
  check "$scala" "$(printf 'Hello, %s!\na  b\n*' "$(id -un)")" "$(sh Greet.sh 'a  b' '*')"
  compile "$scala" Logs
  check "$scala" "$(printf '1 of 2 files are logs\n<a  *.log>')" "$(bash Logs.sh logs)"
done
echo 'smoke test passed'
