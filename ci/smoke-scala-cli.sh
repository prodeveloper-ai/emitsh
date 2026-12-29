#!/bin/sh
# Publishes the core to a repository of its own, as a user would get it, and runs a script written in a
# single file against it with scala-cli, on both Scala versions.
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

# A copy, because scala-cli writes a folder of its own beside the source.
cp examples/single-file/Greet.scala "$work/"
cd "$work"
expected=$(printf 'Hello, %s!\na  b\n*' "$(id -un)")
for scala in 3.3.9 3.9.0; do
  scala-cli --power run --server=false --suppress-outdated-dependency-warning --scala "$scala" \
    --repository "file://$work/repository" Greet.scala </dev/null >greet.sh
  cat greet.sh
  actual=$(sh greet.sh 'a  b' '*')
  [ "$actual" = "$expected" ] || {
    printf 'Scala %s: the script printed:\n%s\n' "$scala" "$actual" >&2
    exit 1
  }
done
echo 'smoke test passed'
