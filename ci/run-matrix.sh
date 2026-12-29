#!/bin/sh
# Starts the pinned shells of ci/shells.tsv in containers, runs the tests against them on every Scala
# version, and removes the containers. Then it runs the tests of the examples once more, with scripts that
# shfmt has formatted: whoever formats a generated script must not get another one (NFR-6).
#
#   ci/run-matrix.sh                         every suite, on Scala 3.3 LTS and on the current Scala 3
#   ci/run-matrix.sh "benchmarkLauncher/testFull"   any sbt commands instead, here Benchmark 1 alone
#
# Needs podman or docker (EMITSH_ENGINE chooses), sbt and a JDK. The containers have no network, and
# of this machine they see only a temporary work folder.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
engine=${EMITSH_ENGINE:-$(command -v podman >/dev/null 2>&1 && echo podman || echo docker)}
shellcheck_image=docker.io/koalaman/shellcheck@sha256:c9a9cafadb136460fb5a362f6d111427486be1762adb3493d80a56a53c1cc00f
# shfmt 3.15.0, from the project mvdan/sh
shfmt_image=docker.io/mvdan/shfmt@sha256:4c931dbe323812524e4ca7bd8d845eca0733067ad89123d518d2a4aa5c886a25
work=$(mktemp -d "${TMPDIR:-/tmp}/emitsh-matrix.XXXXXX")
case $engine in
  podman) user='--userns=keep-id' ;;
  *) user="--user=$(id -u):$(id -g)" ;;
esac

services=$(grep -v '^#' "$root/ci/shells.tsv" | cut -f 3,4 | sort -u)
names=$(printf '%s\n' "$services" | cut -f 1)
stop() {
  for s in $names; do "$engine" rm -f "emitsh-$s" >/dev/null 2>&1 || :; done
  rm -rf -- "$work"
}
trap stop EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

printf '%s\n' "$services" | while IFS="$(printf '\t')" read -r service image; do
  "$engine" run -d --init --network=none "$user" -v "$work:$work" --entrypoint sleep \
    --name "emitsh-$service" "$image" 86400 >/dev/null
done

export EMITSH_MATRIX="$root/ci/shells.tsv" EMITSH_ENGINE="$engine" EMITSH_WORK="$work"
export EMITSH_SHELLCHECK_IMAGE="$shellcheck_image"
cd "$root"
# The tests are compiled afresh: many of them are snippets that the compiler checks while it compiles the test, and sbt
# keeps their old results when only the inside of a macro has changed.
# --server: sbt's client would hand the work to a server that was started without these variables
if [ "$#" -gt 0 ]; then
  sbt --server "$@" </dev/null
else
  sbt --server '+emitshCore/Test/clean' '+emitshTest/Test/clean' '+testFull' </dev/null
  # On one version of Scala: the first run has shown that both make the same scripts.
  EMITSH_SHFMT_IMAGE=$shfmt_image sbt --server 'emitshTest/testOnly emitsh.test.ShfmtSuite' benchmarkLauncher/testFull \
    benchmarkFlagsConfig/testFull benchmarkBash32/testFull demoLibs/testFull benchmarkInterop/testFull </dev/null
fi
