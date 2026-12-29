#!/bin/sh
# emitsh: target=posix-2017
set -eu

scriptDir=$(dirname -- "$0") || exit 1
here=$(CDPATH='' cd -- "$scriptDir" && pwd -P) || exit 1
project=$(CDPATH='' cd -- "$here/.." && pwd -P) || exit 1
claude --add-dir="$here/shared" --settings="$project/config/settings.json" ${1+"$@"}
