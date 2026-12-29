#!/bin/sh
# emitsh: target=posix-2017
set -eu

if [ "$#" -ne 2 ]; then
  printf '%s\n' "usage: $0 FOLDER REPORT" >&2
  exit 64
fi
here=$(dirname -- "$0") || exit 1
. "$here/log.sh"
from=$1
report=$2
if ! [ -d "$from" ]; then
  printf '%s\n' "no folder $from" >&2
  exit 1
fi
# emitsh:raw
readonly from report
log_info "reading $from"
total=0
{
  for file in "${from:?}"/*.log; do
    [ -e "$file" ] || [ -L "$file" ] || continue
    if [ -f "$file" ]; then
      name=$(basename -- "$file") || exit 1
      lines=$(count_lines "$file") || lines=''
      lines=${lines#"${lines%%[![:blank:]]*}"}
      lines=${lines%"${lines##*[![:blank:]]}"}
      case "${lines#-}" in
        ''|*[!0123456789]*|0?*) exit 1 ;;
      esac
      printf '%s\n' "${name%.log} $lines"
      total=$((total + lines))
    fi
  done
  printf '%s\n' "total $total"
} >"$report"
log_info "wrote $report"
