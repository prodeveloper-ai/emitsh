#!/usr/bin/env bash
# emitsh: target=bash-3.2+ caps=mktemp
set -euo pipefail

is_any_of() {
  local _is_any_of_1
  _is_any_of_1=$1
  shift || return
  local name
  name=${_is_any_of_1##*/}
  local skipped
  for skipped in "$@"; do
    if [ "$name" = "$skipped" ]; then
      return 0
    fi
  done
  return 1
}

keep() {
  local dir
  dir="$2/${1%/*}"
  mkdir -p -- "$dir" || return
  cp -p -- "$1" "$dir"
}

# Removes the temporary folders when the script ends, or a signal ends it.
_emitsh_tmpdirs=()
_emitsh_ended=''
_emitsh_cleanup() {
  trap '' HUP INT TERM
  local _emitsh_i
  _emitsh_i=${#_emitsh_tmpdirs[@]}
  while [ "$_emitsh_i" -gt 0 ]; do
    _emitsh_i=$((_emitsh_i - 1))
    case ${_emitsh_tmpdirs[_emitsh_i]} in
      */pack-release.??????) rm -rf -- "${_emitsh_tmpdirs[_emitsh_i]}" || : ;;
    esac
  done
}
_emitsh_on_exit() {
  _emitsh_cleanup
  # Bash 3.2 gives status 0 here when a variable that is not set ends the script.
  [ "$1" -ne 0 ] || exit "${_emitsh_ended:-1}"
}
_emitsh_exit() {
  _emitsh_ended=$1
  exit "$1"
}
_emitsh_on_signal() {
  _emitsh_cleanup
  trap - "$1" EXIT
  kill -s "$1" "$$"
  # No signal ends process 1 of a container.
  exit "$2"
}
trap '_emitsh_on_exit "$?"' EXIT
trap '_emitsh_on_signal HUP 129' HUP
trap '_emitsh_on_signal INT 130' INT
trap '_emitsh_on_signal TERM 143' TERM

if [ "$#" -lt 3 ]; then
  printf 'pack-release: %s\n' "usage: $0 TARGET VERSION FOLDER..., with names to skip in SKIP, one a line" >&2
  exit 64
fi
target=$(CDPATH='' cd -- "$1" && pwd -P) || exit 1
version=$2
form='^[0-9]+([.][0-9]+)*(-[a-z]+)?$'
if [[ ! $version =~ $form ]]; then
  printf 'pack-release: %s\n' "$version is no version, such as 1.20 or 2.0-beta" >&2
  exit 64
fi
shift 2
skip=()
line=''
while IFS= read -r line || [ -n "$line" ]; do
  if [ -n "$line" ]; then
    skip+=("$line")
  fi
done <<<"${SKIP:-}"
start=$(pwd -P) || exit 1
archives=()
while [ "$#" -gt 0 ]; do
  source=$(CDPATH='' cd -- "$1" && pwd -P) || exit 1
  _emitsh_tmpdirs+=("$(mktemp -d "${TMPDIR:-/tmp}/pack-release.XXXXXX")") || exit 1
  tmp_pack_release=${_emitsh_tmpdirs[${#_emitsh_tmpdirs[@]} - 1]}
  case $tmp_pack_release in
    /*/pack-release.??????) ;;
    */pack-release.??????)
      tmp_pack_release=$PWD/$tmp_pack_release
      _emitsh_tmpdirs[${#_emitsh_tmpdirs[@]} - 1]=$tmp_pack_release
      ;;
    *)
      printf '%s\n' 'mktemp has made no folder pack-release.XXXXXX' >&2
      exit 1
      ;;
  esac
  kept=0
  mkdir "$tmp_pack_release/files"
  CDPATH='' cd -- "$source"
  file=''
  while IFS= read -r -d '' file || [ -n "$file" ]; do
    if [[ $file != */.git/* ]] && ! is_any_of "$file" ${skip[@]+"${skip[@]}"}; then
      keep "$file" "$tmp_pack_release/files"
      kept=$((kept + 1))
    fi
  done < <(find . -type f -print0 || touch "$tmp_pack_release/failed")
  if [ -e "$tmp_pack_release/failed" ]; then
    printf 'pack-release: %s\n' "cannot read all of $source" >&2
    exit 1
  fi
  if [ "$kept" -eq 0 ]; then
    printf 'pack-release: %s\n' "nothing to pack in $source" >&2
    exit 1
  fi
  name=${source##*/}
  archive="$target/$name-$version.tar"
  tar -cf "$tmp_pack_release/archive" -C "$tmp_pack_release/files" .
  mv -f -- "$tmp_pack_release/archive" "$archive"
  printf '%s: %s files\n' "$archive" "$kept"
  archives+=("$archive")
  CDPATH='' cd -- "$start"
  shift
done
sum=$(cat -- ${archives[@]+"${archives[@]}"} | cksum) || exit 1
printf '%s archives, checksum %s\n' "${#archives[@]}" "${sum%%' '*}"
_emitsh_ended=$?
