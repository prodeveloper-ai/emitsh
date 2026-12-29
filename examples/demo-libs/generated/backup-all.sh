#!/usr/bin/env bash
# emitsh: target=bash-3.2+
set -euo pipefail

archive_name_of() {
  _archive_name_of_dir=$(CDPATH='' cd -- "$1" && pwd -P) || return 1
  basename -- "$_archive_name_of_dir"
}

archive_pack() {
  _archive_pack_dir=$(CDPATH='' cd -- "$2" && pwd -P) || return 1
  _archive_pack_file="$_archive_pack_dir/$3.tar"
  _archive_pack_tmp="$_archive_pack_dir/.$3.part"
  if ! tar -cf - -C "$1" . >"$_archive_pack_tmp"; then
    rm -f -- "$_archive_pack_tmp" || return
    return 1
  fi
  mv -f -- "$_archive_pack_tmp" "$_archive_pack_file" || return
  printf '%s\n' "$_archive_pack_file"
}

checksum_of() {
  _checksum_of_tmp=$(cksum <"$1") || return 1
  printf '%s\n' "${_checksum_of_tmp%%' '*}"
}

checksum_note_of() {
  _checksum_note_of_dir=$(dirname -- "$1") || return 1
  _checksum_note_of_name=$(basename -- "$1") || return 1
  printf '%s\n' "$_checksum_note_of_dir/$_checksum_note_of_name.sum"
}

checksum_save() {
  _checksum_save_sum=$(checksum_of "$1") || return 1
  _checksum_save_note=$(checksum_note_of "$1") || return 1
  printf '%s\n' "$_checksum_save_sum" >"$_checksum_save_note"
}

backup_one() {
  local name
  name=$(archive_name_of "$1") || return 1
  local file
  file=$(archive_pack "$1" "$2" "$name") || return 1
  checksum_save "$file" || return
  local sum
  sum=$(checksum_of "$file") || return 1
  printf '%s\n' "$file $sum"
}

if [ "$#" -lt 2 ]; then
  printf '%s\n' "usage: $0 TARGET SOURCE..." >&2
  exit 64
fi
target=$1
shift
failed=()
while [ "$#" -gt 0 ]; do
  if ! backup_one "$1" "$target"; then
    failed+=("$1")
  fi
  shift
done
if [ "${#failed[@]}" -gt 0 ]; then
  printf 'no backup of %s\n' ${failed[@]+"${failed[@]}"} >&2
  exit 1
fi
