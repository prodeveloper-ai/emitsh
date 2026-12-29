#!/bin/sh
# emitsh: target=posix-2017
set -eu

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

checksum_note_of() {
  _checksum_note_of_dir=$(dirname -- "$1") || return 1
  _checksum_note_of_name=$(basename -- "$1") || return 1
  printf '%s\n' "$_checksum_note_of_dir/$_checksum_note_of_name.sum"
}

checksum_of() {
  _checksum_of_tmp=$(cksum <"$1") || return 1
  printf '%s\n' "${_checksum_of_tmp%%' '*}"
}

checksum_save() {
  _checksum_save_sum=$(checksum_of "$1") || return 1
  _checksum_save_note=$(checksum_note_of "$1") || return 1
  printf '%s\n' "$_checksum_save_sum" >"$_checksum_save_note"
}

checksum_verify() {
  _checksum_verify_now=$(checksum_of "$1") || return 1
  _checksum_verify_note=$(checksum_note_of "$1") || return 1
  _checksum_verify_saved=''
  IFS= read -r _checksum_verify_saved <"$_checksum_verify_note" || return
  if [ "$_checksum_verify_now" != "$_checksum_verify_saved" ]; then
    return 1
  fi
}

if [ "$#" -ne 2 ]; then
  printf '%s\n' "usage: $0 SOURCE TARGET" >&2
  exit 64
fi
source=$1
name=$(archive_name_of "$source") || exit 1
packed=$(archive_pack "$source" "$2" "$name") || exit 1
checksum_save "$packed"
if ! checksum_verify "$packed"; then
  printf '%s\n' "$packed has changed while it was written" >&2
  exit 1
fi
sum=$(checksum_of "$packed") || exit 1
printf '%s\n' "$packed $sum"
