# emitsh: target=posix-2017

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
  IFS= read -r _checksum_verify_saved <"$_checksum_verify_note" || return "$?"
  if [ "$_checksum_verify_now" != "$_checksum_verify_saved" ]; then
    return 1
  fi
}
