# emitsh: target=posix-2017

archive_name_of() {
  _archive_name_of_dir=$(CDPATH='' cd -- "$1" && pwd -P) || return 1
  basename -- "$_archive_name_of_dir"
}

archive_pack() {
  _archive_pack_dir=$(CDPATH='' cd -- "$2" && pwd -P) || return 1
  _archive_pack_file="$_archive_pack_dir/$3.tar"
  _archive_pack_tmp="$_archive_pack_dir/.$3.part"
  if ! tar -cf - -C "$1" . >"$_archive_pack_tmp"; then
    rm -f -- "$_archive_pack_tmp" || return "$?"
    return 1
  fi
  mv -f -- "$_archive_pack_tmp" "$_archive_pack_file" || return "$?"
  printf '%s\n' "$_archive_pack_file"
}
