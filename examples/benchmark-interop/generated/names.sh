# emitsh: target=posix-2017

names_slug() {
  _names_slug_dashed=$(printf %s "$1" | tr '[:upper:]' '[:lower:]' | tr -cs a-z0-9 -) || return 1
  _names_slug_name=${_names_slug_dashed#-}
  if [ -z "$_names_slug_name" ]; then
    printf '%s\n' 'a title needs a letter or a digit' >&2 || return "$?"
    return 1
  fi
  printf '%s\n' "${_names_slug_name%-}"
}
