#!/bin/sh
# emitsh: target=posix-2017 caps=mktemp
set -eu

usage() {
  cat <<'EOF'
usage: site-config [--host NAME] [--port N] [-o FILE] [--check PROGRAM] [--] SERVER...
Writes the configuration of a proxy for the servers, by default to site.conf.
A PROGRAM gets the new file as its argument, and the old one stays if it fails.
EOF
}

# Removes the temporary folders when the script ends, or a signal ends it.
_emitsh_tmp_1=''
_emitsh_tmp_2=''
_emitsh_ended=''
_emitsh_cleanup() {
  trap '' HUP INT TERM
  case $_emitsh_tmp_2 in */site-draft.??????) rm -rf -- "$_emitsh_tmp_2" || : ;; esac
  case $_emitsh_tmp_1 in */site-parts.??????) rm -rf -- "$_emitsh_tmp_1" || : ;; esac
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

host=localhost
port=8080
output=site.conf
check=true
while [ "$#" -gt 0 ]; do
  case "$1" in
    -h|--help)
      usage
      _emitsh_exit 0
      ;;
    --host|--port|-o|--output|--check)
      if [ "$#" -lt 2 ]; then
        printf 'site-config: %s\n' "$1 needs a value" >&2
        exit 64
      fi
      case "$1" in
        --host) host=$2 ;;
        --port)
          port=$2
          case "${port#-}" in
            ''|*[!0123456789]*|0?*)
              printf 'site-config: %s\n' "$2 is no port" >&2
              exit 64
              ;;
          esac
          ;;
        --check) check=$2 ;;
        *) output=$2 ;;
      esac
      shift 2
      ;;
    --)
      shift
      break
      ;;
    -*)
      printf 'site-config: %s\n' "there is no option $1" >&2
      exit 64
      ;;
    *) break ;;
  esac
done
if [ "$#" -eq 0 ]; then
  printf 'site-config: %s\n' 'name at least one server' >&2
  exit 64
fi
if ! { [ "$port" -ge 1 ] && [ "$port" -le 65535 ]; }; then
  printf 'site-config: %s\n' "$port is no port" >&2
  exit 64
fi
_emitsh_tmp_1=$(mktemp -d "${TMPDIR:-/tmp}/site-parts.XXXXXX") || exit 1
case $_emitsh_tmp_1 in
  /*/site-parts.??????) ;;
  */site-parts.??????) _emitsh_tmp_1=$PWD/$_emitsh_tmp_1 ;;
  *)
    printf '%s\n' 'mktemp has made no folder site-parts.XXXXXX' >&2
    exit 1
    ;;
esac
tmp_site_parts=$_emitsh_tmp_1
_emitsh_tmp_2=$(mktemp -d "${TMPDIR:-/tmp}/site-draft.XXXXXX") || exit 1
case $_emitsh_tmp_2 in
  /*/site-draft.??????) ;;
  */site-draft.??????) _emitsh_tmp_2=$PWD/$_emitsh_tmp_2 ;;
  *)
    printf '%s\n' 'mktemp has made no folder site-draft.XXXXXX' >&2
    exit 1
    ;;
esac
tmp_site_draft=$_emitsh_tmp_2
for server in "$@"; do
  printf '    server %s;\n' "$server" >>"$tmp_site_parts/servers"
done
{
  printf '%s\n' 'upstream site {'
  sort -u "$tmp_site_parts/servers"
  printf '%s\n' '}'
  cat <<EOF
server {
    listen $port;
    server_name $host;
EOF
  cat <<'EOF'
    location / {
        proxy_pass http://site;
        proxy_set_header Host $host;
        proxy_set_header X-Real-IP $remote_addr;
    }
}
EOF
} >"$tmp_site_draft/site.conf"
if ! "$check" "$tmp_site_draft/site.conf" >"$tmp_site_parts/log" 2>&1; then
  printf '%s\n' "site-config: $check does not accept the file:" >&2
  cat "$tmp_site_parts/log" >&2
  exit 1
fi
if ! { cp -- "$tmp_site_draft/site.conf" "$output.$$" && mv -f -- "$output.$$" "$output"; }; then
  rm -f -- "$output.$$"
  exit 1
fi
printf '%s\n' "$output is written"
_emitsh_ended=$?
