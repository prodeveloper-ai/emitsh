# Functions that the old scripts share. Read it with `.`.

log_info() {
  echo "[info] $*"
}

count_lines() {
  wc -l < "$1"
}
