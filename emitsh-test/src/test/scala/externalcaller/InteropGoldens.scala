package externalcaller

import emitsh.{run as sh, *}

/** Goldens for files that a script reads, for functions that emitsh has not written, and for raw code. */
object InteropGoldens:
  import Goldens.{Golden, posix}

  private val P  = Target.Posix2017
  private val B  = Target.Bash32
  private val mk = P.withCaps(Caps.mktemp)

  val log    = P.externShFn1[Str, Silent]("log_info")
  val count  = P.externShFn1[Path, Str]("count_files")
  val either = P.externShFnVarargs[Str]("either")

  def callsLegacy = P.script:
    val dir = define("dir", capture(cd(dirname1) && pwd()) orElse exit(1))
    source(dir / "legacy.sh")
    sh(log(str"in $dir"))
    val n = define("n", parseNum(capture(count(dir))) orElse exit(1))
    when(succeeds(either("-n", "a b", allArgs)))(sh(echo("some")))
    n := parseNum(n) orElse exit(1)
    subshell()(sh(log("apart")))
    sh(echo(n + 1))

  private def dirname1: Expr[Path] = arg[Path](1)

  private val load = P.shFn1[Path, Silent]("load"): file =>
    source(file)
    val dir = define("dir", capture(dirname(file)) orElse returnCode(1))
    source(dir / "more.sh")
    sh(log(str"loaded from $dir").redirectStdout(dir / "log"))

  def sources = P.script:
    source(path("lib.sh"))
    source(path("-x"))
    source(path("/etc/my lib.sh"))
    val file = define("file", arg[Path](1))
    source(file)
    source(arg[Path](10))
    sh(load(file))

  private val stop = P.shFn0[Silent]("stop")(sh(echo("stopped").stdoutToStderr))

  private val tidy = P.shFn1[Path, Str]("tidy"): dir =>
    val name = define("name", dir)
    unsafeRawSh("name_of=${_tidy_name##*/}")
    unsafeRawSh("""
      |# keeps the newest
      |ls -t "$1" | tail -n +2""".stripMargin)
    sh(echo(name, unsafeRawExpr[Str]("\"$name_of\"")))

  def raw = P.script:
    unsafeRawSh("umask 077")
    unsafeRawSh("trap 'stop; exit 1' INT\nif [ -t 0 ]; then\n  stty -echo\nfi", stop)
    sh(tidy(arg[Path](1)))
    val home =
      define("home", unsafeRawExpr[Path]("~root") / str"x${unsafeRawExpr[Str]("$PWD")}${unsafeRawExpr[Str]("$$")}")
    when(succeeds(cmd("ls", unsafeRawExpr[Str]("*.txt")))):
      sh(echo("texts"))
    .elif(isDir(home)):
      sh(cmd("ls", unsafeRawExpr[Str]("$LS_OPTIONS"), home))
    val list = define("list", capture(cmd("ls")) orElse sh(cmd("ls", unsafeRawExpr[Str]("*"))))
    onTrap(Signal.EXIT)(unsafeRawSh("echo 'bye'"))
    matchOn(list)(caseOf(lit("One"))(unsafeRawSh("echo one")), caseOf(glob("*"))(sh(echo("other"))))
    sh(echo(unsafeRawExpr[Num]("$#") * 2))

  def rawInFolder = mk.script:
    val tmp = mktempDir("work")
    unsafeRawSh("PATH=/opt/bin:$PATH")
    sh(cmd("tool", tmp))

  private val loud = B.shFn1[Str, Str]("loud"): text =>
    val upper = define("upper", unsafeRawExpr[Str]("\"$(printf '%s' \"$1\" | tr a-z A-Z)\""))
    unsafeRawSh("declare -A seen; seen[$upper]=1")
    sh(echo(upper, text))

  def rawBash = B.script(sh(loud(arg[Str](1))))

  val all: List[Golden] = List(
    posix(
      "a script with functions of a file",
      () => callsLegacy,
      """
        |dir=$(CDPATH='' cd -- "$1" && pwd -P) || exit 1
        |. "$dir/legacy.sh"
        |log_info "in $dir"
        |n=$(count_files "$dir") || n=''
        |case "${n#-}" in
        |  ''|*[!0123456789]*|0?*) exit 1 ;;
        |esac
        |if either -n 'a b' "$@"; then
        |  printf '%s\n' some
        |fi
        |case "${n#-}" in
        |  ''|*[!0123456789]*|0?*) exit 1 ;;
        |esac
        |(
        |  log_info apart
        |)
        |(exit "$?") || exit
        |printf '%s\n' "$((n + 1))"
        |"""
    ),
    posix(
      "files that a script reads",
      () => sources,
      """
        |load() {
        |  case $1 in
        |    */*) . "$1" || return ;;
        |    *) . "./${1:?}" || return ;;
        |  esac
        |  _load_dir=$(dirname -- "$1") || return 1
        |  . "$_load_dir/more.sh" || return
        |  log_info "loaded from $_load_dir" >"$_load_dir/log"
        |}
        |
        |. ./lib.sh
        |. ./-x
        |. '/etc/my lib.sh'
        |file=$1
        |case $file in
        |  */*) . "$file" ;;
        |  *) . "./${file:?}" ;;
        |esac
        |case ${10} in
        |  */*) . "${10}" ;;
        |  *) . "./${10:?}" ;;
        |esac
        |load "$file"
        |"""
    ),
    posix(
      "raw code",
      () => raw,
      """
        |stop() {
        |  printf '%s\n' stopped >&2
        |}
        |
        |tidy() {
        |  _tidy_name=$1
        |  # emitsh:raw
        |  name_of=${_tidy_name##*/} || return
        |  # emitsh:raw
        |  {
        |    # keeps the newest
        |    ls -t "$1" | tail -n +2
        |  } || return
        |  # emitsh:raw
        |  printf '%s\n' "$_tidy_name ""$name_of"
        |}
        |
        |# emitsh:raw
        |umask 077
        |# emitsh:raw
        |trap 'stop; exit 1' INT
        |if [ -t 0 ]; then
        |  stty -echo
        |fi
        |tidy "$1"
        |# emitsh:raw
        |home=~root/x$PWD""$$
        |# emitsh:raw
        |if ls *.txt; then
        |  printf '%s\n' texts
        |elif [ -d "$home" ]; then
        |  # emitsh:raw
        |  ls $LS_OPTIONS "$home"
        |fi
        |list=$(ls) || {
        |  # emitsh:raw
        |  ls *
        |}
        |trap '
        |  # emitsh:raw
        |  echo '\''bye'\''
        |' EXIT
        |case "$list" in
        |  One)
        |    # emitsh:raw
        |    echo one
        |    ;;
        |  *) printf '%s\n' other ;;
        |esac
        |# emitsh:raw
        |printf '%s\n' "$((($#) * 2))"
        |"""
    ),
    Golden(
      "raw code beside a temporary folder",
      () => rawInFolder,
      """
        |#!/bin/sh
        |# emitsh: target=posix-2017 caps=mktemp
        |set -eu
        |
        |# Removes the temporary folders when the script ends, or a signal ends it.
        |_emitsh_tmp_1=''
        |_emitsh_path=${PATH-}
        |_emitsh_cleanup() {
        |  trap '' HUP INT TERM
        |  PATH=$_emitsh_path
        |  case $_emitsh_tmp_1 in */work.??????) rm -rf -- "$_emitsh_tmp_1" || : ;; esac
        |}
        |_emitsh_on_signal() {
        |  _emitsh_cleanup
        |  trap - "$1" EXIT
        |  kill -s "$1" "$$"
        |  # No signal ends process 1 of a container.
        |  exit "$2"
        |}
        |trap _emitsh_cleanup EXIT
        |trap '_emitsh_on_signal HUP 129' HUP
        |trap '_emitsh_on_signal INT 130' INT
        |trap '_emitsh_on_signal TERM 143' TERM
        |
        |_emitsh_tmp_1=$(mktemp -d "${TMPDIR:-/tmp}/work.XXXXXX") || exit 1
        |case $_emitsh_tmp_1 in
        |  /*/work.??????) ;;
        |  */work.??????) _emitsh_tmp_1=$PWD/$_emitsh_tmp_1 ;;
        |  *)
        |    printf '%s\n' 'mktemp has made no folder work.XXXXXX' >&2
        |    exit 1
        |    ;;
        |esac
        |tmp_work=$_emitsh_tmp_1
        |# emitsh:raw
        |PATH=/opt/bin:$PATH
        |tool "$tmp_work"
        |""".stripMargin.stripPrefix("\n")
    ),
    Golden(
      "raw code of Bash",
      () => rawBash,
      """
        |#!/usr/bin/env bash
        |# emitsh: target=bash-3.2+
        |set -euo pipefail
        |
        |loud() {
        |  # emitsh:raw
        |  local upper
        |  upper="$(printf '%s' "$1" | tr a-z A-Z)" || return
        |  # emitsh:raw
        |  {
        |    declare -A seen; seen[$upper]=1
        |  } || return
        |  printf '%s\n' "$upper $1"
        |}
        |
        |loud "$1"
        |""".stripMargin.stripPrefix("\n")
    ),
  )
