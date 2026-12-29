package externalcaller

import emitsh.{run as sh, *}

/** Goldens for traps, temporary folders and the checks at the start. */
object TrapGoldens:
  private val P  = Target.Posix2017
  private val mk = P.withCaps(Caps.mktemp)

  private val note = P.shFn1[Str, Silent]("note"): text =>
    sh(cmd("date").stdoutToStderr)
    sh(echo(text).stdoutToStderr)

  def traps = P.script:
    val lock = define("lock", path("/tmp/my lock"))
    onTrap(Signal.EXIT)(sh(cmd("rm", "-f", "--", lock)))
    onTrap(Signal.INT, Signal.TERM):
      val status = defineLastStatus("status")
      subshell()(sh(cmd("a")))
      sh(note(str"stopped at $status"))
      sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"it's $lock\n")))
      exit(1)
    onTrap(Signal.QUIT)(())
    sh(note("begins"))
    resetTrap(Signal.INT, Signal.HUP)

  private val packs = mk.shFn1[Path, Silent]("packs"): file =>
    val parts = mktempDir("parts")
    sh(cmd("split", file, parts / "part-"))

  def folders = mk.script:
    val tmp = mktempDir("my-work")
    sh(cmd("sort", path("list")).redirectStdout(tmp / "sorted"))
    sh(packs(tmp / "sorted"))
    onTrap(Signal.QUIT)(exit(3))
    when(!isNonEmptyFile(tmp / "sorted"))(exit(0))

  def marked = mk.script:
    val list = define("list", arg[Path](1))
    val tmp  = mktempDir("work")
    sh(cmd("sort", list).redirectStdout(tmp / "sorted"))
    when(isFile(tmp / "none"))(exit(0))
    when(isFile(tmp / "one"))(exit(4))

  trait Jq extends Capability
  trait Gnu extends Capability
  private val jq  = ext.declareCapability[Jq]("jq", Some(cmd("jq", "--version")))
  private val gnu = ext.declareCapability[Gnu]("gnu-date", Some(cd(path("/")) && cmd("date", "-d", "@0")))

  def guarded = P.withCaps(jq & gnu).script:
    sh(cmd("command", "-p", "git", "status"))
    sh(cmd("/bin/ls") && cmd("test", "-f", "a") && cmd("./here"))
    sh(cmd(arg[Path](1)))
    when(succeeds(cmd("jq", ".")))(sh(note("odd")))

  private val guards = CompileConfig(emitCommandGuard = true, emitCapabilityGuard = true)

  def all: List[Goldens.Golden] = List(
    Goldens.posix(
      "traps",
      () => traps,
      """
        |note() {
        |  date >&2 || return "$?"
        |  printf '%s\n' "$1" >&2
        |}
        |
        |lock='/tmp/my lock'
        |trap 'rm -f -- "$lock"' EXIT
        |trap '
        |  status=$?
        |  (
        |    a
        |  )
        |  (exit "$?") || exit "$?"
        |  note "stopped at $status"
        |  cat <<EOF
        |it'\''s $lock
        |EOF
        |  exit 1
        |' INT TERM
        |trap ':' QUIT
        |note begins
        |trap - INT HUP
        |"""
    ),
    Goldens.Golden(
      "temporary folders",
      () => folders,
      """#!/bin/sh
        |# emitsh: target=posix-2017 caps=mktemp
        |set -eu
        |
        |packs() {
        |  _emitsh_tmp_2=$(mktemp -d "${TMPDIR:-/tmp}/parts.XXXXXX") || return 1
        |  case $_emitsh_tmp_2 in
        |    /*/parts.??????) ;;
        |    */parts.??????) _emitsh_tmp_2=$PWD/$_emitsh_tmp_2 ;;
        |    *)
        |      printf '%s\n' 'mktemp has made no folder parts.XXXXXX' >&2
        |      return 1
        |      ;;
        |  esac
        |  _packs_tmp_parts=$_emitsh_tmp_2
        |  split "$1" "$_packs_tmp_parts/part-"
        |}
        |
        |# Removes the temporary folders when the script ends, or a signal ends it.
        |_emitsh_tmp_1=''
        |_emitsh_tmp_2=''
        |_emitsh_cleanup() {
        |  trap '' HUP INT TERM
        |  case $_emitsh_tmp_2 in */parts.??????) rm -rf -- "$_emitsh_tmp_2" || : ;; esac
        |  case $_emitsh_tmp_1 in */my-work.??????) rm -rf -- "$_emitsh_tmp_1" || : ;; esac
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
        |_emitsh_tmp_1=$(mktemp -d "${TMPDIR:-/tmp}/my-work.XXXXXX") || exit 1
        |case $_emitsh_tmp_1 in
        |  /*/my-work.??????) ;;
        |  */my-work.??????) _emitsh_tmp_1=$PWD/$_emitsh_tmp_1 ;;
        |  *)
        |    printf '%s\n' 'mktemp has made no folder my-work.XXXXXX' >&2
        |    exit 1
        |    ;;
        |esac
        |tmp_my_work=$_emitsh_tmp_1
        |sort list >"$tmp_my_work/sorted"
        |packs "$tmp_my_work/sorted"
        |trap 'exit 3' QUIT
        |if ! [ -s "$tmp_my_work/sorted" ]; then
        |  exit 0
        |fi
        |""".stripMargin
    ),
    Goldens.Golden(
      "temporary folders and a value that may be missing",
      () => marked,
      """#!/bin/sh
        |# emitsh: target=posix-2017 caps=mktemp
        |set -eu
        |
        |# Removes the temporary folders when the script ends, or a signal ends it.
        |_emitsh_tmp_1=''
        |_emitsh_ended=''
        |_emitsh_cleanup() {
        |  trap '' HUP INT TERM
        |  case $_emitsh_tmp_1 in */work.??????) rm -rf -- "$_emitsh_tmp_1" || : ;; esac
        |}
        |_emitsh_on_exit() {
        |  _emitsh_cleanup
        |  # Bash 3.2 gives status 0 here when a variable that is not set ends the script.
        |  [ "$1" -ne 0 ] || exit "${_emitsh_ended:-1}"
        |}
        |_emitsh_exit() {
        |  _emitsh_ended=$1
        |  exit "$1"
        |}
        |_emitsh_on_signal() {
        |  _emitsh_cleanup
        |  trap - "$1" EXIT
        |  kill -s "$1" "$$"
        |  # No signal ends process 1 of a container.
        |  exit "$2"
        |}
        |trap '_emitsh_on_exit "$?"' EXIT
        |trap '_emitsh_on_signal HUP 129' HUP
        |trap '_emitsh_on_signal INT 130' INT
        |trap '_emitsh_on_signal TERM 143' TERM
        |
        |list=$1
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
        |sort "$list" >"$tmp_work/sorted"
        |if [ -f "$tmp_work/none" ]; then
        |  _emitsh_exit 0
        |fi
        |if [ -f "$tmp_work/one" ]; then
        |  exit 4
        |fi
        |_emitsh_ended=$?
        |""".stripMargin
    ),
    Goldens.Golden(
      "guards",
      () => guarded,
      """#!/bin/sh
        |# emitsh: target=posix-2017 caps=gnu-date,jq
        |set -eu
        |
        |_emitsh_missing() {
        |  printf '%s: %s\n' "$0" "$1" >&2
        |  exit 127
        |}
        |command -v date >/dev/null 2>&1 || _emitsh_missing 'needs the command date'
        |command -v jq >/dev/null 2>&1 || _emitsh_missing 'needs the command jq'
        |
        |note() {
        |  date >&2 || return
        |  printf '%s\n' "$1" >&2
        |}
        |
        |(CDPATH='' cd -- / && date -d @0) </dev/null >/dev/null 2>&1 || _emitsh_missing 'needs the capability gnu-date'
        |(jq --version) </dev/null >/dev/null 2>&1 || _emitsh_missing 'needs the capability jq'
        |
        |command -p git status
        |/bin/ls && test -f a && ./here
        |"$1"
        |if jq .; then
        |  note odd
        |fi
        |""".stripMargin,
      guards
    ),
  )
end TrapGoldens
