package externalcaller

import emitsh.{run as sh, *}

/** Goldens for functions, namespaces and libraries. */
object FunctionGoldens:
  object git:
    given Namespace = Namespace("git")

    val root = Target.Posix2017.shFn1[Path, Path]("root"): file =>
      val dir = define("dir", capture(dirname(file)) orElse returnCode(1))
      sh(cd(dir) && cmd("git", "rev-parse", "--show-toplevel"))

    val requireClean = Target.Posix2017.shFn1[Path, Silent]("require_clean"): file =>
      val dir = define("dir", capture(root(file)) orElse returnCode(1))
      when(!succeeds(cmd("git", "-C", dir, "diff", "--quiet"))):
        sh(echo(str"$dir has changes").stdoutToStderr)
        returnCode(2)
  end git

  val log = Target.Posix2017.shFnVarargs1[Str, Silent]("log"): level =>
    forEach("line", allArgs): line =>
      sh(printf("%s: %s\n", level, line).stdoutToStderr)

  val sum = Target.Posix2017.shFn2[Num, Num, Str]("sum")((a, b) => sh(echo(a + b)))

  def functions = Target.Posix2017.script:
    val dir = define("dir", arg[Path](1))
    sh(git.requireClean(dir))
    val root = define("root", capture(git.root(dir)) orElse exit(1))
    sh(log("note", root, "two  words", allArgs))
    when(succeeds(git.requireClean(root) && log("ok")))(exit(0))
    val n = define("n", parseNum(capture(sum(3, argCount))) orElse exit(1))
    sh(sum(n, -1).redirectStdout(path("/dev/null")) || log("no sum"))

  /** Every kind of statement in a function, at its end and before it. */
  val everything = Target.Posix2017.shFn1[Path, Str]("everything"): file =>
    sh(cmd("a") && cmd("b"))
    sh(cmd("a") || cmd("b"))
    sh(cmd("a") || trueCmd)
    val x = define("x", capture(cmd("a")))
    x := capture(cmd("b")) orElse sh(cmd("c"))
    x := capture(cmd("b")) orElse { sh(cmd("c")); sh(cmd("d")) }
    val n = define("n", parseNum(x) orElse returnCode(3))
    n := parseNum(x) orDefault { sh(cmd("c")); 4 }
    execRedirects(Redirect.read(3, file))
    subshell():
      sh(cd(file))
      sh(cmd("a"))
    group(Redirect.stdoutTo(file)):
      sh(cmd("a"))
    whileRead("line", Redirect.stdinFrom(file)): line =>
      when(isEmpty(line))(continueLoop())
      sh(cmd("a", line, n))
    val job = background("job", cmd("a"))
    waitFor(job)
    matchOn(x)(caseOf(lit("a"))(sh(cmd("a"))), caseOf(glob("*")) { sh(cmd("b")); sh(cmd("c")) })
    when(isFile(file)):
      sh(cmd("a"))
      sh(cmd("b"))
    .otherwise:
      subshell()(sh(cmd("c")))

  def inFunctions = Target.Posix2017.script(sh(everything(path("f"))))
  def library     = Target.Posix2017.library(git.requireClean, log)

  // A def, because the goldens are built with `posix` of an object that lists these.
  def all: List[Goldens.Golden] = List(
    Goldens.posix(
      "functions",
      () => functions,
      """
        |git_root() {
        |  _git_root_dir=$(dirname -- "$1") || return 1
        |  CDPATH='' cd -- "$_git_root_dir" && git rev-parse --show-toplevel
        |}
        |
        |git_require_clean() {
        |  _git_require_clean_dir=$(git_root "$1") || return 1
        |  if ! git -C "$_git_require_clean_dir" diff --quiet; then
        |    printf '%s\n' "$_git_require_clean_dir has changes" >&2 || return
        |    return 2
        |  fi
        |}
        |
        |log() {
        |  _log_1=$1
        |  shift || return
        |  for _log_line in "$@"; do
        |    printf '%s: %s\n' "$_log_1" "$_log_line" >&2 || return
        |  done
        |}
        |
        |sum() {
        |  printf '%s\n' "$(($1 + $2))"
        |}
        |
        |dir=$1
        |git_require_clean "$dir"
        |root=$(git_root "$dir") || exit 1
        |log note "$root" 'two  words' "$@"
        |if git_require_clean "$root" && log ok; then
        |  exit 0
        |fi
        |n=$(sum 3 "$#") || n=''
        |case "${n#-}" in
        |  ''|*[!0123456789]*|0?*) exit 1 ;;
        |esac
        |sum "$n" -1 >/dev/null || log 'no sum'
        |"""
    ),
    Goldens.posix(
      "every statement in a function",
      () => inFunctions,
      """
        |everything() {
        |  a && b || return
        |  a || b || return
        |  a || true
        |  _everything_x=$(a) || return
        |  _everything_x=$(b) || c || return
        |  _everything_x=$(b) || {
        |    c || return
        |    d || return
        |  }
        |  _everything_n=$_everything_x
        |  case "${_everything_n#-}" in
        |    ''|*[!0123456789]*|0?*) return 3 ;;
        |  esac
        |  _everything_n=$_everything_x
        |  case "${_everything_n#-}" in
        |    ''|*[!0123456789]*|0?*)
        |      c || return
        |      _everything_n=4
        |      ;;
        |  esac
        |  exec 3<"$1" || return
        |  (
        |    CDPATH='' cd -- "$1" || exit
        |    a
        |  ) || return
        |  {
        |    a || return
        |  } >"$1" || return
        |  _everything_line=''
        |  while IFS= read -r _everything_line || [ -n "$_everything_line" ]; do
        |    if [ -z "$_everything_line" ]; then
        |      continue
        |    fi
        |    a "$_everything_line" "$_everything_n" || return
        |  done <"$1" || return
        |  a &
        |  _everything_job=$!
        |  wait "$_everything_job" || return
        |  case "$_everything_x" in
        |    a) a || return ;;
        |    *)
        |      b || return
        |      c || return
        |      ;;
        |  esac
        |  if [ -f "$1" ]; then
        |    a || return
        |    b
        |  else
        |    (
        |      c
        |    )
        |  fi
        |}
        |
        |everything f
        |"""
    ),
    Goldens.Golden(
      "a library",
      () => library,
      """# emitsh: target=posix-2017
        |
        |git_root() {
        |  _git_root_dir=$(dirname -- "$1") || return 1
        |  CDPATH='' cd -- "$_git_root_dir" && git rev-parse --show-toplevel
        |}
        |
        |git_require_clean() {
        |  _git_require_clean_dir=$(git_root "$1") || return 1
        |  if ! git -C "$_git_require_clean_dir" diff --quiet; then
        |    printf '%s\n' "$_git_require_clean_dir has changes" >&2 || return "$?"
        |    return 2
        |  fi
        |}
        |
        |log() {
        |  _log_1=$1
        |  shift || return "$?"
        |  for _log_line in "$@"; do
        |    printf '%s: %s\n' "$_log_1" "$_log_line" >&2 || return "$?"
        |  done
        |}
        |""".stripMargin
    ),
  )
end FunctionGoldens
