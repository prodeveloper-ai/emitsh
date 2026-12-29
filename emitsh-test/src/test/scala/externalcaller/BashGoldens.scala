package externalcaller

import emitsh.*
import emitsh.bash32.*

/** Scripts for Bash and the shell they must compile to, as in [[Goldens]]. */
object BashGoldens:
  private val B = Target.Bash32

  def arrays = B.script:
    val files = defineArray("files", "a b", path("/tmp") / "x", allArgs)
    val none  = defineArray[Path]("none")
    val sizes = defineArray("sizes", 10, 20)
    val n     = define("n", 1)
    files.append("last", str"$n")
    files(0) = "first"
    files(n + 1) = sizes(n)
    sizes(files.length - 1) = 30
    run(printf("%s\n", files.all, none.all, files(0), str"${files(n)}: ${files.length} files"))
    forEach("file", files.all)(file => run(echo(file)))

  /** Without the braces a missing element would count as 0, also under `set -u`. */
  def sums = B.script:
    val sizes = defineArray("sizes", 10, 20)
    val n     = define("n", sizes(0) + sizes(sizes.length - 1) * 2)
    run(echo(sizes(n - 50) + 1))

  def conditions = B.script:
    val name  = define("name", arg[Str](1))
    val regex = define("regex", "^v([0-9]+)[.]")
    when(name.matchesGlob(glob("*.tar.gz")))(run(echo("archive")))
    when((name.matchesGlob(lit("a*")) || name.matchesRegex(regex)) && !nonEmpty(name))(run(echo("both")))
      .elif(isFile(path("x")) && name.matchesRegex(regex) || succeeds(trueCmd))(run(echo("mixed")))
    loopWhile(!name.matchesGlob(glob("?")))(name := name.stripPrefix(glob("?")))

  def words = B.script:
    val tab = define("tab", ansiC("\\t"))
    run(printf("%s\n", ansiC("it\\'s\\n"), str"a${ansiC("\\t")}$tab", bashSource0))
    run(cmd("cat").hereString(tab))
    whileRead("line", hereString(str"$tab b"))(line => run(echo(line)))

  def reading = B.script:
    val files = defineArray[Str]("files")
    whileReadNul("file", procSubIn(cmd("find", ".", "-type", "f", "-print0") || cmd("touch", "failed"))): file =>
      files.append(file)
    run(cmd("sort").stdinFromProcess(printf("%s\n", files.all) || trueCmd))
    run(cmd("make").stdoutToProcess(cmd("tee", "log") || trueCmd))

  private val report = B.shFn2[Str, Num, Str]("report") { (dir, limit) =>
    val count = define("count", capture(cmd("ls", dir)) orElse returnCode(1))
    val found = defineArray("found", dir, "x y")
    val last  = defineLastStatus("last")
    forEach("item", found.all)(item => run(echo(item, limit + 1, last)))
    val job = background("job", cmd("sleep", 1))
    waitFor(job)
    run(echo(count))
  }

  private val posixName = Target.Posix2017.shFn1[Str, Str]("posix_name") { text =>
    val short = define("short", text)
    run(echo(short))
  }

  def functions = B.script:
    val count = define("count", 3)
    run(report("a", count))
    run(posixName("b"))

  private val fresh = B.withCaps(Caps.mktemp).shFn1[Str, Silent]("fresh") { text =>
    val dir = mktempDir("work")
    run(cmd("touch", dir / text))
  }

  def folders = B.withCaps(Caps.mktemp).script:
    forEach("i", 1, 2) { i =>
      val dir = mktempDir("loop")
      run(cmd("touch", dir / i))
    }
    run(fresh("a"))
    run(fresh("b"))

  private val shown = B.shFn0[Str]("shown") {
    run(cmd("date"))
    forEach("i", 1, 2) { i =>
      val status = defineLastStatus("status"); run(echo(i, status))
    }
  }

  /** The first program of each pipe can end before it has written all. */
  def lastStatus = B.script:
    val first = define("first", capture(cmd("yes") | cmd("head", "-n", 1)).unsafeLastStatus orElse exit(1))
    val all   = define("all", capture(shown()).unsafeLastStatus)
    run(echo(first, all, capture(cmd("date") | cmd("cat")).unsafeInline))

  private val newest = B.shFn1[Path, Str]("newest") { dir =>
    val last = define("last", "")
    forEachFile("file", dir, glob("*.log"))(file => last := file)
    run(echo(last))
  }

  def filesInFunction = B.script(run(newest(path("logs"))))

  private val head = "#!/usr/bin/env bash\n# emitsh: target=bash-3.2+\nset -euo pipefail\n"

  private def bash(name: String, script: () => Script[?, ?], shell: String, first: String = head): Goldens.Golden =
    Goldens.Golden(name, script, s"$first\n${shell.stripMargin.stripPrefix("\n")}")

  def all: List[Goldens.Golden] = List(
    bash(
      "arrays",
      () => arrays,
      """
        |files=('a b' /tmp/x "$@")
        |none=()
        |sizes=(10 20)
        |n=1
        |files+=(last "$n")
        |files[0]=first
        |files[n + 1]=${sizes[n]}
        |sizes[${#files[@]} - 1]=30
        |printf '%s\n' ${files[@]+"${files[@]}"} ${none[@]+"${none[@]}"} "${files[0]}" "${files[n]}: ${#files[@]} files"
        |for file in ${files[@]+"${files[@]}"}; do
        |  printf '%s\n' "$file"
        |done
        |"""
    ),
    bash(
      "only the last status",
      () => lastStatus,
      """
        |shown() {
        |  local i
        |  date || return
        |  for i in 1 2; do
        |    local status=$?
        |    printf '%s\n' "$i $status" || return
        |  done
        |}
        |
        |first=$(set +o pipefail; yes | head -n 1) || exit 1
        |all=$(set +o pipefail; shown)
        |printf '%s\n' "$first $all $(date | cat)"
        |"""
    ),
    bash(
      "sums of elements",
      () => sums,
      """
        |sizes=(10 20)
        |n=$((${sizes[0]} + (${sizes[${#sizes[@]} - 1]} * 2)))
        |printf '%s\n' "$((${sizes[n - 50]} + 1))"
        |"""
    ),
    bash(
      "tests in brackets",
      () => conditions,
      """
        |name=$1
        |regex='^v([0-9]+)[.]'
        |if [[ $name == *.tar.gz ]]; then
        |  printf '%s\n' archive
        |fi
        |if [[ $name == 'a*' || $name =~ $regex ]] && ! [ -n "$name" ]; then
        |  printf '%s\n' both
        |elif [ -f x ] && [[ $name =~ $regex ]] || true; then
        |  printf '%s\n' mixed
        |fi
        |while [[ $name != ? ]]; do
        |  name=${name#?}
        |done
        |"""
    ),
    bash(
      "a loop over files in a function",
      () => filesInFunction,
      """
        |newest() {
        |  local last
        |  last=''
        |  local file
        |  for file in "${1:?}"/*.log; do
        |    [ -e "$file" ] || [ -L "$file" ] || continue
        |    last=$file
        |  done
        |  printf '%s\n' "$last"
        |}
        |
        |newest logs
        |"""
    ),
    bash(
      "words of Bash",
      () => words,
      """
        |tab=$'\t'
        |printf '%s\n' $'it\'s\n' a$'\t'"$tab" "${BASH_SOURCE[0]}"
        |cat <<<"$tab"
        |line=''
        |while IFS= read -r line || [ -n "$line" ]; do
        |  printf '%s\n' "$line"
        |done <<<"$tab b"
        |"""
    ),
    bash(
      "reading records",
      () => reading,
      """
        |files=()
        |file=''
        |while IFS= read -r -d '' file || [ -n "$file" ]; do
        |  files+=("$file")
        |done < <(find . -type f -print0 || touch failed)
        |sort < <(printf '%s\n' ${files[@]+"${files[@]}"} || true)
        |make > >(tee log || true)
        |"""
    ),
    bash(
      "local variables",
      () => functions,
      """
        |posix_name() {
        |  _posix_name_short=$1
        |  printf '%s\n' "$_posix_name_short"
        |}
        |
        |report() {
        |  local count
        |  count=$(ls "$1") || return 1
        |  local -a found
        |  found=("$1" 'x y')
        |  local last=$?
        |  local item
        |  for item in ${found[@]+"${found[@]}"}; do
        |    printf '%s\n' "$item $(($2 + 1)) $last" || return
        |  done
        |  local job
        |  sleep 1 &
        |  job=$!
        |  wait "$job" || return
        |  printf '%s\n' "$count"
        |}
        |
        |count=3
        |report a "$count"
        |posix_name b
        |"""
    ),
    bash(
      "folders in an array",
      () => folders,
      """
        |fresh() {
        |  local tmp_work
        |  _emitsh_tmpdirs+=("$(mktemp -d "${TMPDIR:-/tmp}/work.XXXXXX")") || return 1
        |  tmp_work=${_emitsh_tmpdirs[${#_emitsh_tmpdirs[@]} - 1]}
        |  case $tmp_work in
        |    /*/work.??????) ;;
        |    */work.??????)
        |      tmp_work=$PWD/$tmp_work
        |      _emitsh_tmpdirs[${#_emitsh_tmpdirs[@]} - 1]=$tmp_work
        |      ;;
        |    *)
        |      printf '%s\n' 'mktemp has made no folder work.XXXXXX' >&2
        |      return 1
        |      ;;
        |  esac
        |  touch "$tmp_work/$1"
        |}
        |
        |# Removes the temporary folders when the script ends, or a signal ends it.
        |_emitsh_tmpdirs=()
        |_emitsh_cleanup() {
        |  trap '' HUP INT TERM
        |  local _emitsh_i
        |  _emitsh_i=${#_emitsh_tmpdirs[@]}
        |  while [ "$_emitsh_i" -gt 0 ]; do
        |    _emitsh_i=$((_emitsh_i - 1))
        |    case ${_emitsh_tmpdirs[_emitsh_i]} in
        |      */loop.??????|*/work.??????) rm -rf -- "${_emitsh_tmpdirs[_emitsh_i]}" || : ;;
        |    esac
        |  done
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
        |for i in 1 2; do
        |  _emitsh_tmpdirs+=("$(mktemp -d "${TMPDIR:-/tmp}/loop.XXXXXX")") || exit 1
        |  tmp_loop=${_emitsh_tmpdirs[${#_emitsh_tmpdirs[@]} - 1]}
        |  case $tmp_loop in
        |    /*/loop.??????) ;;
        |    */loop.??????)
        |      tmp_loop=$PWD/$tmp_loop
        |      _emitsh_tmpdirs[${#_emitsh_tmpdirs[@]} - 1]=$tmp_loop
        |      ;;
        |    *)
        |      printf '%s\n' 'mktemp has made no folder loop.XXXXXX' >&2
        |      exit 1
        |      ;;
        |  esac
        |  touch "$tmp_loop/$i"
        |done
        |fresh a
        |fresh b
        |""",
      head.replace("\nset", " caps=mktemp\nset")
    ),
  )
end BashGoldens
