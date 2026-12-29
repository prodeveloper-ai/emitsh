package externalcaller

import emitsh.*

/** Goldens for control flow, redirections, here-documents and expansions. */
object ControlFlowGoldens:
  def backup = Target.Posix2017.script:
    val source = define("source", arg[Path](1))
    val target = define("target", envVar[Path]("BACKUP_DIR").orDefault(path("/var/backups")))
    val keep   = define("keep", parseNum(envVar[Str]("KEEP").orDefault("7")) orElse exit(2))
    when(!isDir(source)):
      run(echo(str"$source is no folder").stdoutToStderr)
      exit(1)
    when(!isDir(target)):
      run(cmd("mkdir", "-p", "--", target))
    .elif(!isWritable(target) || (nonEmpty(target) && keep < 1)):
      exit(1)
    .otherwise:
      run(echo(str"keeping $keep in $target"))
    val name = define("name", source.stripLongestPrefix(glob("*/")))
    subshell():
      run(cd(source))
      run(cmd("tar", "-cf", target / str"${name.orDefault("root")}.tar", "."))
    val count = define("count", 0)
    whileRead("line", Redirect.stdinFrom(source / "list")): line =>
      when(isEmpty(line))(continueLoop())
      count := count + 1
      when(count === keep)(breakLoop())
      run(printf("%s %s\n", count, line))
    run(echo(str"$count files"))

  def options = Target.Posix2017.script:
    val verbose = define("verbose", 0)
    val output  = define("output", path("/dev/stdout"))
    loopWhile(argCount > 0):
      matchOn(arg[Str](1))(
        caseOf(lit("-v"), lit("--verbose")) { verbose := verbose + 1 },
        caseOf(glob("--output=*")) { output := path("./") / arg[Str](1).stripPrefix(lit("--output=")) },
        caseOf(lit("--")) {
          shift()
          breakLoop()
        },
        caseOf(glob("-?*")) {
          run(echo(str"unknown option ${arg[Str](1)}").stdoutToStderr)
          exit(2)
        },
        caseOf(glob("*"))(breakLoop()),
      )
      shift()
    setArgs("first", allArgs, "it's", verbose)
    forEach("item", allArgs)(item => run(echo(item).appendStdout(output)))

  def conditions = Target.Posix2017.script:
    val a     = define("a", arg[Path](1))
    val n     = define("n", argCount)
    val check = cmd("check")
    when(isFile(a) && exists(a) && isReadable(a) && isWritable(a) && isExecutable(a) && isNonEmptyFile(a) &&
      isSymlink(a))(run(check))
    when(isFile(a) || isDir(a) && exists(a))(run(check))
    when((isFile(a) || isDir(a)) && exists(a))(run(check))
    when(!(isFile(a) || isDir(a)))(run(check))
    when(!(!isFile(a)))(run(check))
    when(!isFile(a) && !succeeds(check && check))(run(check))
    when(succeeds(check || check) && !succeeds(check | check))(run(check))
    when(a === "/" ||
      (a !== n) || n === 5 ||
      (n !== n + 1) || n < 5 || n <= 5 || 3 > n || 3 >= n)(run(check))
    when(isFile(a)):
      ()
    .otherwise:
      ()

  def loops = Target.Posix2017.script:
    val n = define("n", 0)
    loopUntil(n >= 3):
      n := n + 1
    forEach("i", 1, 2, n + 1, Redirect.stdoutTo(path("out")), Redirect.stderrToStdout): i =>
      forEach("word", "a b", "*", str"$i-$n"): word =>
        when(word === "x")(breakLoop(2)).elif(word === "y")(continueLoop(2))
        run(echo(word))
    forEach("nothing")(nothing => run(echo(nothing)))
    loopWhile(succeeds(trueCmd)):
      val port = define("port", parseNum(arg[Str](1)) orElse breakLoop())
      run(echo(port))

  def hereDocs = Target.Posix2017.script:
    val name = define("name", "World")
    val page =
      hereDocExpanded("EOF", str"Hello, $name!\n\tcosts $$5 `now` \"quoted\" \\ ${name.orDefault("no name")}\n")
    run(cmd("cat").hereDoc(page))
    run(cmd("cat").hereDoc(hereDocLiteral("END", "as it is: $name `x` \\ '")))
    run(cmd("cat").hereDoc(hereDocLiteral("END", "")) &&
      cmd("cat", "-").hereDoc(hereDocLiteral("B", "second\n")).stdoutToStderr)
    when(succeeds(cmd("grep", "-q", "x").hereDoc(hereDocLiteral("END", "x")))):
      run(cmd("sort").hereDoc(hereDocLiteral("END", "b\n  a\n")) | cmd("tr", "a", "b"))
    whileRead("line", Redirect.hereDoc(page)): line =>
      run(echo(line))
    val text = define(
      "text",
      capture(cmd("cat").hereDoc(hereDocExpanded(
        "EOF",
        str"in $name: ${capture(cmd("cat").hereDoc(hereDocLiteral("END", "x"))).unsafeInline}!"
      )) && pwd()) orElse {
        run(cmd("cat").hereDoc(hereDocLiteral("END", "failed")).stdoutToStderr)
        exit(1)
      }
    )
    group(Redirect.stdoutTo(path("copy")), Redirect.hereDoc(3, hereDocExpanded("EOF", text))):
      run(cmd("cat").redirectFd(Redirect.duplicateInput(0, 3)))
    matchOn(text, Redirect.hereDoc(page))(caseOf(glob("*"))(run(cmd("cat").hereDoc(page))))

  def jobs = Target.Posix2017.script:
    val first  = background("first", cmd("sleep", 1))
    val second = background("second", cmd("cat").hereDoc(hereDocLiteral("END", "text")) && cmd("sleep", 2))
    waitFor(first, second)
    execRedirects(Redirect.write(3, path("log file")), Redirect.append(4, path("log")), Redirect.read(5, path("in")))
    run(echo("x").redirectFd(Redirect.duplicate(1, 3)).redirectFd(Redirect.close(4)))
    execRedirects(
      Redirect.close(3),
      Redirect.stderrTo(path("err")),
      Redirect.appendStdout(path("out")),
      Redirect.stdoutToStderr
    )
    group()(())
    subshell(Redirect.stdoutTo(path("out")))(exit(3))
    val line = defineRead("line")
    run(readLine(line).stdinFrom(path("in")))
    run(echo(line))

  def rawReading = Target.Posix2017.script:
    val raw = defineReadRaw("raw")
    run(readLineRaw(raw).stdinFrom(path("in")))
    whileReadRaw("other")(other => run(echo(other, raw)))

  def environment = Target.Posix2017.script:
    val level = define("LEVEL", 3)
    exportVar(level)
    val home = envVar[Path]("HOME")
    home := path("/tmp")
    exportVar(home)
    unsetEnv(envVar[Str]("CDPATH"))
    run(printf(
      "%s\n",
      home,
      home.length,
      envVar[Str]("X").orDefaultUnset(""),
      envVar[Str]("X").orDefault(str"$home/a b"),
      envVar[Str]("X").alt("set")
    ))
    run(cmd(":", envVar[Str]("X").assignDefault("it's"), envVar[Str]("Y").orFail("Y is missing")))
    val file = define("file", path("/a/b.tar.gz"))
    run(printf("%s\n", file.stripPrefix(glob("*/")), file.stripLongestPrefix(glob("*/")), file.stripSuffix(glob(".*")),
      file.stripLongestSuffix(glob(".[!x-z' ']*"))))
    run(printf(
      "%s\n",
      file.stripPrefix(lit("*")),
      file.stripSuffix(lit("a b")),
      str"${file.length + 1}",
      level.orDefault(2) + 1
    ))

  val all: List[Goldens.Golden] = List(
    Goldens.posix(
      "a backup with checks and a loop over a file",
      () => backup,
      """
        |source=$1
        |target=${BACKUP_DIR:-/var/backups}
        |keep=${KEEP:-7}
        |case "${keep#-}" in
        |  ''|*[!0123456789]*|0?*) exit 2 ;;
        |esac
        |if ! [ -d "$source" ]; then
        |  printf '%s\n' "$source is no folder" >&2
        |  exit 1
        |fi
        |if ! [ -d "$target" ]; then
        |  mkdir -p -- "$target"
        |elif ! [ -w "$target" ] || { [ -n "$target" ] && [ "$keep" -lt 1 ]; }; then
        |  exit 1
        |else
        |  printf '%s\n' "keeping $keep in $target"
        |fi
        |name=${source##*/}
        |(
        |  CDPATH='' cd -- "$source"
        |  tar -cf "$target/${name:-root}.tar" .
        |)
        |(exit "$?") || exit
        |count=0
        |line=''
        |while IFS= read -r line || [ -n "$line" ]; do
        |  if [ -z "$line" ]; then
        |    continue
        |  fi
        |  count=$((count + 1))
        |  if [ "$count" -eq "$keep" ]; then
        |    break
        |  fi
        |  printf '%s %s\n' "$count" "$line"
        |done <"$source/list"
        |printf '%s\n' "$count files"
        |"""
    ),
    Goldens.posix(
      "options of a command line",
      () => options,
      """
        |verbose=0
        |output=/dev/stdout
        |while [ "$#" -gt 0 ]; do
        |  case "$1" in
        |    -v|--verbose) verbose=$((verbose + 1)) ;;
        |    --output=*) output=./"${1#--output=}" ;;
        |    --)
        |      shift
        |      break
        |      ;;
        |    -?*)
        |      printf '%s\n' "unknown option $1" >&2
        |      exit 2
        |      ;;
        |    *) break ;;
        |  esac
        |  shift
        |done
        |set -- first "$@" 'it'\''s' "$verbose"
        |for item in "$@"; do
        |  printf '%s\n' "$item" >>"$output"
        |done
        |"""
    ),
    Goldens.posix(
      "conditions",
      () => conditions,
      """
        |a=$1
        |n=$#
        |if [ -f "$a" ] && [ -e "$a" ] && [ -r "$a" ] && [ -w "$a" ] && [ -x "$a" ] && [ -s "$a" ] && [ -L "$a" ]; then
        |  check
        |fi
        |if [ -f "$a" ] || { [ -d "$a" ] && [ -e "$a" ]; }; then
        |  check
        |fi
        |if [ -f "$a" ] || [ -d "$a" ] && [ -e "$a" ]; then
        |  check
        |fi
        |if ! { [ -f "$a" ] || [ -d "$a" ]; }; then
        |  check
        |fi
        |if ! { ! [ -f "$a" ]; }; then
        |  check
        |fi
        |if ! [ -f "$a" ] && ! { check && check; }; then
        |  check
        |fi
        |if check || check && ! check | check; then
        |  check
        |fi
        |if [ "$a" = / ] || [ "$a" != "$n" ] || [ "$n" -eq 5 ] || [ "$n" -ne "$((n + 1))" ] || [ "$n" -lt 5 ] || [ "$n" -le 5 ] || [ 3 -gt "$n" ] || [ 3 -ge "$n" ]; then
        |  check
        |fi
        |if [ -f "$a" ]; then
        |  :
        |fi
        |"""
    ),
    Goldens.posix(
      "loops",
      () => loops,
      """
        |n=0
        |until [ "$n" -ge 3 ]; do
        |  n=$((n + 1))
        |done
        |for i in 1 2 "$((n + 1))"; do
        |  for word in 'a b' '*' "$i-$n"; do
        |    if [ "$word" = x ]; then
        |      break 2
        |    elif [ "$word" = y ]; then
        |      continue 2
        |    fi
        |    printf '%s\n' "$word"
        |  done
        |done >out 2>&1
        |for nothing in; do
        |  printf '%s\n' "$nothing"
        |done
        |while true; do
        |  port=$1
        |  case "${port#-}" in
        |    ''|*[!0123456789]*|0?*) break ;;
        |  esac
        |  printf '%s\n' "$port"
        |done
        |"""
    ),
    Goldens.posix(
      "here-documents",
      () => hereDocs,
      """
        |name=World
        |cat <<EOF
        |Hello, $name!
        |	costs \$5 \`now\` "quoted" \\ ${name:-"no name"}
        |EOF
        |cat <<'END'
        |as it is: $name `x` \ '
        |END
        |cat <<'END' && cat - <<'B' >&2
        |END
        |second
        |B
        |if grep -q x <<'END'; then
        |x
        |END
        |  sort <<'END' | tr a b
        |b
        |  a
        |END
        |fi
        |line=''
        |while IFS= read -r line || [ -n "$line" ]; do
        |  printf '%s\n' "$line"
        |done <<EOF
        |Hello, $name!
        |	costs \$5 \`now\` "quoted" \\ ${name:-"no name"}
        |EOF
        |text=$(cat <<EOF && pwd -P
        |in $name: $(cat <<'END'
        |x
        |END
        |)!
        |EOF
        |) || {
        |  cat <<'END' >&2
        |failed
        |END
        |  exit 1
        |}
        |{
        |  cat <&3
        |} >copy 3<<EOF
        |$text
        |EOF
        |case "$text" in
        |  *) cat <<EOF ;;
        |Hello, $name!
        |	costs \$5 \`now\` "quoted" \\ ${name:-"no name"}
        |EOF
        |esac <<EOF
        |Hello, $name!
        |	costs \$5 \`now\` "quoted" \\ ${name:-"no name"}
        |EOF
        |"""
    ),
    Goldens.posix(
      "jobs, file descriptors and reading",
      () => jobs,
      """
        |sleep 1 &
        |first=$!
        |cat <<'END' && sleep 2 &
        |text
        |END
        |second=$!
        |wait "$first"
        |wait "$second"
        |exec 3>'log file' 4>>log 5<in
        |printf '%s\n' x >&3 4>&-
        |exec 3>&- 2>err >>out >&2
        |{
        |  :
        |}
        |(
        |  exit 3
        |) >out
        |(exit "$?") || exit
        |line=''
        |IFS= read -r line || [ -n "$line" ]
        |IFS= read -r line <in
        |printf '%s\n' "$line"
        |"""
    ),
    Goldens.posix(
      "variables of the environment and expansions",
      () => environment,
      """
        |LEVEL=3
        |export LEVEL
        |HOME=/tmp
        |export HOME
        |unset -v CDPATH
        |printf '%s\n' "$HOME" "${#HOME}" "${X-}" "${X:-"$HOME/a b"}" "${X:+set}"
        |: "${X:="it's"}" "${Y:?"Y is missing"}"
        |file=/a/b.tar.gz
        |printf '%s\n' "${file#*/}" "${file##*/}" "${file%.*}" "${file%%.[!x-z''\'''' '''\''']*}"
        |printf '%s\n' "${file#'*'}" "${file%'a b'}" "$((${#file} + 1))" "$((${LEVEL:-2} + 1))"
        |"""
    ),
    Goldens.posix(
      "reading with backslashes",
      () => rawReading,
      """
        |raw=''
        |read raw || [ -n "$raw" ]
        |read raw <in
        |other=''
        |while read other || [ -n "$other" ]; do
        |  printf '%s\n' "$other $raw"
        |done
        |"""
    ),
  )
end ControlFlowGoldens
