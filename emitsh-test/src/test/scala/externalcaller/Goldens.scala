package externalcaller

import emitsh.*

/** Scripts and the shell they must compile to, letter by letter: what a careful person would write by hand.
  * Each script is a `def`, so that it is built anew at every use.
  */
object Goldens:
  final case class Golden(
      name: String,
      script: () => CompilationUnit[?, ?],
      shell: String,
      config: CompileConfig = CompileConfig.default
  )

  private val head = "#!/bin/sh\n# emitsh: target=posix-2017\nset -eu\n"

  def posix(name: String, script: () => Script[?, ?], shell: String): Golden =
    Golden(name, script, s"$head\n${shell.stripMargin.stripPrefix("\n")}")

  def words = Target.Posix2017.script:
    run(printf("%s\n", "plain", "a=b", "two words", "", "*", "it's", "-rf", 42))
    val name  = define("name", "World & co")
    val count = define("count", 3)
    val dir   = define("dir", path("/usr/share"))
    val empty = define("empty", "")
    val copy  = define("copy", name)
    run(printf("%s\n", name, str"Hello, $name!", str"${name}_x${name}…", str"--name=$name", dir / count / "a b"))
    run(printf("%s\n", str"""$copy costs $$5, "quoted", a \\ and a `""", empty))
    run(printf(
      "%s\n",
      arg[Str](1),
      arg[Str](10),
      str"${arg[Str](1)}0",
      str"${arg[Str](1)}-$argCount arguments",
      scriptPath,
      str"$shellPid[$shellPid{$shellPid($shellPid)"
    ))
    name  := str"Hello, $copy"
    count := count + 1
    dir   := path("/") / name
    run(echo("now", name, "in", dir, count))

  def arithmetic = Target.Posix2017.script:
    val n       = define("n", 7)
    val sum     = define("sum", n + 2 * argCount)
    val grouped = define("grouped", (n + 2) * 3)
    val mixed   = define("mixed", n * 2 - 10 % unsafeNonZero(n) / -2)
    val half    = define("half", unsafeNonZero(n / 2))
    val ids     = define("ids", shellPid + n / half - argCount)
    run(printf("%s\n", sum, grouped + mixed, str"id ${ids + 1}"))

  def captures = Target.Posix2017.script:
    val dir    = define("dir", capture(dirname(scriptPath)) orElse exit(1))
    val here   = define("here", capture(cd(dir) && pwd()) orElse exit(1))
    val name   = define("name", capture(basename(here / "a b")))
    val status = defineLastStatus("status")
    val home   = define(
      "home",
      capture(cmd("cat", here / "home")) orElse {
        run(echo(str"no home in $here").stdoutToStderr)
        exit(2)
      }
    )
    home := capture(cmd("cat", "/etc/home") | cmd("tr", "-d", " ")).unsafeLastStatus orElse (home := "/root")
    home := capture(cmd("cat", "/etc/home")) orElse run(trueCmd && echo("none"))
    home := capture(cmd("cat", "/etc/home")) orElse (())
    home := capture(cmd("cat", "/etc/home")) orElse saveLastStatus(status)
    run(printf("%s\n", capture(printf("%s", capture(printf("%s", name)).unsafeInline)).unsafeInline, home, status))

  def numbers = Target.Posix2017.script:
    val port  = define("port", parseNum(envVar[Str]("SERVER_PORT")) orElse exit(2))
    val lines = define(
      "lines",
      parseNum(capture(cmd("wc", "-l").stdinFrom(arg[Path](1))), trim = true) orElse {
        run(echo("cannot count the lines").stdoutToStderr)
        exit(1)
      }
    )
    val workers = define("workers", parseNum(arg[Str](2)) orDefault 4)
    val next    = define(
      "next",
      parseNum(workers) orDefault {
        run(echo("no number of workers").stdoutToStderr)
        port + 1
      }
    )
    workers := parseNum(str"$next$lines") orDefault next
    run(printf("%s\n", port, lines, workers))

  def commands = Target.Posix2017.script:
    val tool = define("tool", path("/opt/my tools/run"))
    run(cmd(
      tool,
      "-v"
    ).withEnv("LC_ALL", "C").withEnv("NOTE", str"for $tool").withEnv("PWD", tool).withEnv("EMPTY", ""))
    run(commandCheck("git") && cmd("git", "--version"))
    run(cmd("a") && (cmd("b") || cmd("c")) && cmd("d"))
    run(cmd("a") && cmd("b") || cmd("c"))
    run(cmd("a") || (cmd("b") && (cmd("c") | cmd("d"))))
    run((cmd("a") | cmd("b") | cmd("c")) || trueCmd)
    run(cmd("a").redirectStdout(path("out file")).stderrToStdout && cmd("b").stderrToStdout.appendStdout(tool))
    run(cmd("a").stdinFrom(tool).redirectStderr(path("/dev/null")).closeStdout)
    run(cmd("if", "then") | cmd("a=b", "a=b") | cmd("my tool"))
    run(printf("-%s-\n", "x") && printf("%s\t%s\n") && printf("\\\\\n"))
    run(cd(path("-")) || falseCmd)
    run(cmd("wrapped", "-x", allArgs, "end"))
    val status = defineLastStatus("status")
    exit(status)

  def bash = Target.Bash32.withCaps(Caps.mktemp).script(run(pwd()))

  // A def, because the other goldens are built with `posix` of this object.
  def all: List[Golden] = List(
    Golden("an empty script", () => Target.Posix2017.script(()), head),
    posix(
      "words",
      () => words,
      """
        |printf '%s\n' plain a=b 'two words' '' '*' 'it'\''s' -rf 42
        |name='World & co'
        |count=3
        |dir=/usr/share
        |empty=''
        |copy=$name
        |printf '%s\n' "$name" "Hello, $name!" "${name}_x${name}…" --name="$name" "$dir/$count/a b"
        |printf '%s\n' "$copy costs \$5, \"quoted\", a \\ and a \`" "$empty"
        |printf '%s\n' "$1" "${10}" "${1}0" "$1-$# arguments" "$0" "${$}[${$}{${$}($$)"
        |name="Hello, $copy"
        |count=$((count + 1))
        |dir=/"$name"
        |printf '%s\n' "now $name in $dir $count"
        |"""
    ),
    posix(
      "arithmetic",
      () => arithmetic,
      """
        |n=7
        |sum=$((n + (2 * $#)))
        |grouped=$(((n + 2) * 3))
        |mixed=$(((n * 2) - ((10 % n) / -2)))
        |half=$((n / 2))
        |ids=$((($$ + (n / half)) - $#))
        |printf '%s\n' "$sum" "$((grouped + mixed))" "id $((ids + 1))"
        |"""
    ),
    posix(
      "captures",
      () => captures,
      """
        |dir=$(dirname -- "$0") || exit 1
        |here=$(CDPATH='' cd -- "$dir" && pwd -P) || exit 1
        |name=$(basename -- "$here/a b")
        |status=$?
        |home=$(cat "$here/home") || {
        |  printf '%s\n' "no home in $here" >&2
        |  exit 2
        |}
        |home=$(cat /etc/home | tr -d ' ') || home=/root
        |home=$(cat /etc/home) || {
        |  true && printf '%s\n' none
        |}
        |home=$(cat /etc/home) || :
        |home=$(cat /etc/home) || status=$?
        |printf '%s\n' "$(printf %s "$(printf %s "$name")")" "$home" "$status"
        |"""
    ),
    posix(
      "numbers from outside",
      () => numbers,
      """
        |port=$SERVER_PORT
        |case "${port#-}" in
        |  ''|*[!0123456789]*|0?*) exit 2 ;;
        |esac
        |lines=$(wc -l <"$1") || lines=''
        |lines=${lines#"${lines%%[![:blank:]]*}"}
        |lines=${lines%"${lines##*[![:blank:]]}"}
        |case "${lines#-}" in
        |  ''|*[!0123456789]*|0?*)
        |    printf '%s\n' 'cannot count the lines' >&2
        |    exit 1
        |    ;;
        |esac
        |workers=$2
        |case "${workers#-}" in
        |  ''|*[!0123456789]*|0?*) workers=4 ;;
        |esac
        |next=$workers
        |case "${next#-}" in
        |  ''|*[!0123456789]*|0?*)
        |    printf '%s\n' 'no number of workers' >&2
        |    next=$((port + 1))
        |    ;;
        |esac
        |workers="$next$lines"
        |case "${workers#-}" in
        |  ''|*[!0123456789]*|0?*) workers=$next ;;
        |esac
        |printf '%s\n' "$port" "$lines" "$workers"
        |"""
    ),
    posix(
      "commands",
      () => commands,
      """
        |tool='/opt/my tools/run'
        |LC_ALL=C NOTE="for $tool" PWD=$tool EMPTY='' "$tool" -v
        |command -v git >/dev/null 2>&1 && git --version
        |a && { b || c; } && d
        |a && b || c
        |a || { b && c | d; }
        |a | b | c || true
        |a >'out file' 2>&1 && b 2>&1 >>"$tool"
        |a <"$tool" 2>/dev/null >&-
        |'if' then | 'a=b' a=b | 'my tool'
        |printf -- '-%s-\n' x && printf '%s\t%s\n' && printf '\\\n'
        |CDPATH='' cd -- ./- || false
        |wrapped -x "$@" end
        |status=$?
        |exit "$status"
        |"""
    ),
    Golden(
      "a script for Bash with a capability",
      () => bash,
      "#!/usr/bin/env bash\n# emitsh: target=bash-3.2+ caps=mktemp\nset -euo pipefail\n\npwd -P\n"
    ),
    Golden(
      "a script with two capabilities, in the order of their names",
      () => twoCapabilities,
      "#!/bin/sh\n# emitsh: target=posix-2017 caps=flock,mktemp\nset -eu\n\npwd -P\n"
    ),
    Golden(
      "four spaces, and no header comment",
      () => captures2,
      "#!/bin/sh\nset -u\n\nx=$(a) || {\n    b\n    c\n}\nd \"$x\"\n",
      CompileConfig(
        indentWidth = 4,
        emitPortabilityHeader = false,
        protectiveOptions = ProtectiveOptions(errexit = false)
      )
    ),
    Golden(
      "only pipefail",
      () => bash,
      "#!/usr/bin/env bash\n# emitsh: target=bash-3.2+ caps=mktemp\nset -o pipefail\n\npwd -P\n",
      CompileConfig(protectiveOptions = ProtectiveOptions(errexit = false, nounset = false))
    ),
    Golden(
      "no protective option",
      () => bash,
      "#!/usr/bin/env bash\n# emitsh: target=bash-3.2+ caps=mktemp\n\npwd -P\n",
      CompileConfig(protectiveOptions = ProtectiveOptions(errexit = false, nounset = false, pipefail = Some(false)))
    ),
  ) ::: ControlFlowGoldens.all ::: FunctionGoldens.all ::: TrapGoldens.all ::: BashGoldens.all ::: InteropGoldens.all

  trait Flock extends Capability
  private def twoCapabilities =
    Target.Posix2017.withCaps(Caps.mktemp).withCaps(ext.declareCapability[Flock]("flock")).script(run(pwd()))

  private def captures2 = Target.Posix2017.script:
    val x = define(
      "x",
      capture(cmd("a")) orElse {
        run(cmd("b"))
        run(cmd("c"))
      }
    )
    run(cmd("d", x))
end Goldens
