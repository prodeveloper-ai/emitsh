package externalcaller

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.{ExecResult, HostAssert, Shell, ShellMatrix, ShRunner, TempDir}

/** Files that a script reads, functions from such files and raw code, in every shell and with hostile names and values. */
class InteropExecutionSuite extends AnyFunSuite, ParallelTestExecution:
  import InteropExecutionSuite.*

  private def inEveryShell(name: String)(check: Shell => Unit): Unit =
    for shell <- ShellMatrix.shells do test(s"$name (${shell.id})")(check(shell))

  private def printed(lines: String*): ExecResult = ExecResult(0, lines.map(_ + "\n").mkString, "")

  /** Runs the script in a folder with these files. */
  private def running(script: Script[?, ?], shell: Shell, files: (String, String)*)(
      args: String*
  )(using config: CompileConfig = CompileConfig.default): ExecResult =
    inFolder(files*)(dir => at(dir, script, shell, args))

  private def inFolder[A](files: (String, String)*)(use: File => A): A = TempDir("emitsh interop") { dir =>
    for (name, text) <- files do Files.writeString(dir.resolve(name), text)
    use(dir)
  }

  private def at(
      dir: File,
      script: Script[?, ?],
      shell: Shell,
      args: Seq[String],
      env: Map[String, String] = Map.empty
  )(
      using config: CompileConfig = CompileConfig.default
  ): ExecResult = TempDir("emitsh script") { place =>
    val file = Files.writeString(place.resolve("main.sh"), HostAssert.assertCompiles(script, config))
    ShRunner.runFile(file.toString, shell, dir, args.toList, env)
  }

  inEveryShell("IR-2: source reads the file that it names, and never one of that name in PATH"): shell =>
    for name <- List("lib.sh", "-x", "--", "a b", "$(touch pwned)", "*", "two\nlines", "it's", "~", "=") do
      inFolder(name -> "echo \"right $1\"\n"): dir =>
        val decoys = Files.createDirectory(dir.resolve("decoys"))
        Files.writeString(decoys.resolve(name), "echo wrong\n")
        val env = Map("PATH" -> s"$decoys:/usr/local/bin:/usr/bin:/bin")
        for path <- List(name, s"./$name", s"$dir/$name") do
          assert(at(dir, readsArgument, shell, List(path), env) == printed(s"right $path", s"right $path"), path)
        assert(at(dir, readsLiteral(name), shell, List("x"), env) == printed("right x"), name)
        assert(!Files.exists(dir.resolve("pwned")))

  inEveryShell("a script ends where the file of source is missing, empty in name or not to be parsed"): shell =>
    for path <- List("gone", "./gone", "/gone/lib.sh", "") do
      val result = running(readsArgument, shell)(path)
      assert(result.exitCode != 0 && result.stdout.isEmpty && result.stderr.nonEmpty, (path, result))
    val broken = running(readsArgument, shell, "broken" -> "if true; then\n")("broken")
    assert(broken.exitCode != 0 && broken.stdout.isEmpty, broken)
    // Some shells end here, and the others ask the condition. None goes on as if the file were read.
    assert(!running(loadsInCondition, shell)("./gone").stdout.contains("loaded"))

  inEveryShell("a file that is read leaves its functions and variables, and its last status counts"): shell =>
    val lib = "greeting=hello\ngreet() { echo \"$greeting $1\"; }\n"
    assert(running(greets, shell, "lib.sh" -> lib)("a  b") == printed("hello a  b", "got hello x"))
    val failing = running(greets, shell, "lib.sh" -> (lib + "false\n"))("x")
    assert(failing == ExecResult(1, "", ""))

  inEveryShell("IR-2: arguments of a function from outside arrive as they were written"): shell =>
    val values = List("a b", "", "*", "-rf", "$HOME", "$(touch pwned)", "it's \"q\"", "two\nlines", "\\", "`id`")
    val lib    = "show() { printf '<%s>\\n' \"$#\" \"$@\"; }\n"
    for value <- values do
      val result = running(passes, shell, "lib.sh" -> lib)(value)
      val one    = s"<1>\n<$value>\n"
      val three  = s"<3>\n<$value>\n<7>\n<-$value>\n"
      assert(result == ExecResult(0, s"<0>\n$one$three<2>\n<$value>\n<$value>\n", ""), value)

  inEveryShell("a function from outside that is missing or fails is noticed wherever it is called"): shell =>
    for lib <- List("missing" -> "", "fails" -> "legacy() { echo part; return 3; }\n") do
      val status = if lib._1 == "missing" then 127 else 3
      val result = running(noticesFailure, shell, "lib.sh" -> lib._2)()
      val part   = if lib._1 == "missing" then "" else "part\n"
      assert(result.exitCode == status && result.stdout == s"${part}no\nfallback $status\n${part}stopped\n$part")

  inEveryShell("SR-10: a number that code from outside has made a text is checked before Bash calculates with it"):
    shell =>
      val attack = "n='x[$(touch pwned)]'"
      val lib    = s"poison() { $attack; }\n"
      for (name, script) <- poisoned do
        inFolder("lib.sh" -> lib, "poison.sh" -> s"$attack\n", "args.sh" -> "set -- 'x[$(touch pwned)]'\n"): dir =>
          val result = at(dir, script, shell, Nil)
          assert(result == printed("8"), name)
          assert(!Files.exists(dir.resolve("pwned")), name)

  for shell <- ShellMatrix.forTier("bash-3.2+") do
    test(s"SR-10: a function from outside reaches a variable that is local in Bash (${shell.id})"):
      inFolder("lib.sh" -> "poison() { n='x[$(touch pwned)]'; }\n"): dir =>
        assert(at(dir, poisonedInBash, shell, Nil) == printed("8"))
        assert(!Files.exists(dir.resolve("pwned")))

  inEveryShell("a division by zero in a function from outside does not leave a text in a number"): shell =>
    val lib    = "die() { echo \"$1\"; echo $((1 / 0)); }\n"
    val result = running(diesInFallback, shell, "lib.sh" -> lib)("x[$(touch pwned)]")
    assert(result.exitCode != 0 && result.stdout == "bad number\n", result)

  inEveryShell("IR-3: raw statements of any form end where they end, and their status counts"): shell =>
    for text <- rawForms do
      val result = ShRunner.runScript(afterRaw(text), shell)
      assert(result.exitCode == 0 && result.stderr.isEmpty, (text, result))
      assert(result.stdout.linesIterator.filter(_.endsWith("next")).toList == List("next", "in function next"), text)
    assert(ShRunner.runScript(rawFails, shell) == ExecResult(4, "stopped 4\nlast 4\nnext\n", ""))

  inEveryShell("IR-3: a raw expression stands as it was written, beside any neighbour"): shell =>
    val value = "a  b*$HOME'\""
    val lines = List(s"$value$value", s"<$value>", "<onetwo>", s"x/$value", "$", "7", "14", "yes", s"$value")
    assert(ShRunner.runScript(rawNeighbours, shell, List(value)) == printed(lines*))

  inEveryShell("a text that looks like the marker stays a text"): shell =>
    val text = "a\n# emitsh:raw\necho pwned"
    assert(ShRunner.runScript(prints(text), shell) == printed(text, text, text))

  inEveryShell("a function and a variable that only raw code uses are there"): shell =>
    assert(ShRunner.runScript(usedByRaw, shell) == printed("value of v", "called with a", "at the end"))

  inEveryShell("a function from outside that ends the script keeps its status, and the temporary folder goes"): shell =>
    for status <- List(0, 6) do
      inFolder("lib.sh" -> s"PATH=/nowhere\nfinish() { exit $status; }\n"): dir =>
        val result = at(dir, leavesFolder, shell, Nil, Map("TMPDIR" -> dir.toString))
        assert(result == ExecResult(status, "made\n", ""))
        assert(dir.toFile.list.toList == List("lib.sh"))

  inEveryShell("CR-5: the look for commands at the start does not ask for functions from outside"): shell =>
    given CompileConfig = CompileConfig(emitCommandGuard = true)
    assert(running(greets, shell, "lib.sh" -> "greet() { echo \"$1\"; }\n")("a") == printed("a", "got x"))

object InteropExecutionSuite:
  private val P = Target.Posix2017

  def readsArgument =
    val load = P.shFn1[Path, Str]("load")(file => source(file))
    P.script { source(arg[Path](1)); sh(load(arg[Path](1))) }

  def readsLiteral(name: String) = P.script(source(path(name)))

  def loadsInCondition =
    val load = P.shFn1[Path, Str]("load")(file => source(file))
    P.script(when(succeeds(load(arg[Path](1))))(sh(echo("loaded"))))

  private val greet = P.externShFn1[Str, Str]("greet")

  def greets = P.script:
    source(path("lib.sh"))
    sh(greet(arg[Str](1)))
    val text = define("text", capture(greet("x")) orElse exit(1))
    sh(echo("got", text))

  def passes = P.script:
    val value = arg[Str](1)
    source(path("lib.sh"))
    sh(P.externShFn0[Str]("show")())
    sh(P.externShFn1[Str, Str]("show")(value))
    sh(P.externShFn3[Str, Num, Str, Str]("show")(value, 7, str"-$value"))
    sh(P.externShFnVarargs[Str]("show")(value, allArgs))

  private val legacy = P.externShFn0[Str]("legacy")

  private val calls = P.shFn0[Str]("calls") { sh(legacy()); sh(echo("went on")) }

  def noticesFailure = P.script:
    source(path("lib.sh"))
    when(succeeds(legacy()))(sh(echo("yes"))).otherwise(sh(echo("no")))
    define("got", capture(legacy()) orElse { val s = defineLastStatus("s"); sh(echo("fallback", s)) })
    sh(calls() || echo("stopped"))
    sh(legacy())
    sh(echo("went on"))

  private val poison = P.externShFn0[Str]("poison")
  private val wraps  = P.shFn0[Str]("wraps")(sh(poison()))
  private val takes  = P.shFn1[Num, Str]("takes"): n =>
    source(path("./args.sh"))
    val m = define("m", parseNum(n) orDefault 7)
    sh(echo(m + 1))
  private val ofBash = Target.Bash32.shFn0[Str]("own"):
    val n = define("n", 7)
    sh(poison())
    n := parseNum(n) orDefault 7
    sh(echo(n + 1))

  def poisoned: List[(String, Script[?, ?])] =
    def checked(change: Builder[Posix2017, Capability] ?=> Unit) = P.script:
      source(path("lib.sh"))
      val n = define("n", 7)
      change
      n := parseNum(n) orDefault 7
      sh(echo(n + 1))
    List(
      "a file"      -> checked(source(path("poison.sh"))),
      "a function"  -> checked(sh(poison())),
      "in a list"   -> checked(sh(trueCmd && poison())),
      "wrapped"     -> checked(sh(wraps())),
      "raw"         -> checked(unsafeRawSh("n='x[$(touch pwned)]'")),
      "a loop"      -> checked(loopWhile(succeeds(trueCmd))(unsafeRawSh("n='x[$(touch pwned)]'; break"))),
      "a parameter" -> P.script(sh(takes(3))),
      "a copy"      -> P.script:
        source(path("lib.sh"))
        val n = define("n", 7)
        subshell()(sh(poison()))
        sh(poison() | cmd("cat"))
        define("text", capture(poison()))
        sh(echo(n + 1))
    )

  def poisonedInBash = Target.Bash32.script { source(path("lib.sh")); sh(ofBash()) }

  def diesInFallback = P.script:
    source(path("lib.sh"))
    val n = define(
      "n",
      parseNum(arg[Str](1)) orElse {
        subshell()(sh(P.externShFn1[Str, Str]("die")("bad number")))
        exit(1)
      }
    )
    sh(echo("went on"))
    sh(echo(n + 1))

  val rawForms = List(
    "echo a # a comment",
    "echo a; # it's",
    "cat <<EOF\nit's $((1 + 1)) \"\nEOF",
    "cat <<-'E F'\n\t$(\n\tE F",
    "case x in\n  (y) echo n ;;\n  x) echo y\nesac",
    "for i in 1 2; do echo \"$i\"; done >/dev/null",
    // Bash 3.2 cannot read a branch in $(...) without the first parenthesis.
    "echo \"$(case a in (a) echo ')';; esac)\"",
    "\n\nif true; then\n  :\nfi\n\n",
    "(echo a; echo b) | cat",
    "echo a \\\n  b",
    "echo '# not a comment' \\\\",
    "true &",
    "f() { echo in f; }\nf",
    "{ echo a; }",
    "x=`echo a`",
    "cat <<EOF\n${x:-a} $(echo ')' b) `echo c` \\$ \" '\nEOF",
    "x=1; echo \"${x%\"$x\"}\" ${x#'}'} \"a \\\n b\"",
    "false || true",
    "while false; do :; done",
    "until true; do :; done",
    "for i do echo \"$i\"; done",
    "for i in 1 2\ndo echo a[; done",
    "true &&\n\n# more\n  echo a",
    "! true |\n false",
    "f()\n{ :; }",
    "echo $((2 * (3 + 1))) ${x:-\"}\"}",
  )

  def afterRaw(text: String) =
    val holds = P.shFn0[Str]("holds") { unsafeRawSh(text); sh(echo("in function next")) }
    P.script { unsafeRawSh(text); sh(echo("next")); sh(holds()) }

  private val fails = P.shFn0[Str]("fails") { unsafeRawSh("true; (exit 4) # c"); sh(echo("went on")) }
  private val last  = P.shFn0[Str]("last")(unsafeRawSh("true\n(exit 4)"))

  def rawFails = P.script:
    define("a", capture(fails()) orElse { val s = defineLastStatus("s"); sh(echo("stopped", s)) })
    define("b", capture(last()) orElse { val t = defineLastStatus("t"); sh(echo("last", t)) })
    sh(echo("next"))
    // Bash 3.2 goes on after a subshell that fails, so this is a command.
    unsafeRawSh("sh -c 'exit 4'")
    sh(echo("went on"))

  def rawNeighbours = P.script:
    val v     = define("v", arg[Str](1))
    val again = unsafeRawExpr[Str]("\"$v\"")
    define("one", "one")
    define("two", "two")
    sh(echo(str"$v$again"))
    sh(echo(str"<$again>"))
    sh(echo(str"<${unsafeRawExpr[Str]("$one")}${unsafeRawExpr[Str]("$two")}>"))
    val x = define("x", path("x") / again)
    sh(echo(x))
    sh(echo(unsafeRawExpr[Str]("'$'")))
    sh(echo(unsafeRawExpr[Num]("$((3 + 4))")))
    sh(echo(unsafeRawExpr[Num]("3+4") * 2))
    when(again === v)(sh(echo("yes")))
    sh(cmd("printf", "%s\\n", again).withEnv("V", again))

  def prints(text: String) = P.script:
    val same = define("same", text)
    sh(echo(text))
    sh(echo(same))
    sh(cmd("cat").hereDoc(hereDocLiteral("EOF", text)))

  private val shown = P.shFn1[Str, Str]("shown")(text => sh(echo("called with", text)))
  private val ends  = P.shFn0[Str]("ends")(sh(echo("at the end")))

  def usedByRaw = P.script:
    define("v", "value of v")
    unsafeRawSh("echo \"$v\"\nshown a", shown)
    unsafeRawSh("trap ends EXIT", ends)

  def leavesFolder = P.withCaps(Caps.mktemp).script:
    val tmp = mktempDir("work")
    source(path("./lib.sh"))
    when(isDir(tmp))(sh(echo("made")))
    sh(P.externShFn0[Str]("finish")())
