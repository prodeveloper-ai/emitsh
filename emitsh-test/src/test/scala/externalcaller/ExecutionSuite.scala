package externalcaller

import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.test.{ExecResult, Shell, ShellMatrix, ShRunner}

/** Every form that a script is written in, run by every shell with values that break careless scripts. A script
  * for POSIX must behave the same in Bash, so each test runs in all the shells.
  */
class ExecutionSuite extends AnyFunSuite, ParallelTestExecution:
  import ExecutionScripts.*

  private def inEveryShell(name: String)(check: Shell => Unit): Unit =
    for shell <- ShellMatrix.shells do test(s"$name (${shell.id})")(check(shell))

  private def lines(values: Seq[Any]): String = values.map(v => s"<$v>\n").mkString

  private def printed(values: Seq[Any]): ExecResult = ExecResult(0, lines(values), "")

  inEveryShell("SR-10: a text arrives as it was written, as an argument, a variable, a part of a word and a capture"):
    shell =>
      val expected =
        values.flatMap(v => List(v, v, s"$v+$v", s"${v}_x$v", s"--o=$v", s"a${v}b", trimmed(v), s"$v|${trimmed(v)}|"))
      assert(ShRunner.runScript(texts, shell) == printed(expected))

  inEveryShell("FR-6: a command gets a variable as it was written, and the script does not keep it"): shell =>
    val expected = values.flatMap(v => List(v, v, s"$v-$v")) :+ "outer"
    assert(ShRunner.runScript(environment, shell, env = Map("V" -> "outer")) == printed(expected))

  inEveryShell("FR-6: a builtin of the shell gets a variable too, and the script does not keep it"): shell =>
    assert(ShRunner.runScript(builtinEnvironment, shell, List("a"), config = noErrexit).stdout ==
      lines(withoutLeaving.map(_ + " outer")))
    for name <- List("exec", "exit") do
      assert(ShRunner.runScript(leavingEnvironment(name), shell).stdout == "<before>\n", name)
    assert(ShRunner.runScript(seenByBuiltins, shell) == printed(List("inner", "inner", "outer")))

  inEveryShell("SR-7: a helper with a Builder of its own writes into the block that calls it"): shell =>
    assert(ShRunner.runScript(helperInBlock, shell) == ExecResult(1, "", "no folder\n"))

  inEveryShell("a list of twenty thousand commands"): shell =>
    assert(ShRunner.runScript(longList, shell) == printed(List("end")))

  inEveryShell("FR-6: a command gets what a script cannot assign for itself"): shell =>
    val result = ShRunner.runScript(specialEnvironment, shell)
    assert(result.stderr == "")
    assert(
      result.stdout.linesIterator.filter(_.matches("(PWD|OLDPWD|RANDOM|IFS|OPTIND|LINENO|SECONDS)=.*")).toList.sorted
        == List("IFS=,", "LINENO=7", "OLDPWD=/old", "OPTIND=7", "PWD=/x", "RANDOM=7", "SECONDS=7")
    )

  inEveryShell("FR-2: the arguments of a script arrive as they were given"): shell =>
    val args = List("a b", "", "*", "-rf", "$HOME", "it's \"q\"", "two\nlines", "ends\n", "\\", "ten", "last")
    val own  = List("a b", "ten", "a b0", s"${args.size}", s"${args.size}1", "--", "-x")
    assert(ShRunner.runScript(arguments, shell, args) == printed(own ++ args ++ List("end") ++ args ++ List("sub")))

  inEveryShell("SR-11: no arguments give no words, under set -u"): shell =>
    assert(ShRunner.runScript(forwarding, shell) == printed(List("start", "end")))
    assert(ShRunner.runScript(forwarding, shell, List("")) == printed(List("start", "", "end")))

  inEveryShell("a missing argument or variable ends the script"): shell =>
    for script <- List(missingArgument, missingVariable) do
      val result = ShRunner.runScript(script, shell)
      assert(result.exitCode != 0 && result.stdout == "<before>\n" && result.stderr.nonEmpty, result)

  inEveryShell("FR-2: a special parameter keeps apart from any character that follows it"): shell =>
    val expected = ascii.flatMap(c => List(s"2$c", s"one$c", s"v$c"))
    assert(ShRunner.runScript(neighbours, shell, List("one", "two")) == printed(expected))

  inEveryShell("FR-2: the process id keeps apart from any character that follows it"): shell =>
    val result = ShRunner.runScript(processId, shell)
    assert(result.exitCode == 0 && result.stderr == "")
    val pid = result.stdout.linesIterator.next().trim
    assert(pid.toInt > 0)
    assert(result.stdout ==
      s"$pid\n" + lines(ascii.map(c => s"$pid$c") ++ List(s"${pid}v", s"${pid}hi", s"${pid}2", s"$pid$pid")))

  inEveryShell("FR-3: arithmetic gives what Scala gives, for every grouping of three numbers"): shell =>
    assert(ShRunner.runScript(calculations.script, shell, List("5")) == printed(calculations.expected))

  inEveryShell("FR-7: && and || group as in Scala, for every list of four commands"): shell =>
    assert(ShRunner.runScript(lists.script, shell, config = lists.config) == ExecResult(0, lists.expected, ""))

  inEveryShell("SR-7: a fallback runs when the captured command fails, and only then"): shell =>
    assert(ShRunner.runScript(fallbacks, shell) == printed(fallbacksExpected))

  inEveryShell("SR-7: a failed capture without a fallback ends the script with the status of the command"): shell =>
    val result = ShRunner.runScript(unhandled, shell)
    assert(result == ExecResult(4, "<before>\n", ""))

  inEveryShell("SR-7: exit in a fallback ends the script"): shell =>
    assert(ShRunner.runScript(exitInFallback, shell) == ExecResult(3, "<before>\n", ""))

  inEveryShell("FR-8: redirections send each stream where the script says"): shell =>
    assert(ShRunner.runScript(redirections, shell) == ExecResult(0, redirectionsExpected, "e\nto err\n"))

  inEveryShell("AR-7: cd goes into any directory, and CDPATH does not lead it astray"): shell =>
    val result = ShRunner.runScript(directories, shell, env = Map("CDPATH" -> "/usr:/"))
    assert(result.exitCode == 0 && result.stderr == "", result)
    val names = result.stdout.split("\u0001").toList.map(p => p.substring(p.indexOf("/work") + 5))
    assert(names == directoryNames.map(n => s"/$n"))

  inEveryShell("AR-7: dirname and basename take any path"): shell =>
    assert(ShRunner.runScript(pathParts, shell) == printed(List("-a b", "-c *", ".", "-rf", "/", "x")))

  inEveryShell("AR-7: commandCheck finds what is there, whatever the name"): shell =>
    assert(ShRunner.runScript(checks, shell) ==
      printed(List("cat is there", "no no-such", "no -v", "no a b", "no empty")))

  inEveryShell("AR-7: printf reads its format as written, and echo leaves backslashes alone"): shell =>
    assert(ShRunner.runScript(formats, shell) == ExecResult(0, "-x-\n--y\na\tb\n\\n\\\n%\na\\nb \\t c *\n\n", ""))

  inEveryShell("CR-5: set -e and set -u work, and can be switched off"): shell =>
    assert(ShRunner.runScript(failsMidway, shell) == ExecResult(1, "<before>\n", ""))
    assert(ShRunner.runScript(failsMidway, shell, config = noErrexit) == ExecResult(0, "<before>\n<1>\n", ""))
    assert(ShRunner.runScript(missingVariable, shell, config = noNounset) == ExecResult(0, "<before>\n<>\n", ""))

  inEveryShell("SR-9: exit gives the status, literal or not"): shell =>
    assert(ShRunner.runScript(exits(0), shell).exitCode == 0)
    assert(ShRunner.runScript(exits(255), shell).exitCode == 255)
    assert(ShRunner.runScript(exitsWithVariable, shell).exitCode == 42)

  for shell <- ShellMatrix.forTier("bash-3.2+") do
    test(s"CR-5: pipefail is on for Bash, and can be switched off (${shell.id})"):
      assert(ShRunner.runScript(pipeFails, shell) == ExecResult(1, "<before>\n", ""))
      val off = CompileConfig(protectiveOptions = ProtectiveOptions(pipefail = Some(false)))
      assert(ShRunner.runScript(pipeFails, shell, config = off) == ExecResult(0, "<before>\n<after>\n", ""))

  test("FR-6: the names that withEnv refuses do not reach a command in Bash, and only these"):
    val refused = List("PPID", "UID", "EUID", "BASH_VERSINFO", "SHELLOPTS", "_", "BASH_ARGC", "BASH_ARGV",
      "BASH_LINENO", "BASH_SOURCE", "FUNCNAME", "GROUPS")
    for shell <- ShellMatrix.forTier("bash-3.2+") do
      emitsh.test.TempDir("emitsh-names") { dir =>
        def passes(name: String) = shell.run(List("-c", s"$name=7 env"), dir).stdout.linesIterator.contains(s"$name=7")
        assert(refused.filter(passes) == Nil, shell.id)
        // It exists since Bash 4.1; an older Bash treats it as any other name.
        val hasBashopts = shell.run(List("-c", "printf %s \"${BASHOPTS+yes}\""), dir).stdout == "yes"
        assert(passes("BASHOPTS") != hasBashopts, shell.id)
        assert(
          List("PWD", "OLDPWD", "RANDOM", "PIPESTATUS", "DIRSTACK", "BASH_VERSION").filterNot(passes) == Nil,
          shell.id
        )
      }

object ExecutionScripts:
  val noErrexit = CompileConfig(protectiveOptions = ProtectiveOptions(errexit = false))
  val noNounset = CompileConfig(protectiveOptions = ProtectiveOptions(nounset = false))

  /** Every ASCII character that a script can hold. */
  val ascii: List[Char] = (1 to 127).map(_.toChar).toList

  val values: List[String] = List(
    "", " ", "a b", " around ", "two\nlines", "\n", "ends\n\n", "tab\there", "\r\n", "*", "/*", "/[a-z]*", "?", "[!a]",
    "'", "''", "\"", "it's \"q\"",
    "\\", "\\\\", "\\n", "ends\\", "$HOME", "${HOME}", "$(echo x)", "`echo x`", "$((1 + 1))", "$", "$$", "-rf", "--",
    "-", "-n", "#x", "a#b",
    "~", "~root", "a:~/b", "a=~", "a=b", "!", "!!", "{a,b}", "{", "}", "(", ")", "((", "<x", ">x", "|", "&", ";", ";;",
    "&&", "%", "%s", "2",
    "é", "…", "日本", "if", "done", ascii.mkString,
  ) ++ ascii.map(_.toString)

  /** What a capture leaves of a text. */
  def trimmed(text: String): String = text.reverse.dropWhile(_ == '\n').reverse

  private def show(args: WordArg*): Command[Str] = printf("<%s>\n", args*)

  def texts = Target.Posix2017.script:
    val v = define("v", "")
    for text <- values do
      v := text
      run(show(text, v, str"$v+$text", str"${v}_x$v", str"--o=$v", str"a${v}b"))
      run(show(
        capture(printf("%s", v)).unsafeInline,
        str"$text|${capture(printf("%s", capture(printf("%s", text)).unsafeInline)).unsafeInline}|"
      ))

  private val showV = "printf '<%s>\\n' \"$V\""

  def environment = Target.Posix2017.script:
    val v = define("v", "")
    for text <- values do
      v := text
      run(cmd("sh", "-c", showV).withEnv("V", text))
      run(cmd("sh", "-c", showV).withEnv("V", v))
      run(cmd("sh", "-c", showV).withEnv("V", "first").withEnv("V", str"$text-$v"))
    run(show(envVar[Str]("V")))

  /** Builtins that dash, BusyBox or `bash --posix` run without giving a variable its old value back. */
  val withoutLeaving: List[String] =
    List(":", "eval", ".", "source", "export", "readonly", "set", "shift", "times", "trap", "unset", "local", "break",
      "continue")

  def builtinEnvironment = Target.Posix2017.script:
    val v = define("V", "outer")
    for name <- withoutLeaving do
      // An error of a special builtin ends the shell, so each gets operands that it takes.
      val operands: List[String] = name match
        case "." | "source"        => List("/dev/null")
        case "eval"                => List(":")
        case "export" | "readonly" => List("Q=1")
        case "trap"                => List("-", "INT")
        case "unset"               => List("R")
        case _                     => Nil
      run(cmd(name, operands*).withEnv("V", "inner").discardAll)
      run(show(str"$name $v"))
      v := "outer"

  def leavingEnvironment(name: String) = Target.Posix2017.script:
    run(show("before"))
    if name == "exec" then run(cmd("exec", "true").withEnv("V", "inner"))
    else run(cmd("exit", "0").withEnv("V", "inner"))
    run(show("after"))

  def seenByBuiltins = Target.Posix2017.script:
    val v = define("V", "outer")
    run(cmd("eval", showV).withEnv("V", "inner"))
    run(cmd("exec", "sh", "-c", showV).withEnv("V", "inner") | cmd("cat"))
    run(show(v))

  private def fail(message: String)(using Builder[Posix2017, Capability]): Unit =
    run(echo(message).stdoutToStderr)
    exit(1)

  def helperInBlock = Target.Posix2017.script:
    val here = define("here", capture(falseCmd) orElse fail("no folder"))
    run(show(here))

  def longList = Target.Posix2017.script:
    run(List.fill[AndOr[Str]](20000)(trueCmd).reduceLeft(_ && _) && show("end"))

  def specialEnvironment = Target.Posix2017.script:
    run(
      cmd("env").withEnv(
        "PWD",
        "/x"
      ).withEnv("OLDPWD", "/old").withEnv("RANDOM", 7).withEnv("IFS", ",").withEnv("OPTIND", 7)
        .withEnv("LINENO", 7).withEnv("SECONDS", 7)
    )

  def arguments = Target.Posix2017.script:
    run(show(arg[Str](1), arg[Str](10), str"${arg[Str](1)}0", argCount, str"${argCount}1", "--", "-x", allArgs, "end"))
    run(cmd("sh", "-c", "printf '<%s>\\n' \"$@\"", "sh", allArgs, "sub"))

  def forwarding = Target.Posix2017.script:
    run(show("start", allArgs, "end"))

  def missingArgument = Target.Posix2017.script:
    run(show("before"))
    run(show(arg[Str](1)))

  def missingVariable = Target.Posix2017.script:
    run(show("before"))
    run(show(envVar[Str]("EMITSH_NOT_SET")))

  def neighbours = Target.Posix2017.script:
    val v = define("v", "v")
    for c <- ascii do
      val next = c.toString
      run(show(str"$argCount$next", str"${arg[Str](1)}$next", str"$v$next"))

  def processId = Target.Posix2017.script:
    // The child prints the id of the shell that started it.
    run(cmd("sh", "-c", "echo \"$PPID\"") && trueCmd)
    for c <- ascii do run(show(str"$shellPid${c.toString}"))
    val v = define("v", "v")
    run(show(
      str"$shellPid$v",
      str"$shellPid${capture(echo("hi")).unsafeInline}",
      str"$shellPid${argCount + 2}",
      str"$shellPid$shellPid"
    ))

  object calculations:
    private val ops: List[(String, (Expr[Num], Expr[Num]) => Expr[Num], (Int, Int) => Int)] = List(
      ("+", _ + _, _ + _),
      ("-", _ - _, _ - _),
      ("*", _ * _, _ * _),
      ("/", (a, b) => a / unsafeNonZero(b), _ / _),
      ("%", (a, b) => a % unsafeNonZero(b), _ % _),
    )
    private val rows = for (_, f, f1) <- ops; (_, g, g1) <- ops yield (f, f1, g, g1)

    def script = Target.Posix2017.script:
      val x = define("x", 170)
      val y = define("y", -31)
      val z = define("z", parseNum(arg[Str](1)) orElse exit(1))
      for (f, _, g, _) <- rows do run(show(f(g(x, y), z), f(x, g(y, z))))
      run(show(10 - x, 100 / unsafeNonZero(y), 3 * z % 4, x * -1 - -2, 4 * (x / List(85).head), str"n${x + 1}n"))

    def expected: List[Any] =
      rows.flatMap((_, f, _, g) => List(f(g(170, -31), 5), f(170, g(-31, 5)))) ++
        List(10 - 170, 100 / -31, 3 * 5 % 4, 170 * -1 - -2, 8, "n171n")

  /** Every way to join four commands that succeed or fail. A command that succeeds prints its number, so the
    * output tells which of them ran.
    */
  object lists:
    val config: CompileConfig = noErrexit

    private enum Tree:
      case Leaf(number: Int, ok: Boolean)
      case Join(and: Boolean, left: Tree, right: Tree)
    import Tree.*

    private def trees(leaves: List[Tree]): List[Tree] = leaves match
      case List(one) => List(one)
      case _         =>
        for
          at    <- (1 until leaves.size).toList
          left  <- trees(leaves.take(at))
          right <- trees(leaves.drop(at))
          and   <- List(true, false)
        yield Join(and, left, right)

    private val all: List[Tree] =
      for
        status <- (0 until 16).toList
        tree   <- trees((0 until 4).toList.map(n => Leaf(n, (status >> n & 1) == 1)))
      yield tree

    private def command(tree: Tree): AndOr[?] = tree match
      case Leaf(number, true)      => printf("%s", number)
      case Leaf(_, false)          => falseCmd
      case Join(true, left, right) => command(left) && command(right)
      case Join(_, left, right)    => command(left) || command(right)

    private def simulate(tree: Tree): (String, Boolean) = tree match
      case Leaf(number, ok)       => (if ok then number.toString else "", ok)
      case Join(and, left, right) =>
        val (before, ok) = simulate(left)
        if ok == and then
          val (after, result) = simulate(right)
          (before + after, result)
        else (before, ok)

    def script = Target.Posix2017.script:
      val status = define("status", 0)
      for tree <- all do
        run(command(tree))
        saveLastStatus(status)
        run(printf(":%s\n", status))

    def expected: String = all.map(simulate).map((out, ok) => s"$out:${if ok then 0 else 1}\n").mkString
  end lists

  private val fails = printf("partial") && falseCmd

  def fallbacks = Target.Posix2017.script:
    val x = define("x", capture(trueCmd && echo("good")) orElse (run(show("wrong"))))
    run(show(x))
    x := capture(fails) orElse (())
    run(show(x))
    x := capture(fails) orElse run(show("one"))
    x := capture(trueCmd) orElse run(show("wrong") && show("wrong too"))
    x := capture(fails) orElse run(falseCmd || show("two"))
    x := capture(fails) orElse {
      run(show("three"))
      x := "inner"
      run(show("four"))
    }
    run(show(x))
    x := capture(fails) orElse (x := "default")
    run(show(x))
    x := capture(fails) orElse (x := capture(fails) orElse (x := "deep"))
    run(show(x))
    run(show(capture(printf("%s", capture(fails).unsafeInline)).unsafeInline))

  val fallbacksExpected: List[String] =
    List("good", "partial", "one", "two", "three", "four", "inner", "default", "deep", "partial")

  def unhandled = Target.Posix2017.script:
    run(show("before"))
    define("x", capture(cmd("sh", "-c", "exit 4")))
    run(show("after"))

  def exitInFallback = Target.Posix2017.script:
    run(show("before"))
    define("x", capture(fails) orElse exit(3))
    run(show("after"))

  private val both = cmd("sh", "-c", "echo o; echo e >&2")

  def redirections = Target.Posix2017.script:
    val odd = define("odd", path("-odd name *\n"))
    run(both.redirectStdout(odd))
    run(show(capture(cmd("cat", "--", odd)).unsafeInline))
    run(both.redirectAllTo(odd, append = true))
    run(show(capture(cmd("cat").stdinFrom(odd)).unsafeInline))
    run(both.redirectStderr(path("2")) && cmd("cat", "2"))
    run(show(capture(both.redirectStdout(path("/dev/null")).stderrToStdout).unsafeInline))
    run(show(capture(both.stderrToStdout.redirectStdout(path("/dev/null"))).unsafeInline))
    run(show(capture(both.stderrToStdout).unsafeInline))
    run(both.discardAll)
    run(echo("to err").stdoutToStderr)

  val redirectionsExpected: String = "<o>\n<o\no\ne>\no\ne\n<>\n<e>\n<o\ne>\n"

  val directoryNames: List[String] = List("sub", "bin", "a b", "-x y", "-", "two\nlines", "*", "it's $HOME", "~")

  def directories = Target.Posix2017.script:
    val start = define("start", capture(pwd()))
    for name <- directoryNames do
      run(cmd("mkdir", "--", start / name))
      run(cd(path(name)))
      run(printf("%s\u0001", capture(pwd()).unsafeInline))
      run(cd(start))

  def pathParts = Target.Posix2017.script:
    val p = define("p", path("-a b/-c *"))
    run(show(
      capture(dirname(p)).unsafeInline,
      capture(basename(p)).unsafeInline,
      capture(dirname(path("-rf"))).unsafeInline,
      capture(basename(path("-rf"))).unsafeInline
    ))
    run(show(path("/"), capture(basename(path("/") / "x")).unsafeInline))

  def checks = Target.Posix2017.script:
    def check(name: Arg, label: String)(using Builder[Posix2017, Capability]): Unit =
      run((commandCheck(name) && show(s"$label is there")) || show(s"no $label"))
    check("cat", "cat")
    check("no-such", "no-such")
    val dash = define("dash", "-v")
    check(dash, "-v")
    check("a b", "a b")
    check("", "empty")

  def formats = Target.Posix2017.script:
    run(printf("-%s-\n", "x"))
    run(printf("--%s\n", "y"))
    run(printf("a\tb\n"))
    run(printf("\\\\n\\\\\n"))
    run(printf("%%\n"))
    run(echo("a\\nb", "\\t", "c", "*"))
    run(echo())

  def failsMidway = Target.Posix2017.script:
    run(show("before"))
    run(falseCmd)
    val status = defineLastStatus("status")
    run(show(status))

  def exits(status: Int) = Target.Posix2017.script(exit(status))

  def exitsWithVariable = Target.Posix2017.script:
    val n = define("n", 21)
    exit(n * 2)

  def pipeFails = Target.Bash32.script:
    run(show("before"))
    run(falseCmd | trueCmd)
    run(show("after"))
end ExecutionScripts
