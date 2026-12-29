package externalcaller

import java.nio.file.Files
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.{ExecResult, HostAssert, Shell, ShellMatrix, ShRunner, TempDir}

/** Functions in every shell, with values that break careless scripts, and called from every place that a command can stand in. */
class FunctionExecutionSuite extends AnyFunSuite, ParallelTestExecution:
  import FunctionExecutionSuite.*

  private def inEveryShell(name: String)(check: Shell => Unit): Unit =
    for shell <- ShellMatrix.shells do test(s"$name (${shell.id})")(check(shell))

  private def lines(values: String*): String = values.map(v => s"<$v>\n").mkString

  inEveryShell("SR-10: an argument arrives as it was written, in a parameter, a variable, a capture and in allArgs"):
    shell =>
      val args =
        List("a b", "", "*", "-rf", "$HOME", "$(touch pwned)", "it's \"q\"", "two\nlines", "\\", "`id`", "last")
      for (value, i) <- args.zipWithIndex do
        val expected = lines(value, value, s"$value+$value", value, value) + lines(args*) +
          lines("3", s"${args.size}", "end")
        assert(ShRunner.runScript(passesOn(i + 1), shell, args) == ExecResult(0, expected, ""))

  inEveryShell("SR-10: a text for a parameter is checked before the function calculates with it"): shell =>
    for text <- List("a[$(touch pwned)]", "x", "", "1 + 1", "08", "PATH") do
      assert(ShRunner.runScript(checksInside, shell, List(text)) == ExecResult(0, "status 2\nno pwned\n", ""), text)
    assert(ShRunner.runScript(checksInside, shell, List("41")) == ExecResult(0, "42\nno pwned\n", ""))

  inEveryShell("a function that fails in the middle stops there, from wherever it is called"): shell =>
    for config <- List(CompileConfig.default, noErrexit) do
      for (place, script) <- failingCalls do
        assert(ShRunner.runScript(script, shell, config = config) == ExecResult(0, "start\nnoticed\n", ""), place)
    // On its own, the call ends the script if set -e is on.
    assert(ShRunner.runScript(plainCall, shell) == ExecResult(5, "start\n", ""))
    assert(ShRunner.runScript(plainCall, shell, config = noErrexit) == ExecResult(0, "start\nwent on\n", ""))

  inEveryShell("a statement of any kind that fails ends the function, although the shell ignores set -e there"):
    shell =>
      for (name, fn, status) <- failingStatements do
        val result = ShRunner.runScript(asks(fn), shell)
        assert(
          result.exitCode == 0 && result.stdout.startsWith("stopped with ") && !result.stdout.contains("went on"),
          (name, result)
        )
        for code <- status do assert(result.stdout == s"stopped with $code\n", name)

  inEveryShell("a failure before the last step of the last statement ends the function too"): shell =>
    for (name, fn) <- failingAtTheEnd do
      assert(ShRunner.runScript(asks(fn), shell) == ExecResult(0, "stopped with 3\n", ""), name)

  inEveryShell("a condition that does not hold is no failure of the function"): shell =>
    assert(ShRunner.runScript(harmless, shell) == ExecResult(0, "end\nsaid yes\n", ""))

  inEveryShell("AR-4: functions with variables of one name do not disturb each other or the script"): shell =>
    assert(ShRunner.runScript(sameNames, shell) == ExecResult(0, lines("inner", "outer", "main", "8"), ""))

  inEveryShell("a function calls itself, directly and through another one"): shell =>
    assert(ShRunner.runScript(recursive, shell) == ExecResult(0, "3\n2\n1\nodd\n", ""))

  inEveryShell("a function runs in a pipe, a capture, a subshell and the background"): shell =>
    assert(ShRunner.runScript(copies, shell) == ExecResult(0, "<A B>\n<a b>\n<a b>\n<a b>\nstatus 7\n", ""))

  inEveryShell("AR-2: the parameters before allArgs stay when the arguments move"): shell =>
    assert(ShRunner.runScript(variadic, shell) ==
      ExecResult(0, lines("one", "8", "2", "b", "c d", "one", "8", "0"), ""))

  inEveryShell("IR-1, CR-5: a shell script reads a library, whose functions work under any options"): shell =>
    TempDir("emitsh library") { dir =>
      Files.writeString(dir.resolve("lib.sh"), HostAssert.assertCompiles(library))
      for options <- List("set -eu", "set +e; set +u", "set -u", "set -e") do
        val caller = Files.writeString(
          dir.resolve("caller.sh"),
          s"""$options
          |before=$$-
          |. ./lib.sh
          |. ./lib.sh
          |[ "$$before" = "$$-" ] && echo same options
          |lib_midway || echo "midway $$?"
          |if x=$$(lib_midway); then echo wrong; else echo "captured $$x $$?"; fi
          |lib_port 'a[$$(touch pwned)]' || echo "port $$?"
          |lib_port 80
          |lib_show 'a  b' '*'
          |ls
          |""".stripMargin
        )
        val expected = "same options\nstart\nmidway 5\ncaptured start 5\nport 2\n81\n<a  b>\n<*>\ncaller.sh\nlib.sh\n"
        assert(ShRunner.runFile(caller.toString, shell, dir) == ExecResult(0, expected, ""), options)
    }

  inEveryShell("VR-3: runFn runs a function with what it calls, and with stubs"): shell =>
    val result =
      ShRunner.runFn(usesTool, Target.Posix2017, shell, List("a b"), stubs = Map("my-tool" -> "echo \"tool $1\""))
    assert(result.stdout == "tool a b\n<done>\n" && result.exitCode == 0, result)
    assert(result.stubInvocations.map(_.args) == List(List("a b")))
    assert(ShRunner.runFn(usesTool, Target.Posix2017, shell, List("x"), stubs = Map("my-tool" -> "exit 9")).exitCode ==
      9)
    assert(ShRunner.runFn(plusOne, Target.Posix2017, shell, List("-3")).stdout == "-2\n")
    assert(ShRunner.runFn(port, Target.Posix2017, shell, List("a[$(id)]")).exitCode == 2)
    assert(ShRunner.runFn(plusOne, Target.Bash32, shell, List("1")).stdout == "2\n" || !shell.tiers("bash-3.2+"))

  inEveryShell("a function and a variable of one name do not disturb each other"): shell =>
    assert(ShRunner.runScript(oneName, shell) == ExecResult(0, "ran\n8\nran\nran\n", ""))

  inEveryShell("SR-10: an option letter in a text is checked before the script calculates with it"): shell =>
    TempDir("emitsh-option"): dir =>
      // Were the letter a number, Bash would look up `a`, and run the command in it.
      val marker = dir.resolve("pwned")
      val result = ShRunner.runScript(readsOption, shell, List("-a"), env = Map("a" -> s"PATH[$$(touch $marker)]"))
      assert(result == ExecResult(0, "a\n6\n", "") && !Files.exists(marker))

  inEveryShell("a trap runs a function that it gets by its name"): shell =>
    assert(ShRunner.runScript(trapped, shell) == ExecResult(3, "working\ncleaned\n", ""))

  inEveryShell("a number of a function stays one, whatever is read under its short name"): shell =>
    val result = ShRunner.runScript(readsOutside, shell, stdin = "a[$(touch pwned)]\n")
    assert(result == ExecResult(0, "2\na[$(touch pwned)]\nno pwned\n", ""))

  test("VR-3: runFn refuses arguments that no script could pass, and a stub that would never run"):
    val shell = ShellMatrix.shells.head
    def refused(
        args: List[String],
        fn: ShFn[Posix2017, Capability, ?, ?],
        stubs: Map[String, String] = Map.empty
    )(says: String) =
      val said =
        intercept[IllegalArgumentException](ShRunner.runFn(fn, Target.Posix2017, shell, args, stubs = stubs)).getMessage
      assert(said.contains(says))
    refused(List("a[$(id)]"), plusOne)("parameter 1 of the function \"plus_one\" is a number")
    refused(List("08"), plusOne)("is a number")
    refused(Nil, plusOne)("takes 1 arguments, and this test gives it 0")
    refused(List("1", "2"), plusOne)("gives it 2")
    refused(Nil, spread)("takes 2 or more arguments")
    refused(List("x"), usesTool, Map("done_line" -> ""))("it is a function that this test runs")

object FunctionExecutionSuite:
  private val P         = Target.Posix2017
  private val noErrexit = CompileConfig(protectiveOptions = ProtectiveOptions(errexit = false))
  private type Body = Builder[Posix2017, Capability] ?=> Unit
  private type Fn0  = ShFn[Posix2017, Capability, Unit, Str]
  private def say(text: Arg) = printf("%s\n", text)

  private val show = P.shFnVarargs[Str]("show")(sh(printf("<%s>\n", allArgs)))

  private val each = P.shFn1[Str, Str]("each"): text =>
    val copy = define("copy", text)
    val got  = define("got", capture(printf("%s", copy)) orElse returnCode(1))
    sh(show(text, copy, str"$text+$copy", got))

  private val counts = P.shFnVarargs1[Str, Str]("counts")(_ => sh(show(argCount)))

  private def passesOn(index: Int) = P.script:
    val value = define("value", arg[Str](index))
    sh(each(value))
    sh(show(capture(printf("%s", value)).unsafeInline))
    sh(show(allArgs))
    sh(counts("first", "", "a b", "*"))
    sh(counts("first", allArgs))
    sh(show("end"))

  private val port = P.shFn1[Str, Str]("port"): text =>
    val n = define("n", parseNum(text) orElse returnCode(2))
    sh(echo(n + 1))

  private val both = P.shFn0[Str]("both")(sh(say("ran")))
  private def oneName = P.script:
    val v = define("both", 7)
    sh(both())
    sh(say(v + 1))
    v := 9
    sh(both())
    envVar[Str]("tool") := "x"
    unsetEnv(envVar[Str]("tool"))
    sh(tool())
  private val tool = P.shFn0[Str]("tool")(sh(say("ran")))

  private def readsOption = P.script:
    val option = define("option", "")
    sh(cmd("getopts", "ab", option.name))
    sh(say(option))
    val n = define("n", parseNum(option) orDefault 5)
    sh(say(n + 1))

  private val cleaning = P.shFn0[Str]("cleaning")(sh(say("cleaned")))
  private def trapped = P.script { sh(cmd("trap", cleaning.name, "EXIT")); sh(say("working")); exit(3) }

  private val asksOutside = P.shFn0[Str]("asks_outside"):
    val n = define("n", 1)
    sh(cmd("read", "-r", "answer"))
    sh(say(n + 1))
    sh(say(envVar[Str]("answer")))
  private def readsOutside = P.script:
    sh(asksOutside())
    when(exists(path("pwned")))(sh(say("pwned"))).otherwise(sh(say("no pwned")))

  private def checksInside = P.script:
    val status = define("status", 0)
    val text   = define("text", capture(port(arg[Str](1))) orElse saveLastStatus(status))
    when(status === 0)(sh(say(text))).otherwise(sh(say(str"status $status")))
    when(exists(path("pwned")))(sh(say("pwned"))).otherwise(sh(say("no pwned")))

  private val midway = P.shFn0[Str]("midway"):
    sh(say("start"))
    sh(cmd("sh", "-c", "exit 5"))
    sh(say("went on"))

  private def plainCall = P.script { sh(midway()); sh(say("went on")) }

  private val through = P.shFn0[Str]("through") { sh(midway()); sh(say("went on")) }

  /** Places where the shell does not look at `set -e`, or runs the function in a copy of itself. */
  private def failingCalls: List[(String, Script[?, ?])] =
    val noticed: Body = sh(say("noticed"))
    val wrong: Body   = sh(say("not noticed"))
    val places        = List[(String, Fn0 => Body)](
      "the left of ||"          -> (f => sh(f() || say("noticed"))),
      "the left of &&"          -> (f => sh(f() && say("not noticed") || say("noticed"))),
      "a condition"             -> (f => when(succeeds(f()))(wrong).otherwise(noticed)),
      "a negated condition"     -> (f => when(!succeeds(f()))(noticed).otherwise(wrong)),
      "the condition of a loop" -> (f => { loopWhile(succeeds(f()))(exit(9)); noticed }),
      "a capture"               -> (f => { val t = define("t", capture(f()) orElse trueInstead); sh(say(t)); noticed }),
      "a subshell" -> (f => { val t = define("t", capture(f()) orElse trueInstead); subshell()(sh(say(t))); noticed }),
      "the background"    -> (f => { val job = background("job", f()); sh(cmd("wait", job) || say("noticed")) }),
      "the end of a pipe" -> (f => when(succeeds(trueCmd | f()))(wrong).otherwise(noticed)),
    )
    for (place, call) <- places; (name, f) <- List("directly" -> midway, "through another" -> through)
    yield s"$place, $name" -> P.script(call(f))

  private def trueInstead: Body = sh(trueCmd)

  private def asks(fn: Fn0) = P.script:
    val status = define("status", 0)
    // Here the function changes the shell of the script, and below only a copy of it.
    when(succeeds(fn()))(sh(say("went on")))
    val text = define("text", capture(fn()) orElse saveLastStatus(status))
    sh(printf("%sstopped with %s\n", text, status))

  private def failing(name: Int)(body: Body): Fn0 = P.shFn0[Str]("tested") { body; sh(say(str"went on $name")) }
  private val fail3 = cmd("sh", "-c", "exit 3")
  private val gone  = path("no/such/file")

  private def failingStatements: List[(String, Fn0, Option[Int])] = List[(String, Body, Option[Int])](
    ("a list with &&, at its start", sh(fail3 && trueCmd), Some(3)),
    ("a list with &&, at its end", sh(trueCmd && fail3), Some(3)),
    ("a list with ||", sh(falseCmd || fail3), Some(3)),
    ("a pipe", sh(echo("x") | fail3), Some(3)),
    ("a capture", { define("x", capture(fail3)); () }, Some(3)),
    ("a new value from a capture", { val x = define("x", "a"); x := capture(fail3) }, Some(3)),
    ("a capture in a word", { define("x", str"a${capture(fail3).unsafeInline}"); () }, Some(3)),
    ("a fallback of one command", { define("x", capture(fail3) orElse sh(cmd("sh", "-c", "exit 4"))); () }, Some(4)),
    (
      "the first of two in a fallback",
      { define("x", capture(falseCmd) orElse { sh(fail3); sh(trueCmd) }); () },
      Some(3)
    ),
    ("a fallback of parseNum", { define("x", parseNum(str"y") orDefault { sh(fail3); 1 }); () }, Some(3)),
    ("a subshell", subshell()(sh(fail3)), Some(3)),
    ("the first in a subshell", subshell() { sh(fail3); sh(trueCmd) }, Some(3)),
    ("exit in a subshell", subshell()(exit(3)), Some(3)),
    ("a branch", when(succeeds(trueCmd)) { sh(fail3); sh(trueCmd) }, Some(3)),
    ("the last in a branch", when(succeeds(trueCmd))(sh(fail3)), Some(3)),
    ("otherwise", when(succeeds(falseCmd))(()).otherwise(sh(fail3)), Some(3)),
    ("matchOn", matchOn(str"x")(caseOf(glob("*"))(sh(fail3))), Some(3)),
    ("a loop", forEach("i", 1, 2)(_ => sh(fail3)), Some(3)),
    ("a loop over files", forEachFile("f", path("/"), glob("*"))(_ => sh(fail3)), Some(3)),
    (
      "a loop over files into a folder that is not there",
      forEachFile("f", path("/"), glob("*"), Redirect.stdoutTo(gone))(_ => sh(trueCmd)),
      None
    ),
    ("loopWhile", loopWhile(succeeds(trueCmd))(sh(fail3)), Some(3)),
    ("loopUntil", loopUntil(succeeds(falseCmd))(sh(fail3)), Some(3)),
    ("a group", group() { sh(fail3); sh(trueCmd) }, Some(3)),
    ("a job", waitFor(background("job", fail3)), Some(3)),
    ("the first of two jobs", waitFor(background("one", fail3), background("two", trueCmd)), Some(3)),
    ("returnCode in a loop", loopWhile(succeeds(trueCmd))(returnCode(3)), Some(3)),
    ("a group with a file that is not there", group(Redirect.stdinFrom(gone))(sh(trueCmd)), None),
    ("a branch with a file that is not there", when(succeeds(trueCmd), Redirect.stdinFrom(gone))(sh(trueCmd)), None),
    ("a loop with a file that is not there", whileRead("l", Redirect.stdinFrom(gone))(_ => sh(trueCmd)), None),
    ("a command with a file that is not there", sh(trueCmd.stdinFrom(gone)), None),
    ("no line to read", group(Redirect.stdinFrom(path("/dev/null"))) { defineRead("l"); () }, Some(1)),
  ).zipWithIndex.map { case ((name, body, status), i) => (name, failing(i)(body), status) }

  /** The last statement of each function takes several steps in the shell, and an early one fails. */
  private def failingAtTheEnd: List[(String, Fn0)] =
    def tested(body: Body): Fn0 = P.shFn0[Str]("tested")(body)
    List(
      "the first of two jobs"          -> tested(waitFor(background("one", fail3), background("two", trueCmd))),
      "before the default of parseNum" -> tested { define("x", parseNum(str"y") orDefault { sh(fail3); 1 }); () },
      "in the first round of a loop"   -> tested(forEach("i", 3, 0)(i => sh(cmd("sh", "-c", str"exit $i")))),
      "the first in the last branch"   -> tested(when(succeeds(falseCmd))(()).otherwise { sh(fail3); sh(trueCmd) }),
      "the first in the last case"     -> tested(matchOn(str"x")(caseOf(glob("*")) { sh(fail3); sh(trueCmd) })),
    )

  private val quiet = P.shFn1[Num, Str]("quiet"): n =>
    when(n > 5)(sh(say("large")))
  private val loops = P.shFn0[Str]("loops"):
    forEach("i", 1, 2)(i => when(i > 5)(sh(say("large"))))
    forEachFile("f", path("/"), glob("*"))(f => when(f === "")(sh(say("empty"))))
    forEachFile("none", path("/no such folder"), glob("*"))(_ => sh(fail3))
  private val yes = P.shFn0[Str]("says_yes")(sh(quiet(1) && loops() && say("said yes")))

  private def harmless = P.script { sh(quiet(1)); sh(loops()); sh(say("end")); sh(yes()) }

  private val inner = P.shFn0[Str]("inner") { val dir = define("dir", "inner"); sh(show(dir)) }
  private val outer = P.shFn0[Str]("outer") { val dir = define("dir", "outer"); sh(inner()); sh(show(dir)) }

  private def sameNames = P.script:
    val dir = define("dir", "main")
    val n   = define("n", 7)
    sh(outer())
    sh(show(dir, n + 1))

  private lazy val countDown: ShFn[Posix2017, Capability, Tuple1[Num], Str] =
    P.shFn1[Num, Str]("count_down")(n => when(n > 0) { sh(echo(n)); sh(countDown(n - 1)) })
  private lazy val even: ShFn[Posix2017, Capability, Tuple1[Num], Str] =
    P.shFn1[Num, Str]("even")(n => when(n === 0)(sh(say("even"))).otherwise(sh(odd(n - 1))))
  private lazy val odd: ShFn[Posix2017, Capability, Tuple1[Num], Str] =
    P.shFn1[Num, Str]("odd")(n => when(n === 0)(sh(say("odd"))).otherwise(sh(even(n - 1))))

  private def recursive = P.script { sh(countDown(3)); sh(even(7)) }

  private val leaves = P.shFn1[Num, Str]("leaves")(n => returnCode(n))

  private def copies = P.script:
    sh(show("a b") | cmd("tr", "ab", "AB"))
    val text = define("text", capture(show("a b")) orElse exit(1))
    sh(say(text))
    subshell()(sh(show("a b")))
    waitFor(background("job", show("a b")))
    val status = define("status", 0)
    val other  = define("other", capture(leaves(7)) orElse saveLastStatus(status))
    sh(say(str"${other}status $status"))

  private val spread = P.shFnVarargs2[Str, Num, Str]("spread"): (word, n) =>
    sh(show(word, n + 1, argCount, allArgs))
    shift(argCount)
    sh(show(word, n + 1, argCount))

  private def variadic = P.script(sh(spread("one", 7, "b", "c d")))

  private val doneLine = P.shFn0[Str]("done_line")(sh(say("<done>")))
  private val usesTool = P.shFn1[Str, Str]("uses_tool") { t => sh(cmd("my-tool", t)); sh(doneLine()) }
  private val plusOne  = P.shFn1[Num, Str]("plus_one")(n => sh(echo(n + 1)))

  private object lib:
    given Namespace = Namespace("lib")
    val midway = P.shFn0[Str]("midway") { sh(say("start")); sh(cmd("sh", "-c", "exit 5")); sh(say("went on")) }
    val port   = P.shFn1[Str, Str]("port") { text =>
      val n = define("n", parseNum(text) orElse returnCode(2))
      sh(echo(n + 1))
    }
    val show = P.shFnVarargs[Str]("show")(sh(printf("<%s>\n", allArgs)))

  private def library = P.library(lib.midway, lib.port, lib.show)
end FunctionExecutionSuite
