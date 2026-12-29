package externalcaller

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.util.concurrent.TimeUnit.SECONDS
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.test.{ExecResult, HostAssert, Shell, ShellMatrix, ShRunner, TempDir}

/** Text from outside becomes a number only through a check in the script, and only a number that is not zero divides
  * (SR-10, FR-3). Captures are here for the same reason: what fails must not go on as an empty text (SR-7).
  */
class NumbersSuite extends AnyFunSuite, CompileChecks, ParallelTestExecution:
  import NumbersSuite.*

  test("SR-10: an argument, a variable of the environment and the output of a program are no numbers"):
    val harm = "Bash runs the commands in a text such as n[$(id)]"
    refuses("val n = arg[Num](1)")(
      "arg[Num] is refused",
      harm,
      """parseNum(arg[Str](1)) orElse exit(1)""",
      "`orDefault 4`"
    )
    refuses("""val n = envVar[Num]("N")""")(
      "envVar[Num] is refused",
      harm,
      """parseNum(envVar[Str]("NAME")) orElse exit(1)"""
    )
    refuses("""val n = ext.typedCmd[Num]("wc")""")(
      "typedCmd[Num] is refused",
      harm,
      "parseNum(capture(cmd(...))) orElse exit(1)"
    )
    refuses("val n = arg[NonZero](1)")("arg[NonZero] is refused", harm)
    refuses("""val n = envVar[NonZero]("N")""")("envVar[NonZero] is refused", harm)
    refuses("""val n = ext.typedCmd[NonZero]("wc")""")("typedCmd[NonZero] is refused", harm)
    refuses("""val n = ext.typedLit[NonZero]("5")""")("typedLit[NonZero] is refused")
    accepts(
      """val a = arg[Str](1); val b = arg[Path](1); val c = envVar[GitSha]("N"); val d = ext.typedCmd[Silent]("true")"""
    )

  test("SR-10: Silent is no type for a value from outside"):
    refuses("val n = arg[Silent](1)")(
      "arg[Silent] is refused: Silent is said of a command that prints nothing",
      "arg[Str](1)"
    )
    refuses("""val n = envVar[Silent]("N")""")("envVar[Silent] is refused", """envVar[Str]("NAME")""")

  test("SR-10: a number does not pass for a text under another name"):
    refuses("type Count = Num; val n = arg[Count](1)")("is refused: an argument can be any text")
    refuses("""object O { opaque type Count <: Str = Num }; val n = envVar[O.Count]("N")""")(
      "is refused: a variable of the environment can be any text"
    )
    refuses("val n = arg[Num | Path](1)")("it is a union of types")
    refuses("val n = arg[Num & Path](1)")("it is an intersection of types")
    refuses("trait Mine extends Str; val n = arg[Mine & Num](1)")("it is an intersection of types")
    refuses("val x: Num = ???; val n = arg[x.type](1)")("it is the type of a single value")
    refuses("val n = arg[Nothing](1)")("the type is missing, or it is Nothing", "arg[Str](1) for any text")
    refuses("val n: Expr[Num] = arg(1)")("is refused")
    refuses("""val n: Command[Num] = ext.typedCmd("wc")""")("is refused")
    refuses("""val n: EnvVar[Num] = envVar("N")""")("envVar[Num] is refused")

  test("SR-10: a generic helper is checked where it is used, and must be inline"):
    refuses("def read[A <: Str] = arg[A](1)")("arg[A] is refused: it is an abstract type", "must be an `inline def`")
    refuses("""def read[A <: Str] = envVar[A]("N")""")("it is an abstract type", "must be an `inline def`")
    refuses("""def tool[A <: Str] = ext.typedCmd[A]("x")""")("it is an abstract type", "must be an `inline def`")
    refuses("trait T { type A <: Str; def n = arg[A](1) }")("it is an abstract type")
    refuses("""inline def tool[A <: Str] = ext.typedCmd[A]("x"); val n = tool[Num]""")("typedCmd[Num] is refused")
    accepts("""inline def tool[A <: Str] = ext.typedCmd[A]("x"); val n: Command[Path] = tool[Path]""")

  test("FR-3: a check of a number is no number before it is given to a variable"):
    refuses("""Target.Posix2017.script { define("n", parseNum(text)) }""")(
      "does not say what happens when the text is no number",
      "orElse exit(1)",
      "orDefault 0"
    )
    refuses("Target.Posix2017.script { numberVar := parseNum(text) }")(
      "does not say what happens when the text is no number"
    )
    refuses("val n = parseNum(text) + 1")("is no number yet")
    refuses("val n = 1 + parseNum(text)")("is no number yet", "define(\"n\", parseNum(...) orElse exit(1))")
    refuses("""Target.Posix2017.script { cmd("x", parseNum(text) orElse emitsh.exit(1)) }""")(
      "parseNum(...) is no word",
      "use n here"
    )
    refuses("Target.Posix2017.script { fileVar := parseNum(text) orElse emitsh.exit(1) }")(
      "this value is of type emitsh.CheckedNum"
    )
    refuses("""Target.Posix2017.script { numberVar := parseNum(text) orDefault "4" }""")("Found: (\"4\" : String)")
    refuses("val n = parseNum(\"5\")")("Found: (\"5\" : String)")
    accepts(
      """Target.Posix2017.script { val n: Var[Num] = define("n", parseNum(text) orElse emitsh.exit(1)); n := parseNum(capture(cmd("date"))) orDefault n + 1 }"""
    )
    accepts("Target.Posix2017.script { numberVar := parseNum(text, trim = true) orDefault 4 }")

  test("FR-3: a divisor is a number that is not zero, or a NonZero"):
    val fix = "50 / unsafeNonZero(n) in place of 50 / n"
    refuses("val n = 50 / numberVar")(
      "the divisor is known only when the script runs",
      "Bash does not stop at a division by zero",
      fix
    )
    refuses("val n = 50 % numberVar")(fix)
    refuses("val n = numberVar / numberVar")(fix)
    refuses("val n = numberVar % (numberVar + 1)")(fix)
    refuses("val n = numberVar / 0")("this divides by zero", "Divide by a number that is not zero")
    refuses("val n = numberVar % 0")("this divides by zero")
    refuses("val n = numberVar / -0")("this divides by zero")
    refuses("inline val z = 0; val n = numberVar / z")("this divides by zero")
    refuses("val n = numberVar / text")("Found: (emitsh.Fixtures.text : emitsh.Expr[emitsh.Str])")
    accepts("val n: Expr[Num] = numberVar / 2 % -3")
    accepts("val n: Expr[Num] = 50 / unsafeNonZero(numberVar) + numberVar % unsafeNonZero(numberVar)")

  test("FR-3: nothing but unsafeNonZero makes a NonZero"):
    refuses("val n: Expr[NonZero] = numberVar")("Required: emitsh.Expr[emitsh.NonZero]")
    refuses("val n: Expr[NonZero] = 5")("Required: emitsh.Expr[emitsh.NonZero]")
    refuses("val n: Expr[NonZero] = unsafeNonZero(numberVar) + 1")("Required: emitsh.Expr[emitsh.NonZero]")
    refuses("val n = unsafeNonZero(text)")("Required: emitsh.Expr[emitsh.Num]")
    refuses("val n = unsafeNonZero(5)")("Required: emitsh.Expr[emitsh.Num]")
    refuses("trait Mine extends NonZero")("Cannot extend sealed trait NonZero")
    refuses("""Target.Posix2017.script { val d = define("d", unsafeNonZero(numberVar)); d := 0 }""")(
      "this value is of type Int",
      "unsafeNonZero(...), after a check"
    )
    refuses("""Target.Posix2017.script { val d = define("d", unsafeNonZero(numberVar)); d := numberVar }""")(
      "unsafeNonZero(...), after a check"
    )
    refuses(
      """Target.Posix2017.script { val d = define("d", unsafeNonZero(numberVar)); d := parseNum(text) orDefault 1 }"""
    )("this value is of type emitsh.CheckedNum")
    refuses("""Target.Posix2017.script { val d = define("d", unsafeNonZero(numberVar)); saveLastStatus(d) }""")(
      "Required: emitsh.Var[emitsh.Num]"
    )
    accepts(
      """Target.Posix2017.script { val d = define("d", unsafeNonZero(numberVar)); d := unsafeNonZero(numberVar); numberVar := 50 / d }"""
    )

  test("FR-3: a wider type of a divisor does not hide what it is"):
    refuses("type Any0 = NumArg; val d: Any0 = 0; val n = numberVar / d")(
      "the divisor is known only when the script runs"
    )
    refuses("val d: Int | Expr[Num] = numberVar; val n = numberVar / d")(
      "the divisor is known only when the script runs"
    )
    refuses("def half[A <: Num](d: Expr[A]) = numberVar / d")("the divisor is known only when the script runs")
    refuses("inline def by(inline d: NumArg) = numberVar / d; val n = by(numberVar)")(
      "the divisor is known only when the script runs"
    )
    accepts("def by(d: Int | Expr[NonZero]) = numberVar / d")
    accepts("inline def by(inline d: NumArg) = numberVar / d; val n = by(3)")

  test("SR-7: a capture is no word, and the author is told what to write"):
    val fix  = "define(\"x\", capture(...) orElse exit(1))"
    val harm = "the shell ignores a $(...) that fails there"
    refuses("Target.Posix2017.script { cd(capture(pwd())) }")(
      harm,
      fix,
      "capture(...).unsafeInline",
      "parseNum(capture(...)) orElse exit(1)"
    )
    refuses("""cmd("ls", capture(pwd()))""")(harm, fix)
    refuses("""str"a${capture(pwd())}"""")(harm, fix)
    refuses("capture(cd(capture(pwd())) && pwd())")(harm, fix)
    refuses("""cmd("ls").withEnv("A", capture(pwd()))""")(harm, fix)
    refuses("""cmd("ls").redirectStdout(capture(pwd()))""")(harm, fix)
    refuses("fileTest(capture(pwd()))")(harm, fix)
    refuses("val e: Expr[Str] = capture(pwd())")(harm, fix)
    refuses("def f[A <: Str](c: Capture[A]): Expr[A] = c")(harm, fix)
    refuses("val e: Expr[Str] | Capture[Str] = capture(pwd()); cmd(\"ls\", e)")("Required: emitsh.WordArg")
    accepts(
      """Target.Posix2017.script { val d: Var[Path] = define("d", capture(pwd())); cd(d); d := capture(pwd()); cmd("ls", capture(pwd()).unsafeInline) }"""
    )

  test("SR-7: an inline capture keeps its type, and has no fallback"):
    accepts("val e: Expr[Path] = capture(pwd()).unsafeInline")
    refuses("val e: Expr[Path] = capture(cmd(\"x\")).unsafeInline")("Required: emitsh.Expr[emitsh.Path]")
    refuses("val e: Expr[Num] = capture(cmd(\"x\")).unsafeInline")("Required: emitsh.Expr[emitsh.Num]")
    refuses("Target.Posix2017.script { capture(pwd()).unsafeInline orElse emitsh.exit(1) }")(
      "value orElse is not a member of"
    )
    refuses("Target.Posix2017.script { cmd(\"x\", capture(pwd()) orElse emitsh.exit(1)) }")(
      "A capture with its fallback is no word"
    )

  test("FR-2: the last exit status is saved by a statement, and is no value"):
    val fix = "val status = defineLastStatus(\"status\")"
    refuses("val s = lastStatus")("every command overwrites it", fix, "saveLastStatus(status)")
    refuses("Target.Posix2017.script { emitsh.exit(lastStatus) }")(fix)
    refuses("""Target.Posix2017.script { val s = defineLastStatus("UID x") }""")("is not a valid shell variable name")
    refuses("Target.Posix2017.script { saveLastStatus(textVar) }")("Required: emitsh.Var[emitsh.Num]")
    accepts(
      """Target.Posix2017.script { val s: Var[Num] = defineLastStatus("status"); saveLastStatus(s); emitsh.exit(s) }"""
    )

  private def script(body: Builder[Posix2017, Capability] ?=> Unit) = Target.Posix2017.script(body)

  test("ES019: a host number that is 0 is refused as a divisor, wherever it stands"):
    def divides(by: Int) = script {
      val n = define("n", argCount / by)
      emitsh.run(cmd("x", str"a${capture(cmd("y", 1 + n % by)).unsafeInline}"))
      n := parseNum(arg[Str](1)) orDefault n / by
    }
    val errors = HostAssert.assertFailsWith(divides(0), ErrorCode.DivisionByZero, ErrorCode.DivisionByZero,
      ErrorCode.UncheckedNumRead, ErrorCode.DivisionByZero)
    HostAssert.assertHint(errors, ErrorCode.DivisionByZero, "Compute a divisor that is not zero")
    HostAssert.assertCompiles(script { define("n", argCount / List(2).head) })

  test("ES020: an orElse of parseNum that lets the script go on is refused"):
    for (name, body) <- goesOn do
      val unreachable = if name == "exit before the end" then List(ErrorCode.UnreachableStmt) else Nil
      val errors      = HostAssert.assertFailsWith(
        script(define("n", parseNum(arg[Str](1)) orElse body)),
        ErrorCode.NonTerminatingFallback :: unreachable*
      )
      assert(errors.last.message.contains("\"n\" would hold a text that is no number"), name)
      HostAssert.assertHint(
        errors,
        ErrorCode.NonTerminatingFallback,
        if name == "exit with a status that Bash could skip" then "Give the result of the division to a variable"
        else "End the block with exit(1). To go on with another number, use orDefault"
      )
    HostAssert.assertCompiles(script(define(
      "n",
      parseNum(arg[Str](1)) orElse { emitsh.run(falseCmd); emitsh.exit(argCount) }
    )))

  test("ES020: a default that Bash could skip is refused"):
    val errors = HostAssert.assertFailsWith(
      script(define("n", parseNum(arg[Str](1)) orDefault 5 + 9 / unsafeNonZero(argCount))),
      ErrorCode.NonTerminatingFallback
    )
    HostAssert.assertHint(errors, ErrorCode.NonTerminatingFallback, "Give the result of the division to a variable")
    HostAssert.assertCompiles(script(define("n", parseNum(arg[Str](1)) orDefault argCount / 2)))

  test("ES022: a fallback that reads the variable while it holds the unchecked text is refused"):
    def reads(body: Var[Num] => Builder[Posix2017, Capability] ?=> CheckedNum) = script {
      val n = define("n", 1)
      n := body(n)
    }
    val refused = List(
      reads(n => parseNum(arg[Str](1)) orDefault n),
      reads(n => parseNum(arg[Str](1)) orDefault n + 1),
      reads(n => parseNum(arg[Str](1)) orElse { emitsh.run(echo(n)); emitsh.exit(1) }),
      reads(n => parseNum(arg[Str](1)) orElse emitsh.exit(n)),
      reads(n => parseNum(arg[Str](1)) orDefault { define("m", parseNum(arg[Str](2)) orDefault n * 2) }),
      reads(n =>
        parseNum(arg[Str](1)) orDefault { emitsh.run(cmd("x", str"a${capture(cmd("y", n)).unsafeInline}")); 1 }
      ),
    )
    for s <- refused do
      val errors = HostAssert.assertFailsWith(s, ErrorCode.UncheckedNumRead)
      assert(errors.head.message.contains("\"n\", which holds the text that is no number"))
      HostAssert.assertHint(errors, ErrorCode.UncheckedNumRead, "n := checked")
    HostAssert.assertCompiles(script {
      val n       = define("n", 1)
      val checked = define("checked", parseNum(str"$n${arg[Str](1)}") orDefault n)
      n := checked
    })

  for shell <- ShellMatrix.shells; (mode, config) <- modes do
    test(s"FR-3: parseNum takes integers, and nothing else gets past it (${shell.id}, $mode)"):
      for (text, result) <- texts.zip(runForEach(aborts(false), shell, config, texts)) do
        val wanted = if isInteger(text) then (0, s"<$text>\n<${plusOne(text)}>\n") else (3, "no number\n")
        assert(result == wanted, s"text: [$text]")
      for (text, result) <- texts.zip(runForEach(defaults, shell, config, texts)) do
        val wanted = if isInteger(text) then s"<$text>\n<$text>\n" else "warned\n<7>\n<8>\n"
        assert(result == (0, wanted), s"text: [$text]")

    test(s"FR-3: trim drops blanks around the integer, and only there (${shell.id}, $mode)"):
      for (text, result) <- paddedTexts.zip(runForEach(aborts(true), shell, config, paddedTexts)) do
        val bare   = text.replaceAll("^[ \t]+|[ \t]+$", "")
        val wanted = if isInteger(bare) then (0, s"<$bare>\n<${plusOne(bare)}>\n") else (3, "no number\n")
        assert(result == wanted, s"text: [$text]")

    test(s"FR-3: a capture that fails is no number, whatever it printed (${shell.id}, $mode)"):
      assert(ShRunner.runScript(captures, shell, config = config) == ExecResult(0, "<12>\n<-1>\n<-2>\n<-3>\n<0>\n", ""))

    test(s"SR-10: a variable of the environment that is not set is no number (${shell.id}, $mode)"):
      val result = ShRunner.runScript(notSet, shell, config = config)
      // Under set -u the script ends where it reads the variable.
      if mode == "set -eu" then assert(result.exitCode != 0 && result.stdout == "" && result.stderr.nonEmpty)
      else assert(result == ExecResult(0, "<7>\n", ""))

    test(s"FR-2: the exit status is saved before another command runs (${shell.id}, $mode)"):
      assert(ShRunner.runScript(statuses, shell, config = config) == ExecResult(5, "<5>\n<3>\n<0>\n", ""))

    test(s"FR-3: a check by the author keeps every zero away from a division (${shell.id}, $mode)"):
      for zero <- List("0", "-0") do
        assert(ShRunner.runScript(checkedDivision, shell, List(zero), config = config) == ExecResult(4, "", ""))
      assert(ShRunner.runScript(checkedDivision, shell, List("-7"), config = config) ==
        ExecResult(0, "<-7>\n<1>\n", ""))

  test("FR-3: a digit of another script is no digit, in a locale where [!0-9] takes it for one"):
    // The pinned images have no such locale, so the Bash of this machine is the one that can tell the difference.
    TempDir("emitsh-locale") { dir =>
      def bash(text: String, args: String*): (String, Int) =
        val file    = Files.write(dir.resolve("script.sh"), text.getBytes(UTF_8))
        val builder = ProcessBuilder(("bash" :: file.toString :: args.toList)*).redirectErrorStream(true)
        builder.environment.put("LC_ALL", "en_US.UTF-8")
        val process = builder.start()
        val out     = String(process.getInputStream.readAllBytes(), UTF_8)
        assert(process.waitFor(10, SECONDS))
        (out, process.exitValue)
      assume(
        ShellMatrix.shells.nonEmpty && Files.isExecutable(java.nio.file.Path.of("/bin/bash")),
        "there is no Bash on this machine"
      )
      val careless = "case \u0663 in *[!0-9]*) echo refused ;; *) echo taken ;; esac\n"
      assume(bash(careless)._1 == "taken\n", "no Bash with a locale that sorts other digits among 0 to 9")
      val checked = HostAssert.assertCompiles(aborts(false))
      for digits <- List("\u0663", "1\u0663", "\uff11", "-\u0663") do
        assert(bash(checked, digits) == ("no number\n", 3), digits)
      assert(bash(checked, "13") == ("<13>\n<14>\n", 0))
    }

  for shell <- ShellMatrix.shells do
    test(s"FR-3: bytes that are no text are no number, in every locale (${shell.id})"):
      for locale <- List("C", "C.UTF-8", "en_US.UTF-8") do
        // The bytes are made by the script, since an argument from here is always valid UTF-8.
        assert(
          ShRunner.runScript(bytes, shell, env = Map("LC_ALL" -> locale)).stdout == "<-1>\n<-1>\n<-1>\n<-1>\n<5>\n",
          locale
        )

object NumbersSuite:
  private val attack = "n[$(echo RAN >&2)]"

  /** What a caller can pass: integers, texts that only look like them, and texts that Bash would run. */
  val texts: List[String] = List(
    "0",
    "5",
    "-5",
    "-0",
    "123456789",
    attack,
    s"1+$attack",
    s"-$attack",
    s"5 $attack",
    "x=5",
    "n",
    "SHLVL",
    "",
    "-",
    "--5",
    "+5",
    "- 5",
    "010",
    "08",
    "-010",
    "00",
    "0x10",
    "2#1",
    "1e3",
    "1.5",
    "1 2",
    "1\n2",
    "5\n",
    "\n5",
    " 5",
    "5 ",
    "\t5",
    "5\r",
    "1,000",
    "*",
    "?",
    "[0-9]",
    "\\5",
    "'5'",
    "\u0663",
    "1\u0663",
    "\uff15",
    "5)",
    "5;;",
  )

  val paddedTexts: List[String] =
    texts ++ List(" 5", "5 ", " \t 5\t ", "\t-5 ", " ", "\n5", "5\n", " 1 2 ", " 010 ", s" $attack ")

  private def isInteger(text: String): Boolean = text.matches("-?(0|[1-9][0-9]*)")

  /** Runs the script once for each text, as its first argument and as N, and gives the exit status and all it wrote. One
    * loop in the shell runs them all, because starting a command in a container takes longer than the script.
    */
  def runForEach(script: Script[?, ?], shell: Shell, config: CompileConfig, texts: List[String]): List[(Int, String)] =
    TempDir("emitsh-each") { dir =>
      val file = Files.write(dir.resolve("script.sh"), HostAssert.assertCompiles(script, config).getBytes(UTF_8))
      val loop = "for t do N=$t $PROGRAM \"$FILE\" \"$t\" 2>&1; printf '\\001%s\\002' \"$?\"; done\n"
      val each = Files.write(dir.resolve("each.sh"), loop.getBytes(UTF_8))
      val env  = Map("FILE" -> file.toString, "PROGRAM" -> shell.program.mkString(" "))
      val all  = ShRunner.runFile(each.toString, shell, dir, texts, env)
      val runs = all.stdout.split("\u0002").toList.map(_.split("\u0001", 2)).map(r => (r(1).toInt, r(0)))
      assert(all.exitCode == 0 && runs.size == texts.size, all.toString)
      runs
    }

  private def plusOne(text: String): String = (text.toLong + 1).toString

  private val off = CompileConfig(protectiveOptions = ProtectiveOptions(errexit = false, nounset = false))
  val modes: List[(String, CompileConfig)] = List("set -eu" -> CompileConfig.default, "set +eu" -> off)

  private def show(args: WordArg*): Command[Str] = printf("<%s>\n", args*)

  val goesOn: List[(String, Builder[Posix2017, Capability] ?=> Unit)] = List(
    ("nothing", ()),
    ("a command", run(falseCmd)),
    ("the builtin exit, which is a command as any other", run(cmd("exit", 1))),
    ("exit before the end", { exit(1); run(trueCmd) }),
    ("exit inside a capture", run(cmd("x", capture(cmd("exit", 1)).unsafeInline))),
    ("exit in the fallback of another capture", { define("m", capture(pwd()) orElse exit(1)); () }),
    ("exit with a status that Bash could skip", exit(5 / unsafeNonZero(argCount))),
  )

  def aborts(trim: Boolean) = Target.Posix2017.script:
    val n = define(
      "n",
      parseNum(arg[Str](1), trim) orElse {
        run(echo("no number").stdoutToStderr)
        exit(3)
      }
    )
    run(show(n))
    run(show(n + 1))

  def defaults = Target.Posix2017.script:
    val n = define("n", parseNum(arg[Str](1)) orDefault 7)
    val m = define("m", 0)
    m := parseNum(envVar[Str]("N")) orDefault {
      run(echo("warned").stdoutToStderr)
      n + 1
    }
    run(show(n, m))

  def captures = Target.Posix2017.script:
    val n = define("n", parseNum(capture(echo("12"))) orDefault -1)
    run(show(n))
    n := parseNum(capture(echo("12") && falseCmd)) orDefault -1
    run(show(n))
    n := parseNum(capture(echo(" 12") && falseCmd), trim = true) orDefault -2
    run(show(n))
    n := parseNum(str"1${capture(echo("2") && falseCmd).unsafeInline}") orDefault -3
    run(show(n))
    // The fallback of another assignment is a block of its own.
    val m = define("m", capture(falseCmd) orElse (n := parseNum(capture(echo("0"))) orElse exit(9)))
    run(show(n) && cmd("test", "-z", m))

  def notSet = Target.Posix2017.script:
    run(show(define("n", parseNum(envVar[Str]("EMITSH_NOT_SET")) orDefault 7)))

  def bytes = Target.Posix2017.script:
    val n = define("n", 0)
    for text <- List("\\377", "1\\377", "\\3771", "1\\3032", "5") do
      n := parseNum(capture(cmd("printf", text))) orDefault -1
      run(show(n))

  def statuses = Target.Posix2017.script:
    val out = define(
      "out",
      capture(cmd("sh", "-c", "exit 5")) orElse {
        val status = defineLastStatus("status")
        run(show(status))
        define("again", capture(cmd("sh", "-c", "exit 3")) orElse saveLastStatus(status))
        run(show(status))
        run(trueCmd)
        saveLastStatus(status)
        run(show(status))
      }
    )
    run(cmd("test", "-z", out))
    define(
      "last",
      capture(cmd("sh", "-c", "exit 5")) orElse {
        val kept = defineLastStatus("kept")
        run(trueCmd)
        exit(kept)
      }
    )

  def checkedDivision = Target.Posix2017.script:
    val n = define("n", parseNum(arg[Str](1)) orElse exit(1))
    run(cmd("test", n, "-ne", 0) || cmd("exit", 4))
    val by = define("by", unsafeNonZero(n))
    run(show(50 / by, 50 % by))
end NumbersSuite
