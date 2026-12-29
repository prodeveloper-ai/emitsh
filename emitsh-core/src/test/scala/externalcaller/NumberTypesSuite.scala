package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

/** Only a check in the script makes a number of a text from outside, and only a number that is not zero divides (SR-10, FR-3). Captures
  * are here for the same reason: what fails must not go on as an empty text (SR-7).
  */
class NumberTypesSuite extends AnyFunSuite, CompileChecks:
  // The compiler does not count what only the snippets use, and would call the import unused.
  val half: Expr[Num] = numberVar / 2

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
end NumberTypesSuite
