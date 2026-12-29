package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

/** What the types of conditions, loops, redirections and expansions refuse, each beside what they accept. */
class ControlFlowTypesSuite extends AnyFunSuite, CompileChecks:
  val silent     = ext.silentCmd("true")
  val printsText = ext.typedCmd[Str]("date")

  test("FR-10: a condition is a Cond, and the error says what to write"):
    accepts("""Target.Posix2017.script { when(textVar === "a")(()) }""")
    refuses("""Target.Posix2017.script { when(1 == 1)(()) }""")(
      "This is a Boolean of Scala",
      "Compare those with === and !=="
    )
    accepts("""Target.Posix2017.script { when(succeeds(silent))(()) }""")
    refuses("""Target.Posix2017.script { when(silent)(()) }""")(
      "Commands are no condition by themselves",
      "succeeds(...)"
    )
    refuses("""Target.Posix2017.script { loopWhile(silent)(()) }""")("Commands are no condition by themselves")
    accepts("""val c: Cond = isDir(file) && (textVar !== "a")""")
    refuses("""val c: Cond = isDir(file) && textVar !== "a"""")(
      "Found: (emitsh.Fixtures.textVar : emitsh.Var[emitsh.Str])"
    )
    refuses("""val c: Cond = isDir(file) && isDir(file) !== "a"""")("Put the comparison in parentheses")

  test("FR-31: a loop over files takes a path and a pattern, and gives its variable the type of a path"):
    accepts("Target.Posix2017.script { forEachFile(\"f\", file, glob(\"*.log\")) { f => val p: Var[Path] = f } }")
    accepts("Target.Posix2017.script { forEachFile(\"f\", file, glob(\"*\"), Redirect.stdoutTo(file)) { f => () } }")
    refuses("Target.Posix2017.script { forEachFile(\"f\", file, glob(\"*.log\")) { f => val n: Var[Num] = f } }")(
      "Required: emitsh.Var[emitsh.Num]"
    )
    refuses("Target.Posix2017.script { forEachFile(\"f\", \"/tmp\", glob(\"*.log\")) { f => () } }")(
      "Found: (\"/tmp\" : String)"
    )
    refuses("Target.Posix2017.script { forEachFile(\"f\", text, glob(\"*.log\")) { f => () } }")(
      "Required: emitsh.Expr[emitsh.Path]"
    )
    refuses("Target.Posix2017.script { forEachFile(\"f\", capture(printsText), glob(\"*.log\")) { f => () } }")(
      "capture"
    )
    refuses("Target.Posix2017.script { forEachFile(\"f\", file, \"*.log\") { f => () } }")("Required: emitsh.Pattern")
    refuses("Target.Posix2017.script { forEachFile(\"a b\", file, glob(\"*\")) { f => () } }")(
      "\"a b\" is not a valid shell variable name"
    )
    refuses("forEachFile(\"f\", file, glob(\"*\")) { f => () }")("block")

  test("SR-8: a comparison of order takes numbers, and === of numbers compares numbers"):
    accepts("val c: Cond = numberVar < 5 && 5 >= numberVar && argCount === numberVar")
    refuses("val c: Cond = textVar < 5")("emitsh.Var[emitsh.Str]")
    refuses("val c: Cond = numberVar < textVar")("Found: (emitsh.Fixtures.textVar : emitsh.Var[emitsh.Str])")
    refuses("""val c: Cond = numberVar < "5"""")("""Found: ("5" : String)""")
    accepts("""val c: Cond = textVar === numberVar""")
    refuses("""val c: Cond = numberVar < capture(printsText)""")("A capture cannot stand inside a word")

  test("SR-8: a file test takes a path"):
    accepts("""val c = isDir(file)""")
    refuses("""val c = isDir("/tmp")""")("""Found: ("/tmp" : String)""")
    refuses("""val c = isFile(text)""")("Required: emitsh.Expr[emitsh.Path]")

  test("FR-11: a loop gives its variable the type of the items"):
    accepts("Target.Posix2017.script { forEach(\"i\", 1, numberVar) { i => val n: Var[Num] = i } }")
    accepts("Target.Posix2017.script { forEach(\"p\", file, file) { p => val n: Var[Path] = p } }")
    accepts("Target.Posix2017.script { forEach(\"t\", allArgs) { t => val n: Var[Str] = t } }")
    accepts("Target.Posix2017.script { forEach(\"i\", 1, Redirect.stdoutTo(file)) { i => val n: Var[Num] = i } }")
    refuses("Target.Posix2017.script { forEach(\"t\", allArgs) { t => val n: Var[Num] = t } }")(
      "Required: emitsh.Var[emitsh.Num]"
    )
    refuses("Target.Posix2017.script { forEach(\"i\", 1, \"n[$(id)]\") { i => val n: Var[Num] = i } }")(
      "Required: emitsh.Var[emitsh.Num]"
    )
    refuses("Target.Posix2017.script { forEach(\"i\", 1, text) { i => val n: Var[Num] = i } }")(
      "Required: emitsh.Var[emitsh.Num]"
    )
    refuses("Target.Posix2017.script { forEach(\"i\", capture(printsText)) { i => () } }")("capture")
    refuses("Target.Posix2017.script { forEach(\"a b\", 1) { i => () } }")("\"a b\" is not a valid shell variable name")

  test("FR-4: a default keeps the type of the parameter, and must be of it"):
    accepts("val n: Expr[Num] = numberVar.orDefault(5)")
    accepts("val n: Expr[Num] = numberVar.orDefaultUnset(numberVar + 1)")
    accepts("""val p: Expr[Path] = fileVar.orDefault(path("/tmp"))""")
    accepts("val p: Expr[Path] = firstArg.orFail(\"no path\")")
    refuses("""val n: Expr[Num] = numberVar.orDefault("5")""")(
      "must be of the type of the variable, emitsh.Num, and this value is of type String"
    )
    refuses("val n: Expr[Num] = numberVar.orDefault(text)")("must be of the type of the variable, emitsh.Num")
    refuses("""val p: Expr[Path] = fileVar.orDefault("/tmp")""")(
      "must be of the type of the variable, emitsh.Path",
      "path(\"/tmp\") for a Path"
    )
    refuses("""val n = numberVar.orDefault("5") + 1""")("must be of the type of the variable")
    refuses("""val n = numberVar.assignDefault("n[$(id)]")""")("The word must be of the type of the variable")
    accepts("val n: Expr[Num] = numberVar.assignDefault(5)")
    refuses("val t = textVar.orDefault(capture(printsText))")("the shell ignores one that fails here")
    refuses("val t = firstArg.assignDefault(file)")("assignDefault is not a member")

  test("FR-4: what is left of a number is a text, and its length a number"):
    accepts("""val t: Expr[Str] = numberVar.stripPrefix(lit("1"))""")
    refuses("""val n: Expr[Num] = numberVar.stripPrefix(lit("1"))""")("Required: emitsh.Expr[emitsh.Num]")
    refuses("""val p: Expr[Path] = fileVar.stripSuffix(glob(".*"))""")("Required: emitsh.Expr[emitsh.Path]")
    refuses("""val n: Expr[Num] = numberVar.alt(1)""")("Required: emitsh.Expr[emitsh.Num]")
    accepts("val n: Expr[Num] = textVar.length + 1")
    refuses("""val t = textVar.stripPrefix("a")""")("Required: emitsh.Pattern")

  test("FR-13: a branch has patterns, and matchOn has branches"):
    accepts("""Target.Posix2017.script { matchOn(textVar)(caseOf(lit("a"), glob("b*"))(())) }""")
    refuses("""Target.Posix2017.script { matchOn(textVar)(caseOf("a")(())) }""")("Required: emitsh.Pattern")
    refuses("""Target.Posix2017.script { matchOn(textVar)("a" -> 1) }""")("Required: emitsh.CaseBranch")
    refuses("""Target.Posix2017.script { matchOn(textVar)() }""")("missing argument for parameter first")

  test("FR-12, FR-16: counts, statuses and jobs are numbers"):
    accepts("Target.Posix2017.script { shift(); shift(2); shift(numberVar) }")
    refuses("Target.Posix2017.script { shift(textVar) }")("Found: (emitsh.Fixtures.textVar : emitsh.Var[emitsh.Str])")
    refuses("Target.Posix2017.script { shift(\"2\") }")("""Found: ("2" : String)""")
    accepts("""Target.Posix2017.script { waitFor(background("job", silent)) }""")
    refuses("Target.Posix2017.script { waitFor(textVar) }")("Required: emitsh.Expr[emitsh.Num]")
    refuses("Target.Posix2017.script { waitFor() }")("missing argument for parameter first")
    accepts("Target.Posix2017.script { returnCode(255); returnCode(numberVar) }")
    refuses("Target.Posix2017.script { returnCode(256) }")("exit status 256 is outside 0 to 255")
    refuses("Target.Posix2017.script { returnCode(textVar) }")("textVar")

  test("FR-14: a variable of the environment can be removed, and one of the script cannot"):
    accepts(
      """Target.Posix2017.script { unsetEnv(envVar[Str]("X")); exportVar(envVar[Str]("X")); exportVar(textVar) }"""
    )
    refuses("Target.Posix2017.script { unsetEnv(textVar) }")("Required: emitsh.EnvVar[?]")
    refuses("""Target.Posix2017.script { exportVar("X") }""")("""Found: ("X" : String)""")
    refuses("Target.Posix2017.script { exportVar(firstArg) }")("emitsh.Fixtures.firstArg")

  test("FR-30: a line is read into a variable for any text"):
    accepts("val c: SingleCmd[Silent] = readLine(textVar)")
    refuses("val c = readLine(numberVar)")("Required: emitsh.Var[emitsh.Str]")
    refuses("val c = readLineRaw(fileVar)")("Required: emitsh.Var[emitsh.Str]")
    refuses("""val c = readLine(envVar[Str]("X"))""")("Required: emitsh.Var[emitsh.Str]")
    refuses("""Target.Posix2017.script { whileRead("n") { n => val m: Var[Num] = n } }""")(
      "Required: emitsh.Var[emitsh.Num]"
    )
    refuses("""Target.Posix2017.script { val x = defineRead("a b") }""")("\"a b\" is not a valid shell variable name")

  test("FR-9: the delimiter of a here-document is a literal, and no line of a literal text"):
    accepts("hereDocLiteral(\"EOF\", \"a\\nb\")")
    refuses("hereDocLiteral(\"EOF\", \"a\\nEOF\")")("which is its own delimiter")
    refuses("hereDocExpanded(\"E F\", text)")("is not a valid here-document delimiter")
    refuses("val c = silent.hereDoc(\"text\")")("Required: emitsh.HereDoc")

  test("FR-8: a redirection keeps the kind of the command, and takes a path"):
    accepts("val c: SilencedCmd = printsText.redirectStdout(file).hereDoc(hereDocLiteral(\"EOF\", \"a\"))")
    accepts("val c: SingleCmd[Str] = printsText.hereDoc(hereDocLiteral(\"EOF\", \"a\"))")
    accepts("val c: MergedCmd = printsText.redirectFd(Redirect.stderrToStdout)")
    refuses("val c: SingleCmd[Str] = printsText.redirectFd(Redirect.stderrToStdout)")("Found: emitsh.MergedCmd")
    refuses("""val r = Redirect.stdoutTo("file")""")("""Found: ("file" : String)""")

  test("PR-3 to PR-5: every block gives what the block around it gives, and no more"):
    accepts("""Target.Bash32.withCaps(Caps.mktemp).script {
      when(textVar === "a")(bashOp(silent)).elif(textVar === "b")(mktempOp(silent)).otherwise(bashOp(silent))
      loopWhile(textVar === "a")(bashOp(silent))
      loopUntil(textVar === "a")(mktempOp(silent))
      forEach("i", 1)(i => bashOp(silent))
      forEachFile("f", file, glob("*"))(f => bashOp(silent))
      forEachFile("g", file, glob("*"))(g => mktempOp(silent))
      whileRead("a")(l => bashOp(silent))
      whileReadRaw("b")(l => mktempOp(silent))
      matchOn(textVar)(caseOf(lit("a"))(bashOp(silent)))
      subshell()(bashOp(silent))
      group()(mktempOp(silent))
    }""")
    refuses("Target.Posix2017.script { when(textVar === \"a\")(bashOp(silent)) }")("requires target emitsh.Bash32")
    refuses("Target.Posix2017.script { when(textVar === \"a\")(()).elif(textVar === \"b\")(bashOp(silent)) }")(
      "requires target emitsh.Bash32"
    )
    refuses("Target.Posix2017.script { when(textVar === \"a\")(()).otherwise(mktempOp(silent)) }")(
      "with capabilities emitsh.Mktemp"
    )
    refuses("Target.Posix2017.script { loopWhile(textVar === \"a\")(bashOp(silent)) }")("requires target emitsh.Bash32")
    refuses("Target.Posix2017.script { loopUntil(textVar === \"a\")(bashOp(silent)) }")("requires target emitsh.Bash32")
    refuses("Target.Posix2017.script { forEach(\"i\", 1)(i => mktempOp(silent)) }")("with capabilities emitsh.Mktemp")
    refuses("Target.Posix2017.script { forEachFile(\"f\", file, glob(\"*\"))(f => mktempOp(silent)) }")(
      "with capabilities emitsh.Mktemp"
    )
    refuses("Target.Posix2017.script { forEachFile(\"f\", file, glob(\"*\"))(f => bashOp(silent)) }")(
      "requires target emitsh.Bash32"
    )
    refuses("Target.Posix2017.script { whileRead(\"l\")(l => bashOp(silent)) }")("requires target emitsh.Bash32")
    refuses("Target.Posix2017.script { matchOn(textVar)(caseOf(lit(\"a\"))(bashOp(silent))) }")(
      "requires target emitsh.Bash32"
    )
    refuses("Target.Posix2017.script { subshell()(bashOp(silent)) }")("requires target emitsh.Bash32")
    refuses("Target.Posix2017.script { group()(bashOp(silent)) }")("requires target emitsh.Bash32")
    refuses("when(textVar === \"a\")(())")("block")
