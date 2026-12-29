package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

trait GitSha extends Str

/** The types of shell values and commands: SR-1, SR-2, SR-4, SR-6 to SR-8, SR-11, and stdout in FR-8. */
class ShellTypesSuite extends AnyFunSuite, CompileChecks:
  val sha        = ext.typedLit[GitSha]("4b825dc")
  val prints     = ext.typedCmd[Str]("date")
  val silent     = ext.silentCmd("true")
  val printsPath = ext.typedCmd[Path]("pwd")

  test("SR-1: a number, a path and a library's own type are text, and text is none of them"):
    accepts("val e: Expr[Str] = number")
    accepts("val e: Expr[Str] = file")
    accepts("val e: Expr[Str] = sha")
    accepts("val e: Expr[GitSha] = sha")
    refuses("val e: Expr[Path] = text")("Required: emitsh.Expr[emitsh.Path]")
    refuses("val e: Expr[Num] = file")("Required: emitsh.Expr[emitsh.Num]")
    refuses("val e: Expr[GitSha] = text")("Required: emitsh.Expr[externalcaller.GitSha]")

  test("SR-1: a library adds types below Str only"):
    accepts("trait Branch extends Str")
    refuses("trait Port extends Num")("Cannot extend sealed trait Num")
    refuses("trait Dir extends Path")("Cannot extend sealed trait Path")
    refuses("trait Mute extends Silent")("Cannot extend sealed trait Silent")

  test("SR-2: a variable is read as any wider type"):
    accepts("val e: Expr[Str] = fileVar")
    accepts("val e: ParamRef[Str] = fileVar")

  test("SR-2: a variable is assigned its own type only, also through a wider one"):
    accepts("Target.Posix2017.script { textVar := file }")
    accepts("Target.Posix2017.script { fileVar := file }")
    refuses("Target.Posix2017.script { fileVar := text }")("this value is of type emitsh.Expr[emitsh.Str]")
    refuses("""Target.Posix2017.script { fileVar := "/etc" }""")(
      "A variable takes one word of its own type, and this value is of type String",
      "path(\"/tmp\")"
    )
    refuses("""Target.Posix2017.script { numberVar := "3" }""")("this value is of type String", "an Int one of numbers")
    refuses("""Target.Posix2017.script { fileVar := 3 }""")("this value is of type Int")
    accepts("""Target.Posix2017.script { textVar := "3"; textVar := 3; numberVar := 3; fileVar := path("/etc") }""")
    refuses("val v: Var[Str] = fileVar")("Required: emitsh.Var[emitsh.Str]")
    refuses("""val v: EnvVar[Str] = envVar[Path]("HOME")""")("Required: emitsh.EnvVar[emitsh.Str]")
    refuses("val v: ArrayVar[Str] = files")("Required: emitsh.ArrayVar[emitsh.Str]")

  test("SR-4: a variable of the environment is a kind of its own, and its name alone does not read it"):
    accepts("""fileTest(envVar[Path]("HOME"))""")
    refuses("""fileTest("HOME")""")("""Found: ("HOME" : String)""")
    refuses("""fileTest(envVar[Str]("HOME"))""")("Required: emitsh.Expr[emitsh.Path]")
    accepts("""unset(envVar[Path]("HOME"))""")
    refuses("unset(fileVar)")("Required: emitsh.EnvVar[?]")
    accepts("""Target.Posix2017.script { envVar[Path]("HOME") := file }""")
    refuses("""Target.Posix2017.script { envVar[Path]("HOME") := text }""")(
      "A variable takes one word of its own type",
      "emitsh.Expr[emitsh.Str]"
    )

  test("SR-4: a variable of the environment and an argument are read with a stated type"):
    refuses("""val v = envVar("HOME")""")("envVar needs the type of the variable", "envVar[Str](\"NAME\") for any text")
    refuses("val v = arg(1)")("the type is missing, or it is Nothing", "arg[Str](1) for any text")
    accepts("""val v: EnvVar[Path] = envVar("HOME")""")
    accepts("val v: Expr[Path] = arg[Path](1)")

  test("SR-6: && keeps the type of the right side when the left side is silent"):
    accepts("val c: AndOr[Path] = silent && printsPath")
    accepts("val c: AndOr[Path] = silent && silent && printsPath")
    accepts("val c: AndOr[Silent] = silent && silent")
    refuses("val c: AndOr[Path] = prints && printsPath")(
      "Found: emitsh.AndOr[emitsh.Str]",
      "Required: emitsh.AndOr[emitsh.Path]",
    )

  test("SR-6: || gives any text, as either side may have printed"):
    refuses("val c: AndOr[Path] = silent || printsPath")("Found: emitsh.AndOr[emitsh.Str]")
    refuses("val c: AndOr[Path] = printsPath || printsPath")("Found: emitsh.AndOr[emitsh.Str]")
    accepts("val c: AndOr[Str] = printsPath || printsPath")

  test("a pipe prints what its last command prints"):
    accepts("val c: Pipeline[Path] = prints | printsPath")
    refuses("val c: Pipeline[Path] = printsPath | prints")("Required: emitsh.Pipeline[emitsh.Path]")

  test("a pipe beside && or || is refused with the parentheses it needs, as Scala binds them tighter"):
    refuses("prints | silent && printsPath")("A pipe joins commands, not lists of commands", "(ls | grep) && pwd")
    refuses("silent && prints | silent")("A pipe joins commands, not lists of commands")
    refuses("prints || prints | silent")("A pipe joins commands, not lists of commands")
    accepts("val c: AndOr[Path] = (prints | silent) && printsPath")
    accepts("val c: AndOr[Silent] = silent && (prints | silent)")
    refuses("val c: Pipeline[Path] = prints | silent")("Required: emitsh.Pipeline[emitsh.Path]")

  test("SR-2: an if of Scala can choose between a literal and an expression"):
    accepts(
      """Target.Posix2017.script { val n: Var[Num] = define("n", if text eq file then 5 else argCount); n := (if text eq file then n else 0) }"""
    )
    accepts(
      """Target.Posix2017.script { val t: Var[Str] = define("t", if text eq file then "a" else text); t := (if text eq file then 1 else file) }"""
    )
    accepts(
      """Target.Posix2017.script { val a = define("a", 5); val b: Var[Num] = a; val c = define("c", file); val d: Var[Path] = c; val e = define("e", "x"); val f: Var[Str] = e }"""
    )
    refuses("""Target.Posix2017.script { numberVar := (if text eq file then "5" else argCount) }""")(
      "this value is of type String | emitsh.Expr[emitsh.Num]",
      "write := in each branch"
    )
    refuses("""Target.Posix2017.script { numberVar := (if text eq file then 5 else text) }""")(
      "this value is of type Int | emitsh.Expr[emitsh.Str]"
    )
    refuses("""Target.Posix2017.script { fileVar := (if text eq file then "/tmp" else file) }""")(
      "write := in each branch"
    )
    refuses(
      """Target.Posix2017.script { val d = define("d", unsafeNonZero(numberVar)); d := (if text eq file then 5 else unsafeNonZero(numberVar)) }"""
    )("write := in each branch")

  test("SR-7: only a capture has a fallback"):
    accepts("Target.Posix2017.script { val f = capture(printsPath) orElse emitsh.run(silent) }")
    refuses("Target.Posix2017.script { val f = text orElse emitsh.run(silent) }")("value orElse is not a member of")
    refuses("Target.Posix2017.script { val f = fileVar orElse emitsh.run(silent) }")("value orElse is not a member of")
    refuses("Target.Posix2017.script { val f = sha orElse emitsh.run(silent) }")("value orElse is not a member of")

  test("SR-7: a capture with a fallback can be assigned, and is no word"):
    accepts("Target.Posix2017.script { fileVar := capture(printsPath) orElse emitsh.run(silent) }")
    accepts("""Target.Posix2017.script { val f: Var[Path] = define("f", capture(printsPath) orElse emitsh.exit(1)) }""")
    refuses("""Target.Posix2017.script { val f: Var[Path] = define("f", capture(prints) orElse emitsh.exit(1)) }""")(
      "this value is of type emitsh.WithFallback[emitsh.Str]"
    )
    refuses("""Target.Posix2017.script { cmd("ls", capture(printsPath) orElse emitsh.run(silent)) }""")(
      "A capture with its fallback is no word",
      "val x = define(\"x\", capture(...) orElse exit(1))"
    )

  test("SR-8: a file test takes a path"):
    accepts("fileTest(file)")
    accepts("fileTest(firstArg)")
    refuses("fileTest(text)")("Required: emitsh.Expr[emitsh.Path]")
    refuses("fileTest(number)")("Required: emitsh.Expr[emitsh.Path]")
    refuses("fileTest(capture(prints).unsafeInline)")("Required: emitsh.Expr[emitsh.Path]")
    accepts("fileTest(capture(printsPath).unsafeInline)")

  test("SR-8: a numeric comparison takes numbers"):
    accepts("lessThan(number, 3)")
    accepts("lessThan(numberVar, number)")
    refuses("lessThan(text, 3)")("text : emitsh.Expr[emitsh.Str])")
    refuses("""lessThan(number, "3")""")("""Found: ("3" : String)""")

  test("FR-3: arithmetic takes numbers and gives a number"):
    accepts("val n: Expr[Num] = (numberVar + 1) * number - 10 % unsafeNonZero(numberVar)")
    accepts("Target.Posix2017.script { numberVar := numberVar + 1 }")
    accepts(
      """Target.Posix2017.script { val n: Var[Num] = define("n", 1); val t: Var[Str] = define("t", 1); val s: Var[Str] = define("s", "1") }"""
    )
    refuses("""Target.Posix2017.script { val n: Var[Num] = define("n", "1") }""")("this value is of type String")
    refuses("val n = numberVar + text")("(emitsh.Fixtures.text : emitsh.Expr[emitsh.Str])")
    refuses("""val n = numberVar * "2"""")("Found: (\"2\" : String)")
    refuses("val n = text * 2")("value * is not a member of")

  test("FR-1: / joins paths, and a path only"):
    accepts("val p: Expr[Path] = file / \"sub\" / text / 3")
    refuses("val p = text / \"sub\"")("value / is not a member of")
    refuses("Target.Posix2017.script { cd(text) }")("Required: emitsh.Expr[emitsh.Path]")
    refuses("""Target.Posix2017.script { cd("/tmp") }""")("Found: (\"/tmp\" : String)")

  test("AR-7: the commands of core print what they say"):
    accepts("val p: Capture[Path] = capture(cd(file) && pwd())")
    accepts("val p: Capture[Path] = capture(dirname(scriptPath))")
    accepts("val c: AndOr[Path] = commandCheck(\"git\") && trueCmd && pwd()")
    refuses("val p: Capture[Path] = capture(basename(file))")("Required: emitsh.AndOr[emitsh.Path]")
    refuses("val p: Capture[Path] = capture(echo(\"/tmp\"))")("Required: emitsh.AndOr[emitsh.Path]")

  test("SR-11: a spread fits an argument list and does not fit where one word goes"):
    accepts("""cmd("ls", "a", 1, file, allArgs)""")
    accepts("""ext.typedCmd[Str]("ls", "-l", allArgs)""")
    accepts("""Target.Posix2017.script { val v = define("v", text); v := text; echo(str"a $v") }""")
    refuses("""Target.Posix2017.script { define("v", allArgs) }""")(
      "this value is of type emitsh.Spread[emitsh.Str]",
      "For several words, as in allArgs"
    )
    refuses("Target.Posix2017.script { textVar := allArgs }")("this value is of type emitsh.Spread[emitsh.Str]")
    refuses("""str"a $allArgs"""")("Found: (emitsh.allArgs : emitsh.Spread[emitsh.Str])")
    refuses("""echo(allArgs)""")("Found: (emitsh.allArgs : emitsh.Spread[emitsh.Str])")
    refuses("""cmd("ls").withEnv("V", allArgs)""")("Found: (emitsh.allArgs : emitsh.Spread[emitsh.Str])")
    refuses("lessThan(allArgs, 1)")("Found: (emitsh.allArgs : emitsh.Spread[emitsh.Str])")
    refuses("val e: Expr[Str] = allArgs")("Required: emitsh.Expr[emitsh.Str]")

  test("FR-8: sending standard output away makes a command silent"):
    accepts("val c: Pipeline[Silent] = prints.redirectStdout(file)")
    accepts("val c: Pipeline[Silent] = prints.appendStdout(file)")
    accepts("val c: Pipeline[Silent] = prints.redirectAllTo(file, append = true)")
    accepts("val c: Pipeline[Silent] = prints.discardAll")
    accepts("val c: Pipeline[Silent] = prints.stdoutToStderr")
    accepts("val c: Pipeline[Silent] = prints.closeStdout")
    refuses("val c: Pipeline[Silent] = prints.redirectStderr(file)")("Found: emitsh.SingleCmd[emitsh.Str]")
    refuses("prints.redirectStdout(text)")("Required: emitsh.Expr[emitsh.Path]")

  test("FR-8: standard error and input leave the type of the output alone"):
    accepts("val c: Pipeline[Path] = printsPath.redirectStderr(file).stdinFrom(file)")

  test("FR-8: the order of the redirections decides whether 2>&1 stays silent"):
    accepts("val c: Pipeline[Silent] = prints.redirectStdout(file).stderrToStdout")
    refuses("val c: Pipeline[Silent] = prints.stderrToStdout.redirectStdout(file)")("Found: emitsh.MergedCmd")
    refuses("val c: Pipeline[Path] = printsPath.stderrToStdout")("Found: emitsh.MergedCmd")
    refuses("val c: Pipeline[Silent] = silent.redirectFd(customFd)")("Found: emitsh.MergedCmd")
    refuses("val c: Pipeline[Silent] = silent.discardAll.redirectFd(customFd)")("Found: emitsh.MergedCmd")

  test("FR-8: a whole pipe has no redirection of its own"):
    refuses("(prints | silent).discardAll")("value discardAll is not a member of")
    accepts("prints | silent.discardAll")
