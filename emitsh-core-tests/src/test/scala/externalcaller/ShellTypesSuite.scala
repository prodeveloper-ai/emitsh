package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

trait GitSha extends Str

/** The types of shell values and commands: SR-1, SR-2, SR-4, SR-6 to SR-8, SR-11, and stdout in FR-8. */
class ShellTypesSuite extends AnyFunSuite, CompileChecks:
  val sha         = ext.typedLit[GitSha]("4b825dc")
  val prints      = ext.typedCmd[Str]("date")
  val silent      = ext.silentCmd("true")
  val printsPath  = ext.typedCmd[Path]("pwd")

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
    accepts("assign(textVar, file)")
    accepts("assign(fileVar, file)")
    refuses("assign[Path](fileVar, text)")("text : emitsh.Expr[emitsh.Str])")
    refuses("val v: Var[Str] = fileVar")("Required: emitsh.Var[emitsh.Str]")
    refuses("val v: EnvVar[Str] = home")("Required: emitsh.EnvVar[emitsh.Str]")
    refuses("val v: ArrayVar[Str] = files")("Required: emitsh.ArrayVar[emitsh.Str]")

  test("SR-4: a variable of the environment is a kind of its own, and its name alone does not read it"):
    accepts("fileTest(home)")
    refuses("""fileTest("HOME")""")("""Found: ("HOME" : String)""")
    accepts("unset(home)")
    refuses("unset(fileVar)")("Required: emitsh.EnvVar[?]")
    refuses("assign(home, file)")("Required: emitsh.Var[")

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

  test("SR-7: only a capture has a fallback"):
    accepts("Target.Posix2017.script { val f = captured(printsPath) orElse posixOp(silent) }")
    refuses("Target.Posix2017.script { val f = text orElse posixOp(silent) }")("value orElse is not a member of")
    refuses("Target.Posix2017.script { val f = fileVar orElse posixOp(silent) }")("value orElse is not a member of")
    refuses("Target.Posix2017.script { val f = sha orElse posixOp(silent) }")("value orElse is not a member of")

  test("SR-7: a capture with a fallback can be assigned, and is no word"):
    accepts("Target.Posix2017.script { assignCapture(fileVar, captured(printsPath) orElse posixOp(silent)) }")
    accepts("oneWord(captured(printsPath))")
    refuses("Target.Posix2017.script { oneWord(captured(printsPath) orElse posixOp(silent)) }")(
      "Found: emitsh.WithFallback"
    )

  test("SR-8: a file test takes a path"):
    accepts("fileTest(file)")
    accepts("fileTest(firstArg)")
    accepts("fileTest(captured(printsPath))")
    refuses("fileTest(text)")("Required: emitsh.Expr[emitsh.Path]")
    refuses("fileTest(number)")("Required: emitsh.Expr[emitsh.Path]")
    refuses("fileTest(captured(prints))")("Required: emitsh.AndOr[emitsh.Path]")

  test("SR-8: a numeric comparison takes numbers"):
    accepts("lessThan(number, 3)")
    accepts("lessThan(numberVar, number)")
    refuses("lessThan(text, 3)")("text : emitsh.Expr[emitsh.Str])")
    refuses("""lessThan(number, "3")""")("""Found: ("3" : String)""")

  test("SR-11: a spread fits an argument list and does not fit where one word goes"):
    accepts("""words("a", 1, file, allArgs)""")
    accepts("""ext.typedCmd[Str]("ls", "-l", allArgs)""")
    accepts("oneWord(text)")
    refuses("oneWord(allArgs)")("Found: (emitsh.allArgs : emitsh.Spread[emitsh.Str])")
    refuses("assign(textVar, allArgs)")("Found: (emitsh.allArgs : emitsh.Spread[emitsh.Str])")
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
