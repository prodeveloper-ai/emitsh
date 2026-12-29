package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.bash32.*

/** PR-3 and PR-4: what the types say about the constructs of Bash. */
class BashTypesSuite extends AnyFunSuite, CompileChecks:
  val tab: Builder[Bash32, Capability] ?=> Expr[Str] = ansiC("\\t")
  val ok                                             = ext.silentCmd("true")
  val inP = Target.Posix2017.shFn1[Str, Str]("in_posix")(text => emitsh.run(echo(text)))
  val inB =
    Target.Bash32.shFn1[Str, Str]("in_bash")(text => emitsh.run(cmd("cat").stdinFromProcess(echo(text) || trueCmd)))
  val inTmp = Target.Bash32.withCaps(Caps.mktemp).shFn0[Str]("in_tmp") { val d = mktempDir("a"); emitsh.run(echo(d)) }

  test("PR-3: no construct of Bash compiles in a script or a function for a POSIX shell"):
    val reason = "requires target emitsh.Bash32 with capabilities emitsh.Capability"

    refuses("Target.Posix2017.script { defineArray(\"a\", \"x\") }")(reason)
    accepts("Target.Bash32.script { defineArray(\"a\", \"x\") }")
    refuses("Target.Posix2017.script { defineArray[Str](\"a\") }")(reason)
    accepts("Target.Bash32.script { defineArray[Str](\"a\") }")
    refuses("def f(a: ArrayVar[Str]) = Target.Posix2017.script { emitsh.run(echo(a(0))) }")(reason)
    accepts("def f(a: ArrayVar[Str]) = Target.Bash32.script { emitsh.run(echo(a(0))) }")
    refuses("def f(a: ArrayVar[Str]) = Target.Posix2017.script { emitsh.run(echo(a.length)) }")(reason)
    accepts("def f(a: ArrayVar[Str]) = Target.Bash32.script { emitsh.run(echo(a.length)) }")
    refuses("def f(a: ArrayVar[Str]) = Target.Posix2017.script { emitsh.run(cmd(\"x\", a.all)) }")(reason)
    accepts("def f(a: ArrayVar[Str]) = Target.Bash32.script { emitsh.run(cmd(\"x\", a.all)) }")
    refuses("def f(a: ArrayVar[Str]) = Target.Posix2017.script { a.append(\"x\") }")(reason)
    accepts("def f(a: ArrayVar[Str]) = Target.Bash32.script { a.append(\"x\") }")
    refuses("def f(a: ArrayVar[Str]) = Target.Posix2017.script { a(0) = \"x\" }")(reason)
    accepts("def f(a: ArrayVar[Str]) = Target.Bash32.script { a(0) = \"x\" }")
    refuses("Target.Posix2017.script { when(scriptPath.matchesGlob(glob(\"*\")))(()) }")(reason)
    accepts("Target.Bash32.script { when(scriptPath.matchesGlob(glob(\"*\")))(()) }")
    refuses("Target.Posix2017.script { when(scriptPath.matchesRegex(envVar[Str](\"RE\")))(()) }")(reason)
    accepts("Target.Bash32.script { when(scriptPath.matchesRegex(envVar[Str](\"RE\")))(()) }")
    refuses("Target.Posix2017.script { emitsh.run(echo(ansiC(\"x\"))) }")(reason)
    accepts("Target.Bash32.script { emitsh.run(echo(ansiC(\"x\"))) }")
    refuses("Target.Posix2017.script { emitsh.run(echo(bashSource0)) }")(reason)
    accepts("Target.Bash32.script { emitsh.run(echo(bashSource0)) }")
    refuses("Target.Posix2017.script { group(hereString(\"x\"))(emitsh.run(ok)) }")(reason)
    accepts("Target.Bash32.script { group(hereString(\"x\"))(emitsh.run(ok)) }")
    refuses("Target.Posix2017.script { emitsh.run(cmd(\"cat\").hereString(\"x\")) }")(reason)
    accepts("Target.Bash32.script { emitsh.run(cmd(\"cat\").hereString(\"x\")) }")
    refuses("Target.Posix2017.script { group(procSubIn(ok))(emitsh.run(ok)) }")(reason)
    accepts("Target.Bash32.script { group(procSubIn(ok))(emitsh.run(ok)) }")
    refuses("Target.Posix2017.script { group(procSubOut(ok))(emitsh.run(ok)) }")(reason)
    accepts("Target.Bash32.script { group(procSubOut(ok))(emitsh.run(ok)) }")
    refuses("Target.Posix2017.script { emitsh.run(cmd(\"cat\").stdinFromProcess(ok)) }")(reason)
    accepts("Target.Bash32.script { emitsh.run(cmd(\"cat\").stdinFromProcess(ok)) }")
    refuses("Target.Posix2017.script { emitsh.run(cmd(\"cat\").stdoutToProcess(ok)) }")(reason)
    accepts("Target.Bash32.script { emitsh.run(cmd(\"cat\").stdoutToProcess(ok)) }")
    refuses("def f(x: Var[Str]) = Target.Posix2017.script { emitsh.run(readNul(x)) }")(reason)
    accepts("def f(x: Var[Str]) = Target.Bash32.script { emitsh.run(readNul(x)) }")
    refuses("Target.Posix2017.script { defineReadNul(\"x\") }")(reason)
    accepts("Target.Bash32.script { defineReadNul(\"x\") }")
    refuses("Target.Posix2017.script { whileReadNul(\"x\")(_ => ()) }")("emitsh.Bash32")
    accepts("Target.Bash32.script { whileReadNul(\"x\")(_ => ()) }")
    refuses("Target.Posix2017.shFn0[Str](\"f\") { defineArray(\"a\", \"x\") }")(reason)
    accepts("Target.Bash32.shFn0[Str](\"f\") { defineArray(\"a\", \"x\") }")

  test("PR-4: a function for Bash is not called in a script for a POSIX shell, nor put into a library for one"):
    refuses("Target.Posix2017.script { emitsh.run(inB(\"a\")) }")("requires target emitsh.Bash32")
    refuses("Target.Posix2017.shFn0[Str](\"f\") { emitsh.run(inB(\"a\")) }")("requires target emitsh.Bash32")
    refuses("Target.Posix2017.library(inB)")("Posix2017")
    accepts("Target.Posix2017.script { emitsh.run(inP(\"a\")) }")
    accepts("Target.Posix2017.library(inP)")
    accepts("Target.Bash32.script { emitsh.run(inB(\"a\")); emitsh.run(inP(\"a\")) }")
    accepts("Target.Bash32.library(inB, inP)")
    refuses("Target.Bash32.script { emitsh.run(inTmp()) }")("with capabilities emitsh.Mktemp")
    accepts("Target.Bash32.withCaps(Caps.mktemp).script { emitsh.run(inTmp()) }")

  test("SR-6: a process prints where the command would have, so the command is not silent"):
    refuses("Target.Bash32.script { val x: AndOr[Path] = cmd(\"a\").stdoutToProcess(ok) && pwd() }")(
      "Required: emitsh.AndOr[emitsh.Path]"
    )
    refuses("Target.Bash32.script { val x: AndOr[Path] = cmd(\"a\").stdoutToStderr.stdoutToProcess(ok) && pwd() }")(
      "Required: emitsh.AndOr[emitsh.Path]"
    )
    accepts("Target.Bash32.script { val x: AndOr[Path] = cmd(\"a\").stdoutToStderr && pwd() }")

  test("PR-3: there is nothing of a newer Bash"):
    val absent = List(
      typeCheck("Target.Bash44.script(())"),
      typeCheck("Target.Bash32.script { defineAssoc[Str](\"a\") }"),
      typeCheck("Target.Bash32.script { mapfile(\"a\") }"),
      typeCheck("Target.Bash32.script { val x = define(\"x\", \"a\"); emitsh.run(echo(x.toLower)) }"),
      typeCheck("Target.Bash32.script { val x = define(\"x\", \"a\"); emitsh.run(echo(x.toUpper)) }"),
      typeCheck("Target.Bash32.script { nameref(\"a\") }"),
      typeCheck("Target.Bash32.script { localOptions() }"),
      typeCheck("Target.Bash32.script { globstar() }"),
      typeCheck("def f(a: ArrayVar[Str]) = Target.Bash32.script { a(\"key\") = \"x\" }"),
    )
    for errors <- absent do assert(errors.nonEmpty)
    accepts("Target.Bash32.script { val x = define(\"x\", \"a\"); emitsh.run(echo(x.length)) }")

  private transparent inline def typeCheck(inline code: String) = compiletime.testing.typeCheckErrors(code)

  test("SR-10: the elements of an array have its type, so a number is always one"):
    val fits = "The elements of an array are words of its type"
    accepts("Target.Bash32.script { val a: ArrayVar[Num] = defineArray(\"a\", 1, argCount) }")
    accepts("Target.Bash32.script { val a: ArrayVar[Str] = defineArray(\"a\", \"x\", allArgs) }")
    accepts("Target.Bash32.script { val a: ArrayVar[Path] = defineArray(\"a\", path(\"/x\"), scriptPath) }")
    refuses("Target.Bash32.script { val a: ArrayVar[Num] = defineArray(\"a\", 1, \"x\") }")(fits)
    refuses("def f(a: ArrayVar[Num]) = Target.Bash32.script { a.append(\"x\") }")(fits)
    refuses("def f(a: ArrayVar[Num]) = Target.Bash32.script { a.append(allArgs) }")(fits)
    refuses("def f(a: ArrayVar[Num]) = Target.Bash32.script { a.append(arg[Str](1)) }")(fits)
    accepts("def f(a: ArrayVar[Num]) = Target.Bash32.script { a.append(1, argCount) }")
    refuses("def f(a: ArrayVar[Num]) = Target.Bash32.script { a(0) = \"x\" }")("The word must be of the type")
    accepts("def f(a: ArrayVar[Num]) = Target.Bash32.script { a(0) = 1 }")
    refuses("def f(a: ArrayVar[Str]) = Target.Bash32.script { a(arg[Str](1)) }")("Required: emitsh.NumArg")
    refuses("def f(a: ArrayVar[Str]) = Target.Bash32.script { a(arg[Str](1)) = \"x\" }")("Required: emitsh.NumArg")
    refuses("def f(a: ArrayVar[Num]) = { val b: ArrayVar[Str] = a }")("Required: emitsh.ArrayVar[emitsh.Str]")
    refuses("def f(a: ArrayVar[Str]) = Target.Bash32.script { emitsh.run(echo(a(0) + 1)) }")(
      "value + is not a member of emitsh.Expr[emitsh.Str]"
    )
    accepts("def f(a: ArrayVar[Num]) = Target.Bash32.script { emitsh.run(echo(a(0) + 1)) }")

  test("SR-7: a capture is no element, and an array is no word"):
    refuses("Target.Bash32.script { defineArray(\"a\", capture(pwd())) }")("A capture goes to a variable first")
    accepts("Target.Bash32.script { val x = define(\"x\", capture(pwd())); defineArray(\"a\", x) }")
    refuses("def f(a: ArrayVar[Str]) = Target.Bash32.script { emitsh.run(echo(a.all)) }")(
      "Found: emitsh.Spread[emitsh.Str]"
    )
    refuses("def f(a: ArrayVar[Str]) = Target.Bash32.script { emitsh.run(echo(str\"$a\")) }")(
      "ArrayVar[emitsh.Str]) Required: emitsh.Arg"
    )
    refuses("def f(a: ArrayVar[Str]) = Target.Bash32.script { emitsh.run(echo(str\"${a.all}\")) }")(
      "Found: emitsh.Spread[emitsh.Str]"
    )
    accepts("def f(a: ArrayVar[Str]) = Target.Bash32.script { emitsh.run(echo(str\"${a(0)}\")) }")
    refuses("Target.Bash32.script { defineArray(\"a\") }")("needs the type of its elements", "defineArray[Str]")

  test("a name of an array, and the escapes of ansiC, are checked while the script compiles"):
    refuses("Target.Bash32.script { defineArray(\"1a\", \"x\") }")("must start with a letter")
    refuses("Target.Bash32.script { defineArray(\"BASH_ARGV\", \"x\") }")("the shell sets it for its own use")
    refuses("Target.Bash32.script { emitsh.run(echo(ansiC(\"\\\\u00e9\"))) }")("which Bash knows only since 4.2")
    refuses("Target.Bash32.script { emitsh.run(echo(ansiC(\"\\\\0\"))) }")("a NUL character")
    refuses("Target.Bash32.script { val x = \"a\"; emitsh.run(echo(ansiC(x.trim))) }")("must be a string literal")
    accepts("Target.Bash32.script { emitsh.run(echo(ansiC(\"\\\\x1b[0m\"))) }")

  test("FR-20: a regular expression stands in a variable, and never in place"):
    refuses("Target.Bash32.script { when(scriptPath.matchesRegex(\"^a\"))(()) }")("ParamRef")
    accepts("Target.Bash32.script { val re = define(\"re\", \"^a\"); when(scriptPath.matchesRegex(re))(()) }")
end BashTypesSuite
