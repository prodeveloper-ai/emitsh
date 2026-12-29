package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.Fixtures.tokenValue
import emitsh.bash32.{checkedAnsiC, checkedDefineArray, checkedDefineReadNul, checkedWhileReadNul}
import emitsh.dsl.{
  checkedArg, checkedBackground, checkedDefine, checkedDefineLastStatus, checkedDefineRead, checkedDivision,
  checkedEnvVar, checkedForEach,
  checkedHereDocExpanded, checkedHereDocLiteral, checkedRawExpr, checkedReturn, checkedWhileRead,
}
import emitsh.types.NumArg
import emitsh.macros.{Checked, IdentMacro, LiteralMacro, TypeMacro}

/** A field that refers to itself is null while it is initialised: a token without any check. */
object Forged:
  val number: Checked[TypeMacro.CustomStr[Num], String]                                  = number
  val mktemp: Checked[IdentMacro.CapId[Mktemp], String]                                  = mktemp
  val variable: Checked[IdentMacro.VarName, String]                                      = variable
  val envVariable: Checked[IdentMacro.EnvVarName, String]                                = envVariable
  val commandEnv: Checked[IdentMacro.CommandEnvName, String]                             = commandEnv
  val function: Checked[IdentMacro.FnName, String]                                       = function
  val namespace: Checked[IdentMacro.NamespacePrefix, String]                             = namespace
  val delimiter: Checked[LiteralMacro.HereDocDelimiter, String]                          = delimiter
  val ansiC: Checked[LiteralMacro.AnsiCText, String]                                     = ansiC
  val readable: Checked[TypeMacro.Readable[Num], String]                                 = readable
  val claimable: Checked[TypeMacro.Claimable[Num], String]                               = claimable
  val kind: Checked[TypeMacro.Kind[Num], String]                                         = kind
  val param: Checked[TypeMacro.Param[Num], String]                                       = param
  val raw: Checked[TypeMacro.Raw[Num], String]                                           = raw
  val divisor: Checked[LiteralMacro.Divisor, NumArg]                                     = divisor
  val exports: Checked[TypeMacro.LibraryExports, Seq[ShFn[Posix2017, Capability, ?, ?]]] = exports
  // An Int is never null: this one is 0, a valid status.
  val status: Checked[LiteralMacro.ExitCode, Int] = status

class ForgedTokenSuite extends AnyFunSuite:
  private def refused(code: => Any): Unit =
    assert(intercept[IllegalArgumentException](code).getMessage.contains("is null, so it was never checked"))

  test("a null in the place of a token is refused where the token is used"):
    refused(ext.checkedLit(Forged.number))
    refused(ext.checkedCapability(Forged.mktemp, None))
    refused(ext.typedLit[GitSha](null))
    refused(Target.Posix2017.script(checkedDefine(Forged.variable, TypeMacro.kindOf[Str], "x")))
    refused(checkedEnvVar(TypeMacro.checkReadable[Str]("envVar"), Forged.envVariable))
    refused(checkedEnvVar(Forged.readable, IdentMacro.checkEnvVarName("N")))
    refused(checkedArg(Forged.readable, 1))
    refused(ext.checkedTypedCmd(Forged.claimable, "wc"))
    refused(checkedDivision(argCount, "/", Forged.divisor))
    refused(Target.Posix2017.script(checkedDefineLastStatus(Forged.variable)))
    refused(cmd("true").checkedWithEnv(Forged.commandEnv, "x"))
    refused(Target.Posix2017.script(checkedForEach(Forged.variable, TypeMacro.kindOf[Str], "x")(_ => ())))
    // A number that passed for a text could be changed by a command such as getopts.
    refused(Target.Posix2017.script(checkedDefine(IdentMacro.checkVarName[Posix2017]("n"), Forged.kind, 1)))
    refused(Target.Posix2017.script(checkedForEach(IdentMacro.checkVarName[Posix2017]("n"), Forged.kind, 1)(_ => ())))
    refused(Target.Posix2017.script(checkedBackground(Forged.variable, trueCmd)))
    refused(Target.Posix2017.script(checkedDefineRead(Forged.variable, rawMode = false)))
    refused(Target.Posix2017.script(checkedWhileRead(Forged.variable, rawMode = false)(_ => ())))
    refused(checkedHereDocLiteral(Forged.delimiter, "x"))
    refused(checkedHereDocExpanded(Forged.delimiter, argCount))
    refused(dsl.Namespace.checkedNamespace(Forged.namespace))
    refused(Target.Posix2017.checkedLibrary(Forged.exports))
    refused(Target.Posix2017.checkedShFn0(Forged.function, Forged.claimable)(()))
    // A Num that passed for a text would be exported by a library.
    val name = IdentMacro.checkFnName[Posix2017]("f")
    val out  = TypeMacro.checkClaimable[Str]("shFn1")
    refused(Target.Posix2017.checkedShFn1(name, Forged.param, out)(_ => ()))
    refused(Target.Posix2017.checkedShFnVarargs1(name, Forged.param, out)(_ => ()))
    refused(Target.Posix2017.checkedShFn0(name, Forged.claimable)(()))
    refused(Target.Posix2017.checkedExternShFn0(Forged.function, out))
    refused(Target.Posix2017.checkedExternShFn0(name, Forged.claimable))
    refused(checkedRawExpr(Forged.raw, "3"))
    refused(Target.Bash32.script(checkedDefineArray[String, Str](Forged.variable, TypeMacro.kindOf[Str], "x")))
    refused(Target.Bash32.script(checkedDefineArray[Int, Num](IdentMacro.checkVarName[Bash32]("n"), Forged.kind, 1)))
    refused(Target.Bash32.script(emitsh.run(echo(checkedAnsiC(Forged.ansiC)))))
    refused(Target.Bash32.script(checkedDefineReadNul(Forged.variable)))
    refused(Target.Bash32.script(checkedWhileReadNul(Forged.variable)(_ => ())))
    // The compiler of the script checks a status as well.
    Target.Posix2017.script(checkedReturn(Forged.status))

  test("every kind of token is refused in the same way"):
    import Forged.*
    refused(tokenValue(number))
    refused(tokenValue(mktemp))
    refused(tokenValue(variable))
    refused(tokenValue(function))
    refused(tokenValue(namespace))
    refused(tokenValue(delimiter))
    refused(tokenValue(ansiC))
    assert(tokenValue(status) == 0)
