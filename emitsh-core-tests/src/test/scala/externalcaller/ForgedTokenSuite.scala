package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.Fixtures.tokenValue
import emitsh.dsl.{
  checkedArg, checkedBackground, checkedDefine, checkedDefineLastStatus, checkedDefineRead, checkedDivision, checkedEnvVar, checkedForEach,
  checkedHereDocExpanded, checkedHereDocLiteral, checkedReturn, checkedWhileRead,
}
import emitsh.types.NumArg
import emitsh.macros.{Checked, IdentMacro, LiteralMacro, TypeMacro}

/** A field that refers to itself is null while it is initialised: a token without any check. */
object Forged:
  val number: Checked[TypeMacro.CustomStr[Num], String]               = number
  val mktemp: Checked[IdentMacro.CapId[Mktemp], String]               = mktemp
  val variable: Checked[IdentMacro.VarName, String]                   = variable
  val envVariable: Checked[IdentMacro.EnvVarName, String]             = envVariable
  val commandEnv: Checked[IdentMacro.CommandEnvName, String]          = commandEnv
  val function: Checked[IdentMacro.FnName, String]                    = function
  val namespace: Checked[IdentMacro.NamespacePrefix, String]          = namespace
  val delimiter: Checked[LiteralMacro.HereDocDelimiter, String]       = delimiter
  val ansiC: Checked[LiteralMacro.AnsiCText, String]                  = ansiC
  val readable: Checked[TypeMacro.Readable[Num], String]              = readable
  val claimable: Checked[TypeMacro.Claimable[Num], String]            = claimable
  val divisor: Checked[LiteralMacro.Divisor, NumArg]                  = divisor
  // An Int is never null: this one is 0, a valid status.
  val status: Checked[LiteralMacro.ExitCode, Int]                     = status

class ForgedTokenSuite extends AnyFunSuite:
  private def refused(code: => Any): Unit =
    assert(intercept[IllegalArgumentException](code).getMessage.contains("is null, so it was never checked"))

  test("a null in the place of a token is refused where the token is used"):
    refused(ext.checkedLit(Forged.number))
    refused(ext.checkedCapability(Forged.mktemp, None))
    refused(ext.typedLit[GitSha](null))
    refused(Target.Posix2017.script(checkedDefine(Forged.variable, "x")))
    refused(checkedEnvVar(TypeMacro.checkReadable[Str]("envVar"), Forged.envVariable))
    refused(checkedEnvVar(Forged.readable, IdentMacro.checkEnvVarName("N")))
    refused(checkedArg(Forged.readable, 1))
    refused(ext.checkedTypedCmd(Forged.claimable, "wc"))
    refused(checkedDivision(argCount, "/", Forged.divisor))
    refused(Target.Posix2017.script(checkedDefineLastStatus(Forged.variable)))
    refused(cmd("true").checkedWithEnv(Forged.commandEnv, "x"))
    refused(Target.Posix2017.script(checkedForEach(Forged.variable, "x")(_ => ())))
    refused(Target.Posix2017.script(checkedBackground(Forged.variable, trueCmd)))
    refused(Target.Posix2017.script(checkedDefineRead(Forged.variable, rawMode = false)))
    refused(Target.Posix2017.script(checkedWhileRead(Forged.variable, rawMode = false)(_ => ())))
    refused(checkedHereDocLiteral(Forged.delimiter, "x"))
    refused(checkedHereDocExpanded(Forged.delimiter, argCount))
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
