package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.Fixtures.tokenValue
import emitsh.macros.{Checked, IdentMacro, LiteralMacro, TypeMacro}

/** A field that refers to itself is null while it is initialised: a token without any check. */
object Forged:
  val number: Checked[TypeMacro.CustomStr[Num], String]               = number
  val mktemp: Checked[IdentMacro.CapId[Mktemp], String]               = mktemp
  val variable: Checked[IdentMacro.VarName, String]                   = variable
  val function: Checked[IdentMacro.FnName, String]                    = function
  val namespace: Checked[IdentMacro.NamespacePrefix, String]          = namespace
  val delimiter: Checked[LiteralMacro.HereDocDelimiter, String]       = delimiter
  val ansiC: Checked[LiteralMacro.AnsiCText, String]                  = ansiC
  // An Int is never null: this one is 0, a valid status.
  val status: Checked[LiteralMacro.ExitCode, Int]                     = status

class ForgedTokenSuite extends AnyFunSuite:
  private def refused(code: => Any): Unit =
    assert(intercept[IllegalArgumentException](code).getMessage.contains("is null, so it was never checked"))

  test("a null in the place of a token is refused where the token is used"):
    refused(ext.checkedLit(Forged.number))
    refused(ext.checkedCapability(Forged.mktemp, None))
    refused(ext.typedLit[GitSha](null))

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
