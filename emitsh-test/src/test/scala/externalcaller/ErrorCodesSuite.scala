package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.bash32.*
import emitsh.test.HostAssert

/** CR-2: one script for each error of the compiler, with what its hint tells the author to write instead. */
class ErrorCodesSuite extends AnyFunSuite:
  import ErrorCode.*

  private val P       = Target.Posix2017
  private val B       = Target.Bash32
  private val tmps    = P.withCaps(Caps.mktemp)
  private val outside = envVar[Str]("OUTSIDE")
  private val yes     = succeeds(trueCmd)

  private def nameF(text: String) = P.shFn0[Str]("f")(sh(echo(text)))
  private lazy val again: ShFn[Posix2017, Capability, Unit, Str] =
    P.shFn0[Str]("again") { val x = define("x", 1); when(x > 1)(sh(again())) }
  private val local = P.shFn0[Str]("f") { val x = define("x", 1); sh(echo(x)) }
  // As a list, whose types the compiler of Scala does not look into.
  private val numbered: List[ShFn[Posix2017, Capability, ?, Str]] = List(P.shFn1[Num, Str]("f")(n => sh(echo(n + 1))))
  private def makes = tmps.shFn0[Str]("makes") { val d = mktempDir("a"); sh(echo(d)) }

  private def examples: List[(ErrorCode, CompilationUnit[?, ?], String)] = List(
    (DuplicateFnName, P.script { sh(nameF("a")()); sh(nameF("b")()) }, "Namespace"),
    (HeredocCollision, P.script(sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"$outside\nEOF")))), "\"EOF_END\""),
    (UnreachableStmt, P.script { exit(1); sh(trueCmd) }, "put exit after them"),
    (InvalidControlFlow, P.script(when(yes)(breakLoop())), "exit"),
    (RecursivePosixLocals, P.script(sh(again())), "Write a loop in place of the recursion"),
    (
      HygieneCollision,
      P.script { sh(local()); define("_f_x", 1); () },
      "Rename one"
    ),
    (
      CrossScopeVarLeak,
      P.script { var x = Option.empty[Var[Num]]; when(yes) { x = Some(define("x", 1)) }; sh(echo(x.get)) },
      "efine"
    ),
    (InvalidExitCode, P.script(exit(List(256).head)), "Compute a status in that range"),
    (TrapConflict, P.script { onTrap(Signal.INT)(exit(1)); onTrap(Signal.INT)(exit(2)) }, "onTrap"),
    (
      TargetBoundaryViolation,
      B.script { define("IFS", ""); val a = defineArray("a", "x"); sh(cmd("a", a.all)) },
      "withEnv"
    ),
    (SplitLocalViolation, B.script(sh(cmd("export", str"A=${capture(pwd()).unsafeInline}"))), "define first"),
    (TempDirWithoutCleanup, P.script(sh(cmd("mktemp", "-d"))), "mktempDir"),
    (UnusedPureVar, P.script { define("unused", 1); sh(trueCmd) }, "Remove its definition"),
    (DuplicateLocalVar, P.script { define("n", 1); define("n", 2); () }, "another name"),
    (RepeatedPosixTempDir, tmps.script(forEach("i", 1, 2) { _ => mktempDir("a"); () }), "before"),
    (SubshellTempDir, tmps.script(define("d", capture(makes()))), "Write mktempDir before it"),
    (ReadInPipeline, P.script { val l = define("l", ""); sh(cmd("ls") | readLine(l)) }, "capture("),
    (InvalidRedirectFd, P.script(sh(cmd("a").redirectFd(Redirect.close(10)))), "9"),
    (DivisionByZero, P.script(sh(echo(argCount / List(0).head))), "zero"),
    (NonTerminatingFallback, P.script { define("m", parseNum(outside) orElse sh(trueCmd)); () }, "exit"),
    (ExportedNumParam, P.library(numbered*), "parseNum"),
    (UncheckedNumRead, P.script(sh(cmd("read", outside))), "Write the name in the script"),
    (HiddenPipeFailure, B.script(sh(cmd("cat").stdinFromProcess(cmd("find", ".")))), "|| trueCmd"),
  )

  private val config = Map(UnusedPureVar -> CompileConfig(failOnUnusedPureVars = true))

  test("CR-2: there is an example of every error"):
    assert(examples.map(_._1).toSet == ErrorCode.values.toSet && ErrorCode.values.length == 23)

  for (code, unit, hint) <- examples do
    test(s"CR-2: ${code.id} $code says what is wrong and what to write instead"):
      val errors = HostAssert.assertFailsWith(unit, config.getOrElse(code, CompileConfig.default), code)
      HostAssert.assertHint(errors, code, hint)
      for text <- errors.flatMap(e => List(e.message, e.hint)) do
        // Codes of the requirements mean nothing to a user.
        assert(text.nonEmpty && !text.matches("(?s).*\\b(PR|SR|FR|AR|CR|VR|NFR)-[0-9].*"), text)
end ErrorCodesSuite
