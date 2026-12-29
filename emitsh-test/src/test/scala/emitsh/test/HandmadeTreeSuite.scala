package emitsh.test

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.ast.{ScopeId, Stmt}
import emitsh.bash32.*
import emitsh.target.{CapSpec, TargetId}
import externalcaller.{BashChecksSuite, BashSuite}

/** What the types refuse is refused again when the script is compiled, in case a tree has come past them. */
class HandmadeTreeSuite extends AnyFunSuite:
  test("ES010: a temporary folder needs a target that declares mktemp"):
    def script[C <: Capability](caps: CapSpec[C]) =
      val scope = ScopeId.fresh()
      new Script[Posix2017, C](TargetId.Posix2017, caps, scope, List(Stmt.TempDir("a", "tmp_a", scope)))
    val errors = HostAssert.assertFailsWith(script(Caps.none), ErrorCode.TargetBoundaryViolation)
    HostAssert.assertHint(errors, ErrorCode.TargetBoundaryViolation, "withCaps(Caps.mktemp)")
    HostAssert.assertCompiles(script(Caps.mktemp))

  /** The same tree, as if it had been written for a POSIX shell. */
  private def asPosix(script: Script[Bash32, Capability]): Script[Posix2017, Capability] =
    new Script(TargetId.Posix2017, Caps.none, script.rootScopeId, script.main)

  test("ES010, PR-3: every construct of Bash is refused in a script for a POSIX shell"):
    val constructs = BashChecksSuite.uses.map: (place, use) =>
      place -> BashSuite.bash { val n = define("n", 1); use(n, defineArray("list", "x")) }
    val others = List[(String, Script[Bash32, Capability])](
      "ansiC"        -> BashSuite.bash(sh(echo(ansiC("\\t")))),
      "bashSource0"  -> BashSuite.bash(sh(echo(bashSource0))),
      "readNul"      -> BashSuite.bash({ val x = define("x", ""); sh(readNul(x)) }),
      "whileReadNul" -> BashSuite.bash(whileReadNul("x")(_ => ())),
      "an array"     -> BashSuite.bash({ defineArray[Str]("a"); () }),
    )
    for (place, script) <- constructs ::: others do
      withClue(place):
        HostAssert.assertCompiles(script)
        EmitSh.compile(asPosix(script)) match
          case Right(shell) => fail(shell)
          case Left(errors) =>
            assert(errors.toList.forall(_.code == ErrorCode.TargetBoundaryViolation), errors)
            HostAssert.assertHint(errors.toList, ErrorCode.TargetBoundaryViolation, "for Target.Bash32")
    HostAssert.assertCompiles(asPosix(BashSuite.bash(sh(echo("a")))))

  test("ES010: the check of a capability is one for the target of the script too"):
    trait Tool extends Capability
    var check: Option[emitsh.AndOr[?]] = None
    val _      = BashSuite.bash { check = Some(cmd("cat").hereString("x")) }
    val caps   = ext.declareCapability[Tool]("tool", check)
    val guard  = CompileConfig(emitCapabilityGuard = true)
    val errors =
      HostAssert.assertFailsWith(Target.Posix2017.withCaps(caps).script(()), guard, ErrorCode.TargetBoundaryViolation)
    assert(errors.head.message.contains("a here-string") && errors.head.context == "capability:tool")
    HostAssert.assertCompiles(Target.Bash32.withCaps(caps).script(()), guard)
