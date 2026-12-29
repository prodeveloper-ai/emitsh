package emitsh.test

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.ast.{ScopeId, Stmt}
import emitsh.target.{CapSpec, TargetId}

/** What the types refuse is refused again when the script is compiled, in case a tree has come past them. */
class HandmadeTreeSuite extends AnyFunSuite:
  test("ES010: a temporary folder needs a target that declares mktemp"):
    def script[C <: Capability](caps: CapSpec[C]) =
      val scope = ScopeId.fresh()
      new Script[Posix2017, C](TargetId.Posix2017, caps, scope, List(Stmt.TempDir("a", "tmp_a", scope)))
    val errors = HostAssert.assertFailsWith(script(Caps.none), ErrorCode.TargetBoundaryViolation)
    HostAssert.assertHint(errors, ErrorCode.TargetBoundaryViolation, "withCaps(Caps.mktemp)")
    HostAssert.assertCompiles(script(Caps.mktemp))
