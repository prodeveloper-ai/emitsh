package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

trait Timeout extends Capability

/** PR-1, and the Builder that PR-3 to PR-5 rest on. */
class TargetSuite extends AnyFunSuite, CompileChecks:
  val ok      = ext.silentCmd("true")
  val timeout = ext.declareCapability[Timeout]("timeout")

  test("PR-1: a script without a target does not compile, and the error says what to write"):
    refuses("script:\n  ()")("A script must declare its target", "Target.Posix2017.script", "Target.Bash32.script")
    accepts("Target.Posix2017.script:\n  ()")
    accepts("Target.Bash32.script:\n  ()")

  test("PR-1: the missing target is the only error, whatever the body needs"):
    val errors = compiletime.testing.typeCheckErrors("script { emitsh.run(ok); bashOp(ok); mktempOp(ok) }")
    assert(errors.map(_.message.takeWhile(_ != ',')) == List("A script must declare its target"))

  test("PR-1: an error in the body of a script without a target is still reported"):
    refuses("script { noSuchOperation() }")("Not found: noSuchOperation")

  test("PR-3: a POSIX block does not give what Bash is needed for"):
    refuses("Target.Posix2017.script { summon[Builder[Bash32, Capability]] }")(
      "requires target emitsh.Bash32 with capabilities emitsh.Capability",
      "a target is never widened silently",
    )
    accepts("Target.Bash32.script { summon[Builder[Bash32, Capability]] }")
    accepts("Target.Posix2017.script { summon[Builder[Posix2017, Capability]] }")

  test("PR-4: a Bash block gives what POSIX is needed for"):
    accepts("Target.Bash32.script { summon[Builder[Posix2017, Capability]] }")

  test("PR-5: a block gives a capability only when its target declares it"):
    refuses("Target.Posix2017.script { summon[Builder[Posix2017, Mktemp]] }")(
      "requires target emitsh.Posix2017 with capabilities emitsh.Mktemp",
      "opt in with withCaps",
    )
    accepts("Target.Posix2017.withCaps(Caps.mktemp).script { summon[Builder[Posix2017, Mktemp]] }")
    refuses("Target.Posix2017.withCaps(Caps.mktemp).script { summon[Builder[Posix2017, Timeout]] }")(
      "with capabilities externalcaller.Timeout"
    )

  test("PR-5, FR-28: mktempDir is there only for a target that declares mktemp"):
    refuses("Target.Posix2017.script { mktempDir(\"work\") }")(
      "requires target emitsh.Posix2017 with capabilities emitsh.Mktemp",
      "opt in with withCaps",
    )
    refuses("Target.Bash32.withCaps(timeout).script { mktempDir(\"work\") }")("with capabilities emitsh.Mktemp")
    refuses("Target.Posix2017.script { onTrap(Signal.INT) { mktempDir(\"work\") } }")("capabilities emitsh.Mktemp")
    refuses("Target.Posix2017.shFn0[Str](\"f\") { mktempDir(\"work\") }")("with capabilities emitsh.Mktemp")
    accepts("Target.Posix2017.withCaps(Caps.mktemp).script { mktempDir(\"work\") }")
    accepts("Target.Bash32.withCaps(timeout & Caps.mktemp).script { mktempDir(\"work\") }")
    accepts("Target.Posix2017.withCaps(Caps.mktemp).shFn0[Str](\"f\") { mktempDir(\"work\") }")

  test("PR-5: capabilities add up"):
    accepts("""Target.Bash32.withCaps(Caps.mktemp & timeout).script {
      summon[Builder[Posix2017, Mktemp]]
      summon[Builder[Posix2017, Timeout]]
      summon[Builder[Bash32, Mktemp & Timeout]]
    }""")
    accepts(
      "Target.Posix2017.withCaps(timeout).withCaps(Caps.mktemp).script { summon[Builder[Posix2017, Mktemp & Timeout]] }"
    )

  test("a nested block gives exactly what the block around it gives"):
    refuses("Target.Posix2017.script { nested { nested { bashOp(ok) } } }")("requires target emitsh.Bash32")
    accepts("Target.Bash32.script { nested { nested { bashOp(ok) } } }")
    refuses("Target.Posix2017.withCaps(timeout).script { nested { mktempOp(ok) } }")("with capabilities emitsh.Mktemp")
    accepts("Target.Posix2017.withCaps(timeout & Caps.mktemp).script { nested { mktempOp(ok) } }")

  test("a script is not opened inside another, where its operations would reach the outer block"):
    val reason = "A script cannot be written inside another script or block"
    refuses("Target.Bash32.script { Target.Posix2017.script { bashOp(ok) } }")(reason, "Define it outside")
    refuses("Target.Posix2017.script { Target.Posix2017.script { emitsh.run(ok) } }")(reason)
    refuses("Target.Posix2017.script { nested { val inner = Target.Posix2017.script(()) } }")(reason)
    refuses("Target.Posix2017.script { capture(ok) orElse { Target.Bash32.script(()) } }")(reason)
    refuses("def helper()(using Builder[Posix2017, Mktemp]) = Target.Posix2017.script(())")(reason)

  test("a script is defined wherever no other one is being written"):
    accepts("val s = Target.Posix2017.script { emitsh.run(ok) }")
    accepts(
      "def s(command: AndOr[?]) = Target.Bash32.withCaps(Caps.mktemp).script { bashOp(command); mktempOp(command) }"
    )
    accepts(
      "object scripts { lazy val all = List(Target.Posix2017.script(()), Target.Posix2017.script(emitsh.run(ok))) }"
    )
    accepts("def s = Target.Posix2017.script(()); Target.Bash32.script { val ids = s.capIds }")

  test("the fallback of a capture gives exactly what the block around it gives"):
    refuses("Target.Posix2017.script { val f = capture(ok) orElse bashOp(ok) }")("requires target emitsh.Bash32")
    accepts("Target.Bash32.script { val f = capture(ok) orElse bashOp(ok) }")

  test("a script has the target and the capabilities it was written for in its type"):
    refuses("val s: Script[Posix2017, Capability] = Target.Bash32.script { () }")(
      "Required: emitsh.ast.Script[emitsh.Posix2017, emitsh.Capability]"
    )
    accepts("val s: Script[Bash32, Capability] = Target.Bash32.script { () }")
    accepts("val s: Script[Posix2017, Capability & Mktemp] = Target.Posix2017.withCaps(Caps.mktemp).script { () }")

  test("the capabilities of one kind do not pass for those of another"):
    refuses("val c: CapSpec[Mktemp] = timeout")("Required: emitsh.CapSpec[emitsh.Mktemp]")
    refuses("val c: CapSpec[Capability] = Caps.mktemp")("Required: emitsh.CapSpec[emitsh.Capability]")
    accepts("val c: CapSpec[Mktemp] = Caps.mktemp")
