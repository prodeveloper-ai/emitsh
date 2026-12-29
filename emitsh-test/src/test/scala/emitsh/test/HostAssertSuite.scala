package emitsh.test

import java.util.concurrent.atomic.AtomicInteger
import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

/** The helpers of VR-7: each one accepts what is right, and says what is wrong. */
class HostAssertSuite extends AnyFunSuite:
  import HostAssertSuite.*

  private def failure(code: => Any): String = intercept[AssertionError](code).getMessage

  test("assertCompiles gives the text of a script, or fails with its errors and their hints"):
    assert(HostAssert.assertCompiles(good) == "#!/bin/sh\n# emitsh: target=posix-2017\nset -eu\n\npwd -P\n")
    val said = failure(HostAssert.assertCompiles(bad))
    assert(said.contains("ES008 InvalidExitCode at script:main: exit status 300 is outside 0 to 255") &&
      said.contains("Compute a status"))

  test("assertFailsWith wants exactly the codes it names"):
    assert(HostAssert.assertFailsWith(bad, ErrorCode.InvalidExitCode).size == 1)
    assert(failure(HostAssert.assertFailsWith(
      good,
      ErrorCode.InvalidExitCode
    )).contains("must be refused with ES008 InvalidExitCode, and compiles to:\n#!/bin/sh"))
    assert(failure(HostAssert.assertFailsWith(
      bad,
      ErrorCode.TrapConflict
    )).contains("must be refused with ES009 TrapConflict, and is with ES008"))
    assert(failure(HostAssert.assertFailsWith(
      bad,
      ErrorCode.InvalidExitCode,
      ErrorCode.InvalidExitCode
    )).contains("and is with ES008"))
    assert(failure(HostAssert.assertFailsWith(bad)).contains("must be refused with no code"))

  test("assertHint looks at the hints of one code"):
    val errors = HostAssert.assertFailsWith(bad, ErrorCode.InvalidExitCode)
    HostAssert.assertHint(errors, ErrorCode.InvalidExitCode, "in that range")
    assert(failure(HostAssert.assertHint(
      errors,
      ErrorCode.InvalidExitCode,
      "nonsense"
    )).contains("no ES008 InvalidExitCode with the hint \"nonsense\""))
    assert(failure(HostAssert.assertHint(
      errors,
      ErrorCode.TrapConflict,
      "in that range"
    )).contains("no ES009 TrapConflict"))

  test("assertSnapshot shows the first line that differs"):
    HostAssert.assertSnapshot(good, "#!/bin/sh\n# emitsh: target=posix-2017\nset -eu\n\npwd -P\n")
    assert(failure(HostAssert.assertSnapshot(good, "#!/bin/sh\n# emitsh: target=posix-2017\nset -e\n\npwd -P\n"))
      .contains("differ at line 3:\n  \"set -e\"\n  \"set -eu\""))
    assert(failure(HostAssert.assertSnapshot(
      good,
      "#!/bin/sh\n# emitsh: target=posix-2017\nset -eu\n\npwd -P"
    )).contains("differ at line 6:\n  (no such line)\n  \"\""))

  test("assertDeterministic builds the script twice"):
    HostAssert.assertDeterministic(good)
    val count = AtomicInteger()
    assert(failure(
      HostAssert.assertDeterministic(counting(count))
    ).contains("differ at line 5:\n  \"printf '%s\\n' 1\"\n  \"printf '%s\\n' 2\""))

object HostAssertSuite:
  def good                           = Target.Posix2017.script(run(pwd()))
  def bad                            = Target.Posix2017.script(exit(300.abs))
  def counting(count: AtomicInteger) = Target.Posix2017.script(run(echo(count.incrementAndGet())))
