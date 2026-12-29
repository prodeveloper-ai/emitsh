package externalcaller

import org.scalatest.funsuite.AnyFunSuite

/** Proves that the harness itself tells good code from bad, in both the ways the later suites need. */
class ScalacSuite extends AnyFunSuite:
  test("code that uses the public API from another package compiles"):
    assert(
      Scalac.errors(
        """package someoneelse
          |import emitsh.target.*
          |val richer: Bash32 => Posix2017 = identity
          |val token: String = TargetId.Posix2017.headerId
          |""".stripMargin
      ) == Nil
    )

  test("a stricter target is not a richer one"):
    val errors =
      Scalac.errors("package someoneelse\nimport emitsh.target.*\nval wrong: Posix2017 => Bash32 = identity\n")
    assert(errors.exists(_.contains("Bash32")), errors.mkString("\n"))

  test("an error of a phase after the type checker is caught"):
    val errors = Scalac.errors("package someoneelse\ndef f(): Int = { val a = b; val b = 1; a }\n")
    assert(errors.exists(_.contains("forward reference")), errors.mkString("\n"))
