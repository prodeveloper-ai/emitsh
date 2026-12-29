package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.{ExecResult, HostAssert, ShellMatrix, ShRunner}

/** A shell knows a variable by its name alone, and a block that did not run has set nothing. So a script has one variable
  * of a name, and uses it where it surely has a value (SR-2, SR-3).
  */
class ScopesSuite extends AnyFunSuite:
  import ErrorCode.{CrossScopeVarLeak, DuplicateLocalVar, NonTerminatingFallback, UncheckedNumRead}

  private type Body = Builder[Posix2017, Capability] ?=> Unit
  private def script(body: Body) = Target.Posix2017.script(body)

  private def refused(body: Body, codes: ErrorCode*)(says: String*): Unit =
    val errors = HostAssert.assertFailsWith(script(body), codes*)
    for text <- says do assert(errors.exists(e => s"${e.message} ${e.hint}".contains(text)), s"no \"$text\" in $errors")

  private def accepted(body: Body): Unit = HostAssert.assertCompiles(script(body))

  private val outside = arg[Str](1)

  test("ES014: a name is defined once, or text could take the place of a number"):
    refused({ val n = define("value", 3); define("value", outside); sh(echo(n + 1)) }, DuplicateLocalVar)(
      "\"value\" is defined twice",
      "value := ...",
      "another name"
    )
    refused({ define("n", 1); define("n", 2) }, DuplicateLocalVar)()
    refused({ define("n", 1); defineLastStatus("n") }, DuplicateLocalVar)()
    refused({ defineLastStatus("n"); define("n", parseNum(outside) orElse exit(1)) }, DuplicateLocalVar)()
    refused(for t <- List("a", "b") do define("n", t), DuplicateLocalVar)()
    accepted { val n = define("value", 3); val l = define("other", outside); sh(echo(n + 1, l)) }
    accepted { define("n", 1); define("N", outside) }
    accepted { val n = define("n", ""); for t <- List("a", "b") do n := t }

  test("ES014: a block is no place of its own for a name"):
    refused({ define("n", 1); define("a", capture(pwd()) orElse { define("n", outside); () }) }, DuplicateLocalVar)()
    refused({ define("a", capture(pwd()) orElse { define("n", outside); () }); define("n", 1) }, DuplicateLocalVar)()
    refused(define("a", capture(pwd()) orElse { define("a", outside); () }), DuplicateLocalVar)()
    refused(
      {
        define("a", capture(pwd()) orElse { define("n", outside); () })
        define("b", parseNum(outside) orDefault { define("n", 2) })
      },
      DuplicateLocalVar
    )()
    accepted {
      define("a", capture(pwd()) orElse { define("n", outside); () })
      define("b", parseNum(outside) orDefault { define("m", 2) })
    }

  test("ES014: after a name is defined, the environment has no variable of that name"):
    val hint = "the variable that define gave back"
    refused(
      { define("HOME", "/x"); sh(echo(envVar[Str]("HOME"))) },
      DuplicateLocalVar
    )("reads \"HOME\" of the environment", hint)
    refused(
      { define("a", capture(pwd()) orElse { define("HOME", "/x"); () }); sh(echo(envVar[Str]("HOME"))) },
      DuplicateLocalVar
    )(hint)
    refused(define("HOME", capture(pwd()) orElse sh(echo(envVar[Str]("HOME")))), DuplicateLocalVar)(hint)
    // Until then it is the variable of the environment, also in the value that replaces it.
    accepted {
      sh(echo(envVar[Str]("PATH")))
      val path = define("PATH", str"/opt/bin:${envVar[Str]("PATH")}")
      sh(echo(path) && cmd("env").withEnv("HOME", "/x") && echo(envVar[Str]("HOME")))
    }

  test("ES022: the text is known by its name, whichever variable reads it"):
    refused(
      {
        val n = define("n", 1)
        define("a", capture(falseCmd) orElse { define("n", parseNum(outside) orDefault n + 1); () })
      },
      DuplicateLocalVar,
      UncheckedNumRead
    )()
    refused(define("N", parseNum(envVar[Str]("N")) orElse { sh(echo(envVar[Str]("N"))); exit(1) }), UncheckedNumRead)(
      "define(\"text\", ...)"
    )
    accepted {
      val text = define("text", envVar[Str]("N"))
      define("N", parseNum(text) orElse { sh(echo(str"no number: $text")); exit(1) })
    }

  test("ES022: a variable that got another value in the fallback can be read there"):
    def parse(body: Var[Num] => Builder[Posix2017, Capability] ?=> Unit): Body =
      val n = define("n", 1)
      n := parseNum(outside) orElse body(n)
    accepted(parse(n => { n := 0; exit(n) }))
    accepted(parse(n => { saveLastStatus(n); exit(n) }))
    accepted(parse(n => { n := parseNum(arg[Str](2)) orDefault 0; exit(n) }))
    accepted { val n = define("n", 1); n := parseNum(outside) orDefault { n := 3; n + 1 } }
    refused(parse(n => { exit(n) }), UncheckedNumRead)()
    refused(parse(n => { sh(echo(n)); n := 0; exit(n) }), UncheckedNumRead)()
    refused(parse(n => { n := n + 1; exit(n) }), UncheckedNumRead)()
    // Bash skips an assignment that divides by zero, and a nested block may not run.
    refused(parse(n => { n := 5 / unsafeNonZero(argCount); exit(n) }), NonTerminatingFallback, UncheckedNumRead)()
    refused(parse(n => { define("a", capture(pwd()) orElse (n := 0)); exit(n) }), UncheckedNumRead)()

  test("ES007: a variable is used in the block that defines it, or in one inside it"):
    def leaks(use: Var[Num] => Builder[Posix2017, Capability] ?=> Unit): Body =
      var n: Option[Var[Num]] = None
      define("a", capture(trueCmd) orElse { n = Some(define("n", 1)) })
      use(n.get)
    val hint = "Define it before the block, and give it another value inside with n := ..."
    refused(leaks(n => sh(echo(n + 1))), CrossScopeVarLeak)("\"n\" is defined in a block that has ended", hint)
    refused(leaks(n => sh(echo(n))), CrossScopeVarLeak)(hint)
    refused(leaks(n => n := 2), CrossScopeVarLeak)(hint)
    refused(leaks(n => saveLastStatus(n)), CrossScopeVarLeak)(hint)
    refused(leaks(n => exit(n)), CrossScopeVarLeak)(hint)
    refused(leaks(n => { define("b", capture(pwd()) orElse exit(n)); () }), CrossScopeVarLeak)(hint)
    refused(leaks(n => sh(cmd("x", str"a${capture(cmd("y", 2 * (n + 1))).unsafeInline}"))), CrossScopeVarLeak)(hint)
    refused(leaks(n => sh(cmd("x").withEnv("V", n) | cmd("y").redirectStdout(path("f") / n))), CrossScopeVarLeak)(hint)
    accepted {
      val n = define("n", 0)
      define("a", capture(trueCmd) orElse { n := 1; define("b", capture(trueCmd) orElse (n := n + 1)); () })
      sh(echo(n + 1))
    }

  test("ES007: the variable of a fallback is not there for the next one, or for the default beside it"):
    var n: Option[Var[Num]] = None
    refused(
      {
        define("a", parseNum(outside) orDefault { n = Some(define("n", 1)); n.get + 1 })
        define("b", parseNum(outside) orDefault n.get)
      },
      CrossScopeVarLeak
    )()

  test("ES007: a variable of another script is refused"):
    var n: Option[Var[Num]] = None
    accepted { n = Some(define("n", 1)) }
    refused(sh(echo(n.get)), CrossScopeVarLeak)("\"n\" is not defined in this script", "as an argument")
    refused({ define("n", 2); sh(echo(n.get)) }, CrossScopeVarLeak)("\"n\" is not defined in this script")
    refused(n.get := 3, CrossScopeVarLeak)()

  test("ES007: a variable of a block that is no part of the script is refused"):
    var n: Option[Var[Num]] = None
    refused({ val _ = capture(pwd()) orElse { n = Some(define("n", 1)) }; sh(echo(n.get)) }, CrossScopeVarLeak)()
    refused(
      {
        try define("a", capture(pwd()) orElse { n = Some(define("n", 1)); sys.error("stop") })
        catch case _: RuntimeException => ()
        sh(echo(n.get))
      },
      CrossScopeVarLeak
    )()

  test("one mistake is reported once, and with the others"):
    var n: Option[Var[Num]] = None
    refused(
      {
        define("a", capture(pwd()) orElse { n = Some(define("n", 1)) })
        sh(echo(n.get) && echo(n.get + 1))
        n.get := parseNum(outside) orElse sh(falseCmd)
        exit(List(256).head)
      },
      CrossScopeVarLeak,
      NonTerminatingFallback,
      ErrorCode.InvalidExitCode
    )()

  for shell <- ShellMatrix.shells do
    test(s"SR-3: a value that a block gives to a variable of the script is there afterwards (${shell.id})"):
      val s = script {
        val n = define("n", 0)
        define("a", capture(falseCmd) orElse (n := 41))
        sh(echo(n + 1))
        n := parseNum(outside) orElse { n := 7; exit(n) }
      }
      assert(ShRunner.runScript(s, shell, List("n[$(echo RAN >&2)]"), Map("n" -> "x[$(echo RAN >&2)]")) ==
        ExecResult(7, "42\n", ""))
