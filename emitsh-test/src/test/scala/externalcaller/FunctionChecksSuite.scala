package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.HostAssert

/** What the compiler of scripts refuses about functions, each with an accepted twin. */
class FunctionChecksSuite extends AnyFunSuite:
  import ControlFlowSuite.{Body, posix}
  import ErrorCode.*

  private type Fn0 = ShFn[Posix2017, Capability, Unit, Str]

  private def fn(name: String)(body: Body)(using Namespace): Fn0 = name match
    case "a"   => Target.Posix2017.shFn0[Str]("a")(body)
    case "b"   => Target.Posix2017.shFn0[Str]("b")(body)
    case "c"   => Target.Posix2017.shFn0[Str]("c")(body)
    case "f"   => Target.Posix2017.shFn0[Str]("f")(body)
    case "a_b" => Target.Posix2017.shFn0[Str]("a_b")(body)

  private def check(unit: CompilationUnit[?, ?], context: String, codes: ErrorCode*)(says: String*): Unit =
    val errors = HostAssert.assertFailsWith(unit, codes*)
    assert(errors.forall(e => e.hint.nonEmpty && e.context == context), errors)
    for text <- says do assert(errors.exists(e => s"${e.message} ${e.hint}".contains(text)), s"no \"$text\" in $errors")

  /** A function with this body, in a script and in a library. */
  private def refused(body: Body, codes: ErrorCode*)(says: String*): Unit =
    val f = fn("f")(body)
    check(posix(sh(f())), "fn:f", codes*)(says*)
    check(Target.Posix2017.library(f), "fn:f", codes*)(says*)

  private def accepted(body: Body): String =
    val f = fn("f")(body)
    HostAssert.assertCompiles(Target.Posix2017.library(f))
    HostAssert.assertCompiles(posix(sh(f())))

  private val outside = arg[Str](1)
  private val yes     = succeeds(trueCmd)

  test("ES001: two functions of one name must be the same function"):
    val one = fn("f")(sh(echo("1")))
    val two = fn("f")(sh(echo("2")))
    check(
      posix { sh(one()); sh(two()) },
      "fn:f",
      DuplicateFnName
    )("two different functions have the name \"f\"", "Namespace")
    check(posix(sh(one() && fn("a")(sh(two()))())), "fn:f", DuplicateFnName)()
    check(Target.Posix2017.library(one, two), "fn:f", DuplicateFnName)()
    // Reported once, however often it is found.
    check(posix { sh(one()); sh(two()); sh(fn("f")(sh(echo("3")))()) }, "fn:f", DuplicateFnName)()
    HostAssert.assertCompiles(posix { sh(one()); sh(one()) })

  test("ES001: a function that a def makes anew is the same one, wherever its variables come from"):
    def made(text: String): Fn0 = Target.Posix2017.shFn0[Str]("made"):
      val x = define("x", text)
      forEach("i", x, "b") { i => when(i === x)(sh(echo(i))) }
      x := capture(helper()()) orElse { val y = define("y", 1); returnCode(y) }
    def helper(): Fn0 = Target.Posix2017.shFn0[Str]("helper")(sh(pwd()))
    val shell = HostAssert.assertCompiles(posix { sh(made("a")()); sh(made("a")()); sh(helper()()) })
    assert(shell.split("made\\(\\) \\{").length == 2 && shell.split("helper\\(\\) \\{").length == 2, shell)
    check(posix { sh(made("a")()); sh(made("b")()) }, "fn:made", DuplicateFnName)("pass what differs between them")

  test("ES001: functions that differ in what they call, or in how they are called, are not the same"):
    val one = fn("a")(sh(echo("1")))
    val two = fn("a")(sh(echo("2")))
    def calls(a: Fn0) = fn("f")(sh(a()))
    check(posix { sh(calls(one)()); sh(calls(two)()) }, "fn:a", DuplicateFnName)()
    val none = Target.Posix2017.shFn0[Str]("p")(sh(trueCmd))
    val text = Target.Posix2017.shFn1[Str, Str]("p")(_ => sh(trueCmd))
    val num  = Target.Posix2017.shFn1[Num, Str]("p")(_ => sh(trueCmd))
    val more = Target.Posix2017.shFnVarargs[Str]("p")(sh(trueCmd))
    val bash = Target.Bash32.shFn0[Str]("p")(sh(trueCmd))
    val tmp  = Target.Posix2017.withCaps(Caps.mktemp).shFn0[Str]("p")(sh(trueCmd))
    for (other, name) <- List[(Body, String)](
        (sh(text("x")), "text"),
        (sh(num(1)), "num"),
        (sh(more("x")), "more")
      )
    do withClue(name)(check(posix { sh(none()); other }, "fn:p", DuplicateFnName)())
    check(posix { sh(text("x")); sh(num(1)) }, "fn:p", DuplicateFnName)()
    val script = Target.Bash32.withCaps(Caps.mktemp).script
    check(script { sh(none()); sh(bash()) }, "fn:p", DuplicateFnName)()
    check(script { sh(none()); sh(tmp()) }, "fn:p", DuplicateFnName)()

  test("ES001: functions that differ only in which function they call are not the same"):
    val a = fn("a")(sh(trueCmd))
    val b = fn("b")(sh(trueCmd))
    check(posix { sh(fn("f")(sh(a()))()); sh(fn("f")(sh(b()))()) }, "fn:f", DuplicateFnName)("two different functions")
    HostAssert.assertCompiles(posix { sh(fn("f")(sh(a()))()); sh(fn("f")(sh(a()))()) })

  test("ES001: a function that calls another one of its name is told of two functions, not of recursion"):
    val inner = fn("f")(sh(echo("inner")))
    val outer = fn("f")(sh(inner()))
    check(posix(sh(outer())), "fn:f", DuplicateFnName)("two different functions")

  test("ES001: the use of a foreign variable is not lost when two functions are compared"):
    var kept: List[Var[Str]] = Nil
    val _ = posix { kept = List(define("x", "a")) }
    val _ = posix { kept ::= define("x", "a") }
    def leaks(v: Var[Str]) = fn("f")(sh(echo(v)))
    val errors = HostAssert.assertFailsWith(
      posix { sh(leaks(kept(0))()); sh(leaks(kept(1))()) },
      DuplicateFnName,
      CrossScopeVarLeak
    )
    assert(errors.forall(_.context == "fn:f"))

  test("ES001: a def that calls itself is refused, and a lazy val is not"):
    def forever: Fn0 = fn("a")(sh(forever()))
    check(posix(sh(forever())), "fn:a", DuplicateFnName)("made anew at every call", "lazy val")
    def ping: Fn0 = fn("a")(sh(pong()))
    def pong: Fn0 = fn("b")(sh(ping()))
    val errors = HostAssert.assertFailsWith(posix(sh(ping())), DuplicateFnName)
    assert(errors.head.message.contains("made anew"))
    lazy val again: Fn0 = fn("a")(when(isFile(path("x")))(sh(again())))
    HostAssert.assertCompiles(posix(sh(again())))
    // A def in a long loop of Scala is no recursion.
    def small = fn("c")(sh(trueCmd))
    HostAssert.assertCompiles(posix((1 to 500).foreach(_ => sh(small()))))

  test("ES003: nothing runs after returnCode"):
    refused({ returnCode(1); sh(trueCmd) }, UnreachableStmt)("after returnCode", "put returnCode after them")
    refused({ returnCode(argCount * 0); sh(trueCmd) }, CrossScopeVarLeak, UnreachableStmt)()
    refused(when(yes) { returnCode(1); returnCode(2) }, UnreachableStmt)()
    accepted { when(yes)(returnCode(1)); sh(trueCmd) }

  test("ES004: returnCode ends a function, and not the script or a subshell in the function"):
    accepted(returnCode(3))
    accepted(when(yes)(loopWhile(yes)(returnCode(3))))
    accepted { define("a", capture(pwd()) orElse returnCode(1)); () }
    accepted { define("a", parseNum(envVar[Str]("X")) orElse returnCode(1)); () }
    check(posix { sh(fn("f")(())()); returnCode(3) }, "script:main", InvalidControlFlow)("outside of a shell function")
    refused(
      subshell()(returnCode(1)),
      InvalidControlFlow
    )("cannot end the function outside of it", "Write exit to end the subshell")
    refused(group()(subshell()(when(yes)(returnCode(1)))), InvalidControlFlow)()
    refused(returnCode(List(256).head), InvalidExitCode)()

  test("ES004: a function does not leave a loop around its call"):
    val jump = fn("f")(breakLoop())
    check(posix(loopWhile(yes)(sh(jump()))), "fn:f", InvalidControlFlow)("there is no loop around it", "returnCode")
    refused(continueLoop(), InvalidControlFlow)("A function cannot leave a loop around its call")
    refused(loopWhile(yes)(breakLoop(2)), InvalidControlFlow)()
    accepted(loopWhile(yes)(breakLoop()))

  test("ES004: the parameters of a function stay where they are"):
    val says = "changes what $1 is"
    def one(body: Body) = Target.Posix2017.shFn1[Num, Str]("f")(n => { body; sh(echo(n + 1)) })
    for (body, call) <- List[(Body, String)](
        (shift(), "shift"),
        (setArgs("a[$(id)]"), "setArgs"),
        (when(yes)(shift(1)), "shift"),
        (sh(cmd("shift")), "cmd(\"shift\")"),
        (sh(cmd("set", "--", "a[$(id)]")), "cmd(\"set\", ...)"),
        (sh(cmd("set", "x")), "cmd(\"set\", ...)"),
      )
    do withClue(call)(check(posix(sh(one(body)(1))), "fn:f", InvalidControlFlow)(says, call, "shFnVarargs"))
    HostAssert.assertCompiles(posix(sh(one(sh(cmd("set", "-x")))(1))))
    accepted { setArgs("a", "b"); shift(); sh(echo(outside, argCount)) }
    val more = Target.Posix2017.shFnVarargs1[Num, Str]("f")(n => { shift(); setArgs("x"); sh(echo(n + 1)) })
    HostAssert.assertCompiles(posix(sh(more(1, "a"))))

  test("ES005: a function without local cannot call itself and have variables"):
    lazy val direct: Fn0 = fn("a") { define("x", pwd2); when(yes)(sh(direct())) }
    check(
      posix(sh(direct())),
      "fn:a",
      RecursivePosixLocals
    )("\"a\" calls itself and has variables of its own, \"x\"", "loop")
    lazy val ping: Fn0 = fn("a") { forEach("i", 1)(_ => sh(pong())) }
    lazy val pong: Fn0 = fn("b")(sh(via()))
    lazy val via: Fn0  = fn("c")(sh(ping()))
    check(posix(sh(pong())), "fn:a", RecursivePosixLocals)("calls itself through \"b\" and \"c\"", "\"i\"")
    check(Target.Posix2017.library(via), "fn:a", RecursivePosixLocals)()
    lazy val more: ShFn[Posix2017, Capability, AndMore[Tuple1[Str]], Str] =
      Target.Posix2017.shFnVarargs1[Str, Str]("more")(t => when(nonEmpty(t))(sh(more(t))))
    check(posix(sh(more("x"))), "fn:more", RecursivePosixLocals)("its parameters in variables")

  test("ES005, ES006: a variable counts, whatever statement defines it"):
    val defines = List[(String, String, Body)](
      ("define", "x", { define("x", 1); () }),
      ("define of a capture", "x", { define("x", capture(pwd())); () }),
      ("defineRead", "x", { defineRead("x"); () }),
      ("defineLastStatus", "x", { defineLastStatus("x"); () }),
      ("forEach", "x", forEach("x", 1)(_ => ())),
      ("forEachFile", "x", forEachFile("x", path("/"), glob("*"))(_ => ())),
      ("whileRead", "x", whileRead("x", Redirect.stdinFrom(path("/dev/null")))(_ => ())),
      ("background", "x", { background("x", trueCmd); () }),
    )
    for (how, name, body) <- defines do
      withClue(how):
        lazy val again: Fn0 = fn("a") { when(yes)(body); sh(again()) }
        check(posix(sh(again())), "fn:a", RecursivePosixLocals)(s"\"$name\"")
        val once = fn("a")(when(yes)(body))
        check(posix { define("_a_x", 1); sh(once()) }, "fn:a", HygieneCollision)()
        val shell = HostAssert.assertCompiles(Target.Posix2017.library(once))
        assert(shell.contains("_a_x"), shell)

  test("ES005: a call in any place is found, and recursion with parameters alone is fine"):
    for (place, use) <- everyPlace do
      withClue(place):
        lazy val again: Fn0 = fn("a") { define("x", 1); use(() => again()) }
        check(posix(sh(again())), "fn:a", RecursivePosixLocals)()
        lazy val plain: Fn0 = fn("b")(use(() => plain()))
        val errors          = EmitSh.compile(posix(sh(plain()))).left.toOption.toList.flatMap(_.toList)
        // Some of the places define a variable themselves.
        assert(errors.forall(_.code == RecursivePosixLocals), errors)
    lazy val count: ShFn[Posix2017, Capability, Tuple1[Num], Str] =
      Target.Posix2017.shFn1[Num, Str]("count")(n => when(n > 0) { sh(echo(n)); sh(count(n - 1)) })
    HostAssert.assertCompiles(posix(sh(count(3))))
    // The one that has the variable is not part of the cycle.
    lazy val outer      = fn("a") { define("x", 1); sh(inner()) }
    lazy val inner: Fn0 = fn("b")(when(yes)(sh(inner())))
    HostAssert.assertCompiles(posix(sh(outer())))

  private def pwd2: String = "x"

  /** Every place that can hold a call. */
  private def everyPlace: List[(String, (() => SingleCmd[Str]) => Builder[Posix2017, Capability] ?=> Unit)] = List(
    "run"                      -> (c => sh(c())),
    "the left of &&"           -> (c => sh(c() && trueCmd)),
    "the right of ||"          -> (c => sh(trueCmd || c())),
    "a pipe"                   -> (c => sh(c() | cmd("cat"))),
    "the end of a pipe"        -> (c => sh(cmd("ls") | c())),
    "a capture"                -> (c => envVar[Str]("X") := capture(c())),
    "a capture in an argument" -> (c => sh(echo(capture(c()).unsafeInline))),
    "a fallback"               -> (c => envVar[Str]("X") := capture(pwd()) orElse sh(c())),
    "parseNum"                 -> (c => { define("n", parseNum(capture(c())) orElse exit(1)); () }),
    "the fallback of parseNum" -> (c => { define("n", parseNum(lit2) orElse { sh(c()); exit(1) }); () }),
    "a default of parseNum"    -> (c => { define("n", parseNum(lit2) orDefault { sh(c()); 1 }); () }),
    "a condition"              -> (c => when(succeeds(c()))(())),
    "a branch"                 -> (c => when(yes)(()).elif(yes)(sh(c()))),
    "otherwise"                -> (c => when(yes)(()).otherwise(sh(c()))),
    "a loop"                   -> (c => loopWhile(yes)(sh(c()))),
    "a loop over files"        -> (c => forEachFile("f", path("/"), glob("*"))(_ => sh(c()))),
    "the folder of a loop"     ->
      (c => forEachFile("f", path("/") / capture(c()).unsafeInline, glob("*"))(_ => ())),
    "the condition of a loop" -> (c => loopUntil(succeeds(c()))(())),
    "matchOn"                 -> (c => matchOn(lit2)(caseOf(glob("*"))(sh(c())))),
    "a subshell"              -> (c => subshell()(sh(c()))),
    "a group"                 -> (c => group()(sh(c()))),
    "a background job"        -> (c => { background("job", c()); () }),
    "a redirected call"       -> (c => sh(c().redirectStdout(path("x")).stderrToStdout)),
    "a here-document"         -> (c => sh(cmd("cat").hereDoc(hereDocExpanded("EOF", capture(c()).unsafeInline)))),
  )

  private def lit2: Expr[Str] = str"x"

  test("AR-3: a call in any place brings the function along"):
    val called = fn("c")(sh(cmd("found")))
    for (place, use) <- everyPlace do
      withClue(place):
        assert(HostAssert.assertCompiles(posix(use(() => called()))).contains("c() {\n  found\n}\n"))
        assert(accepted(use(() => called())).contains("c() {\n  found\n}\n"))

  test("ES006: the variable of a function has the name of no other variable"):
    val a = fn("a") { val v = define("b_c", 1); sh(echo(v)) }
    val b = fn("a_b") { val v = define("c", 1); sh(echo(v)) }
    check(
      posix { sh(a()); sh(b()) },
      "fn:a_b",
      HygieneCollision
    )("_a_b_c in the shell", "\"b_c\" of the function \"a\"")
    check(Target.Posix2017.library(a, b), "fn:a_b", HygieneCollision)()
    val foo = fn("f") { val v = define("bar", 1); sh(echo(v)) }
    check(
      posix { define("_f_bar", 1); sh(foo()) },
      "fn:f",
      HygieneCollision
    )("the variable \"_f_bar\" of the script", "Rename")
    check(
      posix(sh(foo() && echo(envVar[Str]("_f_bar")))),
      "script:main",
      HygieneCollision
    )("taken from the environment")
    check(posix { sh(foo()); envVar[Str]("_f_bar") := "x" }, "script:main", HygieneCollision)()
    check(posix { sh(foo()); exportVar(envVar[Str]("_f_bar")) }, "script:main", HygieneCollision)()
    check(posix { sh(foo()); unsetEnv(envVar[Str]("_f_bar")) }, "script:main", HygieneCollision)()
    check(posix { sh(foo()); sh(echo(envVar[Str]("_f_bar").assignDefault("x"))) }, "script:main", HygieneCollision)()
    refused({ val v = define("bar", 1); sh(echo(v, envVar[Str]("_f_bar"))) }, HygieneCollision)()
    HostAssert.assertCompiles(posix { define("f_bar", 1); sh(foo()) })
    HostAssert.assertCompiles(posix { val bar = define("bar", 1); sh(foo() && echo(bar)) })

  test("ES006: a variable of a function is not exported"):
    refused({ val v = define("mode", "C"); exportVar(v) }, HygieneCollision)("as _f_mode", "withEnv(\"mode\", mode)")
    accepted { envVar[Str]("LC_ALL") := "C"; exportVar(envVar[Str]("LC_ALL")) }
    accepted { val v = define("mode", "C"); sh(cmd("sort").withEnv("LC_ALL", v)) }

  test("ES006: a function does not take the place of a program that the script runs"):
    val deploy = Target.Posix2017.shFn0[Str]("deploy")(sh(cmd("deploy", "--all")))
    check(
      posix(sh(deploy())),
      "fn:deploy",
      HygieneCollision
    )("the command \"deploy\" would be the function", "cmd(\"command\", \"deploy\", ...)")
    val plain = Target.Posix2017.shFn0[Str]("deploy")(sh(cmd("other")))
    check(posix { sh(plain()); sh(cmd("deploy")) }, "script:main", HygieneCollision)()
    check(posix(sh(plain() && commandCheck("deploy"))), "script:main", HygieneCollision)()
    HostAssert.assertCompiles(posix { sh(plain()); sh(cmd("command", "deploy")); sh(echo("deploy")) })
    locally:
      given Namespace = Namespace("my")
      val named = Target.Posix2017.shFn0[Str]("deploy")(sh(cmd("deploy", "--all")))
      HostAssert.assertCompiles(posix(sh(named())))

  test(
    "ES007: a function does not see the variables of the script or of another function, and they do not see its own"
  ):
    var kept: Option[Var[Num]] = None
    val leaky = fn("f") { kept = Some(define("n", 1)); () }
    val takes = fn("f")(sh(echo(kept.get + 1)))
    check(posix { sh(leaky()); sh(echo(forced(leaky, kept))) }, "script:main", CrossScopeVarLeak)(
      "\"n\" is not defined in this script",
      "It belongs to a function",
      "capture(f())"
    )
    check(posix { kept = Some(define("n", 1)); sh(takes()) }, "fn:f", CrossScopeVarLeak)(
      "\"n\" is not defined in this function",
      "Give the value to the function as an argument"
    )
    val other = fn("a")(sh(echo(kept.get)))
    check(posix { sh(leaky()); sh(other()) }, "fn:a", CrossScopeVarLeak)()

  /** The variable that a function has left behind, once its body is made. */
  private def forced(fn: Fn0, kept: => Option[Var[Num]]): Expr[Num] =
    HostAssert.assertCompiles(Target.Posix2017.library(fn))
    kept.get

  test("ES007: a parameter is used only in the body of its function"):
    var kept: Option[ParamRef[Num]] = None
    val f = Target.Posix2017.shFn1[Num, Str]("f") { n => kept = Some(n); sh(echo(n)) }
    HostAssert.assertCompiles(posix(sh(f(1))))
    val says = "parameter 1 of a function is used outside of that function"
    check(posix(sh(echo(kept.get + 1))), "script:main", CrossScopeVarLeak)(says)
    check(posix(sh(echo(kept.get))), "script:main", CrossScopeVarLeak)(says)
    check(posix(sh(echo(kept.get.length))), "script:main", CrossScopeVarLeak)(says)
    check(posix(when(kept.get > 1)(())), "script:main", CrossScopeVarLeak)(says)
    check(posix(sh(fn("a")(exit(kept.get))())), "fn:a", CrossScopeVarLeak)(says)
    val more = Target.Posix2017.shFnVarargs1[Num, Str]("f") { n => kept = Some(n); sh(echo(n)) }
    HostAssert.assertCompiles(posix(sh(more(1))))
    check(posix(sh(echo(kept.get + 1))), "script:main", CrossScopeVarLeak)("\"1\" is not defined in this script")

  test("ES007: a function without parameters does not look at the arguments of the script"):
    refused(
      sh(echo(outside)),
      CrossScopeVarLeak
    )("arg(1) in a function is about the arguments of the function", "shFn1")
    refused(sh(echo(argCount)), CrossScopeVarLeak)("argCount in a function")
    refused(sh(echo(argCount + 1)), CrossScopeVarLeak)("argCount in a function")
    refused(sh(cmd("x", allArgs)), CrossScopeVarLeak)("allArgs in a function")
    refused(sh(echo(outside.orDefault("x"))), CrossScopeVarLeak)()
    accepted(sh(echo(shellPid, scriptPath)))
    val one = Target.Posix2017.shFn1[Str, Str]("f")(t => sh(echo(t, arg[Str](2))))
    check(posix(sh(one("a"))), "fn:f", CrossScopeVarLeak)("arg(2) in a function", "it has 1")
    val first = Target.Posix2017.shFn1[Str, Str]("f")(t => sh(echo(t, arg[Str](1), argCount)))
    HostAssert.assertCompiles(posix(sh(first("a"))))
    val any = Target.Posix2017.shFnVarargs[Str]("f")(sh(echo(arg[Str](7), argCount)))
    HostAssert.assertCompiles(posix(sh(any("a"))))

  test("ES010: a function for a richer target is refused, also where a cast got it past Scala"):
    val bash = Target.Bash32.shFn0[Str]("f")(sh(trueCmd)).asInstanceOf[Fn0]
    check(posix(sh(bash())), "fn:f", TargetBoundaryViolation)("written for bash-3.2+, and this script for posix-2017")
    check(posix(sh(fn("a")(sh(bash()))())), "fn:f", TargetBoundaryViolation)()
    check(Target.Posix2017.library(bash), "fn:f", TargetBoundaryViolation)("this library for posix-2017")
    val tmp = Target.Posix2017.withCaps(Caps.mktemp).shFn0[Str]("f")(sh(trueCmd)).asInstanceOf[Fn0]
    check(posix(sh(tmp())), "fn:f", TargetBoundaryViolation)("needs mktemp on the host", "withCaps")
    check(Target.Posix2017.library(tmp), "fn:f", TargetBoundaryViolation)()
    HostAssert.assertCompiles(Target.Bash32.script(sh(bash())))
    HostAssert.assertCompiles(Target.Bash32.withCaps(Caps.mktemp).script(sh(tmp())))

  test("ES013: a variable of a function that nothing uses is named as its author named it"):
    val strict = CompileConfig(failOnUnusedPureVars = true)
    val f      = fn("f") { define("x", 1); sh(trueCmd) }
    for unit <- List[CompilationUnit[?, ?]](posix(sh(f())), Target.Posix2017.library(f)) do
      val errors = HostAssert.assertFailsWith(unit, strict, UnusedPureVar)
      assert(errors.map(e => (e.context, e.message)) == List(("fn:f", "nothing uses the variable \"x\"")))
    HostAssert.assertCompiles(posix(sh(fn("f") { val x = define("x", 1); sh(echo(x)) }())), strict)
    // unsetEnv takes the variable of the environment away and reads nothing.
    val foo    = Target.Bash32.shFn0[Str]("f") { define("foo", "a"); sh(trueCmd) }
    val unsets = Target.Bash32.script { unsetEnv(envVar[Str]("foo")); sh(foo()) }
    HostAssert.assertFailsWith(unsets, strict, UnusedPureVar)
    assert(!HostAssert.assertCompiles(unsets).contains("foo=a"))
    // The parameter belongs to how the function is called.
    val more = Target.Posix2017.shFnVarargs1[Str, Str]("f")(_ => sh(cmd("x", allArgs)))
    HostAssert.assertCompiles(posix(sh(more("a"))), strict)

  test("ES014: a name is defined once in a function, and each function has its own"):
    refused(
      { define("n", 1); define("n", outside2) },
      DuplicateLocalVar
    )("defined twice", "a function of the shell", "shFn0 to shFn3")
    refused({ define("n", 1); when(yes) { define("n", 2); () } }, DuplicateLocalVar)()
    val a = fn("a") { val n = define("n", 1); sh(echo(n + 1)) }
    val b = fn("b") { val n = define("n", outside2); sh(echo(n)) }
    HostAssert.assertCompiles(posix { val n = define("n", 1); sh(a()); sh(b()); sh(echo(n + 1)) })
    // The variable of the environment is not that of the function, whose name differs.
    accepted { val dir = define("dir", "x"); sh(echo(dir, envVar[Str]("dir"))); envVar[Str]("dir") := dir }

  private def outside2: Expr[Str] = envVar[Str]("OUTSIDE")

  test("ES014: a function does not change or read a variable of the script through the environment"):
    val writes = fn("f")(envVar[Str]("n") := "a[$(id)]")
    check(posix { val n = define("n", 3); sh(writes()); sh(echo(n + 1)) }, "fn:f", DuplicateLocalVar)(
      "the script defines its own \"n\"",
      "as an argument"
    )
    check(posix { sh(fn("a")(sh(writes()))()); define("n", 3) }, "fn:f", DuplicateLocalVar)()
    for (use, i) <- List[Body](
        sh(echo(envVar[Str]("n"))),
        sh(echo(envVar[Str]("n").assignDefault("x"))),
        unsetEnv(envVar[Str]("n")),
        exportVar(envVar[Str]("n")),
      ).zipWithIndex
    do withClue(i)(check(posix { define("n", 3); sh(fn("f")(use)()) }, "fn:f", DuplicateLocalVar)())
    HostAssert.assertCompiles(posix { val m = define("m", 3); sh(writes()); sh(echo(m + 1)) })

  test("ES020: the fallback of parseNum does not call a function that Bash could leave with all around it"):
    val divides = Target.Posix2017.shFn1[Num, Str]("divides")(n => sh(echo(10 / unsafeNonZero(n))))
    val through = fn("a")(sh(divides(0)))
    for call <- List[() => Builder[Posix2017, Capability] ?=> SingleCmd[Str]](() => divides(0), () => through()) do
      check(
        posix { define("n", parseNum(outside) orElse { sh(call()); exit(1) }); () },
        "script:main",
        NonTerminatingFallback
      )(
        "\"divides\" divides by a number that could be zero",
        "Call the function before the parseNum"
      )
    HostAssert.assertCompiles(posix {
      sh(divides(1)); define("n", parseNum(outside) orElse { sh(fn("b")(sh(trueCmd))()); exit(1) }); ()
    })

  test("ES021: a library does not export a function that takes a number, also from a list"):
    val num  = Target.Posix2017.shFn1[Num, Str]("num")(n => sh(echo(n)))
    val more = Target.Posix2017.shFnVarargs2[Str, Num, Str]("more")((_, n) => sh(echo(n)))
    val text = Target.Posix2017.shFn1[Str, Str]("text")(_ => sh(num(1)))
    val listed: List[ShFn[Posix2017, Capability, ?, Str]] = List(text, num, more)
    val errors = HostAssert.assertFailsWith(Target.Posix2017.library(listed*), ExportedNumParam, ExportedNumParam)
    assert(errors.map(_.context) == List("fn:num", "fn:more") && errors.head.hint.contains("parseNum(text)"))
    HostAssert.assertCompiles(Target.Posix2017.library(text))

  test("ES023: a capture is refused if a function that it calls hides the failure of a pipe"):
    val hides   = fn("f")(sh(cmd("cat", "/missing") | cmd("tr", "a", "b")))
    val through = fn("a") { when(yes)(sh(hides())) }
    for f <- List(hides, through) do
      check(posix { define("x", capture(f()) orElse exit(9)); () }, "script:main", HiddenPipeFailure)(
        "in the function \"f\", which a capture calls",
        "`cat /missing`",
        "unsafeLastStatus"
      )
      check(
        posix { define("x", parseNum(capture(trueCmd && f())) orElse exit(9)); () },
        "script:main",
        HiddenPipeFailure
      )()
      HostAssert.assertCompiles(posix { define("x", capture(f()).unsafeLastStatus orElse exit(9)); () })
      HostAssert.assertCompiles(posix(sh(f())))
      HostAssert.assertCompiles(Target.Bash32.script { define("x", capture(f()) orElse exit(9)); () })
    // The call can fail before the pipe ends, and so can what is in the function.
    val both = posix { define("x", capture(hides() | cmd("cat"))); () }
    check(both, "script:main", HiddenPipeFailure, HiddenPipeFailure)(
      "of `f | cat` in this capture",
      "in the function \"f\""
    )
    val quiet = fn("f")(sh(echo("a") | cmd("tr", "a", "b")))
    HostAssert.assertCompiles(posix { define("x", capture(quiet()) orElse exit(9)); () })
    val behind = fn("f")(waitFor(background("job", cmd("a") | cmd("b"))))
    check(posix { define("x", capture(behind()) orElse exit(9)); () }, "script:main", HiddenPipeFailure)()
    // A condition without a pipe whose first command fails has its answer.
    val asks = fn("f")(when(succeeds(cmd("a") && cmd("b")))(sh(echo("yes"))))
    HostAssert.assertCompiles(posix { define("x", capture(asks()) orElse exit(9)); () })
    // Nor does what a function takes into a capture of its own, whose author has decided about it.
    val takes = fn("c") { val x = define("x", capture(hides()).unsafeLastStatus); sh(echo(x)) }
    HostAssert.assertCompiles(posix { define("x", capture(takes()) orElse exit(9)); () })

  test("ES023: a pipe in a capture of a function is refused, and a library never relies on pipefail"):
    val hides: Body = { define("x", capture(cmd("a") | cmd("b"))); () }
    refused(hides, HiddenPipeFailure)()
    check(Target.Bash32.library(Target.Bash32.shFn0[Str]("f")(hides)), "fn:f", HiddenPipeFailure)()
    HostAssert.assertCompiles(Target.Bash32.script(sh(fn("f")(hides)())))
    // A parameter always has a value where Scala checks the call, and may have none where another script calls.
    val shown = Target.Posix2017.shFn1[Str, Str]("f")(t => { define("x", capture(echo(t) | cmd("b"))); () })
    HostAssert.assertCompiles(posix(sh(shown("a"))))
    check(Target.Posix2017.library(shown), "fn:f", HiddenPipeFailure)()

  test("CR-2: mistakes in the script, in functions and between them are all reported at once"):
    val f           = fn("f") { define("n", 1); define("n", 2); returnCode(1); sh(trueCmd) }
    val g           = fn("f")(sh(trueCmd))
    lazy val r: Fn0 = fn("a") { define("x", 1); sh(r()) }
    val errors      = HostAssert.assertFailsWith(
      posix { sh(f()); sh(g()); sh(r()); breakLoop() },
      DuplicateFnName,
      DuplicateLocalVar,
      UnreachableStmt,
      RecursivePosixLocals,
      InvalidControlFlow
    )
    assert(errors.map(_.context).toSet == Set("fn:f", "fn:a", "script:main"))

  test("CR-5: a function that a script only carries along is written, and checked, when nothing is left out"):
    val spare  = fn("a") { val x = define("x", 1); sh(echo(x)); sh(fn("b")(sh(cmd("helper")))()) }
    val script = posix(sh(cmd("main"))).withExtraFns(spare)
    val all    = CompileConfig(deadCodeElimination = Some(false))
    assert(!HostAssert.assertCompiles(script).contains("()"))
    val shell = HostAssert.assertCompiles(script, all)
    assert(shell.contains("a() {") && shell.contains("b() {\n  helper\n}") && shell.endsWith("\nmain\n"), shell)
    assert(HostAssert.assertCompiles(posix(sh(spare())).withExtraFns(spare), all).split("a\\(\\) \\{").length == 2)
    HostAssert.assertFailsWith(posix(()).withExtraFns(fn("f")(breakLoop())), all, InvalidControlFlow)

  test("CR-5: what nothing uses is left out of the functions of a script, and stays in a library"):
    val f = fn("f") { define("x", 1); sh(cmd("used")) }
    assert(!HostAssert.assertCompiles(posix(sh(f()))).contains("_f_x"))
    assert(HostAssert.assertCompiles(
      posix(sh(f())),
      CompileConfig(deadCodeElimination = Some(false))
    ).contains("_f_x=1"))
    assert(HostAssert.assertCompiles(Target.Posix2017.library(f)).contains("_f_x=1"))
    assert(!HostAssert.assertCompiles(
      Target.Posix2017.library(f),
      CompileConfig(deadCodeElimination = Some(true))
    ).contains("_f_x"))

  test("CR-4: a variable that any part of the script could use stays"):
    def main(f: Fn0): Body                        = { define("total", 1); sh(f()) }
    def stays(line: String, script: Script[?, ?]) = assert(HostAssert.assertCompiles(script).contains(line), line)
    stays("total=1\n", posix(main(fn("f")(sh(cmd("eval", "echo x"))))))
    stays("total=1\n", posix(main(fn("f")(sh(cmd("sh", "-c", "echo $total"))))))
    stays("total=1\n", posix(main(fn("f") { val s = defineLastStatus("s"); sh(echo(s)) })))
    stays("total=1\n", posix(main(fn("f")(sh(fn("a")(sh(cmd("return")))())))))
    stays("_f_x=1\n", posix { sh(fn("f") { define("x", 1); sh(trueCmd) }()); sh(cmd("eval", "x")) })
    stays("_f_x=1\n", posix(sh(fn("f") { define("x", 1); () }())))
    assert(!HostAssert.assertCompiles(posix(main(fn("f")(sh(trueCmd))))).contains("total"))

  test("CR-6: helpers come before their callers, by name, and not by the order in which they were made or called"):
    lazy val b: Fn0  = fn("b")(sh(c() || a()))
    lazy val a: Fn0  = fn("a")(sh(c() && b2()))
    lazy val c: Fn0  = fn("c")(sh(trueCmd))
    lazy val b2: Fn0 = fn("f")(sh(a()))
    def names(script: Script[?, ?]) =
      HostAssert.assertCompiles(script).linesIterator.collect { case s"$name() {" => name }.toList
    val calls = List(a, b, c, b2)
    assert(calls.permutations.map(order => names(posix(order.foreach(f => sh(f()))))).toSet ==
      Set(List("c", "f", "a", "b")))

  test("CR-6: the helpers of one function are sorted, and not in the order of its calls"):
    val b     = fn("b")(sh(trueCmd))
    val c     = fn("c")(sh(trueCmd))
    val shell = HostAssert.assertCompiles(posix(sh(fn("a") { sh(c()); sh(b()) }())))
    assert(shell.indexOf("b() {") < shell.indexOf("c() {") && shell.indexOf("c() {") < shell.indexOf("a() {"), shell)

  test("a body is made once, when a script that calls the function is compiled, however often it is called"):
    var made = 0
    val f = fn("f") { made += 1; sh(trueCmd) }
    val s = posix { sh(f()); sh(f() && f()) }
    assert(made == 0)
    HostAssert.assertDeterministic(s)
    HostAssert.assertCompiles(Target.Posix2017.library(f, f))
    assert(made == 1)

  test("a statement of a function cannot end up in another block"):
    var late: Option[() => Unit] = None
    val f = fn("f") { late = Some(() => sh(cmd("late"))); sh(trueCmd) }
    HostAssert.assertCompiles(posix(sh(f())))
    assert(intercept[IllegalStateException](late.get()).getMessage.contains("already complete"))
    val inner = fn("f") { def helper() = sh(cmd("x")); when(yes)(helper()) }
    assert(intercept[IllegalStateException](
      HostAssert.assertCompiles(posix(sh(inner())))
    ).getMessage.contains("inside another block"))

  test("ES023: what a condition prints reaches the capture, and the failure of a pipe in it does not show"):
    val pipe = cmd("cat", "/missing") | cmd("sort")
    val no   = !succeeds(trueCmd)
    def capt(f: Fn0) = posix { define("x", capture(f()) orElse exit(9)); () }
    for (body, i) <- List[Body](
        when(!succeeds(pipe))(returnCode(1)),
        when(no)(()).elif(succeeds(pipe))(()),
        when(no && (yes || !succeeds(pipe)))(()),
        loopWhile(succeeds(pipe))(()),
        loopUntil(succeeds(pipe))(()),
        subshell()(when(succeeds(pipe))(())),
        forEachFile("f", path("/"), glob("*"))(_ => when(succeeds(pipe))(())),
        group()(matchOn(str"x")(caseOf(glob("*"))(forEach("i", 1)(_ => when(succeeds(pipe))(()))))),
        when(no)(()).otherwise(when(succeeds(pipe))(())),
        { define("y", capture(trueCmd) orElse when(succeeds(pipe))(())); () },
        { define("y", parseNum(str"y") orDefault { when(succeeds(pipe))(()); 1 }); () },
        when(succeeds(cmd("a") | cmd("b").stderrToStdout))(()),
        when(succeeds(fn("a")(sh(pipe))()))(()),
        when(succeeds(fn("a")(when(succeeds(pipe))(()))() | cmd("cat")))(()),
        // The second call prints what the first one threw away.
        { val asks = fn("a")(when(succeeds(pipe))(())); sh(asks().discardAll); sh(asks()) },
        // The errors go where the output went, so the output that follows them does not leave.
        when(succeeds(cmd("a") | cmd("b").stderrToStdout.stdoutToStderr))(()),
      ).zipWithIndex
    do
      withClue(i):
        val errors = EmitSh.compile(capt(fn("f")(body))).left.toOption.toList.flatMap(_.toList)
        assert(errors.nonEmpty && errors.forall(_.code == HiddenPipeFailure), errors)
        HostAssert.assertCompiles(posix(sh(fn("f")(body)())))

  test("ES023: a condition whose output goes elsewhere is accepted, and one of which only the status goes there too"):
    val quiet = cmd("cat", "/missing") | cmd("sort").discardAll
    def capt(f: Fn0) = posix { define("x", capture(f()) orElse exit(9)); () }
    val away = Redirect.stdoutTo(path("/dev/null"))
    val pipe = cmd("cat", "/missing") | cmd("sort")
    for (body, i) <- List[Body](
        when(succeeds(quiet))(sh(echo("yes"))),
        when(succeeds(cmd("a") | cmd("b").stdoutToStderr))(sh(echo("yes"))),
        when(succeeds(cmd("a") | cmd("b").closeStdout))(sh(echo("yes"))),
        when(succeeds(pipe), away)(()),
        loopWhile(succeeds(pipe), away)(()),
        loopUntil(succeeds(pipe), away)(()),
        forEach("i", 1)(_ => when(succeeds(pipe), away)(())),
        forEachFile("f", path("/"), glob("*"), away)(_ => when(succeeds(pipe))(())),
        subshell(away)(when(succeeds(pipe))(())),
        group(away)(when(succeeds(pipe))(())),
        when(succeeds(fn("a")(sh(pipe))().discardAll))(()),
        sh(fn("a")(when(succeeds(pipe))(()))().discardAll),
      ).zipWithIndex
    do withClue(i)(HostAssert.assertCompiles(capt(fn("f")(body))))
    // The status of what runs outside of a condition counts wherever it prints.
    for (body, i) <- List[Body](sh(quiet), sh(fn("a")(sh(quiet))().discardAll), group(away)(sh(pipe))).zipWithIndex do
      withClue(i)(check(capt(fn("f")(body)), "script:main", HiddenPipeFailure)())

  test("ES004, SR-10: the parameters stay where they are, however a command that moves them is called"):
    val moves = List[Command[Str]](
      cmd("command", "shift"),
      cmd("command", "-p", "shift"),
      cmd("command", "--", "shift"),
      cmd("command", "-p", "--", "shift"),
      cmd("command", "command", "shift"),
      cmd("builtin", "shift"),
      cmd("builtin", "--", "shift"),
      cmd("command", "builtin", "shift", 1),
      cmd("builtin", "command", "shift"),
      cmd("shi" + "ft"),
      cmd("command", str"${"shi"}${"ft"}"),
      cmd("command", "set", "--", "x"),
      cmd("set", "-o", "noglob", "x"),
      cmd("set", "-eo", "noglob", "x"),
      cmd("set", "-", "x"),
      cmd("set", "--"),
      cmd("set", "-o", allArgs),
      cmd("builtin", "set", scriptPath),
    )
    for (move, i) <- moves.zipWithIndex do
      withClue(i):
        val f = Target.Posix2017.shFn2[Num, Str, Silent]("f")((n, _) => { sh(move); sh(echo(n + 1)) })
        check(posix(sh(f(1, "x"))), "fn:f", InvalidControlFlow)("changes what $1 is")
    for (stays, i) <- List[Command[Str]](
        cmd("set", "-o", "noglob"),
        cmd("set", "-eo", "noglob"),
        cmd("set", "+o", "noglob", "-u"),
        cmd("set", "-o"),
        cmd("set", "-"),
        cmd("command", "-v", "shift"),
        cmd("command", "-V", "shift"),
        cmd("echo", "shift"),
      ).zipWithIndex
    do
      withClue(i):
        val f = Target.Posix2017.shFn1[Num, Silent]("f")(n => { sh(stays); sh(echo(n + 1)) })
        HostAssert.assertCompiles(posix(sh(f(1))))

  /** Builtins that these calls use in a way that a POSIX shell, or Bash 3.2, does not have. */
  private val tooNew = Set("declare", "typeset", "local", "mapfile", "readarray", "let", "wait", "test", "[")

  private def withTooNew(command: String, codes: ErrorCode*): List[ErrorCode] =
    (if tooNew(command) then List(TargetBoundaryViolation) else Nil) ::: codes.toList

  /** Nothing is wrong with the call but, for some, that the target does not have it. */
  private def fine(command: String, unit: CompilationUnit[?, ?], context: String = "script:main"): Unit =
    if tooNew(command) then check(unit, context, TargetBoundaryViolation)(command)
    else
      val _ = HostAssert.assertCompiles(unit)

  /** Each way of naming the variable of a builtin that changes it. */
  private def changing(name: String): List[(String, Command[Str])] = List(
    "read"      -> cmd("read", name),
    "read"      -> cmd("read", "-r", "other", name),
    "read"      -> cmd("read", "-rp", "a prompt", name),
    "read"      -> cmd("read", "-p", "a prompt", "--", name),
    "read"      -> cmd("read", "-ra", name),
    "read"      -> cmd("read", s"-a$name"),
    "read"      -> cmd("command", "-p", "read", name),
    "read"      -> cmd("builtin", "read", s"$name[0]"),
    "unset"     -> cmd("unset", name),
    "unset"     -> cmd("unset", "-v", "other", name),
    "export"    -> cmd("export", s"$name=5"),
    "export"    -> cmd("export", str"$name=$scriptPath"),
    "export"    -> cmd("export", str"$name+=$scriptPath"),
    "export"    -> cmd("command", "export", name),
    "getopts"   -> cmd("getopts", "ab:", name),
    "getopts"   -> cmd("command", "getopts", "ab:", name, "x"),
    "printf"    -> cmd("printf", "-v", name, "%s", "x"),
    "printf"    -> cmd("printf", s"-v$name", "%s", "x"),
    "readonly"  -> cmd("readonly", name),
    "declare"   -> cmd("declare", "-x", name),
    "typeset"   -> cmd("typeset", "+x", name),
    "local"     -> cmd("local", s"$name=1"),
    "mapfile"   -> cmd("mapfile", "-t", "-n", "5", name),
    "readarray" -> cmd("readarray", "-t", name),
    "let"       -> cmd("let", s"$name = 1"),
    "wait"      -> cmd("wait", "-p", name),
  )

  /** Commands that have the name in another place, and change no variable of that name. */
  private def harmless(name: String): List[Command[Str]] = List(
    cmd("read", "-p", name, "other"),
    cmd("read", s"-p$name", "other"),
    cmd("unset", "-f", name),
    cmd("getopts", name, "other"),
    cmd("printf", "%s", name),
    cmd("printf", "--", "-v", name),
    cmd("echo", "read", name),
    cmd("command", "-v", "read", name),
  )

  test(
    "SR-10: a builtin gets no name of a variable that only the running script knows, because Bash calculates with an index in it"
  ):
    val text = envVar[Str]("TEXT")
    for
      (command, call) <- List[(String, Command[Str])](
        "read"     -> cmd("read", text),
        "read"     -> cmd("read", "-r", str"n$text"),
        "read"     -> cmd("read", "-ra", text),
        "read"     -> cmd("read", str"a[$text]"),
        "read"     -> cmd("read", "a[text]"),
        "read"     -> cmd("read", allArgs),
        "unset"    -> cmd("unset", str"a[$text]"),
        "unset"    -> cmd("unset", "-v", text),
        "unset"    -> cmd("command", "unset", "a[text]"),
        "printf"   -> cmd("printf", "-v", str"a[$text]", "%s", "x"),
        "printf"   -> cmd("printf", str"-v$text", "%s", "x"),
        "wait"     -> cmd("wait", "-p", text),
        "mapfile"  -> cmd("mapfile", "-t", text),
        "declare"  -> cmd("declare", str"a[$text]=1"),
        "declare"  -> cmd("declare", str"a[x=$text]=1"),
        "local"    -> cmd("builtin", "local", str"a[$text]"),
        "readonly" -> cmd("readonly", text),
        "typeset"  -> cmd("typeset", text),
        "test"     -> cmd("test", "-v", str"a[$text]"),
        "["        -> cmd("[", "-v", text, "]"),
      )
    do
      check(
        posix(sh(call)),
        "script:main",
        withTooNew(command, UncheckedNumRead)*
      )(s"$command gets the name of a variable", "files(n) = value")
    for
      call <- List[Command[Str]](
        cmd("read", "-r", "other"),
        cmd("read", "-p", text, "other"),
        cmd("read", str"-p$text", "other"),
        cmd("test", "-n", text),
        cmd("unset", "a[0]"),
        cmd("unset", "-f", text),
        cmd("printf", "%s", text),
        cmd("printf", "-v", "a[12]", "%s", text),
        cmd("export", str"other=$text"),
        cmd("readonly", str"other=$text"),
        cmd("echo", str"a[$text]"),
      )
    do HostAssert.assertCompiles(posix(sh(call)))
    for
      (command, call) <- List[(String, Command[Str])](
        "test"    -> cmd("test", "-v", "other"),
        "mapfile" -> cmd("mapfile", "-t", "-n", text, "other"),
        "declare" -> cmd("declare", str"other=$text"),
        "declare" -> cmd("declare", str"other[1]+=$text"),
        "let"     -> cmd("let", "other=1"),
      )
    do fine(command, posix(sh(call)))

  test("SR-10: a builtin does not calculate with a text, nor read it as the items of an array"):
    val text  = envVar[Str]("TEXT")
    val calls = List[(String, Command[Str], String)](
      ("let", cmd("let", text), "let calculates"),
      ("let", cmd("let", str"n=$text"), "let calculates"),
      ("let", cmd("builtin", "let", str"n=$text"), "let calculates"),
      // The value of `k` or `n` is a text, and is calculated as well.
      ("let", cmd("let", "n=k"), "let calculates"),
      ("let", cmd("let", "n+=1"), "let calculates"),
      ("let", cmd("let", "n++"), "let calculates"),
      ("let", cmd("let", "n=1", "m=n"), "let calculates"),
      ("let", cmd("let", allArgs), "let calculates"),
      ("declare", cmd("declare", "-i", str"n=$text"), "declare -i calculates"),
      ("declare", cmd("declare", "-xi", "n"), "declare -i calculates"),
      ("typeset", cmd("typeset", "-i", "n"), "typeset -i calculates"),
      ("local", cmd("command", "local", "-i", "n"), "local -i calculates"),
      ("declare", cmd("declare", "-a", str"a=$text"), "declare -a reads a value"),
      ("local", cmd("local", "-xa", str"a=$text"), "local -a reads a value"),
      ("readonly", cmd("readonly", "-a", str"a=$text"), "readonly -a reads a value"),
      ("readonly", cmd("builtin", "readonly", "-a", "b", str"a=$text"), "readonly -a reads a value"),
    )
    for ((command, call, says), i) <- calls.zipWithIndex do
      withClue(i)(check(posix(sh(call)), "script:main", withTooNew(command, UncheckedNumRead)*)(
        says,
        "runs the commands in"
      ))
    check(posix(sh(cmd("declare", "-A", str"a=$text"))), "script:main", TargetBoundaryViolation, UncheckedNumRead)()
    for call <- List[Command[Str]](cmd("readonly", "-a", "a=(1 2)"), cmd("readonly", "-a", "a")) do
      HostAssert.assertCompiles(posix(sh(call)))

  test(
    "SR-10: a word that could be an option with the name of a variable is refused, where the shell looks for options"
  ):
    val x     = envVar[Str]("X")
    val y     = envVar[Str]("Y")
    val calls = List[(String, Command[Str], String)](
      ("test", cmd("test", x, y), "a condition"),
      ("[", cmd("[", x, y, "]"), "a condition"),
      ("test", cmd("test", "!", x, y), "a condition"),
      ("test", cmd("test", "-n", "a", "-a", x, y), "a condition"),
      ("test", cmd("test", str"-$x", y), "a condition"),
      ("test", cmd("command", "test", str"${x}v", str"a[$y]"), "a condition"),
      ("test", cmd("test", x, "a[k]"), "a condition"),
      ("test", cmd("test", allArgs), "a condition"),
      ("test", cmd("test", "-n", allArgs), "a condition"),
      ("printf", cmd("printf", x, y), "cmd(\"printf\", \"--\", ...)"),
      ("printf", cmd("printf", allArgs), "cmd(\"printf\", \"--\", ...)"),
      ("printf", cmd("printf", str"-$x", "a"), "cmd(\"printf\", \"--\", ...)"),
      ("printf", cmd("printf", "-v", "n", x, y), "cmd(\"printf\", \"--\", ...)"),
      ("wait", cmd("wait", x, y), "waitFor(job, ...)"),
      ("wait", cmd("wait", allArgs), "waitFor(job, ...)"),
    )
    for ((command, call, says), i) <- calls.zipWithIndex do
      withClue(i)(check(posix(sh(call)), "script:main", UncheckedNumRead)(
        s"$command gets a word that could turn out to be -",
        says
      ))
    // With -n, wait takes the option even without a job after it.
    check(posix(sh(cmd("wait", "-n", x))), "script:main", TargetBoundaryViolation, UncheckedNumRead)()
    for
      (call, i) <- List[Command[Str]](
        cmd("test", x),
        cmd("test", "-f", x),
        cmd("test", "!", "-f", x),
        cmd("test", "!", x),
        cmd("test", x, "=", y),
        cmd("test", x, "-eq", y),
        cmd("test", x, "-a", "-n", y),
        cmd("test", "-f", x, "-a", "-d", y),
        cmd("test", str"/$x", y),
        cmd("[", x, "!=", y, "]"),
        cmd("printf", x),
        cmd("printf", "--", x, y),
        cmd("printf", "%s", x, y),
        cmd("printf", "%s", allArgs),
        cmd("printf", str"%s$x", y),
        printf("%s", x, y),
        echo(x, y),
        cmd("wait", x),
        cmd("wait", "--", x, y),
      ).zipWithIndex
    do withClue(i)(HostAssert.assertCompiles(posix(sh(call))))
    HostAssert.assertCompiles(posix(when(x === y && nonEmpty(x) && isFile(arg[Path](1)))(sh(trueCmd))))

  test("PR-3: a plain command that not every shell of the target has is refused"):
    for
      (says, call) <- List[(String, Command[Str])](
        "set -o pipefail" -> cmd("set", "-o", "pipefail"),
        "set -o pipefail" -> cmd("set", "-euo", "pipefail"),
        "set -o pipefail" -> cmd("command", "set", "+o", "pipefail"),
        "local"           -> cmd("local", "x"),
        "declare"         -> cmd("declare", "-A", "x"),
        "typeset"         -> cmd("typeset", "x"),
        "mapfile"         -> cmd("mapfile", "-c", "n", "x"),
        "readarray"       -> cmd("readarray", "x"),
        "shopt"           -> cmd("shopt", "-s", "nullglob"),
        "test -v"         -> cmd("test", "-v", "x"),
        "[ -v"            -> cmd("[", "!", "-v", "x", "]"),
        "wait -n"         -> cmd("wait", "-n"),
      )
    do
      refused(sh(call), TargetBoundaryViolation)(s"$says is written for posix-2017")
      check(posix(sh(call)), "script:main", TargetBoundaryViolation)(s"$says is written for posix-2017")
    for call <- List(
        cmd("set", "-o", "noglob"),
        cmd("set", "--", "-o", "pipefail"),
        cmd("echo", "local"),
        cmd("wait"),
        cmd("test", "x", "=", "-v"),
        cmd("[", "x", "!=", "-v", "]"),
        cmd("test", "-v", "=", "x")
      )
    do
      HostAssert.assertCompiles(posix(sh(call)))

  test("AR-4, SR-10: a builtin does not change a variable of the function that it names"):
    for ((command, call), i) <- changing("n").zipWithIndex do
      withClue(i):
        refused({ val n = define("n", 1); sh(call); sh(echo(n + 1)) }, withTooNew(command, HygieneCollision)*)(
          s"$command would change \"n\" of the shell",
          "_f_n there",
          "envVar"
        )
    for (call, i) <- harmless("n").zipWithIndex do
      withClue(i)(accepted { setArgs(); val n = define("n", 1); sh(call); sh(echo(n + 1)) })
    refused({ val n = define("n", 1); sh(cmd("read", n.name)); sh(echo(n + 1)) }, HygieneCollision)()

  test("SR-10: a builtin in a function does not change a variable of the script or of another function"):
    for ((command, call), i) <- changing("n").zipWithIndex do
      withClue(i):
        val f = fn("f")(sh(call))
        check(
          posix { val n = define("n", 1); sh(f()); sh(echo(n + 1)) },
          "fn:f",
          withTooNew(command, DuplicateLocalVar)*
        )(
          s"$command would change the variable \"n\" of the script",
          "any text"
        )
        // The script defines no such variable.
        fine(command, posix { val m = define("m", 1); sh(f()); sh(echo(m + 1, envVar[Str]("n"))) }, "fn:f")
    for ((command, call), i) <- changing("_a_n").zipWithIndex do
      withClue(i):
        val a = fn("a") { val n = define("n", 1); sh(echo(n + 1)) }
        check(
          posix { sh(a()); sh(fn("f")(sh(call))()) },
          "fn:f",
          withTooNew(command, HygieneCollision)*
        )(command, "\"n\" of the function \"a\"")
        check(posix { sh(a()); sh(call) }, "script:main", withTooNew(command, HygieneCollision)*)(
          command,
          "\"n\" of the function \"a\""
        )

  test(
    "SR-10: a script does not change its numbers with any builtin, nor a text with one that emitsh has an operation for"
  ):
    for ((command, call), i) <- changing("n").zipWithIndex do
      withClue(i):
        check(
          posix { val n = define("n", 1); sh(call); sh(echo(n + 1)) },
          "script:main",
          withTooNew(command, DuplicateLocalVar)*
        )(
          s"$command would change the variable \"n\"",
          "envVar[Str](\"answer\")",
          "parseNum makes it a number"
        )
        val text = posix { val n = define("n", "x"); sh(call); sh(echo(n)) }
        if Set("read", "unset", "export")(command) then check(text, "script:main", DuplicateLocalVar)()
        else fine(command, text)
    for (call, i) <- harmless("n").zipWithIndex do
      withClue(i)(HostAssert.assertCompiles(posix { val n = define("n", 1); sh(call); sh(echo(n + 1)) }))
    // What the hint says works.
    HostAssert.assertCompiles(posix {
      sh(cmd("read", "-rs", "answer")); val a = define("a", envVar[Str]("answer")); sh(echo(a))
    })
    check(posix { define("REPLY", "x"); sh(cmd("read")) }, "script:main", DuplicateLocalVar)()

  private inline def generic[A <: Str](value: Expr[A])(using Builder[Posix2017, Capability]): Var[A] =
    define("n", value)
  private def abstractly[A <: Str](value: Expr[A])(using Builder[Posix2017, Capability]): Var[A] = define("n", value)

  test("SR-10: a number is known as one, whatever statement defines it"):
    val option = cmd("getopts", "ab", "n")
    for (body, i) <- List[Body](
        { define("n", 1); sh(option) },
        { define("n", argCount); sh(option) },
        { define("n", unsafeNonZero(argCount)); sh(option) },
        { define("n", parseNum(arg[Str](1)) orElse exit(1)); sh(option) },
        { defineLastStatus("n"); sh(option) },
        { background("n", trueCmd); sh(option) },
        forEach("n", 1, 2)(_ => sh(option)),
        when(yes) { define("n", 1); sh(option) },
        { sh(option); define("n", 1); () },
        { generic(argCount); sh(option) },
        // Nobody knows what A is here, and it can be Num.
        { abstractly(argCount); sh(option) },
      ).zipWithIndex
    do withClue(i)(check(posix(body), "script:main", DuplicateLocalVar)("getopts would change the variable \"n\""))
    for (body, i) <- List[Body](
        { define("n", "1"); sh(option) },
        { define("n", path("/")); sh(option) },
        { define("n", capture(pwd()) orElse exit(1)); sh(option) },
        { defineRead("n"); sh(option) },
        forEach("n", "a", "b")(_ => sh(option)),
        forEachFile("n", path("/"), glob("*"))(_ => sh(option)),
        { generic(scriptPath); sh(option) },
      ).zipWithIndex
    do withClue(i)(HostAssert.assertCompiles(posix(body)))

  test("SR-10: a text that a builtin can change stands in no arithmetic"):
    import scala.compiletime.testing.typeCheckErrors
    val used = List(
      typeCheckErrors("Target.Posix2017.script { val t = define(\"t\", \"x\"); emitsh.run(echo(t + 1)) }"),
      typeCheckErrors("Target.Posix2017.script { val t = define(\"t\", \"x\"); when(t > 1)(()) }"),
      typeCheckErrors("Target.Posix2017.script { val t = define(\"t\", \"x\"); exit(t) }"),
      typeCheckErrors("Target.Posix2017.script { val t = define(\"t\", \"x\"); shift(t) }"),
      typeCheckErrors("Target.Posix2017.script { val t = define(\"t\", \"x\"); val n = define(\"n\", 1); n := t }"),
    )
    for (errors, i) <- used.zipWithIndex do assert(errors.nonEmpty, i)
    val number = typeCheckErrors(
      "Target.Posix2017.script { val t = define(\"t\", 1); emitsh.run(echo(t + 1)); shift(t); val n = define(\"n\", 1); n := t; when(t > 1)(exit(t)) }"
    )
    assert(number == Nil)

  test("ES001: a def that calls itself more than once is refused as fast as one that does so once"):
    def twice: Fn0 = fn("a") { sh(twice()); sh(twice()) }
    def ping: Fn0  = fn("a") { sh(pong()); sh(pong()); sh(trueCmd) }
    def pong: Fn0  = fn("b") { sh(ping()); sh(ping()) }
    def last: Fn0  = fn("c") { sh(fn("b")(sh(trueCmd))()); sh(last() || last() || last()) }
    val started = System.nanoTime
    check(posix(sh(twice())), "fn:a", DuplicateFnName)("calls itself, and is made anew at every call", "lazy val")
    check(posix(sh(last())), "fn:c", DuplicateFnName)("made anew at every call")
    assert(HostAssert.assertFailsWith(posix(sh(ping())), DuplicateFnName).head.message.contains("made anew"))
    // Without a bound it would be 2 to the power of 50 functions.
    assert((System.nanoTime - started) / 1000000000 < 20)

  test("ES001: functions made anew that differ far down in a cycle of names are two functions"):
    def down(n: Int): Fn0  = fn("a") { sh(down2(n)()); sh(down2(n)()) }
    def down2(n: Int): Fn0 = fn("b")(if n == 0 then sh(echo("end")) else { sh(down(n - 1)()); sh(down(n - 1)()) })
    check(posix(sh(down(9)())), "fn:b", DuplicateFnName)("two different functions")

  test("ES006: a variable of a function has no name that the shell or other programs give a meaning"):
    for (body, name) <- List[(Body, String)](
        ({ define("PATH", "/bin"); () }, "PATH"),
        ({ define("IFS", ":"); () }, "IFS"),
        ({ define("LC_ALL", "C"); () }, "LC_ALL"),
        ({ define("http_proxy", "x"); () }, "http_proxy"),
        (forEach("LANG", "C")(_ => ()), "LANG"),
        (forEachFile("PATH", path("/"), glob("*"))(_ => ()), "PATH"),
        (when(yes) { defineRead("HOME"); () }, "HOME"),
      )
    do
      withClue(name):
        refused(body, HygieneCollision)(s"\"$name\" would be _f_$name in the shell", s"envVar[Str](\"$name\") := ...")
        HostAssert.assertCompiles(posix(body))
    accepted { envVar[Str]("PATH") := "/bin"; val v = define("path", "/bin"); sh(cmd("x").withEnv("PATH", v)) }

  test("AR-3: the name of a function in a word brings the function along"):
    val cleanup = fn("a")(sh(cmd("rm", "-rf", "/tmp/x")))
    for (body, i) <- List[Body](
        sh(cmd("trap", cleanup.name, "EXIT")),
        sh(cmd("trap", str"${cleanup.name} 1", "EXIT")),
        { define("x", cleanup.name); () },
        when(cleanup.name === "a")(()),
        sh(fn("b")(sh(cmd("trap", cleanup.name, "EXIT")))()),
      ).zipWithIndex
    do
      withClue(i):
        assert(HostAssert.assertCompiles(
          posix(body),
          CompileConfig(deadCodeElimination = Some(false))
        ).contains("a() {\n  rm -rf /tmp/x\n}"))
    assert(HostAssert.assertCompiles(posix(sh(cmd("trap", cleanup.name, "EXIT")))).endsWith("trap a EXIT\n"))
    // The text is the name of the shell, and no text of Scala, which would not bring the function.
    intercept[Exception](s"${cleanup.name}")

  test("ES001, ES021: the name of a function is a use of it"):
    val one = fn("a")(sh(echo("1")))
    val two = fn("a")(sh(echo("2")))
    check(posix { sh(one()); sh(cmd("trap", two.name, "EXIT")) }, "fn:a", DuplicateFnName)("two different functions")
    def user(f: Fn0) = fn("f")(sh(cmd("x", f.name)))
    def made         = fn("a")(sh(echo("1")))
    HostAssert.assertCompiles(posix { sh(user(made)()); sh(user(made)()) })
    check(posix { sh(user(one)()); sh(fn("f")(sh(cmd("x", "a")))()) }, "fn:f", DuplicateFnName)()
    val num = Target.Posix2017.shFn1[Num, Str]("num")(n => sh(echo(n + 1)))
    check(
      posix(sh(cmd("x", num.name))),
      "script:main",
      ExportedNumParam
    )("a command gets the name of \"num\"", "Take a Str")

  test("ES006: a program is found by its name however the word and the question are written"):
    val tool = fn("a")(sh(cmd("other")))
    for (call, i) <- List[AndOr[Str]](
        commandCheck(str"${"a"}"),
        cmd("command", "-v", "a"),
        cmd("command", "-v", "--", "a"),
        cmd("command", "-pv", "b", "a"),
        cmd("command", "-p", "-V", "a"),
        cmd("command", "command", "-v", "a"),
      ).zipWithIndex
    do withClue(i)(check(posix { sh(tool()); sh(call) }, "script:main", HygieneCollision)("the command \"a\""))
    HostAssert.assertCompiles(posix { sh(tool()); sh(cmd("command", "-p", "a")); sh(cmd("command", "--", "a")) })

  test("ES006: no Namespace makes the function that Bash calls for a command that it does not find"):
    given Namespace = Namespace("command_not_found")
    val f = Target.Posix2017.shFn0[Str]("handle")(sh(trueCmd))
    check(posix(sh(f())), "fn:command_not_found_handle", HygieneCollision)("for every command that it does not find")

  test("CR-4: every command that can use any variable, or the status before it, keeps the variables"):
    for name <- List("eval", ".", "source", "trap", "set") do
      withClue(name):
        def keeps(call: Command[Str]) =
          HostAssert.assertCompiles(posix { define("total", 1); sh(call) }).contains("total=1\n")
        assert(keeps(cmd(name, "x")) && keeps(cmd("command", name, "x")) &&
          keeps(cmd("env", str"${name.take(1)}${name.drop(1)}")))
        assert(!keeps(cmd("echo", s"$name-x")))
    for name <- List("exit", "return") do
      withClue(name):
        def keeps(call: Command[Str]) =
          HostAssert.assertCompiles(posix { define("total", 1); sh(call) }).contains("total=1\n")
        assert(keeps(cmd(name)) && keeps(cmd("command", name)) && keeps(cmd("builtin", name)) &&
          !keeps(cmd("echo", name)))
end FunctionChecksSuite
