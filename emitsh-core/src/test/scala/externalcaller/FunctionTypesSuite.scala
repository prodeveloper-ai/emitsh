package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

/** What Scala refuses in the definition and in the calls of shell functions. */
class FunctionTypesSuite extends AnyFunSuite, CompileChecks:
  val ok      = ext.silentCmd("true")
  val none    = Target.Posix2017.shFn0[Silent]("none")(emitsh.run(ok))
  val addOne  = Target.Posix2017.shFn1[Num, Str]("add_one")(n => emitsh.run(echo(n + 1)))
  val show    = Target.Posix2017.shFn1[Str, Str]("show")(t => emitsh.run(echo(t)))
  val here    = Target.Posix2017.shFn1[Path, Path]("here")(p => emitsh.run(cd(p) && pwd()))
  val three   = Target.Posix2017.shFn3[Str, Path, Num, Str]("three")((a, b, c) => emitsh.run(echo(a, b, c)))
  val many    = Target.Posix2017.shFnVarargs2[Path, Num, Str]("many")((p, n) => emitsh.run(cmd("x", p, n, allArgs)))
  val bashFn  = Target.Bash32.shFn0[Silent]("bash_fn")(emitsh.run(ok))
  val withTmp = Target.Posix2017.withCaps(Caps.mktemp).shFn0[Silent]("with_tmp")(emitsh.run(ok))

  test("AR-2: a function is called with arguments of the types of its parameters"):
    accepts("Target.Posix2017.script { emitsh.run(addOne(1)); emitsh.run(addOne(argCount)) }")
    accepts("""Target.Posix2017.script { emitsh.run(show("a")); emitsh.run(show(3)); emitsh.run(show(path("/"))) }""")
    accepts("""Target.Posix2017.script { emitsh.run(three("a", path("/"), 3)); emitsh.run(none()) }""")
    accepts(
      """Target.Posix2017.script { emitsh.run(many(path("/"), 3)); emitsh.run(many(path("/"), 3, "a", allArgs)) }"""
    )
    refuses("""Target.Posix2017.script { emitsh.run(here("/tmp")) }""")(
      "argument of type emitsh.Path here",
      "type String"
    )
    refuses("Target.Posix2017.script { emitsh.run(show(capture(pwd()))) }")(
      "argument of type emitsh.Str",
      "A capture goes to"
    )
    refuses("""Target.Posix2017.script { emitsh.run(many("/", 3)) }""")("argument of type emitsh.Path here")
    refuses("Target.Posix2017.script { emitsh.run(show()) }")("missing argument")
    refuses("""Target.Posix2017.script { emitsh.run(show("a", "b")) }""")("this value is of type (String, String)")
    refuses("Target.Posix2017.script { emitsh.run(show(allArgs)) }")("argument of type emitsh.Str here")

  test("AR-2: a function with its type written out, as recursion needs it, is called like any other"):
    accepts("""lazy val f: ShFn[Posix2017, Capability, AndMore[Tuple1[Str]], Str] =
      Target.Posix2017.shFnVarargs1[Str, Str]("f")(t => emitsh.run(f(t, allArgs)))""")
    accepts("""lazy val f: ShFn[Posix2017, Capability, AndMore[(Path, Num)], Str] =
      Target.Posix2017.shFnVarargs2[Path, Num, Str]("f")((p, n) => emitsh.run(f(p, n + 1, "x")))""")
    accepts("""lazy val f: ShFn[Posix2017, Capability, AndMore[Unit], Str] =
      Target.Posix2017.shFnVarargs[Str]("f")(emitsh.run(f(allArgs)))""")
    accepts("""lazy val f: ShFn[Posix2017, Capability, (Str, Path, Num), Str] =
      Target.Posix2017.shFn3[Str, Path, Num, Str]("f")((a, b, c) => emitsh.run(f(a, b, c)))""")

  test("SR-10: a text does not get into a parameter that is a number"):
    val reason = "The function takes an argument of type emitsh.Num here"
    refuses("""Target.Posix2017.script { emitsh.run(addOne("1")) }""")(reason, "parseNum(text) orElse exit(1)")
    refuses("Target.Posix2017.script { emitsh.run(addOne(arg[Str](1))) }")(reason)
    refuses("""Target.Posix2017.script { emitsh.run(addOne(envVar[Str]("N"))) }""")(reason)
    refuses("""Target.Posix2017.script { emitsh.run(addOne(capture(addOne(1)))) }""")(reason)
    refuses("""Target.Posix2017.script { emitsh.run(many(path("/"), arg[Str](1))) }""")(reason)
    accepts("""Target.Posix2017.script {
      val n = define("n", parseNum(capture(addOne(1))) orElse exit(1))
      emitsh.run(addOne(n))
    }""")

  test("SR-10: what a function prints is no number, and neither is a parameter for any text"):
    refuses("""Target.Posix2017.shFn0[Num]("f")(())""")("shFn0[Num] is refused", "parseNum")
    refuses("""Target.Posix2017.shFn1[Str, Num]("f")(_ => ())""")("shFn1[Num] is refused")
    refuses("""Target.Posix2017.shFnVarargs[Num]("f")(())""")("shFnVarargs[Num] is refused")
    refuses("""Target.Posix2017.shFn0("f")(())""")("the type is missing")
    refuses("""Target.Posix2017.shFn1[Str, Str]("f")(t => emitsh.run(echo(argCount + t)))""")("Required: emitsh.NumArg")
    accepts("""Target.Posix2017.shFn1[Num, Str]("f")(t => emitsh.run(echo(argCount + t)))""")

  test("AR-2: a parameter has one known type"):
    refuses("""def f[A <: Str] = Target.Posix2017.shFn1[A, Str]("f")(_ => ())""")(
      "a parameter of type A in shFn1",
      "inline def"
    )
    refuses("""Target.Posix2017.shFn1[Num | Path, Str]("f")(_ => ())""")("it is a union of types")
    refuses("""Target.Posix2017.shFn1[Silent, Str]("f")(_ => ())""")("Silent is said of a command")
    refuses("""Target.Posix2017.shFnVarargs1[Nothing, Str]("f")(_ => ())""")("it is Nothing")
    accepts("""inline def f[A <: Str] = Target.Posix2017.shFn1[A, Str]("f")(_ => ()); f[GitSha]""")

  test("AR-2: a parameter cannot be assigned"):
    refuses("""Target.Posix2017.shFn1[Str, Str]("f")(t => t := "x")""")("value := is not a member")

  test("AR-2: a call is a command with the type of what the function prints"):
    accepts("""Target.Posix2017.script { val c: Capture[Path] = capture(here(path("/"))) }""")
    accepts("""Target.Posix2017.script { val c: AndOr[Path] = none() && here(path("/")) }""")
    accepts("""Target.Posix2017.script { val c: Pipeline[Str] = here(path("/")) | show("x") }""")
    accepts("""Target.Posix2017.script { val c: SilencedCmd = here(path("/")).redirectStdout(path("x")) }""")
    refuses("""Target.Posix2017.script { val c: Capture[Path] = capture(show("/")) }""")(
      "Required: emitsh.AndOr[emitsh.Path]"
    )
    refuses("""Target.Posix2017.script { emitsh.run(none().withEnv("A", "b")) }""")("value withEnv is not a member")

  test("PR-3, PR-4: a function for POSIX is used in Bash, and not the other way round"):
    accepts("Target.Bash32.script { emitsh.run(none()) }")
    accepts("Target.Bash32.library(none, bashFn)")
    accepts("""Target.Bash32.shFn0[Silent]("f")(emitsh.run(none()))""")
    refuses("Target.Posix2017.script { emitsh.run(bashFn()) }")("requires target emitsh.Bash32")
    refuses("""Target.Posix2017.shFn0[Silent]("f")(emitsh.run(bashFn()))""")("requires target emitsh.Bash32")
    refuses("Target.Posix2017.library(bashFn)")("Required: emitsh.ShFn[emitsh.Posix2017")
    refuses("Target.Posix2017.script(()).withExtraFns(bashFn)")("Required: emitsh.ShFn[emitsh.Posix2017")
    accepts("Target.Bash32.script(()).withExtraFns(bashFn, none)")

  test("PR-5: a function that needs a capability is used only where the target declares it"):
    refuses("Target.Posix2017.script { emitsh.run(withTmp()) }")(
      "with capabilities emitsh.Mktemp",
      "opt in with withCaps"
    )
    refuses("Target.Posix2017.library(withTmp)")("Required: emitsh.ShFn[emitsh.Posix2017, emitsh.Capability")
    refuses("Target.Posix2017.script(()).withExtraFns(withTmp)")(
      "Required: emitsh.ShFn[emitsh.Posix2017, emitsh.Capability"
    )
    refuses("val f: ShFn[Posix2017, Capability, Unit, Silent] = withTmp")("Required: emitsh.ShFn")
    accepts("val f: ShFn[Bash32, Mktemp & Timeout, Unit, Str] = withTmp")
    accepts("Target.Posix2017.withCaps(Caps.mktemp).script { emitsh.run(withTmp()); emitsh.run(none()) }")
    accepts("Target.Posix2017.withCaps(Caps.mktemp).library(withTmp, none)")

  test("AR-2, SR-10: a library does not export a function that takes a number"):
    val reason = "a library cannot export a function with a Num parameter"
    refuses("Target.Posix2017.library(addOne)")(reason, "parseNum(text) orElse returnCode(2)")
    refuses("Target.Posix2017.library(none, three)")(reason)
    refuses("Target.Posix2017.library(many)")(reason)
    accepts("Target.Posix2017.library(none, show, here)")
    accepts("Target.Posix2017.script(()).withExtraFns(addOne)")

  test("a function is not defined inside a script, a block or another function"):
    val reason = "neither can a shell function"
    refuses("""Target.Posix2017.script { val f = Target.Posix2017.shFn0[Str]("f")(()) }""")(reason, "Define it outside")
    refuses("""Target.Posix2017.shFn0[Str]("g") { val f = Target.Posix2017.shFn0[Str]("f")(()) }""")(reason)
    refuses("""Target.Posix2017.shFn1[Str, Str]("g") { t => val f = Target.Posix2017.script(()) }""")(reason)
    refuses("""def f(using Builder[Posix2017, Capability]) = Target.Bash32.shFn0[Str]("f")(())""")(reason)
    accepts(
      """object lib { val f = Target.Posix2017.shFn0[Str]("f")(()); lazy val s = Target.Posix2017.script(emitsh.run(f())) }"""
    )

  test("a function is called only where statements are written"):
    refuses("emitsh.run(none())")("requires target")
    refuses("val c = none()")("requires target")

  test("SR-5: a function does not take the name of a command that emitsh writes"):
    refuses("""Target.Posix2017.shFn0[Str]("cd")(())""")(
      "\"cd\" cannot be a shell function name",
      "a command that emitsh writes"
    )
    refuses("""Target.Posix2017.shFn0[Str]("printf")(())""")("would run in its place")
    refuses("""Target.Posix2017.shFn1[Str, Str]("dirname")(_ => ())""")("a command that emitsh writes")
    refuses("""Target.Posix2017.shFn2[Str, Str, Str]("basename")((_, _) => ())""")("a command that emitsh writes")
    refuses("""Target.Posix2017.shFn3[Str, Str, Str, Str]("mktemp")((_, _, _) => ())""")("a command that emitsh writes")
    refuses("""Target.Posix2017.shFnVarargs[Str]("command")(())""")("a command that emitsh writes")
    refuses("""Target.Posix2017.shFnVarargs1[Str, Str]("pwd")(_ => ())""")("a command that emitsh writes")
    refuses("""Target.Posix2017.shFnVarargs2[Str, Str, Str]("read")((_, _) => ())""")("a command that emitsh writes")
    refuses("""Target.Posix2017.shFn0[Str]("wait")(())""")("a command that emitsh writes")
    refuses("""Target.Posix2017.shFn0[Str]("true")(())""")("a command that emitsh writes")
    refuses("""Target.Posix2017.shFn0[Str]("rm")(())""")("a command that emitsh writes")
    refuses("Target.Posix2017.shFn0[Str](\"exit\")(())")("a special builtin")
    refuses("""Target.Posix2017.shFn0[Str]("command_not_found_handle")(())""")(
      "Bash calls for every command that it does not find"
    )
    accepts("""Target.Posix2017.shFn0[Str]("cd_there")(())""")

  test("AR-5: a namespace stands before the name, and only where it is given"):
    object lib:
      given Namespace = Namespace("git")
      val fetch = Target.Posix2017.shFn0[Str]("fetch")(())
    val shell = EmitSh.compile(Target.Posix2017.script { emitsh.run(lib.fetch()); emitsh.run(none()) })
    assert(shell.exists(text => text.endsWith("git_fetch\nnone\n")), shell)
    refuses("""Namespace("a b")""")("is not a valid namespace")
    refuses("""Namespace("emitsh")""")("reserved for code that emitsh generates")

  test("a null in the place of a Builder fails at the call"):
    intercept[NullPointerException](withTmp()(using null))
end FunctionTypesSuite
