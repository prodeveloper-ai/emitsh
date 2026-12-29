package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

/** What Scala refuses about functions that emitsh has not written, and about raw code. */
class InteropTypesSuite extends AnyFunSuite, CompileChecks:
  val ok         = ext.silentCmd("true")
  val own        = Target.Posix2017.shFn0[Silent]("own")(emitsh.run(ok))
  val none       = Target.Posix2017.externShFn0[Silent]("none")
  val show       = Target.Posix2017.externShFn1[Str, Str]("show")
  val addOne     = Target.Posix2017.externShFn1[Num, Str]("add_one")
  val here       = Target.Posix2017.externShFn2[Path, Num, Path]("here")
  val three      = Target.Posix2017.externShFn3[Str, Path, Num, Str]("three")
  val many       = Target.Posix2017.externShFnVarargs[Str]("many")
  val ofBash     = Target.Bash32.externShFn0[Silent]("of_bash")
  val withMktemp = Target.Posix2017.withCaps(Caps.mktemp).externShFn0[Silent]("with_mktemp")

  test("IR-2: no library exports a function that emitsh has not written"):
    accepts("Target.Posix2017.library(own)")
    refuses("Target.Posix2017.library(none)")(": emitsh.ExternShFn[emitsh.Posix2017", "Required: emitsh.ShFn")
    refuses("Target.Posix2017.library(own, none)")(": emitsh.ExternShFn[emitsh.Posix2017", "Required: emitsh.ShFn")
    refuses("val f: ShFn[Posix2017, Capability, Unit, Silent] = none")("Required: emitsh.ShFn")
    accepts("""Target.Posix2017.script(unsafeRawSh("own", own))""")
    refuses("""Target.Posix2017.script(unsafeRawSh("none", none))""")("Required: emitsh.ShFn")

  test("IR-2: a function from outside needs the target and the capabilities that it was declared with"):
    accepts("Target.Bash32.script(emitsh.run(none()))")
    accepts("val f: ExternShFn[Bash32, Mktemp, Unit, Silent] = none")
    refuses("val f: ExternShFn[Posix2017, Capability, Unit, Silent] = ofBash")("Required: emitsh.ExternShFn")
    refuses("val f: ExternShFn[Posix2017, Capability, Unit, Silent] = withMktemp")("Required: emitsh.ExternShFn")
    accepts("Target.Bash32.script(emitsh.run(ofBash()))")
    refuses("Target.Posix2017.script(emitsh.run(ofBash()))")("requires target emitsh.Bash32")
    accepts("Target.Posix2017.withCaps(Caps.mktemp).script(emitsh.run(withMktemp()))")
    refuses("Target.Posix2017.script(emitsh.run(withMktemp()))")("with capabilities emitsh.Mktemp")
    refuses("""Target.Posix2017.shFn0[Silent]("f")(emitsh.run(ofBash()))""")("requires target emitsh.Bash32")

  test("IR-2: a function from outside is called with arguments of the types that it declares"):
    accepts("""Target.Posix2017.script { emitsh.run(show("a")); emitsh.run(show(3)); emitsh.run(addOne(argCount)) }""")
    accepts("""Target.Posix2017.script { emitsh.run(here(path("/"), 1)); emitsh.run(three("a", path("/"), 3)) }""")
    accepts("""Target.Posix2017.script { emitsh.run(many()); emitsh.run(many("a", path("/"), 3, allArgs)) }""")
    refuses("""Target.Posix2017.script(emitsh.run(addOne("1")))""")("argument of type emitsh.Num here")
    refuses("""Target.Posix2017.script(emitsh.run(here("/", 1)))""")("argument of type emitsh.Path here")
    refuses("Target.Posix2017.script(emitsh.run(show(capture(pwd()))))")("argument of type emitsh.Str")
    refuses("Target.Posix2017.script(emitsh.run(show(allArgs)))")("argument of type emitsh.Str here")
    refuses("Target.Posix2017.script(emitsh.run(show()))")("missing argument")

  test("IR-2: what such a function prints has one known type, and is no number"):
    refuses("""Target.Posix2017.externShFn0[Num]("f")""")("externShFn0[Num] is refused", "parseNum")
    refuses("""Target.Posix2017.externShFn1[Str, Num]("f")""")("externShFn1[Num] is refused")
    refuses("""Target.Posix2017.externShFn2[Str, Str, Num]("f")""")("externShFn2[Num] is refused")
    refuses("""Target.Posix2017.externShFn3[Str, Str, Str, Num]("f")""")("externShFn3[Num] is refused")
    refuses("""Target.Posix2017.externShFnVarargs[Num]("f")""")("externShFnVarargs[Num] is refused")
    refuses("""Target.Posix2017.externShFn0("f")""")("the type is missing")
    accepts(
      """Target.Posix2017.script { val p: Var[Path] = define("p", capture(here(path("/"), 1)) orElse exit(1)) }"""
    )
    refuses("""Target.Posix2017.script { val p: Var[Path] = define("p", capture(show("1")) orElse exit(1)) }""")("Path")

  test("SR-5: the name of a function from outside is one that a shell takes, and no command that emitsh writes"):
    accepts("""Target.Posix2017.externShFn0[Str]("log_info2")""")
    refuses("""Target.Posix2017.externShFn0[Str]("log-info")""")("log-info")
    refuses("""Target.Posix2017.externShFn0[Str]("2log")""")("2log")
    refuses("""Target.Posix2017.externShFn0[Str]("")""")("name")
    refuses("""Target.Posix2017.externShFn0[Str]("done")""")("reserved word")
    refuses("""Target.Posix2017.externShFn0[Str]("_emitsh_x")""")("_emitsh_")
    refuses("""Target.Posix2017.externShFn0[Str]("printf")""")("printf")
    refuses("""def f(name: String) = Target.Posix2017.externShFn0[Str](name)""")("literal")

  test("IR-3: raw code stands inside a script, and is no command"):
    accepts("""Target.Posix2017.script(unsafeRawSh("umask 077"))""")
    refuses("""unsafeRawSh("umask 077")""")("block")
    refuses("""Target.Posix2017.script(emitsh.run(unsafeRawSh("ls")))""")("Required: emitsh.AndOr")
    accepts("""Target.Posix2017.script(source(path("./a.sh")))""")
    refuses("""source(path("./a.sh"))""")("block")
    refuses("""Target.Posix2017.script(source("./a.sh"))""")("Required: emitsh.Expr[emitsh.Path]")

  test("IR-3: a raw expression says what it gives"):
    accepts("""val a: Expr[Path] = unsafeRawExpr[Path]("~root")""")
    accepts("""Target.Posix2017.script(emitsh.run(echo(unsafeRawExpr[Num]("3") + 1)))""")
    accepts("""inline def raw[A <: Str](text: String): Expr[A] = unsafeRawExpr[A](text); raw[GitSha]("a")""")
    refuses("""val a: Expr[Num] = unsafeRawExpr("a")""")("unsafeRawExpr[Str](...)")
    refuses("""unsafeRawExpr[Nothing]("a")""")("unsafeRawExpr[Nothing] is refused")
    refuses("""unsafeRawExpr[Silent]("a")""")("Silent is said of a command")
    refuses("""def raw[A <: Str](text: String): Expr[A] = unsafeRawExpr[A](text)""")("inline def")
    refuses("""val n: Expr[Num] = unsafeRawExpr[Str]("a")""")("Num")
