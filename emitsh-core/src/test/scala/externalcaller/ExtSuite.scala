package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

final class Branch extends Str
trait Flavoured[A] extends Str
trait GnuTimeout extends Timeout
trait MyMktemp extends Mktemp

/** Types as a library declares them. An opaque type is transparent inside the object that defines it. */
object Declared:
  opaque type Tag <: Str               = Str
  opaque type ShaTag <: Str            = GitSha
  opaque type FakeNumber <: Str        = Num
  opaque type FakeSilent[X] <: Str     = Silent
  opaque type FakeMktemp <: Capability = Mktemp
  type Alias                           = GitSha
  type NumberAlias                     = Num

trait Holder:
  type Member <: Str
  type Utility <: Capability

/** The factories for libraries: AR-6 and the declaration part of FR-29. */
class ExtSuite extends AnyFunSuite, CompileChecks:
  test("AR-6: typedLit makes a value of a library's own type"):
    accepts("""ext.typedLit[GitSha]("x")""")
    accepts("""ext.typedLit[Branch]("x")""")
    accepts("""ext.typedLit[Flavoured[Int]]("x")""")
    accepts("""ext.typedLit[Declared.Alias]("x")""")
    accepts("""ext.typedLit[Declared.Tag]("x")""")
    accepts("""ext.typedLit[Declared.ShaTag]("x")""")

  test("AR-6: typedLit does not make a value of emitsh's own types"):
    refuses("""ext.typedLit[Str]("x")""")("typedLit[Str] is refused: Str is any text", "trait GitSha extends Str")
    refuses("""ext.typedLit[Num]("x")""")("typedLit[Num] is refused: Num, Path and Silent carry guarantees")
    refuses("""ext.typedLit[Path]("x")""")("typedLit[Path] is refused: Num, Path and Silent carry guarantees")
    refuses("""ext.typedLit[Silent]("x")""")("typedLit[Silent] is refused: Num, Path and Silent carry guarantees")

  test("AR-6: typedLit is not deceived by another name for a type of emitsh"):
    refuses("""ext.typedLit[Declared.NumberAlias]("x")""")("carry guarantees")
    refuses("""ext.typedLit[Declared.FakeNumber]("x")""")("carry guarantees")
    refuses("""ext.typedLit[Declared.FakeSilent[Int]]("x")""")("carry guarantees")
    refuses("""object o { opaque type T <: Str = Num; val n: Expr[Num] = ext.typedLit[T]("x") }""")("carry guarantees")

  test("AR-6: typedLit takes one concrete type"):
    refuses("""def forge[X <: Str](s: String): Expr[X] = ext.typedLit[X](s)""")(
      "typedLit[X] is refused: it is an abstract type"
    )
    refuses("""def forge(h: Holder): Expr[h.Member] = ext.typedLit[h.Member]("x")""")("it is an abstract type")
    refuses("""ext.typedLit[GitSha | Branch]("x")""")("it is a union of types")
    refuses("""ext.typedLit[GitSha & Flavoured[Int]]("x")""")("it is an intersection of types")
    refuses("""ext.typedLit("x")""")("the type is missing, or it is Nothing")
    refuses("""ext.typedLit[Any]("x")""")("Any does not conform to")

  test("AR-6: an opaque type over Str is refused inside the scope that defines it, and nowhere else"):
    refuses("""object o { opaque type Tag <: Str = Str; val t = ext.typedLit[Tag]("x") }""")(
      "is refused: Str is any text"
    )
    accepts("""object o { opaque type Tag <: Str = Str }; val t = ext.typedLit[o.Tag]("x")""")

  test("AR-6: typedLit takes no type of one value, which could also be a value of another type"):
    refuses("""def forge(x: GitSha): Expr[x.type] = ext.typedLit[x.type]("x")""")("it is the type of a single value")
    refuses("""object o { val x: GitSha & Num = null; val n: Expr[Num] = ext.typedLit[x.type]("x") }""")(
      "it is the type of a single value"
    )
    refuses("""trait Self extends Str { def forge: Expr[this.type] = ext.typedLit[this.type]("x") }""")(
      "it is the type of a single value"
    )
    refuses("""object o { val x: GitSha = null; type T = x.type; ext.typedLit[T]("x") }""")(
      "it is the type of a single value"
    )
    refuses("""object o { val x: GitSha = null; opaque type T <: Str = x.type }; ext.typedLit[o.T]("x")""")(
      "it is the type of a single value"
    )
    refuses("""def forge(x: GitSha) = ext.typedLit[x.type { type Q = Int }]("x")""")("it is the type of a single value")

  test("AR-6: typedCmd wants the type of the output, and does not take a missing one for a silent command"):
    accepts("""val c: Command[GitSha] = ext.typedCmd[GitSha]("git", "rev-parse", "HEAD")""")
    refuses("""ext.typedCmd("git", "rev-parse", "HEAD")""")(
      "the type is missing, or it is Nothing",
      "typedCmd[Str](...) for any text"
    )
    refuses("""ext.typedCmd(file)""")("the type is missing, or it is Nothing", "typedCmd[Str](...) for any text")
    refuses("""val c: AndOr[Path] = ext.typedCmd("ls") && ext.typedCmd[Path]("pwd")""")(
      "typedCmd[Nothing] is refused: the type is missing"
    )

  test("FR-29: a library declares a capability of its own"):
    val timeout =
      ext.declareCapability[Timeout]("timeout", startupCheck = Some(ext.silentCmd("timeout", "--version").discardAll))
    assert(timeout.ids == Vector("timeout"))
    assert(Target.Posix2017.withCaps(timeout & Caps.mktemp).script(()).capIds == Vector("mktemp", "timeout"))
    accepts("""val c: CapSpec[Timeout] = ext.declareCapability("timeout")""")
    accepts("""ext.declareCapability[GnuTimeout]("gnu-timeout")""")

  test("FR-29: a capability of emitsh cannot be declared again"):
    refuses("""ext.declareCapability[Capability]("x")""")(
      "declareCapability[Capability] is refused: Capability alone names no utility"
    )
    refuses("""ext.declareCapability[Mktemp]("x")""")(
      "declareCapability[Mktemp] is refused: Mktemp belongs to emitsh",
      "Caps.mktemp"
    )
    refuses("""ext.declareCapability[MyMktemp]("x")""")("Mktemp belongs to emitsh")
    refuses("""ext.declareCapability[Declared.FakeMktemp]("x")""")("Mktemp belongs to emitsh")

  test("FR-29: a declaration names one concrete capability"):
    refuses("""def forge[C <: Capability]: CapSpec[C] = ext.declareCapability[C]("x")""")("it is an abstract type")
    refuses("""def forge(h: Holder) = ext.declareCapability[h.Utility]("x")""")("it is an abstract type")
    refuses("""ext.declareCapability[Timeout & GnuTimeout & MyCap]("x")""")("it is an intersection of types")
    refuses("""ext.declareCapability("x")""")("Capability alone names no utility")
    refuses("""ext.declareCapability[Nothing]("x")""")("the type is missing, or it is Nothing")

  test("FR-29: a declaration takes no type of one value"):
    refuses("""def forge(x: Timeout): CapSpec[x.type] = ext.declareCapability[x.type]("x")""")(
      "it is the type of a single value"
    )
    refuses("""object o { val x: Timeout & Mktemp = null; val c = ext.declareCapability[x.type]("x") }""")(
      "it is the type of a single value"
    )
    refuses("""trait Self extends Capability { def forge = ext.declareCapability[this.type]("x") }""")(
      "it is the type of a single value"
    )

  test("FR-29: the id of a capability of emitsh is taken"):
    refuses("""ext.declareCapability[Timeout]("mktemp")""")("\"mktemp\" is a capability of emitsh", "Caps.mktemp")
    accepts("""ext.declareCapability[Timeout]("mktemp2")""")

  test("FR-29: the id fits the header of the script"):
    accepts("""ext.declareCapability[Timeout]("timeout")""")
    refuses("""ext.declareCapability[Timeout]("Time Out")""")("\"Time Out\" is not a valid capability id")
    refuses("""ext.declareCapability[Timeout]("a,b")""")("\"a,b\" is not a valid capability id")
    refuses("""ext.declareCapability[Timeout]("")""")("is not a valid capability id")

trait MyCap extends Capability
