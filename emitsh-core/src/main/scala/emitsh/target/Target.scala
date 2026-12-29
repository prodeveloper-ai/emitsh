package emitsh.target

import scala.annotation.implicitNotFound
import scala.util.NotGiven
import emitsh.ast.{Library, ScopeId, Script}
import emitsh.dsl.{AndMore, Builder, ExternShFn, Namespace, ShFn}
import emitsh.macros.{Checked, IdentMacro, TypeMacro}
import emitsh.types.{ParamRef, Str}

/** Where a script must run: a shell, and the capabilities its host must have. Every script starts from
  * one, so none has a target by accident (PR-1).
  */
final class Target[T <: ShellTarget, C <: Capability] private[emitsh] (
    val targetId: TargetId,
    val caps: CapSpec[C],
):
  /** The same shell, on hosts that also have `extra`. */
  def withCaps[C2 <: Capability](extra: CapSpec[C2]): Target[T, C & C2] =
    new Target[T, C & C2](targetId, caps & extra)

  /** A standalone script. `body` can use what this target and its capabilities provide, nothing more.
    *
    * It cannot be written inside another script: its body would also see the Builder around it, and an
    * operation that this target refuses would go to the outer script in silence.
    */
  def script(using Outermost)(body: Builder[T, C] ?=> Unit): Script[T, C] =
    val root = ScopeId.fresh()
    new Script(targetId, caps, root, new Builder[T, C](targetId, caps, root, root, None).complete(body))

  /** A file of functions for other shell scripts. They must fit this target and its capabilities. */
  inline def library(inline exports: ShFn[T, C, ?, ?]*): Library[T, C] =
    checkedLibrary(TypeMacro.checkLibraryExports[T, C](exports))

  /** What [[library]] expands to in the caller's code; only its check can make `exports`. */
  def checkedLibrary(exports: Checked[TypeMacro.LibraryExports, Seq[ShFn[T, C, ?, ?]]]): Library[T, C] =
    new Library(targetId, caps, exports.proven.map(_.fnDef).toList)

  // A function takes the types of its parameters, and then the type of what it prints. The parameters are $1, $2 and $3, and the body
  // gets them as values. In the body `arg(1)`, `argCount` and `allArgs` are the arguments of the function and not those of the script.

  /** A shell function without parameters: `Target.Posix2017.shFn0[Path]("here")(run(pwd()))`. */
  inline def shFn0[Out <: Str](inline name: String)(using
      Outermost,
      Namespace
  )(
      body: Builder[T, C] ?=> Unit
  ): ShFn[T, C, Unit, Out] =
    checkedShFn0(IdentMacro.checkFnName[T](name), TypeMacro.checkClaimable[Out]("shFn0"))(body)

  /** A shell function with one parameter:
    * {{{
    *   val resolveDir = Target.Posix2017.shFn1[Path, Path]("resolve_dir"): file =>
    *     val dir = define("dir", capture(dirname(file)) orElse returnCode(1))
    *     run(cd(dir) && pwd())
    * }}}
    */
  inline def shFn1[A <: Str, Out <: Str](inline name: String)(using
      Outermost,
      Namespace
  )(
      body: Builder[T, C] ?=> ParamRef[A] => Unit
  ): ShFn[T, C, Tuple1[A], Out] =
    checkedShFn1(
      IdentMacro.checkFnName[T](name),
      TypeMacro.checkParam[A]("shFn1"),
      TypeMacro.checkClaimable[Out]("shFn1"),
    )(body)

  /** A shell function with two parameters. */
  inline def shFn2[A1 <: Str, A2 <: Str, Out <: Str](inline name: String)(using
      Outermost,
      Namespace
  )(
      body: Builder[T, C] ?=> (ParamRef[A1], ParamRef[A2]) => Unit
  ): ShFn[T, C, (A1, A2), Out] =
    checkedShFn2(
      IdentMacro.checkFnName[T](name),
      TypeMacro.checkParam[A1]("shFn2"),
      TypeMacro.checkParam[A2]("shFn2"),
      TypeMacro.checkClaimable[Out]("shFn2"),
    )(body)

  /** A shell function with three parameters. */
  inline def shFn3[A1 <: Str, A2 <: Str, A3 <: Str, Out <: Str](inline name: String)(using
      Outermost,
      Namespace
  )(
      body: Builder[T, C] ?=> (ParamRef[A1], ParamRef[A2], ParamRef[A3]) => Unit
  ): ShFn[T, C, (A1, A2, A3), Out] =
    checkedShFn3(
      IdentMacro.checkFnName[T](name),
      TypeMacro.checkParam[A1]("shFn3"),
      TypeMacro.checkParam[A2]("shFn3"),
      TypeMacro.checkParam[A3]("shFn3"),
      TypeMacro.checkClaimable[Out]("shFn3"),
    )(body)

  /** A shell function that takes any number of texts, which are `allArgs` in the body. */
  inline def shFnVarargs[Out <: Str](inline name: String)(using
      Outermost,
      Namespace
  )(
      body: Builder[T, C] ?=> Unit
  ): ShFn[T, C, AndMore[Unit], Out] =
    checkedShFnVarargs(IdentMacro.checkFnName[T](name), TypeMacro.checkClaimable[Out]("shFnVarargs"))(body)

  /** A shell function with one parameter and any number of texts after it. `allArgs` holds only those texts. */
  inline def shFnVarargs1[A <: Str, Out <: Str](inline name: String)(using
      Outermost,
      Namespace
  )(
      body: Builder[T, C] ?=> ParamRef[A] => Unit
  ): ShFn[T, C, AndMore[Tuple1[A]], Out] =
    checkedShFnVarargs1(
      IdentMacro.checkFnName[T](name),
      TypeMacro.checkParam[A]("shFnVarargs1"),
      TypeMacro.checkClaimable[Out]("shFnVarargs1"),
    )(body)

  /** A shell function with two parameters and any number of texts after them. `allArgs` holds only those texts. */
  inline def shFnVarargs2[A1 <: Str, A2 <: Str, Out <: Str](inline name: String)(using
      Outermost,
      Namespace
  )(
      body: Builder[T, C] ?=> (ParamRef[A1], ParamRef[A2]) => Unit
  ): ShFn[T, C, AndMore[(A1, A2)], Out] =
    checkedShFnVarargs2(
      IdentMacro.checkFnName[T](name),
      TypeMacro.checkParam[A1]("shFnVarargs2"),
      TypeMacro.checkParam[A2]("shFnVarargs2"),
      TypeMacro.checkClaimable[Out]("shFnVarargs2"),
    )(body)

  // Functions of other shell code. Their names have no Namespace, because that code has chosen them.

  /** A function without parameters that emitsh has not written, and what its author says that it prints. See [[ExternShFn]]. */
  inline def externShFn0[Out <: Str](inline name: String): ExternShFn[T, C, Unit, Out] =
    checkedExternShFn0(IdentMacro.checkFnName[T](name), TypeMacro.checkClaimable[Out]("externShFn0"))

  /** The same with one parameter: `Target.Posix2017.externShFn1[Str, Silent]("log_info")`. */
  inline def externShFn1[A <: Str, Out <: Str](inline name: String): ExternShFn[T, C, Tuple1[A], Out] =
    checkedExternShFn1(
      IdentMacro.checkFnName[T](name),
      TypeMacro.checkParam[A]("externShFn1"),
      TypeMacro.checkClaimable[Out]("externShFn1"),
    )

  /** The same with two parameters. */
  inline def externShFn2[A1 <: Str, A2 <: Str, Out <: Str](inline name: String): ExternShFn[T, C, (A1, A2), Out] =
    checkedExternShFn2(
      IdentMacro.checkFnName[T](name),
      TypeMacro.checkParam[A1]("externShFn2"),
      TypeMacro.checkParam[A2]("externShFn2"),
      TypeMacro.checkClaimable[Out]("externShFn2"),
    )

  /** The same with three parameters. */
  inline def externShFn3[A1 <: Str, A2 <: Str, A3 <: Str, Out <: Str](
      inline name: String
  ): ExternShFn[T, C, (A1, A2, A3), Out] =
    checkedExternShFn3(
      IdentMacro.checkFnName[T](name),
      TypeMacro.checkParam[A1]("externShFn3"),
      TypeMacro.checkParam[A2]("externShFn3"),
      TypeMacro.checkParam[A3]("externShFn3"),
      TypeMacro.checkClaimable[Out]("externShFn3"),
    )

  /** The same with any number of texts. */
  inline def externShFnVarargs[Out <: Str](inline name: String): ExternShFn[T, C, AndMore[Unit], Out] =
    checkedExternShFnVarargs(IdentMacro.checkFnName[T](name), TypeMacro.checkClaimable[Out]("externShFnVarargs"))

  // What the methods above expand to in the caller's code; only their checks can make the tokens.

  def checkedShFn0[Out <: Str](name: FnName, out: Prints[Out])(using
      o: Outermost,
      n: Namespace
  )(
      body: Builder[T, C] ?=> Unit
  ): ShFn[T, C, Unit, Out] = ShFn.define(this, name, out, n, Nil, takesMore = false)(_ => body)

  def checkedShFn1[A <: Str, Out <: Str](name: FnName, a: Takes[A], out: Prints[Out])(using
      o: Outermost,
      n: Namespace
  )(body: Builder[T, C] ?=> ParamRef[A] => Unit): ShFn[T, C, Tuple1[A], Out] =
    ShFn.define(this, name, out, n, List(isNumber(a)), takesMore = false)(params => body(params(0)))

  def checkedShFn2[A1 <: Str, A2 <: Str, Out <: Str](name: FnName, a1: Takes[A1], a2: Takes[A2], out: Prints[Out])(
      using
      o: Outermost,
      n: Namespace,
  )(body: Builder[T, C] ?=> (ParamRef[A1], ParamRef[A2]) => Unit): ShFn[T, C, (A1, A2), Out] =
    ShFn.define(this, name, out, n, List(isNumber(a1), isNumber(a2)), takesMore = false)(params =>
      body(params(0), params(1))
    )

  def checkedShFn3[A1 <: Str, A2 <: Str, A3 <: Str, Out <: Str](
      name: FnName,
      a1: Takes[A1],
      a2: Takes[A2],
      a3: Takes[A3],
      out: Prints[Out],
  )(using
      o: Outermost,
      n: Namespace,
  )(body: Builder[T, C] ?=> (ParamRef[A1], ParamRef[A2], ParamRef[A3]) => Unit): ShFn[T, C, (A1, A2, A3), Out] =
    ShFn.define(this, name, out, n, List(isNumber(a1), isNumber(a2), isNumber(a3)), takesMore = false)(params =>
      body(params(0), params(1), params(2))
    )

  def checkedShFnVarargs[Out <: Str](name: FnName, out: Prints[Out])(using
      o: Outermost,
      n: Namespace
  )(
      body: Builder[T, C] ?=> Unit
  ): ShFn[T, C, AndMore[Unit], Out] = ShFn.define(this, name, out, n, Nil, takesMore = true)(_ => body)

  def checkedShFnVarargs1[A <: Str, Out <: Str](name: FnName, a: Takes[A], out: Prints[Out])(using
      o: Outermost,
      n: Namespace,
  )(body: Builder[T, C] ?=> ParamRef[A] => Unit): ShFn[T, C, AndMore[Tuple1[A]], Out] =
    ShFn.define(this, name, out, n, List(isNumber(a)), takesMore = true)(params => body(params(0)))

  def checkedShFnVarargs2[A1 <: Str, A2 <: Str, Out <: Str](
      name: FnName,
      a1: Takes[A1],
      a2: Takes[A2],
      out: Prints[Out],
  )(using
      o: Outermost,
      n: Namespace,
  )(body: Builder[T, C] ?=> (ParamRef[A1], ParamRef[A2]) => Unit): ShFn[T, C, AndMore[(A1, A2)], Out] =
    ShFn.define(this, name, out, n, List(isNumber(a1), isNumber(a2)), takesMore = true)(params =>
      body(params(0), params(1))
    )

  def checkedExternShFn0[Out <: Str](name: FnName, out: Prints[Out]): ExternShFn[T, C, Unit, Out] =
    ExternShFn.named(name, out)

  def checkedExternShFn1[A <: Str, Out <: Str](
      name: FnName,
      a: Takes[A],
      out: Prints[Out]
  ): ExternShFn[T, C, Tuple1[A], Out] =
    val _ = a.proven
    ExternShFn.named(name, out)

  def checkedExternShFn2[A1 <: Str, A2 <: Str, Out <: Str](
      name: FnName,
      a1: Takes[A1],
      a2: Takes[A2],
      out: Prints[Out],
  ): ExternShFn[T, C, (A1, A2), Out] =
    val _ = List(a1.proven, a2.proven)
    ExternShFn.named(name, out)

  def checkedExternShFn3[A1 <: Str, A2 <: Str, A3 <: Str, Out <: Str](
      name: FnName,
      a1: Takes[A1],
      a2: Takes[A2],
      a3: Takes[A3],
      out: Prints[Out],
  ): ExternShFn[T, C, (A1, A2, A3), Out] =
    val _ = List(a1.proven, a2.proven, a3.proven)
    ExternShFn.named(name, out)

  def checkedExternShFnVarargs[Out <: Str](name: FnName, out: Prints[Out]): ExternShFn[T, C, AndMore[Unit], Out] =
    ExternShFn.named(name, out)

  private type FnName             = Checked[IdentMacro.FnName, String]
  private type Prints[Out <: Str] = Checked[TypeMacro.Claimable[Out], String]
  private type Takes[A <: Str]    = Checked[TypeMacro.Param[A], String]

  private def isNumber[A <: Str](param: Takes[A]): Boolean = param.proven == TypeMacro.NumberParam

/** Evidence that no script, function or block is being written here. */
@implicitNotFound(
  "A script cannot be written inside another script or block, and neither can a shell function: an operation could end up in the " +
    "wrong one. Define it outside, as a val or a def of its own."
)
type Outermost = NotGiven[Builder[ShellTarget, Capability]]

object Target:
  /** Any POSIX.1-2017 `/bin/sh`. */
  val Posix2017: Target[Posix2017, Capability] = new Target(TargetId.Posix2017, Caps.none)

  /** Bash 3.2 and newer, the stock Bash of macOS included. */
  val Bash32: Target[Bash32, Capability] = new Target(TargetId.Bash32, Caps.none)

/** Refuses a script that names no target, with a message that says what to write instead (PR-1).
  *
  * A `Builder[Nothing, Nothing]` satisfies every operation, so the missing target is the only error a
  * well-typed body gets.
  */
inline def script(inline body: Builder[Nothing, Nothing] ?=> Unit): Nothing =
  scala.compiletime.error(
    "A script must declare its target, and there is no default. " +
      "Write Target.Posix2017.script for any POSIX sh, or Target.Bash32.script for Bash 3.2 and newer."
  )
