package emitsh.dsl

import emitsh.ast as Ast
import emitsh.ast.ArgItem
import emitsh.macros.{Checked, IdentMacro, TypeMacro}
import emitsh.target.{Capability, ShellTarget}
import emitsh.types.*

/** A function of the shell that emitsh has not written: the script reads it with `source`, or gets it from `unsafeRawSh`.
  * {{{
  *   val logInfo = Target.Posix2017.externShFn1[Str, Silent]("log_info")
  *
  *   source(path("./legacy.sh"))
  *   run(logInfo("starting"))
  * }}}
  * It is called like a [[ShFn]]. What it takes and prints is what its author says, and if there is no such function when the script
  * runs, the call fails with status 127.
  *
  * It runs in this shell and can change any variable, so a number that was there before the call is a text afterwards, until `parseNum`
  * has checked it again. In a `capture`, a pipe or a `subshell` it changes nothing of the script.
  *
  * No library can export it: the library does not hold it.
  */
final class ExternShFn[-ReqT <: ShellTarget, -ReqC <: Capability, Args, +Out <: Str] private[emitsh] (val name: String):
  private[emitsh] def call(args: ArgItem*)(using b: Builder[ReqT, ReqC]): SingleCmd[Out] =
    val _ = b.targetId
    new RedirectableCmd[Out](Ast.Pipeline.CallExternFn(name, args.toList, Nil))

object ExternShFn:
  import ShFn.{Passed, one}

  private[emitsh] def named[T <: ShellTarget, C <: Capability, Args, Out <: Str](
      name: Checked[IdentMacro.FnName, String],
      out: Checked[TypeMacro.Claimable[Out], String],
  ): ExternShFn[T, C, Args, Out] =
    val _ = out.proven
    new ExternShFn(name.proven)

  extension [T <: ShellTarget, C <: Capability, Out <: Str](fn: ExternShFn[T, C, Unit, Out])
    def apply()(using Builder[T, C]): SingleCmd[Out] = fn.call()

  extension [T <: ShellTarget, C <: Capability, A <: Str, Out <: Str](fn: ExternShFn[T, C, Tuple1[A], Out])
    def apply[V](first: V)(using Passed[V, A], Builder[T, C]): SingleCmd[Out] = fn.call(one(first))

  extension [T <: ShellTarget, C <: Capability, A1 <: Str, A2 <: Str, Out <: Str](
      fn: ExternShFn[T, C, (A1, A2), Out]
  )
    def apply[V1, V2](first: V1, second: V2)(using Passed[V1, A1], Passed[V2, A2], Builder[T, C]): SingleCmd[Out] =
      fn.call(one(first), one(second))

  extension [T <: ShellTarget, C <: Capability, A1 <: Str, A2 <: Str, A3 <: Str, Out <: Str](
      fn: ExternShFn[T, C, (A1, A2, A3), Out]
  )
    def apply[V1, V2, V3](first: V1, second: V2, third: V3)(using
        Passed[V1, A1],
        Passed[V2, A2],
        Passed[V3, A3],
        Builder[T, C],
    ): SingleCmd[Out] = fn.call(one(first), one(second), one(third))

  extension [T <: ShellTarget, C <: Capability, Out <: Str](fn: ExternShFn[T, C, AndMore[Unit], Out])
    def apply(rest: WordArg*)(using Builder[T, C]): SingleCmd[Out] = fn.call(rest.map(argItem)*)
