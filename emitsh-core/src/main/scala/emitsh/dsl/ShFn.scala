package emitsh.dsl

import scala.annotation.implicitNotFound
import emitsh.ast as Ast
import emitsh.ast.{ArgItem, AssignRhs, FnDef, FnId, ScopeId, Stmt, WordPart}
import emitsh.macros.{Checked, IdentMacro, TypeMacro}
import emitsh.target.{Capability, ShellTarget, Target}
import emitsh.types.*

/** A function of the shell. It is called like one of Scala, `resolve(dir)`, and the call is a command: it goes to `run`, into a
  * pipe, or into a `capture`. A script holds the functions that it calls, and those that they call, without being told.
  *
  * A function never sees the variables of the script or of another function. What it needs it gets as an argument, and it gives a
  * value back by printing it.
  *
  * When a statement of a function fails, the function ends there with that status, whatever options the shell has and wherever the
  * function is called. `set -e` alone would not do that: the shell ignores it inside a condition, and in Bash inside a capture.
  *
  * It is contravariant: a function for a stricter target can be used where a richer one is given (PR-4).
  *
  * @tparam Args the parameters as a tuple, `Unit` if there are none. With [[AndMore]] any number of texts can follow.
  * @tparam Out what the function prints, as its author says
  */
final class ShFn[-ReqT <: ShellTarget, -ReqC <: Capability, Args, +Out <: Str] private[emitsh] (
    private[emitsh] val fnDef: FnDef
):
  /** The name that the shell knows the function by, for a command that calls it: `cmd("trap", cleanup.name, "EXIT")`. The script
    * then holds the function, as it does for a call. To call it yourself, write `cleanup()`.
    */
  def name: Expr[Str] = new WordExpr(Ast.Word(WordPart.FnName(fnDef)))

  /** Only a block that gives what the function needs has the Builder. A null in its place fails here. */
  private[emitsh] def call(args: ArgItem*)(using b: Builder[ReqT, ReqC]): SingleCmd[Out] =
    val _ = b.targetId
    new RedirectableCmd[Out](Ast.Pipeline.CallFn(fnDef, args.toList, Nil))

/** The parameters `Fixed` of a function, and any number of texts after them. It exists as a type only. */
sealed trait AndMore[Fixed]

object ShFn:
  /** Evidence that a value of type `V` can be passed where a function takes an `A`. */
  @implicitNotFound(
    "The function takes an argument of type ${A} here, and this value is of type ${V}. Write path(\"/tmp\") for a Path and an Int for a " +
      "Num. A text from outside becomes a number with val n = define(\"n\", parseNum(text) orElse exit(1)). A capture goes to a variable " +
      "first, val x = define(\"x\", capture(...) orElse exit(1)), because the shell ignores one that fails here."
  )
  final class Passed[-V, A <: Str] private[ShFn] (private[ShFn] val word: WordOf[V, A])
  object Passed:
    given passed[V, A <: Str](using word: WordOf[V, A]): Passed[V, A] = new Passed(word)

  private[dsl] def one[V, A <: Str](value: V)(using p: Passed[V, A]): ArgItem = ArgItem.Single(p.word.wordOf(value))

  // Each kind of function has a call of its own, so that the types of the arguments show in the editor.
  extension [T <: ShellTarget, C <: Capability, Out <: Str](fn: ShFn[T, C, Unit, Out])
    def apply()(using Builder[T, C]): SingleCmd[Out] = fn.call()

  extension [T <: ShellTarget, C <: Capability, A <: Str, Out <: Str](fn: ShFn[T, C, Tuple1[A], Out])
    def apply[V](first: V)(using Passed[V, A], Builder[T, C]): SingleCmd[Out] = fn.call(one(first))

  extension [T <: ShellTarget, C <: Capability, A1 <: Str, A2 <: Str, Out <: Str](fn: ShFn[T, C, (A1, A2), Out])
    def apply[V1, V2](first: V1, second: V2)(using Passed[V1, A1], Passed[V2, A2], Builder[T, C]): SingleCmd[Out] =
      fn.call(one(first), one(second))

  extension [T <: ShellTarget, C <: Capability, A1 <: Str, A2 <: Str, A3 <: Str, Out <: Str](
      fn: ShFn[T, C, (A1, A2, A3), Out]
  )
    def apply[V1, V2, V3](first: V1, second: V2, third: V3)(using
        Passed[V1, A1],
        Passed[V2, A2],
        Passed[V3, A3],
        Builder[T, C],
    ): SingleCmd[Out] = fn.call(one(first), one(second), one(third))

  extension [T <: ShellTarget, C <: Capability, Out <: Str](fn: ShFn[T, C, AndMore[Unit], Out])
    def apply(rest: WordArg*)(using Builder[T, C]): SingleCmd[Out] = fn.call(rest.map(argItem)*)

  extension [T <: ShellTarget, C <: Capability, A <: Str, Out <: Str](fn: ShFn[T, C, AndMore[Tuple1[A]], Out])
    def apply[V](first: V, rest: WordArg*)(using Passed[V, A], Builder[T, C]): SingleCmd[Out] =
      fn.call(one(first) +: rest.map(argItem)*)

  extension [T <: ShellTarget, C <: Capability, A1 <: Str, A2 <: Str, Out <: Str](
      fn: ShFn[T, C, AndMore[(A1, A2)], Out]
  )
    def apply[V1, V2](first: V1, second: V2, rest: WordArg*)(using
        Passed[V1, A1],
        Passed[V2, A2],
        Builder[T, C],
    ): SingleCmd[Out] = fn.call(one(first) +: one(second) +: rest.map(argItem)*)

  private type Body[T <: ShellTarget, C <: Capability] = Builder[T, C] ?=> Unit

  /** What a function is made of, however many parameters it has.
    *
    * @param params for each parameter, whether it is a number
    * @param body what the function does, given its parameters
    */
  private[emitsh] def define[T <: ShellTarget, C <: Capability, Args, Out <: Str](
      target: Target[T, C],
      name: Checked[IdentMacro.FnName, String],
      out: Checked[TypeMacro.Claimable[Out], String],
      namespace: Namespace,
      params: List[Boolean],
      takesMore: Boolean,
  )(body: List[ParamRef[Nothing]] => Body[T, C]): ShFn[T, C, Args, Out] =
    out.proven
    val scope    = ScopeId.fresh()
    val fullName = namespace.nameOf(name.proven)
    val numbers  = params.indices.map(_ + 1).toList
    def build(): List[Stmt] =
      val builder = new Builder[T, C](target.targetId, target.caps, scope, scope, Some(fullName))
      // The rest of the arguments moves to $1, so the parameters before it get names.
      if takesMore && params.nonEmpty then
        val bound = numbers.map: i =>
          Stmt.Assign(
            s"$i",
            scope,
            AssignRhs.WordRhs(Ast.Word(WordPart.SpecialParam(s"$i", Some(scope))), Nil),
            params(i - 1),
          )
        val drop = Stmt.Shift(Option.when(params.size > 1)(Ast.Word.lit(s"${params.size}")))
        bound ::: drop :: builder.complete(body(numbers.map(i => new LocalParam(s"$i", scope))))
      else builder.complete(body(numbers.map(i => new PositionalParam(i, Some(scope)))))
    new ShFn(new FnDef(
      FnId.fresh(),
      fullName,
      target.targetId,
      target.caps,
      scope,
      params.size,
      takesMore,
      numbers.zip(params).collect { case (i, true) => i }.toSet,
      () => build(),
    ))
