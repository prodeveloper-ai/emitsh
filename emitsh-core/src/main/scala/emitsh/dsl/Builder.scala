package emitsh.dsl

import scala.annotation.implicitNotFound
import scala.collection.mutable.ListBuffer
import emitsh.ast as Ast
import emitsh.target.{CapSpec, Capability, ShellTarget, TargetId}
import emitsh.types.Cond

/** The block being written. An operation asks for the Builder it needs, such as
  * `(using Builder[Posix2017, Mktemp])`, and gets it only where the target and the capabilities allow.
  *
  * It is covariant: the block of a richer target serves an operation written for a stricter one.
  *
  * A method that opens a block takes `(using b: Builder[T, C])` before `(body: Builder[T, C] ?=> Unit)`.
  * The enclosing block then fixes `T` and `C` before `body` is type-checked; in the other order Scala
  * would have to guess them from `body`.
  *
  * No Builder can be made outside emitsh, but Scala lets a caller pass null for one, which defeats the checks.
  * An operation that writes a statement fails on it.
  *
  * Only the block being written takes statements. A helper that is defined inside a script without a Builder of
  * its own holds the one it was defined with, and no type tells from where it is called. Were its statements
  * accepted, they would run outside the block that called it, so [[emit]] throws instead.
  */
@implicitNotFound(
  "This construct or library requires target ${T} with capabilities ${C}, " +
    "which the enclosing block does not provide. Choose a target that includes " +
    "it or opt in with withCaps; a target is never widened silently (PR-3..PR-5)."
)
final class Builder[+T <: ShellTarget, +C <: Capability] private[emitsh] (
    private[emitsh] val targetId: TargetId,
    private[emitsh] val caps: CapSpec[?],
    private[emitsh] val rootScopeId: Ast.ScopeId,
    private[emitsh] val scopeId: Ast.ScopeId,
    private[emitsh] val fnContext: Option[String],
):
  private enum State:
    case Writing, InsideAnother, Complete

    /** The condition of this statement is being built. */
    case Asking(statement: String)

  private var state = State.Writing
  private val written = ListBuffer.empty[Ast.Stmt]

  private[emitsh] def emit(stmt: Ast.Stmt): Unit =
    requireWriting()
    written += stmt

  /** Puts `next` in the place of `previous`, which must be the last statement of this block: an `elif` belongs to the `if`
    * before it.
    */
  private[emitsh] def amend(previous: Ast.Stmt, next: Ast.Stmt): Unit =
    requireWriting()
    if !written.lastOption.exists(_ eq previous) then
      throw IllegalStateException(
        "an elif or otherwise must follow its when directly, and here the script has another statement between the two."
      )
    written(written.size - 1) = next

  /** The condition of `statement`. The shell has no place for a statement in it: one that is written there would stand before
    * `statement` and run once, also where a loop asks again and again.
    */
  private[emitsh] def ask(statement: String, cond: => Cond): Cond =
    requireWriting()
    state = State.Asking(statement)
    try cond
    finally state = State.Writing

  /** What `body` writes, in a block of its own inside this one. Every method that opens a block does it here. */
  private[emitsh] def block(body: Builder[T, C] ?=> Unit): List[Ast.Stmt] =
    requireWriting()
    state = State.InsideAnother
    try new Builder[T, C](targetId, caps, rootScopeId, Ast.ScopeId.fresh(), fnContext).complete(body)
    finally state = State.Writing

  /** What `body` writes with this Builder, which takes nothing afterwards. */
  private[emitsh] def complete(body: Builder[T, C] ?=> Unit): List[Ast.Stmt] =
    try body(using this)
    finally state = State.Complete
    written.toList

  private def requireWriting(): Unit = state match
    case State.Writing       => ()
    case State.InsideAnother =>
      throw IllegalStateException(
        "this statement is written inside another block than the one its Builder belongs to, and would run outside of " +
          s"it. A helper that is defined inside a script holds the Builder of the script. $remedy"
      )
    case State.Asking(statement) =>
      throw IllegalStateException(
        s"the condition of $statement writes a statement into the script, such as a define, and a condition holds none: it would run " +
          "once, before the condition is asked for the first time. Write the statement before, and use its variable in the condition. " +
          "For a loop, give the variable its next value inside the body, with :=."
      )
    case State.Complete =>
      throw IllegalStateException(
        "this statement comes too late: the script or block that its Builder belongs to is already complete, and the " +
          s"statement would be lost. $remedy"
      )

  private def remedy: String =
    s"Give a helper a Builder of its own, and it writes where it is called: def fail()(using Builder[$targetId, Capability]): Unit = ..."
