package emitsh.dsl

import scala.annotation.implicitNotFound
import scala.collection.mutable.ListBuffer
import emitsh.ast as Ast
import emitsh.target.{CapSpec, Capability, ShellTarget, TargetId}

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
  private val written = ListBuffer.empty[Ast.Stmt]

  private[emitsh] def emit(stmt: Ast.Stmt): Unit = written += stmt

  private[emitsh] def statements: List[Ast.Stmt] = written.toList

  /** What `body` writes, in a block of its own inside this one. */
  private[emitsh] def block(body: Builder[T, C] ?=> Unit): List[Ast.Stmt] =
    val child = new Builder[T, C](targetId, caps, rootScopeId, Ast.ScopeId.fresh(), fnContext)
    body(using child)
    child.statements
