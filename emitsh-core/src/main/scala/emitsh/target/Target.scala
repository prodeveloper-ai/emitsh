package emitsh.target

import scala.annotation.implicitNotFound
import scala.util.NotGiven
import emitsh.ast.{ScopeId, Script}
import emitsh.dsl.Builder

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
    val root    = ScopeId.fresh()
    val builder = new Builder[T, C](targetId, caps, root, root, None)
    body(using builder)
    new Script(targetId, caps, root, builder.statements)

/** Evidence that no script or block is being written here. */
@implicitNotFound(
  "A script cannot be written inside another script or block: an operation could end up in the wrong one. " +
    "Define it outside, as a val or a def of its own."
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
    "A script must declare its target, and there is no default (PR-1). " +
      "Write Target.Posix2017.script for any POSIX sh, or Target.Bash32.script for Bash 3.2 and newer."
  )
