package emitsh.target

import emitsh.ast as Ast

/** A utility of the host that the shell target does not promise, as a type.
  *
  * It is open: a library adds its own with `trait Timeout extends Capability` and
  * `emitsh.ext.declareCapability[Timeout]("timeout")`.
  */
trait Capability

/** A `mktemp` that takes `-d` and a template. */
trait Mktemp extends Capability

/** A capability as a value: its name in the portability header, and an optional check that the host
  * has it.
  */
final case class CapEntry private[emitsh] (
    id: String,
    startupCheck: Option[Ast.AndOr] = None,
)

/** The capabilities `C`, for [[Target.withCaps]]. It is invariant, so it cannot pass for others. */
final class CapSpec[C <: Capability] private[emitsh] (
    // A set, so that joining keeps every entry and does not depend on the order. Two libraries may declare one
    // id with different checks: both entries stay, and both checks must pass.
    private[emitsh] val entries: Set[CapEntry]
):
  /** The names of the capabilities, sorted, each once. */
  def ids: Vector[String] = entries.map(_.id).toVector.sorted

  /** Both sets of capabilities. */
  def &[C2 <: Capability](other: CapSpec[C2]): CapSpec[C & C2] = new CapSpec[C & C2](entries ++ other.entries)

object Caps:
  /** No capability: only what the shell target promises. */
  val none: CapSpec[Capability] = new CapSpec(Set.empty)
  val mktemp: CapSpec[Mktemp]   = new CapSpec(Set(CapEntry("mktemp")))

  /** The capabilities of emitsh, whose ids no library can declare. Each has the name of its id here. */
  private[emitsh] val builtin: List[CapSpec[?]] = List(mktemp)
