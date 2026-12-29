package emitsh.ast

import emitsh.target.{CapSpec, Capability, ShellTarget, TargetId}

/** What is compiled to one shell file. `T` and `C` are the target and the capabilities it declares. */
sealed trait CompilationUnit[T <: ShellTarget, C <: Capability]:
  def targetId: TargetId
  def caps: CapSpec[?]
  def capIds: Vector[String] = caps.ids

/** A standalone script. It is made by the `script` method of a target. */
final class Script[T <: ShellTarget, C <: Capability] private[emitsh] (
    val targetId: TargetId,
    val caps: CapSpec[?],
    private[emitsh] val rootScopeId: ScopeId,
    private[emitsh] val main: List[Stmt],
) extends CompilationUnit[T, C]
