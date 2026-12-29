package emitsh.ast

import emitsh.dsl.ShFn
import emitsh.target.{CapSpec, Capability, ShellTarget, TargetId}

/** What is compiled to one shell file. `T` and `C` are the target and the capabilities it declares. */
sealed trait CompilationUnit[T <: ShellTarget, C <: Capability]:
  def targetId: TargetId
  def caps: CapSpec[?]
  def capIds: Vector[String] = caps.ids

/** A standalone script. It is made by the `script` method of a target. The functions that it calls become part of it. */
final class Script[T <: ShellTarget, C <: Capability] private[emitsh] (
    val targetId: TargetId,
    val caps: CapSpec[?],
    private[emitsh] val rootScopeId: ScopeId,
    private[emitsh] val main: List[Stmt],
    private[emitsh] val extraFns: List[FnDef] = Nil,
) extends CompilationUnit[T, C]:
  /** The script with functions that it does not call, for a person who works with the file. They are written only with
    * `CompileConfig.deadCodeElimination = Some(false)`.
    */
  def withExtraFns(fns: ShFn[T, C, ?, ?]*): Script[T, C] =
    new Script(targetId, caps, rootScopeId, main, extraFns ++ fns.map(_.fnDef))

/** A file of functions for other shell scripts, which read it with `. ./lib.sh`. It is made by the `library` method of a
  * target, and changes nothing in the shell that reads it: it only defines the functions.
  */
final class Library[T <: ShellTarget, C <: Capability] private[emitsh] (
    val targetId: TargetId,
    val caps: CapSpec[?],
    private[emitsh] val exports: List[FnDef],
) extends CompilationUnit[T, C]
