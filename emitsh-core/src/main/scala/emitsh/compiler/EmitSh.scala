package emitsh.compiler

import scala.annotation.unused
import scala.collection.mutable.ListBuffer
import emitsh.ast.{CompilationUnit, Script, Stmt}
import emitsh.target.{Capability, CapSpec, ShellTarget, TargetId}

object EmitSh:
  /** The shell text of a script, or everything that is wrong with it. The same script and configuration always
    * give the same text.
    *
    * Every stage runs, whatever the ones before it found, so that an author sees all errors at once (CR-2). Only
    * the last one, which writes the text, needs a script without errors.
    */
  def compile[T <: ShellTarget, C <: Capability](
      unit: CompilationUnit[T, C],
      config: CompileConfig = CompileConfig.default,
  ): Either[Nel[ScriptError], String] =
    val errors = ListBuffer.empty[ScriptError]
    try
      val linked      = Link(unit, errors)
      val transformed = Transform(linked, errors)
      val unused      = UnusedVars.of(transformed.main)
      Verify(transformed, unused, config, errors)
      errors.toList match
        case Nil =>
          val kept = if config.deadCodeElimination.getOrElse(true) then UnusedVars.without(transformed.main, unused)
          else transformed.main
          Right(Render(transformed.copy(main = kept), config))
        case head :: tail => Left(Nel(head, tail))
    catch
      // The stages follow the nesting of the script, and the stack of the thread sets the limit.
      case _: StackOverflowError =>
        throw IllegalStateException(
          "an expression of this script is nested too deeply to compile, such as a sum of thousands of numbers. Split it " +
            "with define."
        )

/** A script as the stages hand it on. */
private[compiler] final case class LinkedScript(targetId: TargetId, caps: CapSpec[?], main: List[Stmt])

/** Stage 1: collects what one file must hold. */
private[compiler] object Link:
  def apply(unit: CompilationUnit[?, ?], @unused errors: ListBuffer[ScriptError]): LinkedScript = unit match
    case script: Script[?, ?] => LinkedScript(script.targetId, script.caps, script.main)

/** Stage 2: rewrites what the target shell cannot take as it was written. Statements outside of functions need
  * nothing.
  */
private[compiler] object Transform:
  def apply(script: LinkedScript, @unused errors: ListBuffer[ScriptError]): LinkedScript = script
