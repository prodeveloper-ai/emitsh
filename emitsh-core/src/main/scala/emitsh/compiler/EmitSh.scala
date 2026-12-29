package emitsh.compiler

import scala.collection.mutable.ListBuffer
import emitsh.ast.{AndOr, CompilationUnit, FnDef, Stmt}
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
      val linked   = Link(unit, config, errors)
      val hygienic = Transform(linked)
      val unused   = UnusedVars.of(hygienic, linked.functions)
      Verify(linked, hygienic, unused, config, errors)
      errors.toList match
        case Nil =>
          val drops = config.deadCodeElimination.getOrElse(!linked.isLibrary)
          Right(Render(linked, if drops then UnusedVars.without(hygienic, unused) else hygienic, config))
        case head :: tail => Left(Nel(head, tail))
    catch
      // The stages follow the nesting of the script, and the stack of the thread sets the limit.
      case _: StackOverflowError =>
        throw IllegalStateException(
          "an expression of this script is nested too deeply to compile, such as a sum of thousands of numbers. Split it " +
            "with define."
        )

/** What a script asks its host for one of its capabilities before it begins. */
private[compiler] final case class StartupCheck(capability: String, commands: AndOr)

/** A unit as the stages hand it on. `exports` are the functions that a library is for, and None for a script. `checks` are those of
  * the capabilities, if the author wants them.
  */
private[compiler] final case class LinkedScript(
    targetId: TargetId,
    caps: CapSpec[?],
    main: List[Stmt],
    functions: Functions,
    exports: Option[List[FnDef]],
    checks: List[StartupCheck],
):
  def isLibrary: Boolean = exports.isDefined
