package emitsh.types

import emitsh.ast as Ast
import emitsh.dsl.Builder
import emitsh.target.{Capability, ShellTarget}

/** A value of the shell that is always one word. It is covariant: an `Expr[Path]` is an `Expr[Str]`. */
sealed trait Expr[+A <: Str]:
  private[emitsh] def word: Ast.Word

/** An expression that is no more than its word. */
private[emitsh] final class WordExpr[+A <: Str](private[emitsh] val word: Ast.Word) extends Expr[A]

/** What commands print, without the trailing newlines: `$(...)`. */
final class Capture[+A <: Str] private[emitsh] (
    private[emitsh] val commands: Ast.AndOr
) extends Expr[A]:
  private[emitsh] def word: Ast.Word = Ast.Word(Ast.WordPart.Capture(commands))

  /** What to do when the commands fail, as in `capture(...) orElse exit(1)`. Only a capture has it:
    * no other expression can fail (SR-7).
    */
  infix def orElse[T <: ShellTarget, C <: Capability](using
      b: Builder[T, C]
  )(fallback: Builder[T, C] ?=> Unit): WithFallback[A] =
    new WithFallback(this, b.block(fallback))

/** A capture and what runs when it fails. It is not an Expr: it can be assigned to a variable, where the
  * shell runs the fallback, but not used inside a word, where the shell would ignore the failure.
  */
final class WithFallback[+A <: Str] private[emitsh] (
    private[emitsh] val capture: Capture[A],
    private[emitsh] val fallback: List[Ast.Stmt],
)

/** A parameter of the shell, read as `$name`. */
sealed trait ParamRef[+A <: Str] extends Expr[A]:
  def name: String

/** `$1`, `$2` and so on. */
final class PositionalParam[+A <: Str] private[emitsh] (
    val index: Int
) extends ParamRef[A]:
  def name: String                    = index.toString
  private[emitsh] def word: Ast.Word = Ast.Word(Ast.WordPart.SpecialParam(name))

/** A variable of the script. It is made together with its first value, so it is never unset (SR-3).
  *
  * It is invariant: were a `Var[Path]` a `Var[Str]`, any text could be assigned to it (SR-2).
  */
final class Var[A <: Str] private[emitsh] (
    val name: String,
    private[emitsh] val ownerScopeId: Ast.ScopeId,
) extends ParamRef[A]:
  private[emitsh] def word: Ast.Word = Ast.Word(Ast.WordPart.VarRef(name, Some(ownerScopeId)))

/** A variable the script takes from its environment, so its caller decides whether it is set (SR-4). */
final class EnvVar[A <: Str] private[emitsh] (
    val name: String
) extends ParamRef[A]:
  private[emitsh] def word: Ast.Word = Ast.Word(Ast.WordPart.VarRef(name, None))

/** An indexed array of Bash. It is no Expr: it is not one word. */
final class ArrayVar[A <: Str] private[emitsh] (
    val name: String,
    private[emitsh] val ownerScopeId: Ast.ScopeId,
)
