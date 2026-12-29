package emitsh.types

import emitsh.ast as Ast
import emitsh.dsl.Builder
import emitsh.target.{Capability, Posix2017, ShellTarget}

/** A value of the shell that is always one word. It is covariant: an `Expr[Path]` is an `Expr[Str]`. */
sealed trait Expr[+A <: Str] extends NoText:
  private[emitsh] def word: Ast.Word

/** An expression that is no more than its word. */
private[emitsh] final class WordExpr[+A <: Str](private[emitsh] val word: Ast.Word) extends Expr[A]

/** What commands print, without the trailing newlines: `$(...)`.
  *
  * It is no Expr. The shell looks at the status of the commands only where the capture is the whole value of a variable;
  * inside a word or an argument it ignores a failure and goes on with an empty text, so that
  * `rm -rf "$(cat no-such-file)/cache"` removes `/cache`. So a capture goes to `define` or `:=` (SR-7).
  */
final class Capture[+A <: Str] private[emitsh] (
    private[emitsh] val commands: Ast.AndOr
) extends NoText:
  private[emitsh] def word: Ast.Word = Ast.Word(Ast.WordPart.Capture(commands))

  /** The capture as a part of a word, an argument or another capture, where the shell may ignore that its commands
    * failed. The value is then empty, or what they printed before.
    */
  def unsafeInline: Expr[A] = new WordExpr(word)

  /** What to do when the commands fail, as in `capture(...) orElse exit(1)` (SR-7). */
  infix def orElse[T <: ShellTarget, C <: Capability](using
      b: Builder[T, C]
  )(fallback: Builder[T, C] ?=> Unit): WithFallback[A] =
    new WithFallback(this, b.block(fallback))

object Capture:
  /** Never compiles: it only explains what is wrong where a capture stands for a value. */
  inline given inAWord: Conversion[Capture[Str], Expr[Nothing]] = scala.compiletime.error(
    "A capture cannot stand inside a word, an argument or another capture: the shell ignores a $(...) that fails there, also " +
      "under set -e, and goes on with an empty text (SR-7). Give it to a variable first, and use the variable: " +
      "val x = define(\"x\", capture(...) orElse exit(1)). For a number, write " +
      "val n = define(\"n\", parseNum(capture(...)) orElse exit(1)). Where a failure may be ignored, write capture(...).unsafeInline."
  )

/** A capture and what runs when it fails. It is not an Expr: it can be assigned to a variable, where the
  * shell runs the fallback, but not used inside a word, where the shell would ignore the failure.
  */
final class WithFallback[+A <: Str] private[emitsh] (
    private[emitsh] val capture: Capture[A],
    private[emitsh] val fallback: List[Ast.Stmt],
) extends NoText

object WithFallback:
  /** Never compiles: it only explains what is wrong where a capture with a fallback stands for a value. */
  inline given inAWord: Conversion[WithFallback[Str], Expr[Nothing]] = scala.compiletime.error(
    "A capture with its fallback is no word: the shell runs a fallback only for the whole value of a variable (SR-7). Write " +
      "val x = define(\"x\", capture(...) orElse exit(1)), and use x here."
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

  /** Gives the variable another value of its own type: `name=value`. */
  def :=[V](value: V)(using a: Assignable[V, A], b: Builder[Posix2017, Capability]): Unit =
    b.emit(Ast.Stmt.Reassign(name, Some(ownerScopeId), a.valueOf(value)))

/** A variable the script takes from its environment, so its caller decides whether it is set (SR-4). */
final class EnvVar[A <: Str] private[emitsh] (
    val name: String
) extends ParamRef[A]:
  private[emitsh] def word: Ast.Word = Ast.Word(Ast.WordPart.VarRef(name, None))

/** An indexed array of Bash. It is no Expr: it is not one word. */
final class ArrayVar[A <: Str] private[emitsh] (
    val name: String,
    private[emitsh] val ownerScopeId: Ast.ScopeId,
) extends NoText
