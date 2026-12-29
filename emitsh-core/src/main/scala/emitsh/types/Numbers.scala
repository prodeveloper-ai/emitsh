package emitsh.types

import emitsh.ast as Ast
import emitsh.ast.NumFallback
import emitsh.dsl.Builder
import emitsh.target.{Capability, ShellTarget}

/** A text that the script will check to be an integer. It has no value before the author says what happens when it is
  * none, with `orElse` or `orDefault`.
  */
final class NumCheck private[emitsh] (
    private[emitsh] val source: Ast.Word,
    private[emitsh] val trim: Boolean,
) extends NoText:
  /** What ends the script when the text is no integer, or a captured command failed: `parseNum(...) orElse exit(1)`.
    *
    * The last statement of `fallback` must be `exit`. Were the script to go on, it would calculate with the text, and
    * Bash runs the commands in a text such as `n[$(id)]`.
    */
  infix def orElse[T <: ShellTarget, C <: Capability](using
      b: Builder[T, C]
  )(fallback: Builder[T, C] ?=> Unit): CheckedNum =
    new CheckedNum(source, trim, NumFallback.Abort(b.block(fallback)))

  /** The number to go on with when the text is no integer, or a captured command failed: `parseNum(...) orDefault 4`.
    * `fallback` can hold statements before the number, such as a warning.
    */
  infix def orDefault[T <: ShellTarget, C <: Capability](using
      b: Builder[T, C]
  )(fallback: Builder[T, C] ?=> NumArg): CheckedNum =
    var value: Option[Ast.Word] = None
    val prelude                 = b.block { value = Some(wordOf(fallback)) }
    new CheckedNum(source, trim, NumFallback.Default(prelude, value.get))

object NumCheck:
  /** Never compiles: it only explains what is wrong where the check stands for a value. */
  inline given inAWord: Conversion[NumCheck, Expr[Nothing]] = scala.compiletime.error(
    "parseNum(...) is no number yet: the script checks it where it gives it to a variable. Write " +
      "val n = define(\"n\", parseNum(...) orElse exit(1)), and use n here."
  )

/** An integer from outside, with what happens when it is none. It can be given to a variable of numbers. */
final class CheckedNum private[emitsh] (
    private[emitsh] val source: Ast.Word,
    private[emitsh] val trim: Boolean,
    private[emitsh] val onInvalid: NumFallback,
) extends NoText

object CheckedNum:
  /** Never compiles: it only explains what is wrong where the check stands for a value. */
  inline given inAWord: Conversion[CheckedNum, Expr[Nothing]] = scala.compiletime.error(
    "parseNum(...) is no word: the script checks the number where it gives it to a variable. Write " +
      "val n = define(\"n\", parseNum(...) orElse exit(1)), and use n here."
  )

/** Lets a number that the script knows only when it runs be a divisor. The author answers for it that the number is not
  * zero, after a check such as `run(cmd("test", n, "-ne", 0) || cmd("exit", 1))`.
  *
  * Bash does not stop at a division by zero, even under `set -e`: it skips the statement, and a variable keeps the value
  * it had. The expression is evaluated where it is used, so the check must hold there.
  */
def unsafeNonZero(number: Expr[Num]): Expr[NonZero] = new WordExpr(number.word)
