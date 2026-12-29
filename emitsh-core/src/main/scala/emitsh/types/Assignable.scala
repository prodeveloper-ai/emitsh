package emitsh.types

import scala.annotation.implicitNotFound
import emitsh.ast as Ast
import emitsh.ast.AssignRhs
import emitsh.ast.AssignRhs.{ParseNumRhs, WordRhs}

/** Evidence that a Scala value of type `V` can be the value of a variable of type `A`. */
@implicitNotFound(
  "A variable takes one word of its own type, and this value is of type ${V}. Give it an expression of the type of the variable, " +
    "such as path(\"/tmp\") or capture(pwd()) for a Path. A String fits a variable of any text only, and an Int one of numbers " +
    "or any text. A text becomes a number with parseNum(...) orElse exit(1), and a number becomes a NonZero with " +
    "unsafeNonZero(...), after a check that it is not zero. If the branches of an if of Scala do not fit together, write := in " +
    "each branch. For several words, as in allArgs, there is no variable."
)
sealed trait Assignable[-V, A <: Str]:
  private[emitsh] def valueOf(value: V): AssignRhs

/** What fits a variable of any text. It comes last, so that a value of a more exact type makes a variable of that type. */
sealed trait AnyText:
  given anyText: Assignable[Arg, Str] with
    private[emitsh] def valueOf(value: Arg): AssignRhs = WordRhs(wordOf(value), Nil)

/** An Int is a number, unless the variable is known to hold any text. So is `if c then 5 else argCount`. */
sealed trait AnyNumber extends AnyText:
  given anyNumber: Assignable[NumArg, Num] with
    private[emitsh] def valueOf(value: NumArg): AssignRhs = WordRhs(wordOf(value), Nil)

object Assignable extends AnyNumber:
  given expression[A <: Str]: Assignable[Expr[A] | Capture[A] | WithFallback[A], A] with
    private[emitsh] def valueOf(value: Expr[A] | Capture[A] | WithFallback[A]): AssignRhs = value match
      case expr: Expr[?]       => WordRhs(expr.word, Nil)
      case capture: Capture[?] => WordRhs(capture.word, Nil)
      // With nothing to run the failure is still handled: without `|| :` it would end the script.
      case fallible: WithFallback[?] =>
        WordRhs(fallible.capture.word, if fallible.fallback.isEmpty then List(nothing) else fallible.fallback)

    private def nothing: Ast.Stmt = Ast.Stmt.Run(Command.of(Ast.Word.lit(":"), Nil).ast)

  given checkedNumber: Assignable[CheckedNum, Num] with
    private[emitsh] def valueOf(value: CheckedNum): AssignRhs = ParseNumRhs(value.source, value.trim, value.onInvalid)

  /** Never compiles: it only explains what is missing. */
  inline given undecided[A <: Str]: Assignable[NumCheck, A] = scala.compiletime.error(
    "parseNum(...) does not say what happens when the text is no number. Write parseNum(...) orElse exit(1) to end the script, " +
      "or parseNum(...) orDefault 0 to go on with another number."
  )
