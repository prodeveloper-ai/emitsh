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

    private def nothing: Ast.Stmt = Ast.Stmt.Run(Command.own(Ast.OwnCommand.Nothing).ast)

  given checkedNumber: Assignable[CheckedNum, Num] with
    private[emitsh] def valueOf(value: CheckedNum): AssignRhs = ParseNumRhs(value.source, value.trim, value.onInvalid)

  /** Never compiles: it only explains what is missing. */
  inline given undecided[A <: Str]: Assignable[NumCheck, A] = scala.compiletime.error(
    "parseNum(...) does not say what happens when the text is no number. Write parseNum(...) orElse exit(1) to end the script, " +
      "or parseNum(...) orDefault 0 to go on with another number."
  )

/** Evidence that a Scala value of type `V` can stand as one word where the shell expects an `A`, as in `v.orDefault(word)`. */
@implicitNotFound(
  "The word must be of the type of the variable, ${A}, and this value is of type ${V}. Write path(\"/tmp\") for a Path and an Int for a " +
    "Num. A capture goes to a variable first, val x = define(\"x\", capture(...) orElse exit(1)), because the shell ignores one " +
    "that fails here."
)
sealed trait WordOf[-V, A <: Str]:
  private[emitsh] def wordOf(value: V): Ast.Word

sealed trait WordOfText:
  given anyText: WordOf[Arg, Str] with
    private[emitsh] def wordOf(value: Arg): Ast.Word = emitsh.types.wordOf(value)

sealed trait WordOfNumber extends WordOfText:
  given anyNumber: WordOf[NumArg, Num] with
    private[emitsh] def wordOf(value: NumArg): Ast.Word = emitsh.types.wordOf(value)

object WordOf extends WordOfNumber:
  given expression[A <: Str]: WordOf[Expr[A], A] with
    private[emitsh] def wordOf(value: Expr[A]): Ast.Word = value.word

/** Evidence that these values, all of type `V`, can be elements of an array of type `A`. */
@implicitNotFound(
  "The elements of an array are words of its type, ${A}, or spreads of such words, as allArgs is for a Str, and here one is of type ${V}. " +
    "Write path(\"/tmp\") for a Path and an Int for a Num. A capture goes to a variable first, " +
    "val x = define(\"x\", capture(...) orElse exit(1)), and is one element, which the shell does not split. For the lines of a command, " +
    "append each in a whileRead."
)
sealed trait Elements[-V, A <: Str]:
  private[emitsh] def itemOf(value: V): Ast.ArgItem

sealed trait ElementsOfText:
  given anyText: Elements[WordArg, Str] with
    private[emitsh] def itemOf(value: WordArg): Ast.ArgItem = argItem(value)

sealed trait ElementsOfNumbers extends ElementsOfText:
  given anyNumber: Elements[NumArg | Spread[Num], Num] with
    private[emitsh] def itemOf(value: NumArg | Spread[Num]): Ast.ArgItem = argItem(value)

object Elements extends ElementsOfNumbers:
  given expression[A <: Str]: Elements[Expr[A] | Spread[A], A] with
    private[emitsh] def itemOf(value: Expr[A] | Spread[A]): Ast.ArgItem = argItem(value)

/** Evidence that the items of a loop, all of type `V`, make a variable of type `A`. A redirection among them is no item. */
@implicitNotFound(
  "A loop goes over words and spreads such as allArgs, and this one has items of type ${V}. A capture goes to a variable first, " +
    "val x = define(\"x\", capture(...) orElse exit(1)): it is one word, which the shell does not split. For the lines of a command " +
    "or a file, use whileRead."
)
sealed trait Items[-V, A <: Str]:
  private[emitsh] def itemOf(value: V): Ast.ArgItem | Ast.Redirect

sealed trait ItemsOfText:
  given anyText: Items[WordArg | RedirectSpec, Str] with
    private[emitsh] def itemOf(value: WordArg | RedirectSpec): Ast.ArgItem | Ast.Redirect = value match
      case redirect: RedirectSpec                     => redirect.node
      case word: (Expr[?] | String | Int | Spread[?]) => argItem(word)

sealed trait ItemsOfNumbers extends ItemsOfText:
  given anyNumber: Items[NumArg | RedirectSpec, Num] with
    private[emitsh] def itemOf(value: NumArg | RedirectSpec): Ast.ArgItem | Ast.Redirect = value match
      case redirect: RedirectSpec  => redirect.node
      case number: (Expr[?] | Int) => argItem(number)

object Items extends ItemsOfNumbers:
  given expression[A <: Str]: Items[Expr[A] | Spread[A] | RedirectSpec, A] with
    private[emitsh] def itemOf(value: Expr[A] | Spread[A] | RedirectSpec): Ast.ArgItem | Ast.Redirect = value match
      case redirect: RedirectSpec      => redirect.node
      case word: (Expr[?] | Spread[?]) => argItem(word)
