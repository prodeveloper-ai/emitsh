package emitsh.types

import emitsh.ast as Ast
import emitsh.ast.{ArithExpr, WordPart}

/** Any number of words, such as `"$@"`. It is no Expr, so it fits an argument list and does not fit
  * where the shell takes exactly one word (SR-11).
  */
sealed trait Spread[+A <: Str] extends NoText:
  private[emitsh] def item: Ast.ArgItem

private object AllArgs extends Spread[Str]:
  private[emitsh] def item: Ast.ArgItem = Ast.ArgItem.AllPositional

private[emitsh] final class AllElements[+A <: Str](private[emitsh] val item: Ast.ArgItem) extends Spread[A]

/** Every argument of the script or function, each kept as one word. */
val allArgs: Spread[Str] = AllArgs

/** What is written where the shell takes one word. */
type Arg = Expr[Str] | String | Int

/** What is written in an argument list. */
type WordArg = Arg | Spread[Str]

/** What is written where the shell takes a number. */
type NumArg = Expr[Num] | Int

private[emitsh] def wordOf(arg: Arg): Ast.Word = arg match
  case expr: Expr[?] => expr.word
  case text: String  => Ast.Word.lit(text)
  case number: Int   => Ast.Word.lit(number.toString)

/** A number as it stands in arithmetic. Bash runs the commands in a text that it calculates with, so nothing else may pass. */
private[emitsh] def arithmeticOf(value: NumArg): ArithExpr =
  wordOf(value).parts match
    case List(WordPart.Lit(text))                   => ArithExpr.Lit(text)
    case List(WordPart.VarRef(name, Some(owner)))   => ArithExpr.VarRef(name, owner)
    case List(WordPart.SpecialParam(symbol, owner)) => ArithExpr.SpecialParam(symbol, owner)
    case List(WordPart.Arith(expr))                 => expr
    case List(part: WordPart.ParamExpand)           => ArithExpr.Expand(part)
    case List(part: WordPart.ArrayElem)             => ArithExpr.Expand(part)
    case List(part: WordPart.ArrayLen)              => ArithExpr.Expand(part)
    case List(part: WordPart.RawExpr)               => ArithExpr.Expand(part)
    // Text from outside, captures, and words of several parts are no numbers.
    case parts => throw IllegalStateException(s"this is no number: $parts")

private[emitsh] def argItem(arg: WordArg): Ast.ArgItem = arg match
  case spread: Spread[?]             => spread.item
  case one: (Expr[?] | String | Int) => Ast.ArgItem.Single(wordOf(one))
