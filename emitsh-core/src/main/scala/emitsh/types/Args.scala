package emitsh.types

import emitsh.ast as Ast

/** Any number of words, such as `"$@"`. It is no Expr, so it fits an argument list and does not fit
  * where the shell takes exactly one word (SR-11).
  */
sealed trait Spread[+A <: Str] extends NoText:
  private[emitsh] def item: Ast.ArgItem

private object AllArgs extends Spread[Str]:
  private[emitsh] def item: Ast.ArgItem = Ast.ArgItem.AllPositional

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

private[emitsh] def argItem(arg: WordArg): Ast.ArgItem = arg match
  case spread: Spread[?]              => spread.item
  case one: (Expr[?] | String | Int) => Ast.ArgItem.Single(wordOf(one))
