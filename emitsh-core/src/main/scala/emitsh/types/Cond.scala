package emitsh.types

import emitsh.ast as Ast

/** What `when` and the loops ask: a test such as `isDir(path)`, a comparison such as `n < 5`, or whether commands succeed.
  *
  * The shell does not tell "no" from "could not ask" in a condition: a command that is missing counts as one that fails, and
  * `set -e` does not stop the script there.
  */
final class Cond private[emitsh] (private[emitsh] val node: Ast.Cond) extends NoText:
  /** Both hold; `other` is asked only when this holds. */
  def &&(other: Cond): Cond = new Cond(Ast.Cond.And(node, other.node))

  /** One of them holds; `other` is asked only when this does not hold. */
  def ||(other: Cond): Cond = new Cond(Ast.Cond.Or(node, other.node))

  /** This does not hold. */
  def unary_! : Cond = new Cond(Ast.Cond.Not(node))

  /** Never compiles: it only explains what is wrong with `isFile(a) || b !== c`. */
  inline def !==(other: Any): Cond = scala.compiletime.error(
    "Scala reads !== after && and ||, because its name ends in an equals sign as += does. Put the comparison in parentheses, as in " +
      "isFile(a) || (b !== c)."
  )

object Cond:
  /** Never compiles: it only explains what is wrong with `when(name == "root")`. */
  inline given aBoolean: Conversion[Boolean, Cond] = scala.compiletime.error(
    "This is a Boolean of Scala, which is known before the script runs: == and != compare the Scala objects, and not the values of " +
      "the shell. Compare those with === and !==, as in when(name === \"root\"). For a choice that Scala can make, write if."
  )

  /** Never compiles: it only explains what is wrong with `when(cmd("x"))`. */
  inline given commands: Conversion[AndOr[?], Cond] = scala.compiletime.error(
    "Commands are no condition by themselves. Write succeeds(...) to ask whether they succeed, as in when(succeeds(cmd(\"grep\", ...)))."
  )
