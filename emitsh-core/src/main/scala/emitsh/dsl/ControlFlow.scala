package emitsh.dsl

import emitsh.ast as Ast
import emitsh.ast.{ArgItem, Stmt}
import emitsh.macros.{Checked, IdentMacro, TypeMacro}
import emitsh.target.{Capability, Posix2017, ShellTarget}
import emitsh.types.*

// Each method that opens a block takes the Builder before the body, so that the block gives what the one around it does
// (see Builder). Redirections are written in the first list, and stand after the word that closes the statement.

/** `if condition; then ... fi`. What follows with `.elif(...)` and `.otherwise` belongs to it:
  * {{{
  *   when(isDir(dir)):
  *     run(cd(dir))
  *   .otherwise:
  *     exit(1)
  * }}}
  */
def when[T <: ShellTarget, C <: Capability](cond: => Cond, redirects: RedirectSpec*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Unit): WhenBranch[T, C] =
  val asked         = b.ask("when", cond)
  val stmt: Stmt.If = new Stmt.If(List(asked.node -> b.block(body)), Nil, nodes(redirects))
  b.emit(stmt)
  new WhenBranch(b, stmt)

/** An `if` that can still get another branch, right after the last one. */
final class WhenBranch[T <: ShellTarget, C <: Capability] private[emitsh] (b: Builder[T, C], stmt: Stmt.If):
  /** `elif condition; then ...` */
  def elif(cond: => Cond)(body: Builder[T, C] ?=> Unit): WhenBranch[T, C] =
    val asked         = b.ask("elif", cond)
    val next: Stmt.If = new Stmt.If(stmt.branches :+ (asked.node -> b.block(body)), Nil, stmt.redirects)
    b.amend(stmt, next)
    new WhenBranch(b, next)

  /** `else ...` */
  def otherwise(body: Builder[T, C] ?=> Unit): Unit =
    b.amend(stmt, new Stmt.If(stmt.branches, b.block(body), stmt.redirects))

/** `while condition; do ... done`. A condition that cannot be asked counts as "no", so the loop ends. */
def loopWhile[T <: ShellTarget, C <: Capability](cond: => Cond, redirects: RedirectSpec*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Unit): Unit =
  val asked = b.ask("loopWhile", cond)
  checkLoopCondition(asked, goesOnIf = true)
  b.emit(Stmt.While(asked.node, b.block(body), nodes(redirects)))

/** `until condition; do ... done`. A condition that cannot be asked counts as "no", so with a command that is missing the loop
  * never ends. Check it with `commandCheck` first, or count the turns.
  */
def loopUntil[T <: ShellTarget, C <: Capability](cond: => Cond, redirects: RedirectSpec*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Unit): Unit =
  val asked = b.ask("loopUntil", cond)
  checkLoopCondition(asked, goesOnIf = false)
  b.emit(Stmt.Until(asked.node, b.block(body), nodes(redirects)))

/** The shell opens the file at every turn, so `while read -r line <file` reads the first line for ever. A loop that ends as soon
  * as there is a line, as `until read -r line <file` does, may do that.
  */
private def checkLoopCondition(cond: Cond, goesOnIf: Boolean): Unit =
  import Ast.Cond.{And, Not, Or, Succeeds}
  import Ast.Fd.Stdin
  import Ast.Redirect.{FromFile, HereDoc, HereString, ProcSubIn}
  def reopens(commands: Ast.AndOr): Boolean = Ast.Tree.all(List(commands)).exists:
    case read: Ast.Pipeline.ReadInto =>
      read.redirects.exists:
        case FromFile(Stdin, _) | HereDoc(Stdin, _, _) | HereString(Stdin, _) | ProcSubIn(Stdin, _) => true
        case _                                                                                      => false
    case _ => false
  // Whether such a read that succeeds can make the condition what it takes for another turn.
  def repeats(asked: Ast.Cond, wanted: Boolean): Boolean = asked match
    case Succeeds(commands) => wanted && reopens(commands)
    case Not(inner)         => repeats(inner, !wanted)
    case And(left, right)   => repeats(left, wanted) || repeats(right, wanted)
    case Or(left, right)    => repeats(left, wanted) || repeats(right, wanted)
    case _                  => false
  if repeats(cond.node, goesOnIf) then
    throw IllegalArgumentException(
      "the loop goes on while there is a line, and opens the input of this readLine again at every turn: a file gives its first line " +
        "each time, so the loop would never end. Give the input to the loop, which opens it once, a terminal too: " +
        "loopWhile(succeeds(readLine(line)), Redirect.stdinFrom(file)), or whileRead(\"line\", Redirect.stdinFrom(file))."
    )

/** `for name in items; do ... done`: `forEach("file", allArgs): file => ...`. A value is one item, whatever it holds; the shell
  * does not split it. The variable has the type that all items share, and belongs to the body. A redirection among the items is
  * one of the whole loop.
  */
inline def forEach[V <: WordArg | RedirectSpec, A <: Str, T <: ShellTarget, C <: Capability](
    inline name: String,
    items: V*
)(using
    i: Items[V, A],
    b: Builder[T, C],
)(body: Builder[T, C] ?=> Var[A] => Unit): Unit =
  checkedForEach(IdentMacro.checkVarName[Posix2017](name), TypeMacro.kindOf[A], items*)(body)

/** What [[forEach]] expands to in the caller's code; only its checks can make `name` and `kind`. */
def checkedForEach[V <: WordArg | RedirectSpec, A <: Str, T <: ShellTarget, C <: Capability](
    name: Checked[IdentMacro.VarName, String],
    kind: Checked[TypeMacro.Kind[A], String],
    items: V*
)(using i: Items[V, A], b: Builder[T, C])(body: Builder[T, C] ?=> Var[A] => Unit): Unit =
  val each     = items.map(i.itemOf).toList
  val variable = name.proven
  val isNumber = kind.proven == TypeMacro.NumberParam
  var scope = b.scopeId
  val stmts = b.block { inner ?=>
    scope = inner.scopeId
    body(new Var(variable, scope))
  }
  b.emit(Stmt.ForIn(
    variable,
    scope,
    each.collect { case item: ArgItem => item },
    stmts,
    each.collect { case r: Ast.Redirect => r },
    isNumber,
  ))

/** `break`: leaves the loop, or as many loops around this statement as `levels` says. */
def breakLoop(levels: Int = 1)(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Stmt.Break(Option.when(levels != 1)(levels)))

/** `continue`: goes on with the next turn of the loop, or of the one that `levels` says, counted from the inside. */
def continueLoop(levels: Int = 1)(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Stmt.Continue(Option.when(levels != 1)(levels)))

/** A branch of [[matchOn]]. */
final class CaseBranch private[emitsh] (
    private[emitsh] val patterns: List[Ast.CasePattern],
    private[emitsh] val body: List[Stmt]
)

/** What to do for a value that matches one of these patterns. It is a value, which [[matchOn]] writes into the script. */
def caseOf[T <: ShellTarget, C <: Capability](first: Pattern, more: Pattern*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Unit): CaseBranch = new CaseBranch((first +: more).map(_.node).toList, b.block(body))

/** `case value in ... esac`: runs the first branch with a pattern that matches the whole value.
  * {{{
  *   matchOn(arg[Str](1))(
  *     caseOf(lit("-v"), lit("--verbose")) { verbose := 1 },
  *     caseOf(glob("-*")) { exit(2) },
  *     caseOf(glob("*")) { () },
  *   )
  * }}}
  * If none matches, the script goes on without a word; a last branch for `glob("*")` handles the rest.
  */
def matchOn(value: Expr[Str], redirects: RedirectSpec*)(first: CaseBranch, more: CaseBranch*)(using
    b: Builder[Posix2017, Capability]
): Unit =
  b.emit(Stmt.Match(value.word, (first +: more).map(branch => branch.patterns -> branch.body).toList, nodes(redirects)))

/** `( ... )`: runs the body in a copy of the shell. What it changes, a variable or the directory, ends with it, and so does an
  * `exit`: with a status other than 0 the script ends too, under `set -e`.
  */
def subshell[T <: ShellTarget, C <: Capability](redirects: RedirectSpec*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Unit): Unit = b.emit(Stmt.Subshell(b.block(body), nodes(redirects)))

/** `{ ...; }`: several statements with redirections in common. */
def group[T <: ShellTarget, C <: Capability](redirects: RedirectSpec*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Unit): Unit = b.emit(Stmt.Group(b.block(body), nodes(redirects)))

private def nodes(redirects: Seq[RedirectSpec]): List[Ast.Redirect] = redirects.map(_.node).toList

/** `commands &` and `name=$!`: starts the commands, goes on at once, and gives back a variable with their process id. Whether they
  * succeed shows only at [[waitFor]].
  */
inline def background(inline name: String, commands: AndOr[?])(using Builder[Posix2017, Capability]): Var[Num] =
  checkedBackground(IdentMacro.checkVarName[Posix2017](name), commands)

/** What [[background]] expands to in the caller's code; only its check can make `name`. */
def checkedBackground(name: Checked[IdentMacro.VarName, String], commands: AndOr[?])(using
    b: Builder[Posix2017, Capability]
): Var[Num] =
  b.emit(Stmt.Background(commands.ast, name.proven, b.scopeId))
  new Var(name.proven, b.scopeId)

/** `wait "$pid"`, once for each job, so that `set -e` sees a failure of any of them; `wait` with several jobs gives only the status
  * of the last. To handle a failure, write `cmd("wait", job)` where commands go, as in `when(!succeeds(cmd("wait", job)))`.
  *
  * A shell waits only for jobs that it has started itself, so in a [[subshell]] this is refused for a job from outside of it.
  */
def waitFor(first: Expr[Num], more: Expr[Num]*)(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Stmt.Wait((first +: more).map(_.word).toList))

/** `shift`: drops the first argument of the script, or as many as `count` says, and the next one becomes `$1`.
  *
  * With fewer arguments than that, the script ends under `set -e`, in Bash without a message. Compare with `argCount` first.
  */
def shift(count: NumArg = 1)(using b: Builder[Posix2017, Capability]): Unit = count match
  case n: Int if n < 0 =>
    throw IllegalArgumentException(s"shift cannot drop $n arguments: the number must not be negative.")
  case 1 => b.emit(Stmt.Shift(None))
  case n => b.emit(Stmt.Shift(Some(wordOf(n))))

/** `set -- ...`: replaces the arguments of the script. */
def setArgs(args: WordArg*)(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Stmt.SetPositional(args.map(argItem).toList))
