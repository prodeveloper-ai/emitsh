package emitsh.types

import scala.annotation.{implicitNotFound, targetName}
import emitsh.ast as Ast
import emitsh.ast.{Fd, Redirect}

/** Commands joined with `&&` and `||`. `A` is the type of what they print on standard output. */
sealed trait AndOr[+A <: Str]:
  private[emitsh] def ast: Ast.AndOr

  /** Never compiles: it only explains what is wrong with `ls | grep && pwd` and `pwd && ls | grep`. */
  def |(next: AndOr[?])(using never: PipeOfLists): Nothing = never.absurd

/** Has no instance. */
@implicitNotFound(
  "A pipe joins commands, not lists of commands. Scala binds && tighter than |, unlike the shell, so put the pipe " +
    "in parentheses: (ls | grep) && pwd. To pipe the output of a whole list, group it."
)
sealed trait PipeOfLists:
  private[emitsh] def absurd: Nothing

private final class AndOrList[+A <: Str](private[emitsh] val ast: Ast.AndOr) extends AndOr[A]

/** Commands joined with `|`, or a single one. */
sealed trait Pipeline[+A <: Str] extends AndOr[A]:
  private[emitsh] def pipeline: Ast.Pipeline
  private[emitsh] def ast: Ast.AndOr = Ast.AndOr.Single(pipeline)

  /** Feeds what this prints to `next`; only what `next` prints is left.
    *
    * Scala binds `&&` tighter than `|`, and the shell the other way round. So a pipe beside `&&` needs
    * parentheses, as in `(ls | grep) && pwd`; without them it does not compile.
    */
  def |[B <: Str](next: Pipeline[B]): Pipeline[B] = new Pipe(Ast.Pipeline.Pipe(pipeline, next.pipeline))

private final class Pipe[+A <: Str](private[emitsh] val pipeline: Ast.Pipeline) extends Pipeline[A]

/** A redirection as a value, for a custom file descriptor or a compound statement. */
final class RedirectSpec private[emitsh] (private[emitsh] val node: Redirect)

/** The redirections, in one place for the three kinds of command below. */
private object Redirects:
  def out(path: Expr[Path], append: Boolean): Redirect = Redirect.ToFile(Fd.Stdout, path.word, append)
  def err(path: Expr[Path]): Redirect                  = Redirect.ToFile(Fd.Stderr, path.word, append = false)
  def in(path: Expr[Path]): Redirect                   = Redirect.FromFile(Fd.Stdin, path.word)
  val outToErr: Redirect                               = Redirect.Dup(Fd.Stdout, Fd.Stderr)
  val errToOut: Redirect                               = Redirect.Dup(Fd.Stderr, Fd.Stdout)
  val closeOut: Redirect                               = Redirect.Close(Fd.Stdout)
  val outToNull: Redirect = Redirect.ToFile(Fd.Stdout, Ast.Word.lit("/dev/null"), append = false)

/** One command. Its redirections change the type of its output in the order the shell applies them
  * (FR-8): once standard output goes elsewhere the command is Silent, and once something else goes to
  * standard output its type is no longer known.
  *
  * A whole pipe has no redirections: which of its commands would they belong to?
  */
sealed trait SingleCmd[+A <: Str] extends Pipeline[A]:
  private[emitsh] def node: Ast.Pipeline & Ast.Redirectable
  private[emitsh] def pipeline: Ast.Pipeline = node

  private def silenced(redirect: Redirect): SilencedCmd = new SilencedCmd(node.redirected(redirect))
  private def merged(redirect: Redirect): MergedCmd     = new MergedCmd(node.redirected(redirect))
  private def same(redirect: Redirect): SingleCmd[A]    = new RedirectableCmd(node.redirected(redirect))

  /** `>path` */
  def redirectStdout(path: Expr[Path]): SilencedCmd = silenced(Redirects.out(path, append = false))

  /** `>>path` */
  def appendStdout(path: Expr[Path]): SilencedCmd = silenced(Redirects.out(path, append = true))

  /** `>path 2>&1`: standard output and standard error to one file. */
  def redirectAllTo(path: Expr[Path], append: Boolean = false): SilencedCmd =
    silenced(Redirects.out(path, append)).stderrToStdout

  /** `>/dev/null 2>&1` */
  def discardAll: SilencedCmd = silenced(Redirects.outToNull).stderrToStdout

  /** `1>&2` */
  def stdoutToStderr: SilencedCmd = silenced(Redirects.outToErr)

  /** `1>&-` */
  def closeStdout: SilencedCmd = silenced(Redirects.closeOut)

  /** `2>&1`: standard output now also carries the error messages, so it can be any text. */
  def stderrToStdout: MergedCmd = merged(Redirects.errToOut)

  /** `2>path` */
  def redirectStderr(path: Expr[Path]): SingleCmd[A] = same(Redirects.err(path))

  /** `<path` */
  def stdinFrom(path: Expr[Path]): SingleCmd[A] = same(Redirects.in(path))

  /** A custom file descriptor may lead to standard output, so it can carry any text afterwards. */
  def redirectFd(r: RedirectSpec): MergedCmd = merged(r.node)

/** A command whose standard output went elsewhere. `2>&1` now follows it there, so it stays Silent. */
final class SilencedCmd private[emitsh] (
    private[emitsh] val node: Ast.Pipeline & Ast.Redirectable
) extends Pipeline[Silent]:
  private[emitsh] def pipeline: Ast.Pipeline = node

  private def add(redirect: Redirect): SilencedCmd = new SilencedCmd(node.redirected(redirect))

  def redirectStdout(path: Expr[Path]): SilencedCmd = add(Redirects.out(path, append = false))
  def appendStdout(path: Expr[Path]): SilencedCmd   = add(Redirects.out(path, append = true))
  def stdoutToStderr: SilencedCmd                   = add(Redirects.outToErr)
  def closeStdout: SilencedCmd                      = add(Redirects.closeOut)
  def stderrToStdout: SilencedCmd                   = add(Redirects.errToOut)
  def redirectStderr(path: Expr[Path]): SilencedCmd = add(Redirects.err(path))
  def stdinFrom(path: Expr[Path]): SilencedCmd      = add(Redirects.in(path))
  def redirectFd(r: RedirectSpec): MergedCmd        = new MergedCmd(node.redirected(r.node))

/** A command with something else sent to its standard output. Redirecting standard output afterwards
  * does not take that along, so it never becomes Silent again.
  */
final class MergedCmd private[emitsh] (
    private[emitsh] val node: Ast.Pipeline & Ast.Redirectable
) extends Pipeline[Str]:
  private[emitsh] def pipeline: Ast.Pipeline = node

  private def add(redirect: Redirect): MergedCmd = new MergedCmd(node.redirected(redirect))

  def redirectStdout(path: Expr[Path]): MergedCmd = add(Redirects.out(path, append = false))
  def appendStdout(path: Expr[Path]): MergedCmd   = add(Redirects.out(path, append = true))
  def stdoutToStderr: MergedCmd                   = add(Redirects.outToErr)
  def closeStdout: MergedCmd                      = add(Redirects.closeOut)
  def redirectStderr(path: Expr[Path]): MergedCmd = add(Redirects.err(path))
  def stdinFrom(path: Expr[Path]): MergedCmd      = add(Redirects.in(path))
  def redirectFd(r: RedirectSpec): MergedCmd      = add(r.node)

/** Any single command of which no more is known: a redirected one, a call of a function, or `read`. */
private[emitsh] final class RedirectableCmd[+A <: Str](
    private[emitsh] val node: Ast.Pipeline & Ast.Redirectable
) extends SingleCmd[A]

/** A program and its arguments. */
final class Command[+A <: Str] private[emitsh] (
    private[emitsh] val node: Ast.Pipeline.Cmd
) extends SingleCmd[A]

extension (left: AndOr[Silent])
  /** A silent command adds nothing to what `right` prints, so the type of `right` is kept (SR-6). */
  @targetName("silentAndThen")
  def &&[B <: Str](right: AndOr[B]): AndOr[B] = new AndOrList(Ast.AndOr.And(left.ast, right.ast))

extension [A <: Str](left: AndOr[A])
  /** Both sides may print, one after the other: the result is any text. */
  def &&(right: AndOr[?]): AndOr[Str] = new AndOrList(Ast.AndOr.And(left.ast, right.ast))

  /** `left` may print before it fails and `right` runs: the result is any text. */
  def ||(right: AndOr[?]): AndOr[Str] = new AndOrList(Ast.AndOr.Or(left.ast, right.ast))
