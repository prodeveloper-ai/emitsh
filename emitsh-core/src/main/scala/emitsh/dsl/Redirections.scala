package emitsh.dsl

import emitsh.ast as Ast
import emitsh.ast.Fd
import emitsh.macros.{Checked, LiteralMacro}
import emitsh.target.{Capability, Posix2017}
import emitsh.types.*

/** Redirections for a compound statement, as in `whileRead("line", Redirect.stdinFrom(file))`, for `execRedirects`, and for
  * the `redirectFd` of a command. The shell applies them from left to right.
  *
  * A file descriptor is a number from 0 to 9: 0 is standard input, 1 standard output and 2 standard error.
  *
  * If a file cannot be opened, the shell prints an error and does not run the statement. BusyBox and Bash 3.2 then go on after a
  * compound statement, also under `set -e`. To be sure that the script ends, open the file with `execRedirects`, which ends it in
  * every shell under `set -e`: `execRedirects(Redirect.read(3, file))`, and then `whileRead("line", Redirect.duplicateInput(0, 3))`.
  */
object Redirect:
  /** `<path` */
  def stdinFrom(path: Expr[Path]): RedirectSpec = read(0, path)

  /** `>path` */
  def stdoutTo(path: Expr[Path]): RedirectSpec = write(1, path)

  /** `>>path` */
  def appendStdout(path: Expr[Path]): RedirectSpec = append(1, path)

  /** `2>path` */
  def stderrTo(path: Expr[Path]): RedirectSpec = write(2, path)

  /** `2>&1`: standard error goes where standard output goes at this point. */
  val stderrToStdout: RedirectSpec = duplicate(2, 1)

  /** `>&2` */
  val stdoutToStderr: RedirectSpec = duplicate(1, 2)

  /** `<<EOF`: the text as standard input. */
  def hereDoc(text: HereDoc): RedirectSpec = hereDoc(0, text)

  /** `3<path` */
  def read(fd: Int, path: Expr[Path]): RedirectSpec = new RedirectSpec(Ast.Redirect.FromFile(descriptor(fd), path.word))

  /** `3>path`, which empties the file first. */
  def write(fd: Int, path: Expr[Path]): RedirectSpec =
    new RedirectSpec(Ast.Redirect.ToFile(descriptor(fd), path.word, append = false))

  /** `3>>path` */
  def append(fd: Int, path: Expr[Path]): RedirectSpec =
    new RedirectSpec(Ast.Redirect.ToFile(descriptor(fd), path.word, append = true))

  /** `3>&1`: what is written to `fd` goes where `to` goes at this point. */
  def duplicate(fd: Int, to: Int): RedirectSpec = new RedirectSpec(Ast.Redirect.Dup(descriptor(fd), descriptor(to)))

  /** `0<&3`: `fd` reads from where `from` reads. */
  def duplicateInput(fd: Int, from: Int): RedirectSpec =
    new RedirectSpec(Ast.Redirect.Dup(descriptor(fd), descriptor(from), isInput = true))

  /** `3>&-` */
  def close(fd: Int): RedirectSpec = new RedirectSpec(Ast.Redirect.Close(descriptor(fd)))

  /** `3<<EOF` */
  def hereDoc(fd: Int, text: HereDoc): RedirectSpec = new RedirectSpec(text.on(descriptor(fd)))

  private[emitsh] def descriptor(fd: Int): Fd = fd match
    case 0     => Fd.Stdin
    case 1     => Fd.Stdout
    case 2     => Fd.Stderr
    case other => Fd.Custom(other)

/** A here-document that says exactly `body`: `<<'EOF'`. The shell always ends it with a newline, so one is added if `body` has
  * none at its end. `delimiter` must be no line of the text.
  */
inline def hereDocLiteral(inline delimiter: String, inline body: String): HereDoc =
  checkedHereDocLiteral(LiteralMacro.checkHereDoc(delimiter, body), body)

/** What [[hereDocLiteral]] expands to in the caller's code; only its check can make `delimiter`. */
def checkedHereDocLiteral(delimiter: Checked[LiteralMacro.HereDocDelimiter, String], body: String): HereDoc =
  val _ = Ast.Word.lit(body)
  new HereDoc(delimiter.proven, Left(body))

/** A here-document with values in it: `<<EOF`, as in `hereDocExpanded("EOF", str"name=$name")`. The texts around the values stay
  * as they are written. The shell always ends it with a newline: one is added, unless `body` ends with a text that has one.
  */
inline def hereDocExpanded(inline delimiter: String, body: Expr[Str]): HereDoc =
  checkedHereDocExpanded(LiteralMacro.checkHereDoc(delimiter), body)

/** What [[hereDocExpanded]] expands to in the caller's code; only its check can make `delimiter`. */
def checkedHereDocExpanded(delimiter: Checked[LiteralMacro.HereDocDelimiter, String], body: Expr[Str]): HereDoc =
  HereDoc.checkExpanded(body.word)
  new HereDoc(delimiter.proven, Right(body.word))

/** Changes the file descriptors of the script itself from here on: `exec 3>&1`. If a file cannot be opened, the script ends under
  * `set -e`. Without it, Bash goes on, except as `bash --posix`.
  */
def execRedirects(first: RedirectSpec, more: RedirectSpec*)(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Ast.Stmt.ExecRedirects((first +: more).map(_.node).toList))
