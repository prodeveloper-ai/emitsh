package emitsh.dsl

import emitsh.ast.{AndOr, AssignRhs, OwnCommand, Pipeline, Stmt, Word}
import emitsh.macros.{Checked, IdentMacro}
import emitsh.target.{Capability, Posix2017, ShellTarget}
import emitsh.types.*

/** Reads a line from standard input into the variable, as it is: `IFS= read -r name`.
  *
  * It fails at the end of the input. If the last line has no newline, the variable holds that line although `readLine` fails, as
  * `read` does in the shell. [[whileRead]] and [[defineRead]] take such a line; with `readLine`, ask for it:
  * `loopWhile(succeeds(readLine(line)) || nonEmpty(line))`.
  *
  * The shell runs a pipe, a capture and a background job in copies of itself, so the script would not get the line; compiling that is
  * refused.
  */
def readLine(target: Var[Str]): SingleCmd[Silent] = read(target, ReadMode.Line)

/** Reads a line as the shell does by default: `read name`. It drops blanks around the line, takes a backslash for an escape, and joins
  * a line that ends in one with the next.
  */
def readLineRaw(target: Var[Str]): SingleCmd[Silent] = read(target, ReadMode.RawLine)

/** What one `read` takes: a line as it is, a line as `read` without options has it, or in Bash all up to a NUL character. */
private[emitsh] enum ReadMode:
  case Line, RawLine, Nul

private[emitsh] def read(target: Var[Str], mode: ReadMode): SingleCmd[Silent] =
  new RedirectableCmd(
    Pipeline.ReadInto(target.name, target.ownerScopeId, mode == ReadMode.RawLine, mode == ReadMode.Nul, Nil)
  )

/** Declares a variable and reads a line into it, also a last line without a newline. If there is no line, the script ends under
  * `set -e`, without a message; to handle that, define the variable with an empty text and write `run(readLine(line) || ...)`.
  */
inline def defineRead(inline name: String)(using Builder[Posix2017, Capability]): Var[Str] =
  checkedDefineRead(IdentMacro.checkVarName[Posix2017](name), rawMode = false)

/** [[defineRead]] with [[readLineRaw]]. */
inline def defineReadRaw(inline name: String)(using Builder[Posix2017, Capability]): Var[Str] =
  checkedDefineRead(IdentMacro.checkVarName[Posix2017](name), rawMode = true)

/** What [[defineRead]] expands to in the caller's code; only its check can make `name`. */
def checkedDefineRead(name: Checked[IdentMacro.VarName, String], rawMode: Boolean)(using
    b: Builder[Posix2017, Capability]
): Var[Str] = defineWith(name, if rawMode then ReadMode.RawLine else ReadMode.Line)

private[emitsh] def defineWith(name: Checked[IdentMacro.VarName, String], mode: ReadMode)(using
    b: Builder[Posix2017, Capability]
): Var[Str] =
  val variable = empty(name)
  val isLine   = Command.own[Silent](OwnCommand.Test, "-n", variable, "]")
  b.emit(Stmt.Run(AndOr.Or(read(variable, mode).ast, isLine.ast)))
  variable

/** Runs the body for every line of standard input, or of the input that the redirections give:
  * `whileRead("line", Redirect.stdinFrom(file)): line => ...`.
  *
  * A last line without a newline is a line too: `while IFS= read -r line || [ -n "$line" ]; do`. The commands in the body have the
  * same standard input, and one that reads it, as ssh does, takes lines away from the loop. Give such a command
  * `.stdinFrom(path("/dev/null"))`.
  *
  * A here-document always ends with a newline, so one of an empty text has one empty line, and the body runs once. For a text that
  * can be empty, write the loop inside `when(nonEmpty(text))`.
  */
inline def whileRead[T <: ShellTarget, C <: Capability](inline name: String, redirects: RedirectSpec*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Var[Str] => Unit): Unit =
  checkedWhileRead(IdentMacro.checkVarName[Posix2017](name), false, redirects*)(body)

/** [[whileRead]] with [[readLineRaw]]. */
inline def whileReadRaw[T <: ShellTarget, C <: Capability](inline name: String, redirects: RedirectSpec*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Var[Str] => Unit): Unit =
  checkedWhileRead(IdentMacro.checkVarName[Posix2017](name), true, redirects*)(body)

/** What [[whileRead]] expands to in the caller's code; only its check can make `name`. */
def checkedWhileRead[T <: ShellTarget, C <: Capability](
    name: Checked[IdentMacro.VarName, String],
    rawMode: Boolean,
    redirects: RedirectSpec*
)(using b: Builder[T, C])(body: Builder[T, C] ?=> Var[Str] => Unit): Unit =
  loopWith(name, if rawMode then ReadMode.RawLine else ReadMode.Line, redirects)(body)

private[emitsh] def loopWith[T <: ShellTarget, C <: Capability](
    name: Checked[IdentMacro.VarName, String],
    mode: ReadMode,
    redirects: Seq[RedirectSpec]
)(using b: Builder[T, C])(body: Builder[T, C] ?=> Var[Str] => Unit): Unit =
  val variable = empty(name)
  loopWhile(succeeds(read(variable, mode)) || nonEmpty(variable), redirects*)(body(variable))

/** A variable has a value before anything reads into it. */
private def empty(name: Checked[IdentMacro.VarName, String])(using b: Builder[?, ?]): Var[Str] =
  b.emit(Stmt.Assign(name.proven, b.scopeId, AssignRhs.WordRhs(Word.lit(""), Nil), isNumber = false))
  new Var(name.proven, b.scopeId)
