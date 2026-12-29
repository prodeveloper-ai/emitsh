package emitsh.bash32

import scala.annotation.implicitNotFound
import scala.util.NotGiven
import emitsh.ast as Ast
import emitsh.ast.{Stmt, WordPart}
import emitsh.dsl.{Builder, ReadMode, Redirect, defineWith, loopWith, read}
import emitsh.macros.{Checked, IdentMacro, LiteralMacro, TypeMacro}
import emitsh.target.{Bash32, Capability}
import emitsh.types.*

// What Bash has from 3.2 on and a POSIX shell does not. Every operation asks for the Builder of a Bash target, so none of them compiles
// in a script for Target.Posix2017. One that only gives a value looks at its Builder, so that a null for it fails.

// Arrays ----------------------------------------------------------------------------------------------------

/** Declares an array with these elements, `name=(...)`, and gives it back: `defineArray("args", "-l", allArgs)`. Each value is one
  * element, whatever it holds, and a spread gives as many as it has. The array has the type that all elements share.
  */
inline def defineArray[V, A <: Str](inline name: String, items: V*)(using
    Elements[V, A],
    Builder[Bash32, Capability],
): ArrayVar[A] = checkedDefineArray(IdentMacro.checkVarName[Bash32](name), TypeMacro.kindOf[A], items*)

/** Declares an empty array, `name=()`. Nothing tells the type of its elements, so it is written: `defineArray[Path]("files")`. */
inline def defineArray[A <: Str](inline name: String)(using
    // An ArrayVar is invariant, so without this the compiler would take a type that was left out for Nothing.
    @implicitNotFound(
      "An empty array needs the type of its elements: write defineArray[Str](\"name\") for any text, or a more exact type such as " +
        "defineArray[Path](\"files\")."
    )
    stated: NotGiven[A =:= Nothing],
    b: Builder[Bash32, Capability],
): ArrayVar[A] =
  checkedDefineArray[Expr[A], A](IdentMacro.checkVarName[Bash32](name), TypeMacro.kindOf[A])

/** What [[defineArray]] expands to in the caller's code; only its checks can make `name` and `kind`. */
def checkedDefineArray[V, A <: Str](
    name: Checked[IdentMacro.VarName, String],
    kind: Checked[TypeMacro.Kind[A], String],
    items: V*
)(using
    e: Elements[V, A],
    b: Builder[Bash32, Capability],
): ArrayVar[A] =
  val isNumber = kind.proven == TypeMacro.NumberParam
  b.emit(Stmt.ArrayDecl(name.proven, b.scopeId, ArrayVar.itemsOf(items), isNumber))
  new ArrayVar(name.proven, b.scopeId)

// Conditions ------------------------------------------------------------------------------------------------

extension (value: Expr[Str])
  /** The whole value matches the pattern: `[[ value == pattern ]]`, as in `name.matchesGlob(glob("*.txt"))`. Unlike the name of a file,
    * a text that starts with a dot matches `*` too, and so does one with a slash.
    */
  def matchesGlob(pattern: Pattern)(using b: Builder[Bash32, Capability]): Cond =
    val _ = b.targetId
    new Cond(Ast.Cond.BashGlobMatch(value.word, pattern.node))

  /** A part of the value matches the extended regular expression in the variable `regex`: `[[ value =~ $regex ]]`. With `^` and `$` in it
    * the whole value has to match.
    *
    * It takes a variable, because Bash reads an expression that is written in place in another way: `define("version", "^[0-9]+$")`.
    * Whatever the variable holds is an expression, so never build it from a text that comes from outside. Bash counts one that is no
    * valid expression as no match, without a message, and so `!` of it holds.
    */
  def matchesRegex(regex: ParamRef[Str])(using b: Builder[Bash32, Capability]): Cond =
    val _ = b.targetId
    new Cond(Ast.Cond.BashRegexMatch(value.word, regex.target))

// Words -----------------------------------------------------------------------------------------------------

/** A text with escapes, as Bash reads it in `$'...'`: `ansiC("\\t")` is a tab. The escapes are those that every Bash reads alike, such as
  * `\n`, `\t`, `\e`, `\x1b` and `\033`; any other is refused while this code compiles. Mind that Scala reads a backslash too.
  */
inline def ansiC(inline escaped: String)(using Builder[Bash32, Capability]): Expr[Str] =
  checkedAnsiC(LiteralMacro.checkAnsiC(escaped))

/** What [[ansiC]] expands to in the caller's code; only its check can make `escaped`. */
def checkedAnsiC(escaped: Checked[LiteralMacro.AnsiCText, String])(using b: Builder[Bash32, Capability]): Expr[Str] =
  val _ = b.targetId
  val _ = Ast.Word.lit(escaped.proven)
  new WordExpr(Ast.Word(WordPart.AnsiC(escaped.proven)))

/** `${BASH_SOURCE[0]}`: the path of the file that holds the running code. In a file that another script reads with `.` it is that
  * file, where `scriptPath` is the script. If Bash reads the script from its standard input there is none, and with `set -u` the script
  * ends.
  */
def bashSource0(using b: Builder[Bash32, Capability]): Expr[Path] =
  val _ = b.targetId
  new WordExpr(Ast.Word(WordPart.BashSource0))

// Redirections ----------------------------------------------------------------------------------------------

/** `<<<text` for a compound statement: the text and a newline as standard input. So an empty text is one empty line. */
def hereString(text: Arg)(using b: Builder[Bash32, Capability]): RedirectSpec = hereString(0, text)

/** `3<<<text` */
def hereString(fd: Int, text: Arg)(using b: Builder[Bash32, Capability]): RedirectSpec =
  val _ = b.targetId
  new RedirectSpec(Ast.Redirect.HereString(Redirect.descriptor(fd), wordOf(text)))

/** `< <(commands)` for a compound statement: what the commands print as standard input. In place of a pipe into a loop it lets the loop run
  * in the script itself, so that what it changes stays:
  * {{{
  *   whileReadNul("file", procSubIn(cmd("find", dir, "-print0") || cmd("touch", failed))): file =>
  *     files.append(file)
  * }}}
  * Bash runs the commands in a copy of itself and forgets their status, so a failure of `find` would look like the end of the input. The
  * commands therefore have to say with `||` what happens then: leave a sign that the script looks for, or `|| trueCmd` to accept it.
  * Commands that can fail without it are refused. Where a failure has to stop the script before anything is done, write the output to a file
  * first, and read that.
  */
def procSubIn(commands: AndOr[?])(using b: Builder[Bash32, Capability]): RedirectSpec = procSubIn(0, commands)

/** `3< <(commands)` */
def procSubIn(fd: Int, commands: AndOr[?])(using b: Builder[Bash32, Capability]): RedirectSpec =
  val _ = b.targetId
  HereDoc.checkCaptured(commands.ast)
  new RedirectSpec(Ast.Redirect.ProcSubIn(Redirect.descriptor(fd), commands.ast))

/** `> >(commands)` for a compound statement: the commands read what it prints. The script does not wait for them, so they can still be
  * writing when it goes on, and after its end. Their failure has to be handled as in [[procSubIn]].
  */
def procSubOut(commands: AndOr[?])(using b: Builder[Bash32, Capability]): RedirectSpec = procSubOut(1, commands)

/** `3> >(commands)` */
def procSubOut(fd: Int, commands: AndOr[?])(using b: Builder[Bash32, Capability]): RedirectSpec =
  val _ = b.targetId
  HereDoc.checkCaptured(commands.ast)
  new RedirectSpec(Ast.Redirect.ProcSubOut(Redirect.descriptor(fd), commands.ast))

// Reading ---------------------------------------------------------------------------------------------------

/** Reads all up to the next NUL character into the variable: `IFS= read -r -d '' name`. The names of files can hold any other character,
  * newlines too, so programs separate them with NUL, as `find -print0` does. It fails at the end of the input, as `readLine` does.
  */
def readNul(target: Var[Str])(using b: Builder[Bash32, Capability]): SingleCmd[Silent] =
  val _ = b.targetId
  read(target, ReadMode.Nul)

/** Declares a variable and reads all up to the next NUL character into it, or up to the end of the input if there is none. If the input
  * holds nothing more, the script ends under `set -e`, without a message.
  */
inline def defineReadNul(inline name: String)(using Builder[Bash32, Capability]): Var[Str] =
  checkedDefineReadNul(IdentMacro.checkVarName[Bash32](name))

/** What [[defineReadNul]] expands to in the caller's code; only its check can make `name`. */
def checkedDefineReadNul(name: Checked[IdentMacro.VarName, String])(using b: Builder[Bash32, Capability]): Var[Str] =
  defineWith(name, ReadMode.Nul)

/** Runs the body for every text of the input that ends with a NUL character, and for one after the last NUL:
  * `whileReadNul("file", procSubIn(...)): file => ...`. As with `whileRead`, the commands in the body have the same standard input.
  */
inline def whileReadNul[T <: Bash32, C <: Capability](inline name: String, redirects: RedirectSpec*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Var[Str] => Unit): Unit =
  checkedWhileReadNul(IdentMacro.checkVarName[Bash32](name), redirects*)(body)

/** What [[whileReadNul]] expands to in the caller's code; only its check can make `name`. */
def checkedWhileReadNul[T <: Bash32, C <: Capability](
    name: Checked[IdentMacro.VarName, String],
    redirects: RedirectSpec*
)(using b: Builder[T, C])(body: Builder[T, C] ?=> Var[Str] => Unit): Unit =
  loopWith(name, ReadMode.Nul, redirects)(body)
