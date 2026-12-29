package emitsh.ext

import emitsh.ast as Ast
import emitsh.macros.{Checked, IdentMacro, TypeMacro}
import emitsh.target.{CapEntry, CapSpec, Capability}
import emitsh.types.*

// What a library needs to wrap a command-line tool. A wrapper states what the tool prints and what the
// host must have; emitsh cannot verify either claim.

/** A command that prints an `A`. The type is always written: `typedCmd[Path]("pwd", "-P")`. The program is a name, or a path
  * that is known only when the script runs.
  *
  * The type is the author's claim, which nothing verifies. So it cannot be a number: Bash runs the commands in a text
  * that it calculates with, and only `parseNum` tells whether the text is a number. A generic helper that passes its own
  * type on is an `inline def`.
  */
inline def typedCmd[A <: Str](program: String | Expr[Path], args: WordArg*): Command[A] =
  checkedTypedCmd(TypeMacro.checkClaimable[A]("typedCmd"), program, args*)

/** What [[typedCmd]] expands to in the caller's code; only its check can make the token. */
def checkedTypedCmd[A <: Str](
    claim: Checked[TypeMacro.Claimable[A], String],
    program: String | Expr[Path],
    args: WordArg*
): Command[A] =
  claim.proven
  Command.of(wordOf(program), args)

/** A command that prints nothing on standard output. */
def silentCmd(program: String, args: WordArg*): Command[Silent] = Command.of(Ast.Word.lit(program), args)

/** A command that prints nothing, for a program whose path is known only when the script runs. */
def silentCmd(program: Expr[Path], args: WordArg*): Command[Silent] = Command.of(program.word, args)

/** A text as a value of a library's own type, such as `typedLit[GitSha]("4b825dc")`. The type must be
  * concrete and must not be one of emitsh (AR-6).
  *
  * A type declared as `opaque type Tag <: Str = Str` can be used here only outside the scope that defines it:
  * inside, Scala sees Tag as Str itself.
  */
inline def typedLit[A <: Str](value: String): Expr[A] = checkedLit(TypeMacro.checkCustomStr[A](value))

/** What [[typedLit]] expands to in the caller's code; only its check can make the argument. */
def checkedLit[A <: Str](text: Checked[TypeMacro.CustomStr[A], String]): Expr[A] =
  new WordExpr(Ast.Word.lit(text.proven))

/** A utility that the host must have, for `Target.withCaps`. `id` is its name in the header of the script,
  * and `startupCheck` a command that succeeds where the utility is present (FR-29).
  */
inline def declareCapability[C <: Capability](
    inline id: String,
    startupCheck: Option[AndOr[?]] = None,
): CapSpec[C] = checkedCapability(IdentMacro.checkCapId[C](id), startupCheck)

/** What [[declareCapability]] expands to in the caller's code; only its check can make `id`. */
def checkedCapability[C <: Capability](
    id: Checked[IdentMacro.CapId[C], String],
    startupCheck: Option[AndOr[?]]
): CapSpec[C] =
  new CapSpec(Set(CapEntry(id.proven, startupCheck.map(_.ast))))
