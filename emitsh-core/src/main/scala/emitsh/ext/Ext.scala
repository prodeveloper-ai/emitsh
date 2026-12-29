package emitsh.ext

import scala.annotation.implicitNotFound
import scala.util.NotGiven
import emitsh.ast as Ast
import emitsh.macros.{Checked, IdentMacro, TypeMacro}
import emitsh.target.{CapEntry, CapSpec, Capability}
import emitsh.types.*

// What a library needs to wrap a command-line tool. A wrapper states what the tool prints and what the
// host must have; emitsh cannot verify either claim.

/** Proof that a type was given. Left out, it would be inferred as Nothing, which is below Silent too, so
  * `typedCmd("ls") && next` would claim that `ls` prints nothing.
  */
@implicitNotFound(
  "typedCmd needs the type of what the program prints: write typedCmd[Str](...) for any text, or a more " +
    "exact type such as typedCmd[Path](...)."
)
type Stated[A <: Str] = NotGiven[A =:= Nothing]

/** A command that prints an `A`. The type is always written: `typedCmd[Path]("pwd", "-P")`.
  *
  * It is the author's claim, which nothing verifies. A generic helper that passes its own type parameter on,
  * as in `def tool[A <: Str](arg: String) = typedCmd[A]("tool", arg)`, also gives up the check that the type
  * is written: `tool("x")` compiles, as a command that prints nothing.
  */
def typedCmd[A <: Str](program: String, args: WordArg*)(using Stated[A]): Command[A] =
  command(Ast.Word.lit(program), args)

/** A command that prints an `A`, for a program whose path is known only when the script runs. */
def typedCmd[A <: Str](program: Expr[Path], args: WordArg*)(using Stated[A]): Command[A] =
  command(program.word, args)

/** A command that prints nothing on standard output. */
def silentCmd(program: String, args: WordArg*): Command[Silent] = command(Ast.Word.lit(program), args)

/** A command that prints nothing, for a program whose path is known only when the script runs. */
def silentCmd(program: Expr[Path], args: WordArg*): Command[Silent] = command(program.word, args)

private def command[A <: Str](program: Ast.Word, args: Seq[WordArg]): Command[A] =
  new Command(Ast.Pipeline.Cmd(Nil, program, args.map(argItem).toList, Nil))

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
def checkedCapability[C <: Capability](id: Checked[IdentMacro.CapId[C], String], startupCheck: Option[AndOr[?]]): CapSpec[C] =
  new CapSpec(Set(CapEntry(id.proven, startupCheck.map(_.ast))))
