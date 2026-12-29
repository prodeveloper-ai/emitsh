package emitsh.dsl

import emitsh.ast.Stmt
import emitsh.macros.{Checked, IdentMacro, LiteralMacro, TypeMacro}
import emitsh.target.{Capability, Posix2017}
import emitsh.types.*

/** Runs commands as a statement of the script.
  *
  * With `set -e` the script ends when the last command of a list fails, but not when an earlier one does:
  * after `run(a && b)` it goes on although `a` failed. Two `run` statements stop at either.
  */
def run(commands: AndOr[?])(using b: Builder[Posix2017, Capability]): Unit = b.emit(Stmt.Run(commands.ast))

/** Declares a variable with its first value, `name=value`, and gives it back. Because this is the only way to
  * get a variable, none can be read before it has a value (SR-3).
  *
  * A name is defined once in a script, and the variable is used in the block that defines it or in one inside it;
  * compiling the script refuses anything else. A block gives a value to the outside with `:=`.
  *
  * The type of the value is the type of the variable: a String makes a `Var[Str]` and an Int a `Var[Num]`. With
  * `capture(...) orElse exit(1)` as the value, the fallback runs when the captured commands fail.
  */
inline def define[V, A <: Str](inline name: String, value: V)(using
    Assignable[V, A],
    Builder[Posix2017, Capability],
): Var[A] = checkedDefine(IdentMacro.checkVarName[Posix2017](name), TypeMacro.kindOf[A], value)

/** What [[define]] expands to in the caller's code; only its checks can make `name` and `kind`. */
def checkedDefine[V, A <: Str](
    name: Checked[IdentMacro.VarName, String],
    kind: Checked[TypeMacro.Kind[A], String],
    value: V,
)(using
    a: Assignable[V, A],
    b: Builder[Posix2017, Capability],
): Var[A] =
  b.emit(Stmt.Assign(name.proven, b.scopeId, a.valueOf(value), kind.proven == TypeMacro.NumberParam))
  new Var(name.proven, b.scopeId)

/** Declares a variable with the exit status of the command before it: `name=$?`. With `set -e` a failed command ends the
  * script before this, unless something handles the failure, as in `run(a || b)` or in the block of an `orElse`.
  */
inline def defineLastStatus(inline name: String)(using Builder[Posix2017, Capability]): Var[Num] =
  checkedDefineLastStatus(IdentMacro.checkVarName[Posix2017](name))

/** What [[defineLastStatus]] expands to in the caller's code; only its check can make `name`. */
def checkedDefineLastStatus(name: Checked[IdentMacro.VarName, String])(using
    b: Builder[Posix2017, Capability]
): Var[Num] =
  b.emit(Stmt.SaveLastStatus(name.proven, b.scopeId, isDecl = true))
  new Var(name.proven, b.scopeId)

/** Gives a variable the exit status of the command before it: `name=$?`. */
def saveLastStatus(target: Var[Num])(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Stmt.SaveLastStatus(target.name, target.ownerScopeId, isDecl = false))

/** Ends the script with this status, 0 to 255. */
inline def exit(inline code: Int)(using Builder[Posix2017, Capability]): Unit =
  checkedExit(LiteralMacro.checkExitCode(code))

/** Ends the script with a status that is known only when it runs. */
def exit(code: Expr[Num])(using b: Builder[Posix2017, Capability]): Unit = b.emit(Stmt.Exit(Right(code.word)))

/** What `exit` of a number expands to in the caller's code. */
def checkedExit(code: Checked[LiteralMacro.ExitCode, Int])(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Stmt.Exit(Left(code.proven)))

/** `return status`: ends a shell function with this status, 0 to 255. Outside of a function it is refused. */
inline def returnCode(inline code: Int)(using Builder[Posix2017, Capability]): Unit =
  checkedReturn(LiteralMacro.checkExitCode(code))

/** Ends a shell function with a status that is known only when the script runs. */
def returnCode(code: Expr[Num])(using b: Builder[Posix2017, Capability]): Unit = b.emit(Stmt.Return(Right(code.word)))

/** What `returnCode` of a number expands to in the caller's code. */
def checkedReturn(code: Checked[LiteralMacro.ExitCode, Int])(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Stmt.Return(Left(code.proven)))

/** Passes a variable on to the commands that the script starts from here on: `export NAME`. The value is given apart from it, with
  * `define` or `:=`, because the shell ignores a capture that fails in `export NAME=$(...)`.
  */
def exportVar(variable: Var[?] | EnvVar[?])(using b: Builder[Posix2017, Capability]): Unit = b.emit(variable match
  case own: Var[?]      => Stmt.ExportVar(own.name, Some(own.ownerScopeId))
  case other: EnvVar[?] => Stmt.ExportVar(other.name, None))

/** Removes a variable from the environment: `unset -v NAME`. A variable of the script always has a value, so it cannot be removed. */
def unsetEnv(variable: EnvVar[?])(using b: Builder[Posix2017, Capability]): Unit =
  variable.requireWritable("removed")
  b.emit(Stmt.UnsetEnv(variable.name))
