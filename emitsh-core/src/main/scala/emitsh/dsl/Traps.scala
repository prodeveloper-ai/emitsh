package emitsh.dsl

import emitsh.ast.{Signal, Stmt}
import emitsh.target.{Capability, Mktemp, Posix2017, ShellTarget}
import emitsh.types.{Path, Var}

/** Runs the body when one of these signals comes, or with `Signal.EXIT` when the script ends: `trap '...' INT TERM`.
  * {{{
  *   onTrap(Signal.EXIT)(run(cmd("rm", "-f", "--", lock)))
  *   onTrap(Signal.INT, Signal.TERM)(exit(1)) // the end of the script then runs the first one
  * }}}
  * After a signal the script goes on where it was, unless the body ends with `exit`. While the script waits for a program, the body
  * runs only when that has ended; Ctrl-C reaches the program too.
  *
  * A signal that ends the script skips the body for `Signal.EXIT` in dash and BusyBox, unless the signal has a trap with `exit`, as
  * above. And a signal interrupts `waitFor` and `readLine`, so beside those a trap has to end with `exit`.
  *
  * The shell keeps one action for a signal, so a script sets each once. The body can use the variables that are there before it, and
  * `defineLastStatus` as its first statement gives the status that the script ends with. It cannot use the arguments of the script,
  * because `$1` is that of whatever function is running at that moment.
  */
def onTrap[T <: ShellTarget, C <: Capability](first: Signal, more: Signal*)(using
    b: Builder[T, C]
)(body: Builder[T, C] ?=> Unit): Unit = b.emit(Stmt.Trap(b.block(body), (first +: more).distinct.toList))

/** Takes the action of these signals away: `trap - INT TERM`. A signal then ends the script, as it does without a trap. */
def resetTrap(first: Signal, more: Signal*)(using b: Builder[Posix2017, Capability]): Unit =
  b.emit(Stmt.ResetTrap((first +: more).distinct.toList))

/** Makes a new empty folder for temporary files, in `$TMPDIR` or else in `/tmp`, and gives back a variable with its path.
  *
  * The script removes it when it ends, also when a failure ends it, or HUP, INT or TERM. It remembers the path by itself: another
  * value for the variable changes nothing about what is removed. After QUIT the folder stays, for a look at what went wrong. If the
  * folder cannot be made, the script ends with status 1, and a function with it.
  *
  * The folder is called `prefix.` and six random characters, and the variable `tmp_` and the prefix, so each folder of a script needs
  * a prefix of its own. `prefix` consists of letters and digits of ASCII, `.`, `_` and `-`.
  */
def mktempDir(prefix: String)(using b: Builder[Posix2017, Mktemp]): Var[Path] =
  if !prefix.matches("[A-Za-z0-9._-]+") then
    throw IllegalArgumentException(
      s"mktempDir takes the start of a name, made of letters and digits of ASCII, dots, dashes and underscores, and this is \"$prefix\". " +
        "The folder itself goes to where TMPDIR of the environment says."
    )
  val name = s"tmp_${prefix.replaceAll("[.-]", "_")}"
  b.emit(Stmt.TempDir(prefix, name, b.scopeId))
  new Var(name, b.scopeId)
