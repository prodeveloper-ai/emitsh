package emitsh.types

import emitsh.ast as Ast
import emitsh.ast.ParamOp
import emitsh.dsl.Builder
import emitsh.macros.IdentMacro
import emitsh.target.{Bash32, Capability, Posix2017, ShellTarget}

/** A value of the shell that is always one word. It is covariant: an `Expr[Path]` is an `Expr[Str]`. */
sealed trait Expr[+A <: Str] extends NoText:
  private[emitsh] def word: Ast.Word

/** An expression that is no more than its word. */
private[emitsh] final class WordExpr[+A <: Str](private[emitsh] val word: Ast.Word) extends Expr[A]

/** What commands print, without the trailing newlines: `$(...)`.
  *
  * It is no Expr. The shell looks at the status of the commands only where the capture is the whole value of a variable;
  * inside a word or an argument it ignores a failure and goes on with an empty text, so that
  * `rm -rf "$(cat no-such-file)/cache"` removes `/cache`. So a capture goes to `define` or `:=` (SR-7).
  */
final class Capture[+A <: Str] private[emitsh] (
    private[emitsh] val commands: Ast.AndOr,
    status: Ast.PipeStatus,
) extends NoText:
  private[emitsh] def word: Ast.Word = Ast.Word(Ast.WordPart.Capture(commands, status))

  /** The capture as a part of a word, an argument or another capture, where the shell may ignore that its commands
    * failed. The value is then empty, or what they printed before. This covers a pipe in the capture too, so it needs no
    * [[unsafeLastStatus]].
    */
  def unsafeInline: Expr[A] =
    val asked = if status == Ast.PipeStatus.Every then Ast.PipeStatus.Unasked else status
    new WordExpr(new Capture(commands, asked).word)

  /** The capture of a pipe of which only the last command counts: `capture(a | b).unsafeLastStatus`. If `a` fails, the
    * script goes on with what `b` printed, and an `orElse` does not run. A POSIX shell has no other way, and such a pipe is refused there
    * without this. In Bash the capture turns `pipefail` off for itself. It is also the way for a `b` that does not read to the end, such
    * as `head`: `pipefail` would take the signal that ends `a` then for a failure.
    */
  def unsafeLastStatus: Capture[A] = new Capture(commands, Ast.PipeStatus.Last)

  /** What to do when the commands fail, as in `capture(...) orElse exit(1)` (SR-7). */
  infix def orElse[T <: ShellTarget, C <: Capability](using
      b: Builder[T, C]
  )(fallback: Builder[T, C] ?=> Unit): WithFallback[A] =
    new WithFallback(this, b.block(fallback))

object Capture:
  /** Never compiles: it only explains what is wrong where a capture stands for a value. */
  inline given inAWord: Conversion[Capture[Str], Expr[Nothing]] = scala.compiletime.error(
    "A capture cannot stand inside a word, an argument or another capture: the shell ignores a $(...) that fails there, also " +
      "under set -e, and goes on with an empty text. Give it to a variable first, and use the variable: " +
      "val x = define(\"x\", capture(...) orElse exit(1)). For a number, write " +
      "val n = define(\"n\", parseNum(capture(...)) orElse exit(1)). Where a failure may be ignored, write capture(...).unsafeInline."
  )

/** A capture and what runs when it fails. It is not an Expr: it can be assigned to a variable, where the
  * shell runs the fallback, but not used inside a word, where the shell would ignore the failure.
  */
final class WithFallback[+A <: Str] private[emitsh] (
    private[emitsh] val capture: Capture[A],
    private[emitsh] val fallback: List[Ast.Stmt],
) extends NoText

object WithFallback:
  /** Never compiles: it only explains what is wrong where a capture with a fallback stands for a value. */
  inline given inAWord: Conversion[WithFallback[Str], Expr[Nothing]] = scala.compiletime.error(
    "A capture with its fallback is no word: the shell runs a fallback only for the whole value of a variable. Write " +
      "val x = define(\"x\", capture(...) orElse exit(1)), and use x here."
  )

/** A parameter of the shell, read as `$name`. Its methods are the expansions `${name...}`, which give a value and leave the
  * parameter as it is. A method that takes a word takes no capture, whose failure the shell would ignore there.
  */
sealed trait ParamRef[+A <: Str] extends Expr[A]:
  /** The name that its author gave it. In a function the shell knows a variable by a longer one, so a command such as `read` cannot
    * take this name to change it.
    */
  def name: String
  private[emitsh] def target: Ast.WordPart.VarRef | Ast.WordPart.SpecialParam
  private[emitsh] def expand[B <: Str](op: ParamOp): Expr[B] =
    for
      case Ast.WordPart.AnsiC(escaped) <- Ast.Tree.all(Ast.Tree.operand(op).toList) if Ast.AnsiC.decode(escaped).isEmpty
    do
      throw IllegalArgumentException(
        s"the word in this expansion of \"$name\" holds $$'$escaped', with a byte that is no character of ASCII, and Bash does not know " +
          "these quotes there. Give the text to a variable with define first, and use that."
      )
    if Ast.Tree.operand(op).exists(_.parts.exists(_.isInstanceOf[Ast.WordPart.RawExpr])) then
      throw IllegalArgumentException(
        s"the word in this expansion of \"$name\" holds raw shell code, and its quotes would mean something else there. Give it to a " +
          "variable with define first, and use that."
      )
    new WordExpr(Ast.Word(Ast.WordPart.ParamExpand(target, op)))

  /** `${name:+word}`: `word` if the parameter is set and not empty, and otherwise an empty text. */
  def alt(word: Arg): Expr[Str] = expand(ParamOp.Alt(wordOf(word)))

  /** `${#name}`: how many characters the value has. dash counts bytes, so a letter such as é counts twice there. */
  def length: Expr[Num] = expand(ParamOp.Length)

  /** `${name#pattern}`: the value without the shortest start that matches, or all of it if none does.
    *
    * With `set -u` an argument or a variable of the environment that is not set ends the script, except in Bash 3.2, where the
    * result is an empty text. Give it to a variable with `define` first, which ends the script everywhere.
    */
  def stripPrefix(pattern: Pattern): Expr[Str] = strip(prefix = true, longest = false, pattern)

  /** `${name##pattern}`: the value without the longest start that matches. See [[stripPrefix]]. */
  def stripLongestPrefix(pattern: Pattern): Expr[Str] = strip(prefix = true, longest = true, pattern)

  /** `${name%pattern}`: the value without the shortest end that matches. See [[stripPrefix]]. */
  def stripSuffix(pattern: Pattern): Expr[Str] = strip(prefix = false, longest = false, pattern)

  /** `${name%%pattern}`: the value without the longest end that matches. See [[stripPrefix]]. */
  def stripLongestSuffix(pattern: Pattern): Expr[Str] = strip(prefix = false, longest = true, pattern)

  private def strip(prefix: Boolean, longest: Boolean, pattern: Pattern): Expr[Str] =
    expand(ParamOp.Strip(prefix, longest, pattern.node))

object ParamRef:
  // Extensions, because the word must be of the very type of the parameter, which a method of a covariant type cannot ask for.
  extension [A <: Str](parameter: ParamRef[A])
    /** `${name:-word}`: the value, or `word` if the parameter is not set or empty. */
    def orDefault[V](word: V)(using w: WordOf[V, A]): Expr[A] =
      parameter.expand(ParamOp.Default(colon = true, w.wordOf(word)))

    /** `${name-word}`: the value, also an empty one, or `word` if the parameter is not set. */
    def orDefaultUnset[V](word: V)(using w: WordOf[V, A]): Expr[A] =
      parameter.expand(ParamOp.Default(colon = false, w.wordOf(word)))

    /** `${name:?message}`: the value; if the parameter is not set or empty, the shell prints the message and ends. In a capture, a
      * pipe or a subshell only that ends.
      */
    def orFail(message: Arg): Expr[A] = parameter.expand(ParamOp.OrFail(emitsh.types.wordOf(message)))

/** `$1`, `$2` and so on. `ownerScopeId` is the function that has it as a parameter of this type. Without one it is whatever
  * argument stands there where the expression is used.
  */
final class PositionalParam[+A <: Str] private[emitsh] (
    val index: Int,
    private[emitsh] val ownerScopeId: Option[Ast.ScopeId] = None,
) extends ParamRef[A]:
  def name: String                                      = index.toString
  private[emitsh] def target: Ast.WordPart.SpecialParam = Ast.WordPart.SpecialParam(name, ownerScopeId)
  private[emitsh] def word: Ast.Word                    = Ast.Word(target)

/** A parameter that a function has moved to a variable of its own, because `"$@"` holds only the arguments after it. */
private[emitsh] final class LocalParam[+A <: Str](
    val name: String,
    ownerScopeId: Ast.ScopeId,
) extends ParamRef[A]:
  private[emitsh] def target: Ast.WordPart.VarRef = Ast.WordPart.VarRef(name, Some(ownerScopeId))
  private[emitsh] def word: Ast.Word              = Ast.Word(target)

/** A variable of the script. It is made together with its first value, so it is never unset (SR-3).
  *
  * It is invariant: were a `Var[Path]` a `Var[Str]`, any text could be assigned to it (SR-2).
  */
final class Var[A <: Str] private[emitsh] (
    val name: String,
    private[emitsh] val ownerScopeId: Ast.ScopeId,
) extends ParamRef[A]:
  private[emitsh] def target: Ast.WordPart.VarRef = Ast.WordPart.VarRef(name, Some(ownerScopeId))
  private[emitsh] def word: Ast.Word              = Ast.Word(target)

  /** Gives the variable another value of its own type: `name=value`. */
  def :=[V](value: V)(using a: Assignable[V, A], b: Builder[Posix2017, Capability]): Unit =
    b.emit(Ast.Stmt.Reassign(name, Some(ownerScopeId), a.valueOf(value)))

  /** `${name:=word}`: the value; if it is empty, `word`, which the variable gets as well.
    *
    * The variable gets it only where the script itself evaluates the expression, as in `run(cmd(":", v.assignDefault("x")))`. In a
    * capture, a pipe, a background job, a redirection or a here-document it can stay empty.
    */
  def assignDefault[V](word: V)(using w: WordOf[V, A]): Expr[A] = expand(ParamOp.AssignDefault(w.wordOf(word)))

/** A variable the script takes from its environment, so its caller decides whether it is set (SR-4). */
final class EnvVar[A <: Str] private[emitsh] (
    val name: String
) extends ParamRef[A]:
  private[emitsh] def target: Ast.WordPart.VarRef = Ast.WordPart.VarRef(name, None)
  private[emitsh] def word: Ast.Word              = Ast.Word(target)

  /** Gives the variable another value: `NAME=value`. Commands see it if the variable came from the environment, and otherwise
    * after `exportVar`.
    */
  def :=[V](value: V)(using a: Assignable[V, A], b: Builder[Posix2017, Capability]): Unit =
    requireWritable("given a value")
    b.emit(Ast.Stmt.Reassign(name, None, a.valueOf(value)))

  /** `${NAME:=word}`: the value; if the variable is not set or empty, `word`, which the variable gets as well. See
    * [[Var.assignDefault]] for where it does.
    */
  def assignDefault[V](word: V)(using w: WordOf[V, A]): Expr[A] =
    requireWritable("given a value")
    expand(ParamOp.AssignDefault(w.wordOf(word)))

  /** Any variable can be read, so its name does not tell that the script may not change it. */
  private[emitsh] def requireWritable(what: String): Unit =
    if IdentMacro.ReadOnly(name) then
      throw IllegalArgumentException(
        s"\"$name\" cannot be $what: it is read-only in Bash. Use a variable of another name."
      )
    if IdentMacro.NotKept(name) then
      throw IllegalArgumentException(
        s"\"$name\" cannot be $what: the shell sets it for its own use, so a script cannot rely on what it does with it. Use a " +
          "variable of another name."
      )

/** An indexed array of Bash, which `emitsh.bash32.defineArray` makes. It is no Expr: it is not one word.
  *
  * Its operations are there only in a script or a function for `Target.Bash32`. An index is a number, never a text: Bash calculates
  * with it, and would run the commands in a text such as `x[$(id)]`.
  */
final class ArrayVar[A <: Str] private[emitsh] (
    val name: String,
    private[emitsh] val ownerScopeId: Ast.ScopeId,
) extends NoText:
  /** `${name[index]}`: one element, counted from 0.
    *
    * With `set -u` the script ends if there is none at this index. An index below 0 ends it in Bash 3.2 and counts from the end in a newer
    * one, so check a number that is calculated.
    */
  def apply(index: NumArg)(using b: Builder[Bash32, Capability]): Expr[A] =
    val _ = b.targetId
    new WordExpr(Ast.Word(Ast.WordPart.ArrayElem(name, ownerScopeId, at(index))))

  /** `${#name[@]}`: how many elements there are. */
  def length(using b: Builder[Bash32, Capability]): Expr[Num] =
    val _ = b.targetId
    new WordExpr(Ast.Word(Ast.WordPart.ArrayLen(name, ownerScopeId)))

  /** All elements, each as one word, for the arguments of a command or the items of a loop: `cmd("rm", "--", files.all)`. An empty array
    * gives no word at all.
    */
  def all(using b: Builder[Bash32, Capability]): Spread[A] =
    val _ = b.targetId
    new AllElements(Ast.ArgItem.AllArray(name, ownerScopeId))

  /** `name+=(...)`: adds elements at the end. */
  def append[V](items: V*)(using e: Elements[V, A], b: Builder[Bash32, Capability]): Unit =
    b.emit(Ast.Stmt.ArrayAppend(name, ownerScopeId, ArrayVar.itemsOf(items)))

  /** `name[index]=value`, written `files(0) = value`. An index after the end leaves a gap, which counts for nothing in [[length]] and
    * [[all]].
    */
  def update[V](index: NumArg, value: V)(using w: WordOf[V, A], b: Builder[Bash32, Capability]): Unit =
    b.emit(Ast.Stmt.ArraySet(name, ownerScopeId, at(index), w.wordOf(value)))

  private def at(index: NumArg): Ast.ArithExpr = index match
    case n: Int if n < 0 =>
      throw IllegalArgumentException(
        s"\"$name\" has no element $n for every Bash: 3.2 ends the script there, and a newer one counts from the end. Write " +
          s"$name($name.length - ${-n.toLong}) for the element from the end."
      )
    case _ => arithmeticOf(index)

private[emitsh] object ArrayVar:
  def itemsOf[V, A <: Str](items: Seq[V])(using e: Elements[V, A]): List[Ast.ArgItem] =
    val made = items.map(e.itemOf).toList
    Ast.Tree.all(made).foreach:
      case Ast.WordPart.Lit(text)      => checkControl(text)
      case Ast.WordPart.AnsiC(escaped) => Ast.AnsiC.decode(escaped).foreach(checkControl)
      case _                           => ()
    made

  private def checkControl(text: String): Unit =
    for code <- text.find(c => c == '\u0001' || c == '\u007f').map(_.toInt) do
      throw IllegalArgumentException(
        f"an element of this array holds the character U+$code%04X, which Bash 3.2 writes twice there. Give the text to a variable " +
          "with define first, and use that."
      )
