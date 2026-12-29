package emitsh.types

import scala.annotation.{implicitNotFound, targetName}
import emitsh.ast as Ast
import emitsh.ast.{Fd, Redirect}
import emitsh.dsl.Builder
import emitsh.macros.{Checked, IdentMacro}
import emitsh.target.{Bash32, Capability}

/** Commands joined with `&&` and `||`. `A` is the type of what they print on standard output. */
sealed trait AndOr[+A <: Str] extends NoText:
  private[emitsh] def ast: Ast.AndOr

  /** Never compiles: it only explains what is wrong with `ls | grep && pwd` and `pwd && ls | grep`. */
  def |(next: AndOr[?])(using never: PipeOfLists): Nothing = never.absurd

/** Has no instance. */
@implicitNotFound(
  "A pipe joins commands, not lists of commands. Scala binds && tighter than |, unlike the shell, so put the pipe " +
    "in parentheses: (ls | grep) && pwd."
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

/** The redirections, in one place for the three kinds of command below. */
private object Redirects:
  def out(path: Expr[Path], append: Boolean): Redirect = Redirect.ToFile(Fd.Stdout, path.word, append)
  def err(path: Expr[Path]): Redirect                  = Redirect.ToFile(Fd.Stderr, path.word, append = false)
  def in(path: Expr[Path]): Redirect                   = Redirect.FromFile(Fd.Stdin, path.word)
  val outToErr: Redirect  = Redirect.Dup(Fd.Stdout, Fd.Stderr)
  val errToOut: Redirect  = Redirect.Dup(Fd.Stderr, Fd.Stdout)
  val closeOut: Redirect  = Redirect.Close(Fd.Stdout)
  val outToNull: Redirect = Redirect.ToFile(Fd.Stdout, Ast.Word.lit("/dev/null"), append = false)

  // Each looks at its Builder, so that a null for one fails.
  def text(value: Arg, b: Builder[Bash32, Capability]): Redirect =
    val _ = b.targetId
    Redirect.HereString(Fd.Stdin, wordOf(value))
  def inProcess(commands: AndOr[?], b: Builder[Bash32, Capability]): Redirect =
    val _ = b.targetId
    HereDoc.checkCaptured(commands.ast)
    Redirect.ProcSubIn(Fd.Stdin, commands.ast)
  def outProcess(commands: AndOr[?], b: Builder[Bash32, Capability]): Redirect =
    val _ = b.targetId
    HereDoc.checkCaptured(commands.ast)
    Redirect.ProcSubOut(Fd.Stdout, commands.ast)

  /** The command with one more redirection. Every redirection of a command is added here, after its `withEnv`. */
  def add(command: Ast.Pipeline & Ast.Redirectable, redirect: Redirect): Ast.Pipeline & Ast.Redirectable =
    CommandEnv.checkRedirect(command, redirect)
    command.redirected(redirect)

/** One command. Its redirections change the type of its output in the order the shell applies them
  * (FR-8): once standard output goes elsewhere the command is Silent, and once something else goes to
  * standard output its type is no longer known.
  *
  * A whole pipe has no redirections: which of its commands would they belong to?
  */
sealed trait SingleCmd[+A <: Str] extends Pipeline[A]:
  private[emitsh] def node: Ast.Pipeline & Ast.Redirectable
  private[emitsh] def pipeline: Ast.Pipeline = node

  private def silenced(redirect: Redirect): SilencedCmd = new SilencedCmd(Redirects.add(node, redirect))
  private def merged(redirect: Redirect): MergedCmd     = new MergedCmd(Redirects.add(node, redirect))
  private def same(redirect: Redirect): SingleCmd[A]    = new RedirectableCmd(Redirects.add(node, redirect))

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

  /** `<<EOF`: the text as standard input. */
  def hereDoc(text: HereDoc): SingleCmd[A] = same(text.on(Fd.Stdin))

  /** `<<<text` of Bash: the text and a newline as standard input. */
  def hereString(text: Arg)(using b: Builder[Bash32, Capability]): SingleCmd[A] = same(Redirects.text(text, b))

  /** `< <(commands)` of Bash: what the commands print as standard input. The shell runs this command itself, and not in a copy as in a
    * pipe, so `readLine` can take a line from there. See `emitsh.bash32.procSubIn` about a failure of the commands.
    */
  def stdinFromProcess(commands: AndOr[?])(using b: Builder[Bash32, Capability]): SingleCmd[A] =
    same(Redirects.inProcess(commands, b))

  /** `> >(commands)` of Bash: what this prints goes to the commands. What they print comes out here, so it is any text. See
    * `emitsh.bash32.procSubOut`.
    */
  def stdoutToProcess(commands: AndOr[?])(using b: Builder[Bash32, Capability]): MergedCmd =
    merged(Redirects.outProcess(commands, b))

/** A command whose standard output went elsewhere. `2>&1` now follows it there, so it stays Silent. */
final class SilencedCmd private[emitsh] (
    private[emitsh] val node: Ast.Pipeline & Ast.Redirectable
) extends Pipeline[Silent]:
  private[emitsh] def pipeline: Ast.Pipeline = node

  private def add(redirect: Redirect): SilencedCmd = new SilencedCmd(Redirects.add(node, redirect))

  def redirectStdout(path: Expr[Path]): SilencedCmd = add(Redirects.out(path, append = false))
  def appendStdout(path: Expr[Path]): SilencedCmd   = add(Redirects.out(path, append = true))
  def stdoutToStderr: SilencedCmd                   = add(Redirects.outToErr)
  def closeStdout: SilencedCmd                      = add(Redirects.closeOut)
  def stderrToStdout: SilencedCmd                   = add(Redirects.errToOut)
  def redirectStderr(path: Expr[Path]): SilencedCmd = add(Redirects.err(path))
  def stdinFrom(path: Expr[Path]): SilencedCmd      = add(Redirects.in(path))
  def redirectFd(r: RedirectSpec): MergedCmd        = new MergedCmd(Redirects.add(node, r.node))
  def hereDoc(text: HereDoc): SilencedCmd           = add(text.on(Fd.Stdin))
  def hereString(text: Arg)(using b: Builder[Bash32, Capability]): SilencedCmd = add(Redirects.text(text, b))
  def stdinFromProcess(commands: AndOr[?])(using b: Builder[Bash32, Capability]): SilencedCmd =
    add(Redirects.inProcess(commands, b))
  def stdoutToProcess(commands: AndOr[?])(using b: Builder[Bash32, Capability]): MergedCmd =
    new MergedCmd(Redirects.add(node, Redirects.outProcess(commands, b)))

/** A command with something else sent to its standard output. Redirecting standard output afterwards
  * does not take that along, so it never becomes Silent again.
  */
final class MergedCmd private[emitsh] (
    private[emitsh] val node: Ast.Pipeline & Ast.Redirectable
) extends Pipeline[Str]:
  private[emitsh] def pipeline: Ast.Pipeline = node

  private def add(redirect: Redirect): MergedCmd = new MergedCmd(Redirects.add(node, redirect))

  def redirectStdout(path: Expr[Path]): MergedCmd                            = add(Redirects.out(path, append = false))
  def appendStdout(path: Expr[Path]): MergedCmd                              = add(Redirects.out(path, append = true))
  def stdoutToStderr: MergedCmd                                              = add(Redirects.outToErr)
  def closeStdout: MergedCmd                                                 = add(Redirects.closeOut)
  def redirectStderr(path: Expr[Path]): MergedCmd                            = add(Redirects.err(path))
  def stdinFrom(path: Expr[Path]): MergedCmd                                 = add(Redirects.in(path))
  def redirectFd(r: RedirectSpec): MergedCmd                                 = add(r.node)
  def hereDoc(text: HereDoc): MergedCmd                                      = add(text.on(Fd.Stdin))
  def hereString(text: Arg)(using b: Builder[Bash32, Capability]): MergedCmd = add(Redirects.text(text, b))
  def stdinFromProcess(commands: AndOr[?])(using b: Builder[Bash32, Capability]): MergedCmd =
    add(Redirects.inProcess(commands, b))
  def stdoutToProcess(commands: AndOr[?])(using b: Builder[Bash32, Capability]): MergedCmd =
    add(Redirects.outProcess(commands, b))

/** Any single command of which no more is known: a redirected one, a call of a function, or `read`. */
private[emitsh] final class RedirectableCmd[+A <: Str](
    private[emitsh] val node: Ast.Pipeline & Ast.Redirectable
) extends SingleCmd[A]

/** A program and its arguments. */
final class Command[+A <: Str] private[emitsh] (
    private[emitsh] val node: Ast.Pipeline.Cmd
) extends SingleCmd[A]:
  /** Sets a variable of the environment for this command alone: `NAME=value command`.
    *
    * A value cannot depend on a variable that was set before it on the same command, and a value that holds a
    * capture must come first: give it to a variable with `define`, and use that. The same goes for a here-document of the command
    * that reads the variable, and for a capture in any of its redirections.
    */
  inline def withEnv(inline name: String, value: Arg): Command[A] =
    checkedWithEnv(IdentMacro.checkCommandEnvName(name), value)

  /** What [[withEnv]] expands to in the caller's code; only its check can make `name`. */
  def checkedWithEnv(name: Checked[IdentMacro.CommandEnvName, String], value: Arg): Command[A] =
    val word = wordOf(value)
    CommandEnv.check(node, name.proven, word)
    new Command(node.copy(env = node.env :+ (name.proven -> word)))

private[emitsh] object Command:
  /** A command that emitsh chooses itself. */
  def own[A <: Str](command: Ast.OwnCommand, args: WordArg*): Command[A] = of(command.word, args)

  def of[A <: Str](program: Ast.Word, args: Seq[WordArg]): Command[A] =
    program.normal.headOption match
      case Some(Ast.WordPart.Lit(name)) if name.startsWith("%") =>
        throw IllegalArgumentException(
          s"\"$name\" cannot be the name of a command: Bash takes a name that starts with % for a job to bring to the " +
            "foreground, in quotes as well. Call the program by a path, such as ./%name."
        )
      case _ => new Command(Ast.Pipeline.Cmd(Nil, program, args.map(argItem).toList, Nil))

/** What `NAME=value command` cannot say. */
private object CommandEnv:
  import Ast.{ArithExpr, WordPart}

  def check(command: Ast.Pipeline.Cmd, name: String, value: Ast.Word): Unit =
    if Ast.Invocation.of(command).viaBuiltin then
      throw IllegalArgumentException(
        s"\"$name\" cannot be set for `builtin`: in bash --posix, the sh of macOS, the script would keep the value. Call " +
          "the command without `builtin`."
      )
    if command.env.nonEmpty then
      val earlier = command.env.map(_._1).toSet
      Ast.Tree.all(List(value)).foreach:
        case WordPart.VarRef(read, _)  => variable(read, name, earlier)
        case ArithExpr.VarRef(read, _) => variable(read, name, earlier)
        case WordPart.Capture(_, _)    => capture(name, earlier)
        case _                         => ()

  /** Bash 3.2 sets the variables of a command before it expands a here-document, and runs the captures in every redirection with
    * them. The name of a file reads the variables of the script in every shell. `readLine` sets IFS, which it does not pass on to
    * the programs in a capture.
    */
  def checkRedirect(command: Ast.Pipeline & Ast.Redirectable, redirect: Redirect): Unit =
    val names = command match
      case cmd: Ast.Pipeline.Cmd                                                            => cmd.env.map(_._1).toSet
      case read: Ast.Pipeline.ReadInto if !read.rawMode                                     => Set("IFS")
      case _: Ast.Pipeline.ReadInto | _: Ast.Pipeline.CallFn | _: Ast.Pipeline.CallExternFn => Set.empty
    if names.nonEmpty then
      val (place, isText) = redirect match
        case Redirect.HereDoc(_, _, _) => ("the here-document", true)
        case Redirect.HereString(_, _) => ("the here-string", true)
        case _                         => ("a redirection", false)
      redirect match
        case Redirect.ProcSubIn(_, _) | Redirect.ProcSubOut(_, _) if command.isInstanceOf[Ast.Pipeline.Cmd] =>
          throw IllegalArgumentException(
            s"this command sets ${names.toList.sorted.mkString(", ")} for itself and has a process substitution: in Bash 3.2 the commands " +
              "in it would run with that as well. Put the command into a group with the redirection: " +
              "group(procSubIn(...)) { run(...) }."
          )
        case _ => ()
      def reads(name: String): Unit =
        if isText && names(name) then
          refuseRedirect(
            s"$place of this command reads \"$name\", which the command sets for itself: Bash 3.2 puts the new value of " +
              s"$name into the text, and the other shells the old one."
          )
      Ast.Tree.all(List(redirect)).foreach:
        case WordPart.VarRef(read, _)                                         => reads(read)
        case ArithExpr.VarRef(read, _)                                        => reads(read)
        case WordPart.Capture(_, _) if command.isInstanceOf[Ast.Pipeline.Cmd] =>
          refuseRedirect(
            s"$place of this command holds a capture, and the command sets ${names.toList.sorted.mkString(", ")} for itself: in " +
              "Bash 3.2 the captured commands would run with that as well."
          )
        case _ => ()

  private def refuseRedirect(why: String): Nothing =
    throw IllegalArgumentException(s"$why Give the text to a variable with define first, and use that.")

  private def variable(read: String, name: String, earlier: Set[String]): Unit =
    if earlier(read) then
      refuse(
        s"the value of \"$name\" reads \"$read\", which this command sets before it: some shells read the new value of $read, " +
          "and others the old one."
      )

  private def capture(name: String, earlier: Set[String]): Unit =
    refuse(
      s"the value of \"$name\" holds a capture, and this command sets ${earlier.toList.sorted.mkString(", ")} before it: " +
        "the captured commands would run with that as well."
    )

  private def refuse(why: String): Nothing =
    throw IllegalArgumentException(s"$why Give the value to a variable with define first, and set that.")

extension (left: AndOr[Silent])
  /** A silent command adds nothing to what `right` prints, so the type of `right` is kept (SR-6). */
  @targetName("silentAndThen")
  def &&[B <: Str](right: AndOr[B]): AndOr[B] = new AndOrList(Ast.AndOr.And(left.ast, right.ast))

extension [A <: Str](left: AndOr[A])
  /** Both sides may print, one after the other: the result is any text. */
  def &&(right: AndOr[?]): AndOr[Str] = new AndOrList(Ast.AndOr.And(left.ast, right.ast))

  /** `left` may print before it fails and `right` runs: the result is any text. */
  def ||(right: AndOr[?]): AndOr[Str] = new AndOrList(Ast.AndOr.Or(left.ast, right.ast))
