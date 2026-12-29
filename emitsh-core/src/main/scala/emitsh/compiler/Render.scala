package emitsh.compiler

import scala.annotation.tailrec
import scala.collection.mutable.ListBuffer
import emitsh.Product
import emitsh.ast.*
import emitsh.macros.IdentMacro
import emitsh.types.Pattern

/** Stage 4: writes a script as shell text. It decides nothing: every construct has one form. */
private[emitsh] object Render:
  private[compiler] def apply(unit: LinkedScript, code: Hygienic, config: CompileConfig): String =
    val folders =
      if Startup.hasArrays(unit.targetId) then Map.empty
      else code.tempDirs.zipWithIndex.map((dir, i) => dir.name -> Startup.folder(i + 1)).toMap
    val marksEnd = !unit.isLibrary && Startup.marksEnd(code, config)
    // The caller of a library can have set pipefail.
    val pipefail = Startup.hasArrays(unit.targetId) &&
      (unit.isLibrary || config.protectiveOptions.hasPipefail(unit.targetId))
    val renderer  = new Render(config.indentWidth, folders, marksEnd, pipefail, config.emitRawOptOutMarkers)
    val shebang   = Option.when(!unit.isLibrary)(unit.targetId.shebang)
    val options   = if unit.isLibrary then None else shellOptions(unit, config)
    val header    = shebang.toList ++ portability(unit, config) ++ options
    val byTraps   = calledByTraps(unit, code)
    val functions = code.functions.map(f => renderer.function(f, byTraps(f.fn.name)))
    val programs  = if unit.isLibrary then Nil else Startup.commandGuard(code, config)
    val startup   =
      if unit.isLibrary then Nil
      else List(Startup.capabilityGuard(unit, code, config), Startup.cleanup(unit.targetId, code, config))
    val main = renderer.script(code.main, config.protectiveOptions.errexit)
    (header :: programs :: functions ::: startup ::: List(main)).filter(_.nonEmpty).map(_.map(_ +
      "\n").mkString).mkString("\n")

  /** The functions that can run inside a trap. Who gets the name of a function, or reads a library, can call it from there. */
  private def calledByTraps(unit: LinkedScript, code: Hygienic): Set[String] =
    val roots = Tree.all(code.bodies.flatten).flatMap:
      case Stmt.Trap(action, _) => Tree.calls(action)
      case WordPart.FnName(fn)  => List(fn)
      case _                    => Nil
    unit.functions.reachable(roots.toList ::: unit.exports.toList.flatten).map(_.name).toSet

  private def portability(script: LinkedScript, config: CompileConfig): Option[String] =
    val caps = if script.caps.ids.isEmpty then "" else script.caps.ids.mkString(" caps=", ",", "")
    Option.when(config.emitPortabilityHeader)(s"${Product.headerPrefix}target=${script.targetId.headerId}$caps")

  private def shellOptions(script: LinkedScript, config: CompileConfig): Option[String] =
    val chosen   = config.protectiveOptions
    val pipefail = chosen.hasPipefail(script.targetId)
    val letters  = (if chosen.errexit then "e" else "") + (if chosen.nounset then "u" else "") +
      (if pipefail then "o" else "")
    Option.when(letters.nonEmpty)(s"set -$letters${if pipefail then " pipefail" else ""}")

  /** A text that means itself to the shell, wherever a word stands except as the name of a command. */
  private val Inert = "[A-Za-z0-9_./:@%+,=-]+".r

  /** A text as one word: bare when the shell sees nothing special in it, else in single quotes. */
  def literal(text: String): String = if Inert.matches(text) then text else singleQuoted(text)

  private def singleQuoted(text: String): String = "'" + text.replace("'", "'\\''") + "'"

  /** The same for the name of a command, where `a=b` would assign a variable and `if` start a statement. */
  private def commandName(text: String): String =
    if text.contains('=') || IdentMacro.ReservedWords(text) then singleQuoted(text) else literal(text)

  /** The comment on the line before raw code of the author, for a reader who has only the script (IR-3). */
  val RawMarker = s"# ${Product.name}:raw"

  /** Whether the lines of this statement itself hold raw code, and not only those of a statement inside it. */
  def isRaw(stmt: Stmt): Boolean = stmt.isInstanceOf[Stmt.RawSh] || Tree.ofItself(stmt).exists:
    case WordPart.RawExpr(_) => true
    case _                   => false

  /** What stands between `<<EOF` and `EOF`, with a newline at its end unless it is empty. */
  def hereDocText(body: Either[String, Word]): String = new Render(0).hereDocText(body)

  /** Commands as one line, followed by their here-documents. */
  def commands(list: AndOr): String = new Render(0).commands(list)

  /** Commands as the script has them, for a message. The texts of their here-documents are left out. */
  def commandText(commands: Pipeline): String = new Render(0).pipeline(commands)

  /** With these, the script would keep the variable of `NAME=value command` in dash, BusyBox or `bash --posix`:
    * POSIX has it so for its special builtins, and BusyBox adds `source`.
    */
  private val KeepsEnv = IdentMacro.SpecialBuiltins ++ Set(OwnCommand.Nothing.text, ".", "source")

  /** The part of a list that stands first, and the others with the operator before each. A loop, because a list
    * that a program made can have thousands of commands.
    */
  @tailrec
  private def chain(commands: AndOr, rest: List[(String, AndOr)]): (Pipeline, List[(String, AndOr)]) = commands match
    case AndOr.Single(p)        => (p, rest)
    case AndOr.And(left, right) => chain(left, ("&&", right) :: rest)
    case AndOr.Or(left, right)  => chain(left, ("||", right) :: rest)

/** Where a statement stands, which decides what has to be written after it for a failure not to be passed over.
  *
  * In the script itself `set -e` sees to that. In a function it cannot: the shell ignores it wherever the call is asked for its
  * status, as in `if f; then` or `f || exit 1`, and in Bash in `x=$(f)`, and a library does not know the options of its caller. So a
  * statement of a function that can fail is followed by `|| return`.
  *
  * @param leave the command that ends the function, or the subshell in it, with the status of the statement before
  * @param isLast whether the function or subshell ends after the statement anyway, with its status
  * @param errexit whether the script has `set -e`
  * @param inTrap whether a trap can be running. `exit` and, in Bash 5.2, `return` without a status then give the one from before the
  *   trap, which is 0 more often than not
  * @param isLocal whether a variable that is defined here belongs to the running call of a function of Bash
  */
private final case class Place(
    leave: Option[OwnCommand],
    isLast: Boolean,
    errexit: Boolean,
    inTrap: Boolean = false,
    isLocal: Boolean = false,
):
  def before: Place                = copy(isLast = false)
  def guard: String                = leave.filterNot(_ => isLast).fold("")(command => s" || ${leaving(command)}")
  def leaving(command: OwnCommand) = if inTrap then s"${command.text} \"$$?\"" else command.text
  def subshell: Place              = if leave.isEmpty then this else copy(leave = Some(OwnCommand.Exit), isLast = true)

/** @param folders the variable that remembers the temporary folder, for each that the script makes, by the name that the script has
  *   on a target without arrays
  * @param marksEnd whether `exit` goes through [[Startup.Exit]] where the status can be 0
  * @param pipefail whether the shell can have `pipefail` on
  * @param marksRaw whether a comment stands before raw code
  */
private final class Render(
    indentWidth: Int,
    folders: Map[String, String] = Map.empty,
    marksEnd: Boolean = false,
    pipefail: Boolean = false,
    marksRaw: Boolean = true,
):
  import Render.*

  /** The here-documents of the line that is being written. They follow it, in the order of their `<<`. */
  private val hereDocs = ListBuffer.empty[String]

  def script(main: List[Stmt], errexit: Boolean): List[String] =
    val end =
      if marksEnd && !leaves(main) then List(s"${Startup.Ended}=$$?") else Nil
    statements(main, Place(None, isLast = false, errexit)) ::: end

  /** Whether a statement after these could not run, which ShellCheck reports. */
  private def leaves(stmts: List[Stmt]): Boolean = stmts.lastOption.exists:
    case Stmt.Exit(_)                   => true
    case Stmt.If(branches, orElse, Nil) => branches.forall((_, body) => leaves(body)) && leaves(orElse)
    case _                              => false

  def function(function: HygienicFn, inTrap: Boolean): List[String] =
    val place = Place(Some(OwnCommand.Return), isLast = true, errexit = false, inTrap, Transform.hasLocal(function.fn))
    // A `local` right before such a loop would set `$?` to 0.
    val early = if place.isLocal then UnusedVars.loopsWithStatus(function.body) else Nil
    s"${function.fn.name}() {" :: early.flatMap(local(_, place)).map(indent) ::: block(function.body, place) :::
      List("}")

  def commands(list: AndOr): String = line(andOr(list))

  /** One entry for each statement line. A quoted text can hold newlines of its own, and so does a here-document, and both must
    * stay as they are, so an entry is indented at its start only.
    */
  private def statements(stmts: List[Stmt], at: Place): List[String] = stmts match
    case Nil => Nil
    case _   => stmts.init.flatMap(marked(_, at.before)) ::: marked(stmts.last, at)

  private def marked(stmt: Stmt, at: Place): List[String] =
    (if marksRaw && isRaw(stmt) then List(RawMarker) else Nil) ::: statement(stmt, at)

  /** A whole line, followed by the here-documents that it opens. */
  private def line(text: => String): String =
    val (written, docs) = withHereDocs(text)
    if docs.isEmpty then written else s"$written\n${docs.stripSuffix("\n")}"

  /** A text, and the here-documents that it opens, apart from those of the text around it. */
  private def withHereDocs(text: => String): (String, String) =
    val around = hereDocs.toList
    hereDocs.clear()
    val written = text
    val docs    = hereDocs.mkString
    hereDocs.clear()
    hereDocs ++= around
    (written, docs)

  private def statement(stmt: Stmt, at: Place): List[String] = stmt match
    case Stmt.Assign(name, _, value, _)         => local(name, at) ::: assign(name, value, at)
    case Stmt.Reassign(name, _, value)          => assign(name, value, at)
    case Stmt.ArrayDecl(name, _, items, _)      => local(name, at, "-a ") ::: List(line(array(name, "=", items, at)))
    case Stmt.ArrayAppend(name, _, items)       => List(line(array(name, "+=", items, at)))
    case Stmt.ArraySet(name, _, index, value)   => List(line(element(name, index, value, at)))
    case Stmt.If(branches, elseBody, redirects) =>
      val conditions = branches.zipWithIndex.flatMap: (branch, i) =>
        line(s"${if i == 0 then "if" else "elif"} ${cond(branch._1)}; then") :: block(branch._2, at)
      conditions ::: (if elseBody.isEmpty then Nil else "else" :: block(elseBody, at)) :::
        List(closing("fi", redirects, at))
    case Stmt.While(condition, body, redirects) =>
      line(s"while ${cond(condition)}; do") :: block(body, at.before) ::: List(closing("done", redirects, at))
    case Stmt.Until(condition, body, redirects) =>
      line(s"until ${cond(condition)}; do") :: block(body, at.before) ::: List(closing("done", redirects, at))
    case Stmt.ForIn(name, _, items, body, redirects, _) =>
      (if UnusedVars.usesStatus(stmt) then Nil else local(name, at)) :::
        line(s"for $name in${items.map(i => s" ${loopItem(i)}").mkString}; do") ::
        items.collect { case files: Files => onlyFiles(name, files.pattern) }.flatten.map(indent) :::
        block(body, at.before) :::
        List(closing("done", redirects, at))
    case Stmt.Match(value, branches, redirects) =>
      val arms = branches.flatMap((patterns, body) => arm(patterns.map(pattern).mkString("", "|", ")"), body, None, at))
      line(s"case ${argument(value)} in") :: arms.map(indent) ::: List(closing("esac", redirects, at))
    case Stmt.Group(body, redirects)    => "{" :: block(body, at) ::: List(closing("}", redirects, at))
    case Stmt.Subshell(body, redirects) =>
      val end = line(")" + redirections(redirects) + at.guard)
      // Bash 3.2 goes on after a subshell that fails, also under set -e. With `|| exit` after the parenthesis, no shell would stop
      // at a failure inside it.
      val check = if at.errexit then
        List(s"(${OwnCommand.Exit.text} \"$$?\") || ${at.leaving(OwnCommand.Exit)}")
      else Nil
      "(" :: block(body, at.subshell) ::: end :: check
    case Stmt.Background(commands, pid, _) => local(pid, at) ::: List(line(s"${andOr(commands)} &"), s"$pid=$$!")
    // The status of `wait` with several jobs is that of the last one.
    case Stmt.Wait(pids) =>
      pids.zipWithIndex.map((pid, i) =>
        line(s"${OwnCommand.Wait.text} ${argument(pid)}${(if i < pids.size - 1 then at.before else at).guard}")
      )
    case Stmt.TempDir(prefix, name, _) if folders.isEmpty => local(name, at) ::: tempDirInArray(prefix, name, at)
    case Stmt.TempDir(prefix, name, _)                    =>
      val folder = folders(name)
      val pad    = " " * indentWidth
      val leave  = at.leave.getOrElse(OwnCommand.Exit).text
      List(
        // In one step, so that no signal finds a folder that the script does not know.
        s"$folder=$$(${OwnCommand.Mktemp.text} -d \"$${TMPDIR:-/tmp}/$prefix.XXXXXX\") || $leave 1",
        // The cleanup removes only what looks like this, so nothing else may pass for a new folder.
        s"case $$$folder in",
        s"$pad/${Startup.made(prefix)}) ;;",
        // TMPDIR can be relative, and the script can go elsewhere before it ends.
        s"$pad${Startup.made(prefix)}) $folder=$$PWD/$$$folder ;;",
      ) ::: noFolder(prefix, leave) ::: List("esac", s"$name=$$$folder")
    case Stmt.Trap(action, signals) =>
      // The commands of a trap are a text, which the shell reads when it runs them. In it `set -e` works as in the script, also where the
      // signal comes in the middle of a condition.
      val inside = Place(None, isLast = false, at.errexit, inTrap = true)
      val text   = action match
        case Nil       => Some(OwnCommand.Nothing.text)
        case List(one) => simple(one, inside).map(_()).filterNot(_.contains('\n'))
        case _         => None
      val quoted = singleQuoted(text.getOrElse(block(action, inside).mkString("\n", "\n", "\n")))
      List(own(OwnCommand.Trap, quoted :: signals.map(_.toString)*))
    case Stmt.Source(path)      => source(path, at)
    case Stmt.RawSh(snippet, _) =>
      val raw = RawShell.statements(snippet)
      if at.guard.isEmpty then raw.lines
      // What follows the last line could be part of a comment, or belong to the last command alone.
      else if raw.isOneCommand then List(snippet + at.guard)
      else "{" :: raw.lines.map(indent) ::: List(s"}${at.guard}")
    case Stmt.ResetTrap(signals) => List(own(OwnCommand.Trap, "-" :: signals.map(_.toString)*))
    case single: OneLine         => List(line(oneLine(single, at)))

  /** Without a slash in the path the shell looks for the file in PATH, and dash nowhere else. */
  private def source(path: Word, at: Place): List[String] =
    val command = OwnCommand.Source.text
    path.normal match
      case List(param @ (WordPart.VarRef(_, _) | WordPart.SpecialParam(_, _))) =>
        val value = expansion(param, None)
        val name  = value.filterNot("${}".contains(_))
        List(
          s"case $value in",
          indent(s"*/*) $command \"$value\"${at.guard} ;;"),
          // dash and BusyBox take a folder, which ./ alone would be, for an empty file.
          indent(s"*) $command \"./$${$name:?}\"${at.guard} ;;"),
          "esac",
        )
      case _ => List(line(s"$command ${argument(path)}${at.guard}"))

  /** The same with arrays, where one list remembers every folder, so that the line can run again. */
  private def tempDirInArray(prefix: String, name: String, at: Place): List[String] =
    val pad   = " " * indentWidth
    val leave = at.leave.getOrElse(OwnCommand.Exit).text
    val last  = s"${Startup.Folders}[$${#${Startup.Folders}[@]} - 1]"
    List(
      s"${Startup.Folders}+=(\"$$(${OwnCommand.Mktemp.text} -d \"$${TMPDIR:-/tmp}/$prefix.XXXXXX\")\") || $leave 1",
      s"$name=$${$last}",
      s"case $$$name in",
      s"$pad/${Startup.made(prefix)}) ;;",
      s"$pad${Startup.made(prefix)})",
      s"$pad$pad$name=$$PWD/$$$name",
      s"$pad$pad$last=$$$name",
      s"$pad$pad;;",
    ) ::: noFolder(prefix, leave) ::: List("esac")

  /** The branch for an answer of `mktemp` that the cleanup would not remove. */
  private def noFolder(prefix: String, leave: String): List[String] =
    val pad = " " * indentWidth
    List(
      s"$pad*)",
      s"$pad${pad}printf '%s\\n' 'mktemp has made no folder $prefix.XXXXXX' >&2",
      s"$pad$pad$leave 1",
      s"$pad$pad;;",
    )

  /** A line of its own, because `local x=$(...)` has the status of `local`, and a capture that fails would go unnoticed. */
  private def local(name: String, at: Place, option: String = ""): List[String] =
    if at.isLocal then List(s"${OwnCommand.Local.text} $option$name") else Nil

  private def array(name: String, operator: String, items: List[ArgItem], at: Place): String =
    s"$name$operator(${items.map(item).mkString(" ")})" + captureGuard(items, at)

  private def element(name: String, index: ArithExpr, value: Word, at: Place): String =
    assignment(s"$name[${arithmetic(index)}]", value) + captureGuard(List(index, value), at)

  /** The statements that are one line, whatever is in them. */
  private type OneLine = Stmt.Run | Stmt.SaveLastStatus | Stmt.ExportVar | Stmt.UnsetEnv | Stmt.Shift |
    Stmt.SetPositional | Stmt.ExecRedirects | Stmt.Break | Stmt.Continue | Stmt.Exit | Stmt.Return

  private def oneLine(stmt: OneLine, at: Place): String = stmt match
    case Stmt.Run(commands) => andOr(commands) + (if surelySucceeds(commands) then "" else at.guard)
    // `local name` on a line of its own would set $? to 0, and $? cannot fail.
    case Stmt.SaveLastStatus(name, _, isDecl) =>
      s"${if isDecl && at.isLocal then s"${OwnCommand.Local.text} " else ""}$name=$$?"
    case Stmt.ExportVar(name, _) => own(OwnCommand.Export, name)
    // Without -v a shell may remove a function of this name.
    case Stmt.UnsetEnv(name)           => own(OwnCommand.Unset, "-v", name)
    case Stmt.Shift(count)             => own(OwnCommand.Shift, count.map(argument).toList*) + at.guard
    case Stmt.SetPositional(args)      => own(OwnCommand.Set, "--" :: args.map(item)*)
    case Stmt.ExecRedirects(redirects) => own(OwnCommand.Exec) + redirections(redirects) + at.guard
    case Stmt.Break(levels)            => own(OwnCommand.Break, levels.map(_.toString).toList*)
    case Stmt.Continue(levels)         => own(OwnCommand.Continue, levels.map(_.toString).toList*)
    case Stmt.Exit(code)               =>
      val command = if marksEnd && !code.left.exists(_ != 0) then Startup.Exit else OwnCommand.Exit.text
      s"$command ${status(code)}"
    case Stmt.Return(code) => own(OwnCommand.Return, status(code))

  private def own(command: OwnCommand, args: String*): String = (command.text +: args).mkString(" ")

  /** Whether a list ends with `true` or `:` at the latest, as `a || true` does. */
  private def surelySucceeds(commands: AndOr): Boolean = commands match
    case AndOr.Single(Pipeline.Cmd(Nil, program, Nil, Nil)) =>
      program == OwnCommand.True.word || program == OwnCommand.Nothing.word
    case AndOr.Single(_)        => false
    case AndOr.Or(_, right)     => surelySucceeds(right)
    case AndOr.And(left, right) => surelySucceeds(right) && surelySucceeds(left)

  private def status(code: Either[Int, Word]): String = code.fold(_.toString, argument)

  /** The word that ends a compound statement, with the redirections of all of it. */
  private def closing(word: String, redirects: List[Redirect], at: Place): String =
    // Without a redirection nothing can fail here that has not ended the function inside.
    line(word + redirections(redirects) + (if redirects.isEmpty then "" else at.guard))

  /** A branch of `case`. `last` is a line after the statements. One simple command stays on the line of the pattern. */
  private def arm(pattern: String, stmts: List[Stmt], last: Option[String], at: Place): List[String] =
    (stmts.map(simple(_, at)), last) match
      case (Nil, Some(assignment))    => List(s"$pattern $assignment ;;")
      case (List(Some(single)), None) => List(line(s"$pattern ${single()} ;;"))
      case (Nil, None)                => List(s"$pattern ${OwnCommand.Nothing.text} ;;")
      case _                          => pattern ::
          (statements(stmts, if last.isEmpty then at else at.before) ::: last.toList ::: List(";;")).map(indent)

  /** The text of a statement that is one simple command, so that it can follow `||` without braces. */
  private def simple(stmt: Stmt, at: Place): Option[() => String] = stmt match
    // The comment that marks raw code needs a line of its own.
    case raw if isRaw(raw)                                                    => None
    case Stmt.Run(commands) if !commands.isInstanceOf[AndOr.Single]           => None
    case single: OneLine                                                      => Some(() => oneLine(single, at))
    case Stmt.Assign(name, _, AssignRhs.WordRhs(word, Nil), _) if !at.isLocal =>
      Some(() => assignment(name, word) + captureGuard(List(word), at))
    case Stmt.Reassign(name, _, AssignRhs.WordRhs(word, Nil)) =>
      Some(() => assignment(name, word) + captureGuard(List(word), at))
    case Stmt.ArrayDecl(name, _, items, _) if !at.isLocal => Some(() => array(name, "=", items, at))
    case Stmt.ArrayAppend(name, _, items)                 => Some(() => array(name, "+=", items, at))
    case Stmt.ArraySet(name, _, index, value)             => Some(() => element(name, index, value, at))
    case _                                                => None

  /** An assignment has the status of the last capture in it. */
  private def captureGuard(values: List[Node], at: Place): String = if hasCapture(values) then at.guard else ""

  private def hasCapture(values: List[Node]): Boolean = Tree.all(values).exists:
    case WordPart.Capture(_, _)    => true
    case WordPart.RawExpr(snippet) => snippet.contains("$(") || snippet.contains('`')
    case _                         => false

  private def assign(name: String, value: AssignRhs, at: Place): List[String] = value match
    case AssignRhs.WordRhs(word, orElse)                => fallback(name, word, orElse, at)
    case AssignRhs.ParseNumRhs(source, trim, onInvalid) =>
      read(name, source) ::: trimmed(name, trim) ::: check(name, onInvalid, at)

  /** A capture that fails must not leave what it printed: `12` before an error is no answer. A variable that is checked again has its
    * value already.
    */
  private def read(name: String, source: Word): List[String] = source.normal match
    case List(WordPart.VarRef(own, Some(_))) if own == name => Nil
    case _ => List(line(assignment(name, source) + (if hasCapture(List(source)) then s" || $name=''" else "")))

  /** Drops the longest run of blanks at the start, and then at the end. */
  private def trimmed(name: String, trim: Boolean): List[String] =
    if trim then List(s"$name=$${$name#\"$${$name%%[![:blank:]]*}\"}", s"$name=$${$name%\"$${$name##*[![:blank:]]}\"}")
    else Nil

  /** The digits are listed, because `[!0-9]` lets digits of other scripts through where Bash 5 sorts by the locale. */
  private def check(name: String, onInvalid: NumFallback, at: Place): List[String] =
    val pattern = "''|*[!0123456789]*|0?*)"
    val arms    = onInvalid match
      case NumFallback.Abort(body)             => arm(pattern, body, None, at)
      case NumFallback.Default(prelude, value) => arm(pattern, prelude, Some(assignment(name, value)), at)
    s"case \"$${$name#-}\" in" :: arms.map(indent) ::: List("esac")

  /** `name=$(...) || fallback`. The shell gives `&&` and `||` the same precedence, so only a single command can
    * follow without braces: in `x=$(a) || b && c`, c would also run when a succeeds.
    */
  private def fallback(name: String, word: Word, stmts: List[Stmt], at: Place): List[String] =
    stmts.map(simple(_, at)) match
      case Nil                => List(line(assignment(name, word) + captureGuard(List(word), at)))
      case List(Some(single)) => List(line(s"${assignment(name, word)} || ${single()}"))
      case _                  => line(s"${assignment(name, word)} || {") :: block(stmts, at) ::: List("}")

  /** An empty block is a syntax error in every shell. */
  private def block(stmts: List[Stmt], at: Place): List[String] =
    (if stmts.isEmpty then List(OwnCommand.Nothing.text) else statements(stmts, at)).map(indent)

  private def indent(entry: String): String = if entry.isEmpty then entry else " " * indentWidth + entry

  /** The shell neither splits the value of an assignment nor expands `*` in it, so a single expansion needs no
    * quotes: `dir=$(pwd -P)`.
    */
  private def assignment(name: String, value: Word): String = value.normal match
    case List(part) if !part.isInstanceOf[WordPart.Lit] => s"$name=${expansion(part, None)}"
    case _                                              => s"$name=${argument(value)}"

  // Commands ------------------------------------------------------------------------------------------------

  /** The shell reads `&&` and `||` from left to right with one precedence, so what is grouped on the left needs
    * no braces, and a list on the right does.
    */
  private def andOr(commands: AndOr): String =
    val (first, rest) = chain(commands, Nil)
    (pipeline(first) :: rest.map((op, right) => s"$op ${rightOperand(right)}")).mkString(" ")

  private def rightOperand(commands: AndOr): String = commands match
    case AndOr.Single(p) => pipeline(p)
    case list            => s"{ ${andOr(list)}; }"

  /** `&&` and `||` between tests are the same as between commands. A `!` belongs to one command or pipe. */
  private def cond(condition: Cond): String = condition match
    case test if isBashTest(test)     => s"[[ ${bashTest(test)} ]]"
    case Cond.And(left, right)        => s"${cond(left)} && ${grouped(right)}"
    case Cond.Or(left, right)         => s"${cond(left)} || ${grouped(right)}"
    case Cond.Not(inner: Cond.Not)    => s"! { ${cond(inner)}; }"
    case Cond.Not(inner)              => s"! ${grouped(inner)}"
    case Cond.Succeeds(commands)      => andOr(commands)
    case Cond.FileTest(flag, path)    => s"${OwnCommand.Test.text} $flag ${argument(path)} ]"
    case Cond.StrTest(flag, word)     => s"${OwnCommand.Test.text} $flag ${argument(word)} ]"
    case Cond.StrCmp(left, eq, right) =>
      s"${OwnCommand.Test.text} ${argument(left)} ${if eq then "=" else "!="} ${argument(right)} ]"
    case Cond.NumCmp(left, op, right) => s"${OwnCommand.Test.text} ${argument(left)} ${op.flag} ${argument(right)} ]"
    // Always inside [[ ]], above.
    case Cond.BashGlobMatch(_, _) | Cond.BashRegexMatch(_, _) => bashTest(condition)

  /** Whether all of it can stand in one `[[ ]]`. */
  private def isBashTest(condition: Cond): Boolean = condition match
    case Cond.BashGlobMatch(_, _) | Cond.BashRegexMatch(_, _) => true
    case Cond.And(left, right)                                => isBashTest(left) && isBashTest(right)
    case Cond.Or(left, right)                                 => isBashTest(left) && isBashTest(right)
    case Cond.Not(inner)                                      => isBashTest(inner)
    case _                                                    => false

  /** What stands between `[[` and `]]`, where `&&` binds tighter than `||`. */
  private def bashTest(condition: Cond): String = condition match
    case Cond.And(left, right)                        => s"${bashOperand(left)} && ${bashOperand(right)}"
    case Cond.Or(left, right)                         => s"${bashOperand(left)} || ${bashOperand(right)}"
    case Cond.Not(Cond.BashGlobMatch(value, pattern)) => bashMatch(value, "!=", pattern)
    case Cond.Not(regex: Cond.BashRegexMatch)         => s"! ${bashTest(regex)}"
    case Cond.Not(inner)                              => s"! ( ${bashTest(inner)} )"
    case Cond.BashGlobMatch(value, pattern)           => bashMatch(value, "==", pattern)
    case Cond.BashRegexMatch(value, regex)            => s"${bashValue(value)} =~ ${expansion(regex, None)}"
    case other                                        => cond(other)

  private def bashOperand(condition: Cond): String = condition match
    case Cond.And(_, _) | Cond.Or(_, _) => s"( ${bashTest(condition)} )"
    case single                         => bashTest(single)

  private def bashMatch(value: Word, operator: String, wanted: CasePattern): String =
    s"${bashValue(value)} $operator ${pattern(wanted)}"

  /** Bash splits no value in `[[ ]]`, so a single one needs no quotes there. A text such as `-f` would be an operator without them. */
  private def bashValue(word: Word): String = word.normal match
    case List(WordPart.Lit(text)) if text.startsWith("-") || text.contains('=') => singleQuoted(text)
    case List(part) if !part.isInstanceOf[WordPart.Lit]                         => expansion(part, None)
    case _                                                                      => argument(word)

  private def grouped(condition: Cond): String = condition match
    case test if isBashTest(test)                        => cond(test)
    case Cond.And(_, _) | Cond.Or(_, _)                  => s"{ ${cond(condition)}; }"
    case Cond.Succeeds(AndOr.And(_, _) | AndOr.Or(_, _)) => s"{ ${cond(condition)}; }"
    case single                                          => cond(single)

  def pipeline(p: Pipeline): String = p match
    case Pipeline.Pipe(left, right)                  => s"${pipeline(left)} | ${pipeline(right)}"
    case Pipeline.Cmd(env, program, args, redirects) =>
      val name = program.normal match
        case Nil                      => literal("")
        case List(WordPart.Lit(text)) => commandName(text)
        // All of it in quotes: in a="$x" the bare start would make it an assignment.
        case parts => doubleQuoted(parts)
      // `[` and `]` stand for themselves around a test.
      val words = if program == OwnCommand.Test.word && args.lastOption.contains(ArgItem.Single(Word.lit("]"))) then
        OwnCommand.Test.text :: args.init.map(item) ::: List("]")
      else name :: args.map(item)
      val plain = if env.nonEmpty && keepsEnv(program) then OwnCommand.Command.text :: words else words
      command(env.map(assignment) ::: plain, redirects)
    case Pipeline.CallFn(fn, args, redirects)                           => command(fn.name :: args.map(item), redirects)
    case Pipeline.CallExternFn(name, args, redirects)                   => command(name :: args.map(item), redirects)
    case Pipeline.ReadInto(target, _, rawMode, nulDelimited, redirects) =>
      val read = if rawMode then List(OwnCommand.Read.text) else List("IFS=", OwnCommand.Read.text, "-r")
      command(read ::: (if nulDelimited then List("-d", "''") else Nil) ::: List(target), redirects)

  private def keepsEnv(program: Word): Boolean = program.normal match
    case List(WordPart.Lit(text)) => KeepsEnv(text)
    case _                        => false

  private def command(words: List[String], redirects: List[Redirect]): String =
    words.mkString(" ") + redirections(redirects)

  private def redirections(redirects: List[Redirect]): String = redirects.map(r => s" ${redirect(r)}").mkString

  private def item(arg: ArgItem): String = arg match
    case ArgItem.Single(word)  => argument(word)
    case ArgItem.AllPositional => "\"$@\""
    // Up to 4.3 Bash takes an empty array for a variable that is not set, which `set -u` does not allow.
    case ArgItem.AllArray(name, _) => s"$${$name[@]+\"$${$name[@]}\"}"

  private def loopItem(one: ArgItem | Files): String = one match
    case arg: ArgItem           => item(arg)
    case Files(folder, matched) =>
      // Two slashes at the start of a path are not one on every system.
      val slash = folder.normal.lastOption match
        case Some(WordPart.Lit(text)) if text.endsWith("/") => ""
        case _                                              => "/"
      s"${argument(folder)}$slash${pattern(matched)}"

  /** Goes on with the next round unless the variable holds a file that matches. Where none does, the shell hands over the pattern. */
  private def onlyFiles(name: String, matched: CasePattern): List[String] =
    val pieces = matched match
      case CasePattern.Literal(text) => List(Pattern.Piece.Text(text))
      case CasePattern.Glob(text)    => Pattern.pieces(text)
    // The folder and the one above it match .* in every shell but the newest Bash.
    val folders = pieces.headOption.collect { case Pattern.Piece.Text("." | "..") =>
      s".|..) ${OwnCommand.Continue.text} ;;"
    }
    // A file can have the name [ab], which the pattern [ab] does not match. With * and ? alone, a pattern matches its own text.
    val matches = if pieces.exists { case Pattern.Piece.Bracket(_, _) => true; case _ => false } then
      List(s"${pattern(matched)}) ;;", s"*) ${OwnCommand.Continue.text} ;;")
    else Nil
    val arms = folders.toList ::: matches
    val file = s"\"$$$name\""
    (if arms.isEmpty then Nil else s"case $${$name##*/} in" :: arms.map(indent) ::: List("esac")) :::
      // A link that leads nowhere is a file too.
      List(s"[ -e $file ] || [ -L $file ] || ${OwnCommand.Continue.text}")

  private def redirect(r: Redirect): String = r match
    case Redirect.ToFile(fd, path, append) =>
      s"${number(fd, Fd.Stdout)}${if append then ">>" else ">"}${argument(path)}"
    case Redirect.FromFile(fd, path)     => s"${number(fd, Fd.Stdin)}<${argument(path)}"
    case Redirect.Dup(from, to, isInput) =>
      s"${number(from, default(isInput))}${if isInput then "<&" else ">&"}${number(to)}"
    case Redirect.Close(fd)                    => s"${number(fd, Fd.Stdout)}>&-"
    case Redirect.HereDoc(fd, delimiter, body) =>
      hereDocs += s"${hereDocText(body)}$delimiter\n"
      s"${number(fd, Fd.Stdin)}<<${if body.isLeft then s"'$delimiter'" else delimiter}"

    case Redirect.HereString(fd, word)     => s"${number(fd, Fd.Stdin)}<<<${argument(word)}"
    case Redirect.ProcSubIn(fd, commands)  => s"${number(fd, Fd.Stdin)}< <(${inside(commands)})"
    case Redirect.ProcSubOut(fd, commands) => s"${number(fd, Fd.Stdout)}> >(${inside(commands)})"

  /** Whether these commands are more than one in a pipe, or a function, which can have one. */
  private def hasPipe(commands: AndOr): Boolean = Tree.all(List(commands)).exists:
    case Pipeline.Pipe(_, _) | Pipeline.CallFn(_, _, _) | Pipeline.CallExternFn(_, _, _) => true
    case _                                                                               => false

  /** Commands between parentheses. A here-document ends with a line of its own, so the closing one goes to the next line. */
  private def inside(commands: AndOr): String =
    val (text, docs) = withHereDocs(andOr(commands))
    if docs.isEmpty then text else s"$text\n$docs"

  private def default(isInput: Boolean): Fd = if isInput then Fd.Stdin else Fd.Stdout

  /** The number of a file descriptor, left out where it is the one the operator stands for. */
  private def number(fd: Fd, default: Fd): String = if fd == default then "" else number(fd)

  private def number(fd: Fd): String = fd match
    case Fd.Stdin       => "0"
    case Fd.Stdout      => "1"
    case Fd.Stderr      => "2"
    case Fd.Custom(num) => num.toString

  // Words ---------------------------------------------------------------------------------------------------

  /** A word that the shell neither splits nor expands as a pattern. A plain start stays outside the quotes, as
    * people write it: `--add-dir="$dir/sub"`.
    */
  private def argument(word: Word): String = word.normal match
    case Nil                                                 => literal("")
    case List(WordPart.Lit(text))                            => literal(text)
    case WordPart.Lit(start) :: rest if Inert.matches(start) => start + doubleQuoted(rest)
    case parts                                               => doubleQuoted(parts)

  /** Between double quotes `$'...'` is no more than its characters, so it stands outside of them: `"$a"$'\t'"$b"`. So does raw
    * code, which brings its own quotes.
    */
  private def doubleQuoted(parts: List[WordPart]): String =
    @tailrec
    def segments(left: List[WordPart], done: String): String = left match
      case Nil                            => done
      case (ansi: WordPart.AnsiC) :: end  => segments(end, done + expansion(ansi, None))
      case WordPart.RawExpr(raw) :: after =>
        after match
          // Two of them side by side could read as one: $a and b.
          case WordPart.RawExpr(_) :: _ => segments(after, s"$done$raw\"\"")
          // The shell does not know the ~ in ~name"/x".
          case WordPart.Lit(text) :: rest if text.startsWith("/") && Inert.matches(text) =>
            segments(rest, done + raw + text)
          case _ => segments(after, done + raw)
      case _ =>
        val (inside, rest) = left.span { case WordPart.AnsiC(_) | WordPart.RawExpr(_) => false; case _ => true }
        segments(rest, done + expansions(inside, "\\$`\"").mkString("\"", "", "\""))
    segments(parts, "")

  /** The parts for a place where `$'...'` does not work either way, with the text that it means. */
  private def decoded(word: Word): List[WordPart] =
    Word(word.parts.map {
      case ansi @ WordPart.AnsiC(escaped) => AnsiC.decode(escaped).fold(ansi)(WordPart.Lit(_))
      case part                           => part
    }).normal

  /** The parts with a backslash before each of the `special` characters in the texts. */
  private def expansions(parts: List[WordPart], special: String): List[String] =
    val following = parts.drop(1).map {
      case WordPart.Lit(text) => text.headOption
      case _                  => None
    } :+ None
    parts.zip(following).map:
      case (WordPart.Lit(text), _) => text.flatMap(c => if special.contains(c) then s"\\$c" else c.toString)
      case (part, next)            => expansion(part, next)

  /** A double quote means itself in a here-document, and a backslash before it would stay. */
  def hereDocText(body: Either[String, Word]): String =
    val text    = body.fold(identity, word => expansions(decoded(word), "\\$`").mkString)
    val isEnded = body match
      case Left(plain) => plain.isEmpty || plain.endsWith("\n")
      case Right(word) =>
        decoded(word).lastOption match
          case Some(WordPart.Lit(last)) => last.endsWith("\n")
          case Some(_)                  => false
          case None                     => true
    if isEnded then text else s"$text\n"

  /** One part as it stands inside double quotes. `next` is the character after it, when it is a literal one. */
  private def expansion(part: WordPart, next: Option[Char]): String = part match
    case WordPart.FnName(fn)              => fn.name
    case WordPart.Lit(text)               => literal(text)
    case WordPart.VarRef(name, _)         => if next.exists(extendsName) then s"$${$name}" else s"$$$name"
    case WordPart.SpecialParam(symbol, _) => special(symbol, next)
    case WordPart.ParamExpand(target, op) =>
      val name = target match
        case WordPart.VarRef(name, _)       => name
        case WordPart.SpecialParam(name, _) => name
      s"$${${parameter(name, op)}}"
    case WordPart.Capture(commands, status) =>
      val off = if pipefail && status == PipeStatus.Last && hasPipe(commands) then "set +o pipefail; " else ""
      s"$$($off${inside(commands)})"
    case WordPart.Arith(expr)               => s"$$((${arithmetic(expr)}))"
    case WordPart.AnsiC(escaped)            => s"$$'$escaped'"
    case WordPart.ArrayElem(name, _, index) => s"$${$name[${arithmetic(index)}]}"
    case WordPart.ArrayLen(name, _)         => s"$${#$name[@]}"
    case WordPart.BashSource0               => "${BASH_SOURCE[0]}"
    case WordPart.RawExpr(snippet)          => snippet

  private def parameter(name: String, op: ParamOp): String = op match
    case ParamOp.Default(colon, word)         => s"$name${if colon then ":" else ""}-${operand(word)}"
    case ParamOp.Alt(word)                    => s"$name:+${operand(word)}"
    case ParamOp.OrFail(message)              => s"$name:?${operand(message)}"
    case ParamOp.AssignDefault(word)          => s"$name:=${operand(word)}"
    case ParamOp.Length                       => s"#$name"
    case ParamOp.Strip(prefix, longest, what) =>
      val symbol = if prefix then "#" else "%"
      // Without a *, a pattern matches one length only. BusyBox with ## then takes a part of the next character too, if that has
      // more than one byte.
      s"$name$symbol${if longest && hasStar(what) then symbol else ""}${pattern(what)}"

  /** The word after `:-` and the like. Double quotes of its own keep it as it is, also inside the double quotes around the
    * expansion, where Bash 3.2 and 5.2 do not agree on what a quote or a brace means without them.
    *
    * A `{` stands outside of them. Bash looks for `{a,b}` before it looks at `${`, and takes the inner quotes for the end of the
    * outer ones, so to that search an inner text has no quotes, and what is between two inner texts has.
    */
  private def operand(word: Word): String =
    val parts = decoded(word)
    val plain = parts.forall { case WordPart.Lit(text) => Inert.matches(text); case _ => true }
    if plain then expansions(parts, "").mkString
    else
      parts.zip(expansions(parts, "\\$`\"")).map {
        case (WordPart.Lit(_), text) => text.replace("{", "\"{\"")
        case (_, text)               => text
      }.mkString("\"", "", "\"")

  private def hasStar(p: CasePattern): Boolean = p match
    case CasePattern.Literal(_) => false
    case CasePattern.Glob(text) => Pattern.pieces(text).contains(Pattern.Piece.Wildcard('*'))

  /** Single quotes work in a pattern wherever it stands, also between double quotes. */
  private def pattern(p: CasePattern): String = p match
    case CasePattern.Literal(text) => patternText(text)
    case CasePattern.Glob(text)    =>
      Pattern.pieces(text) match
        case Nil    => patternText("")
        case pieces => pieces.map(piece).mkString

  private def piece(p: Pattern.Piece): String = p match
    case Pattern.Piece.Text(text)                => patternText(text)
    case Pattern.Piece.Wildcard(symbol)          => symbol.toString
    case Pattern.Piece.Bracket(negated, members) =>
      // BusyBox takes a quoted -, ], !, * or ? in a set for something else, and they need no quotes there.
      val inside =
        members.map(m => if m.length > 1 || Inert.matches(m) || "]!*?[^".contains(m) then m else singleQuoted(m))
      s"[${if negated then "!" else ""}${inside.mkString}]"

  /** `esac` as a pattern would end the statement. A backslash at the end of a line is kept apart from the newline, because in a
    * here-document the shell would drop both, also in single quotes.
    */
  private def patternText(text: String): String =
    // A % at the start would make %% of the operator before it.
    if IdentMacro.ReservedWords(text) || text.startsWith("%") then singleQuoted(text)
    else literal(text).replace("\\\n", "\\''\n")

  /** POSIX names are ASCII, but a shell that asks its locale may take any letter for a part of the name. */
  private def extendsName(c: Char): Boolean = c == '_' || c.isLetterOrDigit || c > 127

  private def special(symbol: String, next: Option[Char]): String =
    val braces = symbol match
      // $10 is $1 and a zero.
      case number if number.forall(_.isDigit) => number.length > 1 || next.exists(c => c >= '0' && c <= '9')
      // Bash looks for the end of ${, $( and $[ before it sees that the dollar belongs to $$.
      case "$" => next.exists("{([".contains(_))
      case _   => false
    if braces then s"$${$symbol}" else s"$$$symbol"

  private def arithmetic(expr: ArithExpr): String = expr match
    case ArithExpr.BinOp(left, op, right) => s"${arithmeticOperand(left)} $op ${arithmeticOperand(right)}"
    case ArithExpr.Lit(value)             => value
    // By its name the value counts as one operand, also when it is negative.
    case ArithExpr.VarRef(name, _)         => name
    case ArithExpr.SpecialParam(symbol, _) => special(symbol, None)
    case ArithExpr.Expand(part)            => expansion(part, None)

  private def arithmeticOperand(expr: ArithExpr): String = expr match
    // Raw code can be a calculation as well.
    case ArithExpr.BinOp(_, _, _) | ArithExpr.Expand(WordPart.RawExpr(_)) => s"(${arithmetic(expr)})"
    case single                                                           => arithmetic(single)
