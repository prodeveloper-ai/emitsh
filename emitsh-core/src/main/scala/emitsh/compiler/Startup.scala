package emitsh.compiler

import scala.annotation.tailrec
import emitsh.Product
import emitsh.ast.*
import emitsh.macros.IdentMacro

/** What a script does before its own first statement: it looks for the programs and the capabilities that it needs (CR-5, FR-29), and
  * gets ready to remove its temporary folders, however it ends (AR-8).
  */
private[compiler] object Startup:
  private val Missing  = s"${Product.reservedPrefix}missing"
  private val Folder   = s"${Product.reservedPrefix}tmp"
  private val Cleanup  = s"${Product.reservedPrefix}cleanup"
  private val OnExit   = s"${Product.reservedPrefix}on_exit"
  private val OnSignal = s"${Product.reservedPrefix}on_signal"

  /** The variable that has the status once the script has come to an end of its own. */
  val Ended = s"${Product.reservedPrefix}ended"

  /** PATH as it was at the start, for a script that changes it and still needs `rm` at its end. */
  private val Path = s"${Product.reservedPrefix}path"

  /** Ends the script in place of a plain `exit`, where [[marksEnd]]. */
  val Exit = s"${Product.reservedPrefix}exit"

  /** The variable that remembers the folder, apart from the one that the script has for it and may change. */
  def folder(number: Int): String = s"${Folder}_$number"

  /** The pattern of the paths that `mktemp` makes for this prefix. A value that does not have it is not removed. A path is relative only
    * between two commands, with nothing in between that could go to another folder.
    */
  def made(prefix: String): String = s"*/$prefix.??????"

  /** Looks for the programs. This stands before the functions, so that `command -v` finds none of them in place of a program. */
  def commandGuard(code: Hygienic, config: CompileConfig): List[String] =
    val lines = (if config.emitCommandGuard then named(code) else Nil).map: name =>
      val dashes = if name.startsWith("-") then "-- " else ""
      s"command -v $dashes${Render.literal(name)} >/dev/null 2>&1 || $Missing ${Render.literal(s"needs the command $name")}"
    if lines.isEmpty then Nil else missing(config) ::: lines

  /** Runs the checks of the capabilities, which can call functions. */
  def capabilityGuard(script: LinkedScript, code: Hygienic, config: CompileConfig): List[String] =
    val checks = script.checks.flatMap: check =>
      // In a subshell, because a check may leave something behind, or call `exit`. Its input is that of the script.
      val commands = Render.commands(check.commands)
      val end      = ") </dev/null >/dev/null 2>&1 || " +
        s"$Missing ${Render.literal(s"needs the capability ${check.capability}")}"
      // The line that ends a here-document holds nothing else.
      if commands.contains('\n') then List("(", s"${config.indent}$commands", end) else List(s"($commands$end")
    if checks.isEmpty then Nil
    else if commandGuard(code, config).isEmpty then missing(config) ::: checks
    else checks

  private def missing(config: CompileConfig): List[String] = List(
    s"$Missing() {",
    s"""${config.indent}printf '%s: %s\\n' "$$0" "$$1" >&2""",
    s"${config.indent}exit 127",
    "}",
  )

  /** The programs that the script calls by a name that is written in it, sorted, if `command -v` at the start says whether the call will
    * find them. It does not for a path, on which the shells do not agree and which can lead elsewhere after a `cd`, for a command that
    * looks in another PATH, and for a reserved word: Bash finds the word, and a script that writes it in quotes needs a program.
    */
  private def named(code: Hygienic): List[String] =
    val called = Tree.all(code.bodies.flatten).collect:
      case cmd: Pipeline.Cmd if !cmd.env.exists(_._1 == "PATH") => Invocation.of(cmd)
    val names =
      called.filterNot(call => call.isQuestion || call.ignoresPath).flatMap(call => call.name ++ call.replacement)
        .filterNot(name => name.isEmpty || name.contains('/') || Builtins(name) || Words(name)).toSet
    val own = if code.tempDirs.isEmpty then Set.empty else Set(OwnCommand.Mktemp.text, OwnCommand.Rm.text)
    (names ++ own).toList.sorted

  private val Words = IdentMacro.ReservedWords ++ Set("{", "}", "!", "[[", "]]")

  /** Whether these statements give the shell another PATH, as far as the compiler can see. */
  def changesPath(stmts: List[Stmt]): Boolean =
    Tree.definitions(stmts).exists(_._1 == "PATH") || Tree.all(stmts).exists:
      case Stmt.Reassign("PATH", _, _) | Stmt.UnsetEnv("PATH")                        => true
      case Stmt.SaveLastStatus("PATH", _, _) | Pipeline.ReadInto("PATH", _, _, _, _)  => true
      case WordPart.ParamExpand(WordPart.VarRef("PATH", _), ParamOp.AssignDefault(_)) => true
      case cmd: Pipeline.Cmd => Invocation.of(cmd).variables.contains("PATH")
      case _                 => false

  /** The commands that every shell of the targets runs itself. */
  private val Builtins: Set[String] = IdentMacro.SpecialBuiltins ++ Set(
    ".", ":", "[", "alias", "bg", "cd", "command", "echo", "false", "fg", "getopts", "hash", "jobs", "kill", "printf",
    "pwd", "read",
    "test", "true", "type", "ulimit", "umask", "unalias", "wait",
  )

  def cleanup(code: Hygienic, config: CompileConfig): List[String] =
    if code.tempDirs.isEmpty then Nil
    else
      val tab     = config.indent
      val folders = code.tempDirs.zipWithIndex.map((dir, i) => folder(i + 1) -> made(dir.prefix))
      val marks   = marksEnd(code, config)
      val newPath = code.bodies.exists(changesPath)
      "# Removes the temporary folders when the script ends, or a signal ends it." ::
        folders.map((name, _) => s"$name=''") :::
        (if marks then List(s"$Ended=''") else Nil) :::
        (if newPath then List(s"$Path=$${PATH-}") else Nil) :::
        s"$Cleanup() {" ::
        s"${tab}trap '' ${Traps.Signals.mkString(" ")}" ::
        (if newPath then List(s"${tab}PATH=$$$Path") else Nil) :::
        folders.reverse.map((name, pattern) =>
          s"""${tab}case $$$name in $pattern) rm -rf -- "$$$name" || : ;; esac"""
        ) :::
        "}" ::
        (if marks then marked(tab) else Nil) :::
        List(
          s"$OnSignal() {",
          s"$tab$Cleanup",
          s"""${tab}trap - "$$1" EXIT""",
          s"""${tab}kill -s "$$1" "$$$$"""",
          s"$tab# No signal ends process 1 of a container.",
          s"""${tab}exit "$$2"""",
          "}",
          if marks then s"""trap '$OnExit "$$?"' EXIT""" else s"trap $Cleanup EXIT",
        ) ::: Traps.Signals.map(signal => s"trap '$OnSignal $signal ${128 + signal.number}' $signal")

  private def marked(tab: String): List[String] = List(
    s"$OnExit() {",
    s"$tab$Cleanup",
    s"$tab# Bash 3.2 gives status 0 here when a variable that is not set ends the script.",
    s"""$tab[ "$$1" -ne 0 ] || exit "$${$Ended:-1}"""",
    "}",
    s"$Exit() {",
    s"$tab$Ended=$$1",
    s"""${tab}exit "$$1"""",
    "}",
  )

  /** Whether the script notes that it has come to an end of its own. Bash 3.2, the `sh` of macOS, ends with status 0 at a variable that
    * is not set, if there is a trap for EXIT. A script that cannot meet such a variable does without the note, and so does one with
    * commands that could end it in a way that emitsh does not see.
    */
  def marksEnd(code: Hygienic, config: CompileConfig): Boolean =
    code.tempDirs.nonEmpty && canStop(code.bodies.flatten, config.protectiveOptions.nounset) &&
      !Tree.all(code.bodies.flatten).exists:
        case cmd: Pipeline.Cmd => Invocation.of(cmd).name.exists(Set("exit", "eval", ".", "source"))
        case _                 => false

  /** Whether the shell can stop at a value that is not there, and not in a copy of itself, which ends with a status that counts. */
  @tailrec
  private def canStop(left: List[Node], nounset: Boolean): Boolean = left match
    case Nil                                                                                              => false
    case WordPart.VarRef(_, None) :: _ if nounset                                                         => true
    case WordPart.SpecialParam(symbol, None) :: _ if nounset && symbol != "0" && symbol.forall(_.isDigit) => true
    case WordPart.ParamExpand(_, ParamOp.OrFail(_)) :: _                                                  => true
    case WordPart.ParamExpand(_, ParamOp.Default(_, word)) :: rest    => canStop(word :: rest, nounset)
    case WordPart.ParamExpand(_, ParamOp.AssignDefault(word)) :: rest => canStop(word :: rest, nounset)
    case WordPart.ParamExpand(_, ParamOp.Alt(word)) :: rest           => canStop(word :: rest, nounset)
    case WordPart.Capture(_, _) :: rest                               => canStop(rest, nounset)
    case node :: rest                                                 => canStop(Tree.children(node) ::: rest, nounset)
