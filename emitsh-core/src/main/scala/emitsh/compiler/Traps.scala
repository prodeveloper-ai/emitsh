package emitsh.compiler

import scala.annotation.tailrec
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import emitsh.Product
import emitsh.ast.*

/** What a shell has once for a whole script: one action for a signal, and one end, at which the temporary folders are removed. So
  * these checks look at the script and all its functions together.
  *
  * @param checks the commands that look for the capabilities at the start
  */
private[compiler] final class Traps(script: LinkedScript, config: CompileConfig, errors: ListBuffer[ScriptError]):
  import Traps.*

  private val functions = script.functions
  private val bodies    = (Option.empty[FnDef], script.main) :: functions.inOrder.map(fn => (Some(fn), fn.body))
  private val folders   = for (fn, body) <- bodies; case dir: Stmt.TempDir <- Tree.all(body) yield (fn, dir)

  private val changes: List[Change] =
    for
      (fn, body) <- bodies
      node       <- Tree.all(body).toList
      change     <- changesOf(fn, node)
    yield change

  def check(): Unit =
    if script.isLibrary then inLibrary()
    else
      conflicts()
      lockedPath()
      repeatedFolders()
      goesOnInside()
      interrupted()
    if !config.suppressedAudits(AuditRule.TempDirWithoutCleanup) then leftBehind()

  private def changesOf(fn: Option[FnDef], node: Node): List[Change] = node match
    case Stmt.Trap(action, signals) =>
      List(Change(fn, "onTrap", signals.map(signal => Some(signal.toString)), sets = true, acts = action.nonEmpty))
    case Stmt.ResetTrap(signals) =>
      List(Change(fn, "resetTrap", signals.map(signal => Some(signal.toString)), sets = false))
    case cmd: Pipeline.Cmd =>
      Invocation.of(cmd).trap.map(change => Change(fn, "cmd(\"trap\", ...)", change.signals, change.sets, change.acts))
        .toList
    case raw: Stmt.RawSh =>
      Invocation.in(raw).flatMap(_.trap).map(change =>
        Change(fn, "a trap in unsafeRawSh", change.signals, change.sets, change.acts)
      )
    case _ => Nil

  /** The shell that reads a library has traps of its own, and a library does not know them. */
  private def inLibrary(): Unit =
    val found = changes.map(change => change.fn -> s"${change.call} would replace a trap") :::
      folders.map((fn, _) => fn -> "mktempDir needs traps, which would replace those")
    for (fn, what) <- found.distinctBy(_._1.map(_.name)) do
      error(
        ErrorCode.TrapConflict,
        s"$what of the shell script that reads this library, and nothing would tell its author",
        fn,
        "Leave the trap to the script that calls the function. Let the function take a folder for temporary files as an argument.",
      )

  /** The cleanup gives PATH back its first value to find `rm`, and cannot if the variable is readonly. */
  private def lockedPath(): Unit =
    if folders.nonEmpty then
      for
        (fn, body) <- bodies
        if Tree.all(body).exists(Invocation.in(_).exists(_.locks("PATH")))
      do
        error(
          ErrorCode.TrapConflict,
          "this makes PATH readonly, and the cleanup of mktempDir could not set it to find rm at the end",
          fn,
          "Leave PATH as it can be changed: envVar[Str](\"PATH\") := ... sets it for the whole script.",
        )

  private def conflicts(): Unit =
    if folders.nonEmpty then
      for change <- changes do
        change.signals.find(_.forall(Handled)) match
          case Some(signal) =>
            error(
              ErrorCode.TrapConflict,
              s"${change.call} changes the trap ${signal.fold("for signals that only the running script knows")(s =>
                  s"for $s"
                )}, and the " +
                "script needs its own there to remove the folder of mktempDir",
              change.fn,
              s"Remove it. ${Product.name} sets the traps for EXIT, HUP, INT and TERM itself when there is a mktempDir. Put files that " +
                "must go at the end into that folder. A trap for QUIT is possible.",
            )
          case None => ()
    else
      val setters = changes.filter(_.sets)
      val twice   = setters.zipWithIndex.flatMap: (change, i) =>
        change.signals.find(signal => setters.take(i).exists(_.meets(signal))).map(change -> _)
      for (change, signal) <- twice.distinctBy(_._2) do
        error(
          ErrorCode.TrapConflict,
          s"${change.call} sets a trap ${signal.fold("for signals that only the running script knows")(s => s"for $s")}, and the script has " +
            "another one for it. The shell keeps only the last",
          change.fn,
          "Write one onTrap for the signal, with all that it has to do. What depends on how far the script has come can ask for a variable.",
        )

  /** In a shell without arrays each folder has one variable that remembers it, so its line can run only once. Bash adds each folder to
    * a list, and takes the last one of it for the variable. A trap between the two could put another folder there.
    */
  private def repeatedFolders(): Unit =
    val runs      = Runs.of(script)
    val hasArrays = Startup.hasArrays(script.targetId)
    val inTraps   = trapped
    for (fn, dir) <- folders do
      val site = Runs.sites(fn.fold(script.main)(_.body)).find(_.node eq dir)
      val many = fn.map(f => runs.count(f)).getOrElse(1) > 1
      if hasArrays && (inTraps.nodes.exists(_ eq dir) || fn.exists(f => inTraps.functions(f.name))) then
        error(
          ErrorCode.RepeatedPosixTempDir,
          s"mktempDir(\"${dir.prefix}\") can run in a trap, between any two commands of the script, also while the script makes another " +
            "folder, which it would then take for its own",
          fn,
          "Make the folder before the trap, in the script itself, and use the variable in the trap.",
        )
      else if !hasArrays && (site.exists(_.repeats) || many) then
        val why =
          if site.exists(_.repeats) then "stands in a loop or a trap"
          else s"stands in the function \"${fn.fold("")(_.name)}\", which can be called more than once"
        error(
          ErrorCode.RepeatedPosixTempDir,
          s"mktempDir(\"${dir.prefix}\") $why, so it could make several folders. A shell without arrays cannot remember them all, and " +
            "the others would stay",
          fn,
          "Make one folder before, in the script itself, and names inside it at every turn or call, as in tmp / \"part\". A function gets " +
            "the folder as an argument.",
        )
      if site.exists(_.inCopy) || fn.exists(runs.inCopy) then
        error(
          ErrorCode.SubshellTempDir,
          s"mktempDir(\"${dir.prefix}\") runs in a subshell, a capture, a pipe or a background job, or in a process substitution. That is a copy of the shell, and the " +
            "script would not know the folder and not remove it",
          fn,
          "Write mktempDir before it, in the script itself, and use the variable inside. A function gets the folder as an argument.",
        )

  /** The nodes in the actions of traps, and the functions that a trap can call. */
  private lazy val trapped: Traps.Trapped =
    val nodes = bodies.flatMap((fn, body) => Tree.all(body).filter(node => changesOf(fn, node).exists(_.sets)))
      .flatMap(node => Tree.all(List(node)))
    val called = nodes.collect:
      case Pipeline.CallFn(fn, _, _) => fn
      case WordPart.FnName(fn)       => fn
    Traps.Trapped(nodes, functions.reachable(called).map(_.name).toSet)

  /** After its action the script goes on where the signal found it, which can be in the middle of the very function that the action
    * calls, and a shell without `local` has the variables of a function once.
    */
  private def goesOnInside(): Unit =
    for
      (fn, body) <- bodies
      node       <- Tree.all(body)
      change     <- changesOf(fn, node)
      if change.sets && change.signals.exists(!_.contains(Signal.EXIT.toString))
      calls = node match
        case Stmt.Trap(action, _) => if endsScript(action) then Nil else Tree.calls(action)
        // The action of a plain trap command is a function that it gets by its name.
        case _ =>
          Tree.all(List(node)).collect { case WordPart.FnName(f) => f }.filterNot(f => endsScript(f.body)).toList
      called <- functions.reachable(calls).find(f => !Transform.hasLocal(f) && Tree.definitions(f.body).nonEmpty)
    do
      error(
        ErrorCode.RecursivePosixLocals,
        s"a trap calls \"${called.name}\" and the script goes on after it. If the signal comes while \"${called.name}\" runs, the call in " +
          "the trap changes the variables of the one that goes on, because a shell without `local` has each variable once",
        fn,
        "End the trap with exit. Or only set a variable in it, and let the script ask for it.",
      )

  /** `wait` and `read` end when a trap has run, and so does the opening of a named pipe. Then `wait` gives the status of the signal in
    * place of that of the job, and in dash and BusyBox `read` has lost the line, which looks like the end of the input.
    */
  private def interrupted(): Unit =
    val waits = bodies.flatMap((_, body) => Tree.all(body)).collectFirst:
      case Stmt.Wait(_)                                                => "waits for a job"
      case Pipeline.ReadInto(_, _, _, _, _)                            => "reads lines"
      case node if Invocation.in(node).exists(_.name.contains("wait")) => "waits for a job"
      case node if Invocation.in(node).exists(_.name.contains("read")) => "reads lines"
    for
      what       <- waits
      (fn, body) <- bodies
      node       <- Tree.all(body)
      change     <- changesOf(fn, node)
      signal     <- change.signals.find(!_.contains(Signal.EXIT.toString))
      if change.sets && goesOn(node)
    do
      error(
        ErrorCode.TrapConflict,
        s"the script goes on after its trap for ${signal.getOrElse("a signal that only the running script knows")}, and it $what. The " +
          "signal interrupts that: the status of the job or the rest of the input would be lost, in some shells without a word",
        fn,
        "End the trap with exit. Or let a program do the waiting or the reading, as in capture(cmd(\"cat\", file)): the shell runs the " +
          "trap only when that has ended.",
      )

  /** Whether the script goes on after this trap. What a plain trap command does in a text is not known. */
  private def goesOn(node: Node): Boolean = node match
    case Stmt.Trap(action, _) => !endsScript(action)
    case _ => Tree.all(List(node)).exists { case WordPart.FnName(f) => !endsScript(f.body); case _ => false }

  private def endsScript(action: List[Stmt]): Boolean = Traps.endsScript(action, functions)

  /** Safety audits, which an author can switch off (CR-4). */
  private def leftBehind(): Unit =
    val runs = Runs.of(script)
    if folders.isEmpty then
      for fn <- unremoved() do
        error(
          ErrorCode.TempDirWithoutCleanup,
          "mktemp makes a file or a folder, and nothing in the script removes it at every end",
          fn,
          "Write val tmp = mktempDir(\"name\") on a target with Caps.mktemp, and put files into it. The script then removes the folder at " +
            "every end, also at Ctrl-C. onTrap(Signal.EXIT) alone does that only in Bash: in dash and BusyBox, INT, TERM and HUP need " +
            s"a trap with exit as well. $Suppress",
        )
    for (fn, body) <- bodies do
      val commands = Runs.sites(body).flatMap(site => Invocation.in(site.node).map(_ -> site.inCopy))
      val replaces = commands.exists((command, inCopy) =>
        command.name.contains("exec") && command.args.nonEmpty && !inCopy
      )
      if folders.nonEmpty && replaces && fn.forall(runs.inScript) then
        error(
          ErrorCode.TempDirWithoutCleanup,
          "exec puts another program in the place of the shell, which then cannot remove the folder of mktempDir",
          fn,
          s"Run the program without exec. $Suppress",
        )

  /** The functions, or None for the script itself, that call `mktemp` in a shell where no trap for EXIT does anything. A subshell, a
    * capture and the like are shells of their own: a trap in one does not help the script, and one of the script helps them, because it
    * runs when they have ended.
    */
  private def unremoved(): List[Option[FnDef]] =
    val found = ListBuffer.empty[Option[FnDef]]
    val seen  = mutable.Set.empty[(String, Boolean)]
    def shell(fn: Option[FnDef], body: List[Node], removed: Boolean): Unit =
      follow(fn, body, removed || setsExit(body, mutable.Set.empty))
    def follow(fn: Option[FnDef], body: List[Node], removed: Boolean): Unit =
      val (here, copies) = Runs.shells(body)
      here.foreach:
        case cmd: Pipeline.Cmd if !removed && makesFile(Invocation.of(cmd)) => found += fn
        case Stmt.RawSh(text, _) if !removed && RawShell.makesFile(text)    => found += fn
        case WordPart.RawExpr(text) if !removed && RawShell.makesFile(text) => found += fn
        case Pipeline.CallFn(called, _, _)                                  => enter(called, removed)
        case WordPart.FnName(called)                                        => enter(called, removed)
        case _                                                              => ()
      copies.foreach(shell(fn, _, removed))
    def enter(called: FnDef, removed: Boolean): Unit =
      for fn <- functions.get(called.name) if seen.add((fn.name, removed)) do follow(Some(fn), fn.body, removed)
    shell(None, script.main, removed = false)
    // Those that nothing calls: the functions of a library, and what an author has kept.
    for fn <- functions.inOrder if !seen.exists(_._1 == fn.name) do shell(Some(fn), fn.body, removed = false)
    found.toList.distinctBy(_.map(_.name))

  private def makesFile(command: Invocation): Boolean =
    command.name.exists(_.split('/').lastOption.contains("mktemp"))

  /** Whether these statements give the shell that runs them a trap for EXIT, themselves or in a function that they call. */
  private def setsExit(body: List[Node], seen: mutable.Set[String]): Boolean =
    Runs.shells(body)._1.exists:
      case Pipeline.CallFn(called, _, _) =>
        functions.get(called.name).exists(fn => seen.add(fn.name) && setsExit(fn.body, seen))
      case node => changesOf(None, node).exists(c => c.sets && c.acts && c.signals.contains(Some(Signal.EXIT.toString)))

  private def error(code: ErrorCode, message: String, fn: Option[FnDef], hint: String): Unit =
    errors += ScriptError(code, message, fn.fold("script:main")(f => s"fn:${f.name}"), hint)

private[compiler] object Traps:
  /** Whether nothing of the script runs after this action. */
  def endsScript(action: List[Stmt], functions: Functions): Boolean =
    !Tree.all(action).exists { case Stmt.Return(_) => true; case _ => false } &&
      new Statements(None, hidesPipes = false, forAnyCaller = false, functions, ListBuffer.empty).surelyEnds(action)

  private final case class Trapped(nodes: List[Node], functions: Set[String])

  /** The signals that the script handles itself when it has temporary folders. The one that is left out is QUIT, which a person sends
    * to look at what a program leaves behind.
    */
  val Signals: List[Signal] = List(Signal.HUP, Signal.INT, Signal.TERM)

  private val Handled = (Signal.EXIT :: Signals).map(_.toString).toSet

  private val Suppress =
    "If it is meant to stay, or something else removes it, add AuditRule.TempDirWithoutCleanup to suppressedAudits of CompileConfig."

  /** One statement that changes traps. A signal is None if only the running script knows it, and `acts` is false for an empty action. */
  private final case class Change(
      fn: Option[FnDef],
      call: String,
      signals: List[Option[String]],
      sets: Boolean,
      acts: Boolean = false
  ):
    /** Whether this one can be about that signal too. */
    def meets(signal: Option[String]): Boolean = signal.isEmpty || signals.exists(own => own.isEmpty || own == signal)

/** How often the script can reach a function, and whether it does so in a copy of the shell. */
private[compiler] final class Runs private (counts: Map[String, Int], copied: Set[String], direct: Set[String]):
  /** 0, 1, or 2 for any more. */
  def count(fn: FnDef): Int        = counts.getOrElse(fn.name, 0)
  def inCopy(fn: FnDef): Boolean   = copied(fn.name)
  def inScript(fn: FnDef): Boolean = direct(fn.name)

private[compiler] object Runs:
  /** A node, whether the shell can come to it more than once, and whether a copy of the shell does. */
  final case class Site(node: Node, repeats: Boolean, inCopy: Boolean)

  def sites(body: List[Stmt]): Iterator[Site] = Iterator.unfold(body.map(Site(_, repeats = false, inCopy = false))):
    case Nil          => None
    case site :: rest => Some((site, inside(site) ::: rest))

  /** The nodes that the shell itself comes to, and what each copy of it runs. */
  def shells(body: List[Node]): (List[Node], List[List[Node]]) =
    val found = List.newBuilder[Node]
    @tailrec
    def walk(left: List[Node], copies: List[List[Node]]): List[List[Node]] = left match
      case Nil                                      => copies.reverse
      case Stmt.Subshell(inside, redirects) :: rest => walk(redirects ::: rest, inside :: copies)
      case (pipe: Pipeline.Pipe) :: rest            => walk(rest, Tree.children(pipe).map(List(_)).reverse ::: copies)
      case (job: Stmt.Background) :: rest           => walk(rest, Tree.children(job) :: copies)
      case (capture: WordPart.Capture) :: rest      => walk(rest, Tree.children(capture) :: copies)
      case Redirect.ProcSubIn(_, commands) :: rest  => walk(rest, List(commands) :: copies)
      case Redirect.ProcSubOut(_, commands) :: rest => walk(rest, List(commands) :: copies)
      case node :: rest                             =>
        found += node
        walk(Tree.children(node) ::: rest, copies)
    val copies = walk(body, Nil)
    (found.result(), copies)

  private def inside(site: Site): List[Site] =
    def as(nodes: List[Node])       = nodes.map(node => site.copy(node = node))
    def repeated(nodes: List[Node]) = nodes.map(node => site.copy(node = node, repeats = true))
    def copied(nodes: List[Node])   = nodes.map(node => site.copy(node = node, inCopy = true))
    site.node match
      case Stmt.While(cond, body, redirects)           => repeated(cond :: body) ::: as(redirects)
      case Stmt.Until(cond, body, redirects)           => repeated(cond :: body) ::: as(redirects)
      case Stmt.ForIn(_, _, items, body, redirects, _) => as(items) ::: repeated(body) ::: as(redirects)
      case Stmt.Trap(action, _)                        => repeated(action)
      case Stmt.Subshell(body, redirects)              => copied(body) ::: as(redirects)
      case node @ (Stmt.Background(_, _, _) | Pipeline.Pipe(_, _) | WordPart.Capture(_, _)) =>
        copied(Tree.children(node))
      case node @ (Redirect.ProcSubIn(_, _) | Redirect.ProcSubOut(_, _)) => copied(Tree.children(node))
      case node                                                          => as(Tree.children(node))

  def of(script: LinkedScript): Runs =
    val counts = mutable.Map.empty[String, Int].withDefaultValue(0)
    val copied = mutable.Set.empty[String]
    val direct = mutable.Set.empty[String]
    val left   = mutable.Queue.empty[(FnDef, Boolean, Boolean)]
    def follow(body: List[Stmt], repeats: Boolean, inCopy: Boolean): Unit =
      for site <- sites(body) do
        site.node match
          case Pipeline.CallFn(fn, _, _) => left += ((fn, repeats || site.repeats, inCopy || site.inCopy))
          // A command that gets the name can call it as often as it likes.
          case WordPart.FnName(fn) => left += ((fn, true, inCopy || site.inCopy))
          case _                   => ()
    follow(script.main, repeats = false, inCopy = false)
    // The checks of the capabilities run in a subshell.
    for check <- script.checks do
      follow(List(Stmt.Subshell(List(Stmt.Run(check.commands)), Nil)), repeats = false, inCopy = false)
    while left.nonEmpty do
      val (called, repeats, inCopy) = left.dequeue()
      for fn <- script.functions.get(called.name) do
        val isNews = counts(fn.name) < 2 || !(if inCopy then copied else direct) (fn.name)
        counts(fn.name) = if repeats then 2 else math.min(2, counts(fn.name) + 1)
        (if inCopy then copied else direct) += fn.name
        if isNews then follow(fn.body, repeats, inCopy)
    new Runs(counts.toMap, copied.toSet, direct.toSet)
