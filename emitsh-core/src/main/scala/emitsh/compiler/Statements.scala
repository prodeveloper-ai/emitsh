package emitsh.compiler

import scala.annotation.tailrec
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import emitsh.ast.*

/** Follows the statements of a script in the order in which the shell reaches them, and records what is wrong.
  *
  * A shell knows a variable by its name alone, so the name counts here, and not the Scala value that stands for it: two
  * variables of one name would let text into a `Var[Num]`, and Bash runs the commands in a text that it calculates with.
  *
  * @param hidesPipes whether the shell reports only the last command of a pipe
  */
private[compiler] final class Statements(context: String, hidesPipes: Boolean, errors: ListBuffer[ScriptError]):
  private type Handle = (String, ScopeId)

  /** What holds before a statement. What a block changes in it ends with the block, because the block may not run.
    *
    * @param visible the variables that surely have a value there, each with the number of loops around its definition
    * @param unchecked the names whose value is a text that `parseNum` has not found to be a number
    * @param loops how many loops are around the statement
    * @param outside how many of them a `break` cannot reach, because a subshell began inside them
    * @param jobs the variables with the process id of a job
    * @param foreign those that a shell around this subshell has started, which alone can wait for them
    * @param repeated what the loops around the statement define anywhere: it is there from their second turn on
    */
  private final case class State(
      visible: Map[Handle, Int] = Map.empty,
      unchecked: Map[String, Unchecked] = Map.empty,
      loops: Int = 0,
      outside: Int = 0,
      jobs: Set[Handle] = Set.empty,
      foreign: Set[Handle] = Set.empty,
      repeated: Set[String] = Set.empty,
  )

  /** A text that is being checked: how many loops are around the definition of its variable, and around the check. */
  private final case class Unchecked(definedIn: Int, checkedIn: Int)

  /** Every name that the script has defined so far, in blocks that have ended as well: their variables are still there. */
  private val names   = mutable.Set.empty[String]
  private val defined = mutable.Set.empty[Handle]

  /** The variables of the environment that the script has changed so far. */
  private val changed = mutable.Set.empty[String]

  def check(main: List[Stmt]): Unit = block(main, State())

  private def block(stmts: List[Stmt], before: State): Unit =
    val _ = run(stmts, before)

  private def run(stmts: List[Stmt], before: State): State =
    unreachable(stmts)
    stmts.foldLeft(before)(statement)

  /** The first statement after one that always leaves the block. */
  private def unreachable(stmts: List[Stmt]): Unit =
    val leaving = stmts.dropRight(1).collectFirst:
      case Stmt.Exit(_)     => "exit"
      case Stmt.Return(_)   => "returnCode"
      case Stmt.Break(_)    => "breakLoop"
      case Stmt.Continue(_) => "continueLoop"
    leaving.foreach: name =>
      error(
        ErrorCode.UnreachableStmt,
        s"the statements after $name in the same block never run",
        s"Remove them, or put $name after them. If it is meant for one case only, write it inside when(...).",
      )

  private def statement(before: State, stmt: Stmt): State = stmt match
    case Stmt.Run(commands) =>
      words(List(commands), before)
      before
    case Stmt.Exit(code) =>
      status(code, before)
      before
    case Stmt.Return(code) =>
      status(code, before)
      error(
        ErrorCode.InvalidControlFlow,
        "returnCode stands outside of a shell function, where the shells do not agree on what it does",
        "Write exit to end the script.",
      )
      before
    case Stmt.Break(levels) =>
      leaves("breakLoop", levels, before)
      before
    case Stmt.Continue(levels) =>
      leaves("continueLoop", levels, before)
      before
    case Stmt.Assign(name, scopeId, value) =>
      val after = assign(name, value, before, before.loops, () => define(name))
      declared(name, scopeId, after)
    case Stmt.Reassign(name, owner, value) =>
      owner.fold(change(name, before))(use(name, _, before))
      val definedIn = owner.flatMap(scope => before.visible.get((name, scope))).getOrElse(before.loops)
      assign(name, value, before, definedIn, () => ())
    case Stmt.SaveLastStatus(name, scopeId, isDecl) =>
      if isDecl then define(name) else use(name, scopeId, before)
      val after = before.copy(unchecked = before.unchecked - name)
      if isDecl then declared(name, scopeId, after) else after
    case Stmt.Background(commands, name, scopeId) =>
      words(List(commands), before)
      lostReads(commands)
      define(name)
      declared(name, scopeId, before.copy(unchecked = before.unchecked - name, jobs = before.jobs + ((name, scopeId))))
    case Stmt.ExportVar(name, owner) =>
      owner.fold(change(name, before))(scope => read(name, Some(scope), before))
      before
    case Stmt.UnsetEnv(name) =>
      change(name, before)
      before
    case Stmt.If(branches, elseBody, redirects) =>
      words(redirects, before)
      for (cond, body) <- branches do
        words(List(cond), before)
        block(body, before)
      block(elseBody, before)
      before
    case Stmt.While(cond, body, redirects)                 => loop(List(cond), body, redirects, before)
    case Stmt.Until(cond, body, redirects)                 => loop(List(cond), body, redirects, before)
    case Stmt.ForIn(name, scopeId, items, body, redirects) =>
      // The shell evaluates the items once, before the first turn.
      words(redirects ::: items, before)
      define(name)
      val inside = turn(stmt :: Nil, before)
      block(body, declared(name, scopeId, inside.copy(unchecked = inside.unchecked - name)))
      before
    case Stmt.Match(value, branches, redirects) =>
      words(value :: redirects, before)
      for (_, body) <- branches do block(body, before)
      before
    case Stmt.Subshell(body, redirects) =>
      words(redirects, before)
      block(body, before.copy(outside = before.loops, foreign = before.jobs))
      before
    case Stmt.Group(body, redirects) =>
      words(redirects, before)
      block(body, before)
      before
    case Stmt.Wait(pids) =>
      words(pids, before)
      for case WordPart.VarRef(name, Some(owner)) <- pids.flatMap(_.parts) if before.foreign((name, owner)) do
        error(
          ErrorCode.InvalidControlFlow,
          s"waitFor cannot wait for \"$name\" in this subshell, which is a copy of the shell that started the job and gets status 127",
          "Write waitFor outside of the subshell, or start the job inside it.",
        )
      before
    case Stmt.Shift(count) =>
      words(count.toList, before)
      before
    case Stmt.SetPositional(args) =>
      words(args, before)
      before
    case Stmt.ExecRedirects(redirects) =>
      words(redirects, before)
      before

  private def loop(cond: List[Cond], body: List[Stmt], redirects: List[Redirect], before: State): State =
    words(redirects, before)
    val inside = turn(body, before)
    words(cond, inside)
    block(body, inside)
    before

  /** What holds at the start of every turn of a loop with these statements. */
  private def turn(repeated: List[Stmt], before: State): State =
    val again = Tree.all(repeated).collect:
      case Stmt.Assign(name, _, _)            => name
      case Stmt.SaveLastStatus(name, _, true) => name
      case Stmt.Background(_, name, _)        => name
      case Stmt.ForIn(name, _, _, _, _)       => name
    before.copy(loops = before.loops + 1, repeated = before.repeated ++ again)

  /** `break` and `continue` leave as many loops as `levels` says, `continue` all but the body of the last. */
  private def leaves(call: String, levels: Option[Int], before: State): Unit =
    val count = levels.getOrElse(1)
    val here  = before.loops - before.outside
    if count < 1 || count > here then
      val around = here match
        case 0 if before.outside > 0 =>
          "there is no loop around it inside the subshell, and a subshell cannot leave a loop outside of it"
        case 0 => "there is no loop around it"
        case 1 => "there is one loop around it"
        case n => s"there are $n loops around it"
      error(
        ErrorCode.InvalidControlFlow,
        s"$call${levels.fold("")(n => s"($n)")} cannot leave a loop here: $around",
        if here == 0 then "Write it inside the body of a loop, or use exit to end the script."
        else s"Count the loops from the inside, from 1 to $here.",
      )
    else
      val left = before.loops - count
      for (name, text) <- before.unchecked.toList.sortBy(_._1) if left < text.checkedIn && left >= text.definedIn do
        error(
          ErrorCode.NonTerminatingFallback,
          s"$call leaves the fallback of parseNum, and \"$name\" would hold a text that is no number after it, because the variable is " +
            "defined outside of the loop",
          s"Define a variable inside the loop for the check, as in val checked = define(\"checked\", parseNum(...) orElse $call()), and " +
            s"then write $name := checked. Or give $name a number before $call.",
        )

  private def declared(name: String, scopeId: ScopeId, after: State): State =
    defined += ((name, scopeId))
    after.copy(visible = after.visible.updated((name, scopeId), after.loops))

  /** The shell evaluates the value first, so it can still read what had the name before. `define` is called next, when the
    * name stands for the variable of the script.
    */
  private def assign(name: String, value: AssignRhs, before: State, definedIn: Int, define: () => Unit): State =
    value match
      case AssignRhs.WordRhs(word, fallback) =>
        words(List(word), before)
        define()
        block(fallback, before)
        // Bash skips an assignment that divides by zero, and the variable keeps what it had.
        if canFail(word) then before else before.copy(unchecked = before.unchecked - name)
      case AssignRhs.ParseNumRhs(source, _, onInvalid) =>
        words(List(source), before)
        define()
        invalid(
          name,
          onInvalid,
          before.copy(unchecked = before.unchecked.updated(name, Unchecked(definedIn, before.loops)))
        )
        before.copy(unchecked = before.unchecked - name)

  /** Every path through the fallback of `parseNum` must leave the script or the loop, or give the variable a number. */
  private def invalid(name: String, fallback: NumFallback, before: State): Unit = fallback match
    case NumFallback.Abort(body) =>
      val known = errors.count(_.code == ErrorCode.NonTerminatingFallback)
      block(body, before)
      // A division that Bash could skip is reported where it stands.
      if known == errors.count(_.code == ErrorCode.NonTerminatingFallback) && !terminates(body) then
        error(
          ErrorCode.NonTerminatingFallback,
          s"the script can go on after the orElse of parseNum, and \"$name\" would hold a text that is no number",
          "End the block with exit(1). To go on with another number, use orDefault in place of orElse. Inside a loop, continueLoop() " +
            "and breakLoop() can end it as well.",
        )
    case NumFallback.Default(prelude, value) => words(List(value), run(prelude, before))

  /** Checks words, commands and the like, and everything inside. */
  private def words(nodes: List[Node], before: State): Unit = Tree.all(nodes).foreach:
    case ArithExpr.BinOp(_, "/" | "%", ArithExpr.Lit("0")) =>
      error(
        ErrorCode.DivisionByZero,
        "a number is divided by an Int that is 0",
        "Compute a divisor that is not zero, or leave the division out for a zero.",
      )
    case division: ArithExpr.BinOp if isUncertain(division) && before.unchecked.nonEmpty =>
      val held = before.unchecked.keys.toList.sorted.map(n => s"\"$n\"").mkString(" and ")
      once(
        ErrorCode.NonTerminatingFallback,
        s"the fallback of parseNum divides by a number that could be zero. Bash would then leave the whole fallback and go on after it, " +
          s"and $held would hold a text that is no number",
        "Give the result of the division to a variable with define first, before the parseNum, and use that in the fallback.",
      )
    case pipe: Pipeline.Pipe       => lostReads(pipe)
    case capture: WordPart.Capture =>
      lostReads(capture)
      if hidesPipes && !capture.anyPipe then pipes(capture.andOr).foreach(hiddenFailure)
    case Pipeline.ReadInto(name, owner, _, _, _)                                     => use(name, owner, before)
    case WordPart.VarRef(name, owner)                                                => read(name, owner, before)
    case ArithExpr.VarRef(name, owner)                                               => read(name, Some(owner), before)
    case WordPart.ParamExpand(WordPart.VarRef(name, None), ParamOp.AssignDefault(_)) => change(name, before)
    case redirect: Redirect                                                          => redirection(redirect)
    case _                                                                           => ()

  /** The shell runs these commands in a copy of itself, which takes the line with it when it ends. */
  private def lostReads(commands: Node): Unit =
    for case Pipeline.ReadInto(name, _, _, _, _) <- Tree.all(List(commands)) do
      once(
        ErrorCode.ReadInPipeline,
        s"a line is read into \"$name\" inside a pipe, a capture or a background job. The shell runs these in copies of itself, so the " +
          "script would not get the line",
        s"Give the text to a variable, val text = define(\"text\", capture(...) orElse exit(1)), and read it from a here-document: " +
          "when(nonEmpty(text)) { whileRead(\"line\", Redirect.hereDoc(hereDocExpanded(\"EOF\", text))) { line => ... } }. Without the when, " +
          "an empty text would count as one empty line. Or write it to a file, and read that with Redirect.stdinFrom.",
      )

  /** The pipes that a capture runs itself, each as its commands, and not those of a capture inside it. */
  private def pipes(commands: AndOr): List[List[Pipeline]] =
    def stages(pipeline: Pipeline): List[Pipeline] = pipeline match
      case Pipeline.Pipe(left, right) => stages(left) ::: stages(right)
      case single                     => List(single)
    @tailrec
    def lists(left: List[AndOr], found: List[Pipeline]): List[Pipeline] = left match
      case Nil                            => found
      case AndOr.Single(pipeline) :: rest => lists(rest, pipeline :: found)
      case AndOr.And(a, b) :: rest        => lists(b :: a :: rest, found)
      case AndOr.Or(a, b) :: rest         => lists(b :: a :: rest, found)
    lists(List(commands), Nil).map(stages).filter(_.sizeIs > 1)

  /** The first command before the last that can fail. Its failure would show neither in the status nor in the value. */
  private def hiddenFailure(stages: List[Pipeline]): Unit =
    stages.init.indexWhere(mayFail) match
      case -1 => ()
      case i  =>
        def text(some: List[Pipeline]) = some.map(Render.commandText).mkString(" | ")
        val culprit = text(List(stages(i)))
        val why     = if onlyPrints(stages(i)) then "a value in it is not set or cannot be calculated" else "it fails"
        val advice  =
          if onlyPrints(stages(i)) then
            "Give that value to a variable with define first, which ends the script if there is none, and print the variable. Or"
          else
            s"Take the output of `${text(stages.take(i + 1))}` into a variable, val out = define(\"out\", capture(...) orElse exit(1)), and " +
              s"feed the rest from it: capture(echo(out) | ...). Or"
        once(
          ErrorCode.HiddenPipeFailure,
          s"the shell reports only the last command of `${text(stages)}` in this capture. Were `$culprit` to end because $why, the script would " +
            "go on with what is left, and a fallback would not run",
          s"$advice, if only the last command counts, write capture(...).unsafeLastStatus.",
        )

  private def mayFail(command: Pipeline): Boolean = !onlyPrints(command) || Tree.children(command).exists(maybeNoValue)

  /** `true`, and a `printf` that takes every value for a text, have nothing to fail at. A redirection has. */
  private def onlyPrints(command: Pipeline): Boolean = command match
    case Pipeline.Cmd(_, program, args, Nil) =>
      val isText = args.dropWhile(_ == ArgItem.Single(Word.lit("--"))).headOption.exists:
        case ArgItem.Single(Word(List(WordPart.Lit(format)))) => TextFormat.matches(format)
        case _                                                => false
      program == Word.lit("true") || (program == Word.lit("printf") && isText)
    case _ => false

  /** A format in which every conversion is `%s`, `%b`, `%c` or `%%`; `%d` fails for a text that is no number. */
  private val TextFormat = "(?s)([^%]|%[-0-9.]*[sbc]|%%)*".r

  /** Whether the shell can stop at this value: under `set -u` at one that is not set. */
  private def maybeNoValue(node: Node): Boolean = node match
    case WordPart.VarRef(_, None)                             => true
    case WordPart.SpecialParam(symbol)                        => symbol != "0" && symbol.forall(_.isDigit)
    case WordPart.ParamExpand(_, ParamOp.OrFail(_))           => true
    case WordPart.ParamExpand(_, ParamOp.Default(_, word))    => maybeNoValue(word)
    case WordPart.ParamExpand(_, ParamOp.Alt(word))           => maybeNoValue(word)
    case WordPart.ParamExpand(_, ParamOp.AssignDefault(word)) => maybeNoValue(word)
    case WordPart.ParamExpand(_: Int, _)                      => true
    // The author has accepted a failure in it.
    case WordPart.Capture(_, _)                             => false
    case division: ArithExpr.BinOp if isUncertain(division) => true
    case _                                                  => Tree.children(node).exists(maybeNoValue)

  private def redirection(redirect: Redirect): Unit =
    val fds = redirect match
      case Redirect.ToFile(fd, _, _)             => List(fd)
      case Redirect.FromFile(fd, _)              => List(fd)
      case Redirect.Dup(from, to, _)             => List(from, to)
      case Redirect.Close(fd)                    => List(fd)
      case Redirect.HereDoc(fd, delimiter, body) =>
        // The shell compares the lines as they are written, before it puts any value in.
        if Render.hereDocText(body).split("\n", -1).contains(delimiter) then
          error(
            ErrorCode.HeredocCollision,
            s"a here-document has a line \"$delimiter\", which is its own delimiter, so the shell would end it there",
            s"Choose a delimiter that is no line of the text, such as \"${delimiter}_END\".",
          )
        List(fd)
    for case Fd.Custom(number) <- fds if number < 0 || number > 9 do
      error(
        ErrorCode.InvalidRedirectFd,
        s"$number is no file descriptor that every shell can redirect: they are numbered from 0 to 9",
        "Choose a number from 3 to 9 for a file descriptor of your own.",
      )

  private def read(name: String, owner: Option[ScopeId], before: State): Unit =
    owner.foreach(use(name, _, before))
    if before.unchecked.contains(name) then
      once(
        ErrorCode.UncheckedNumRead,
        s"the fallback of parseNum reads \"$name\", which holds the text that is no number at that moment, and no longer its old value",
        s"To keep the old value, check the text in a variable of its own, as in val checked = define(\"checked\", parseNum(...) " +
          s"orDefault $name), and then write $name := checked. To print the text, give it to a variable first, as in val text = " +
          "define(\"text\", ...), and read that.",
      )
    else if owner.isEmpty && !changed(name) && (names(name) || before.repeated(name)) then
      once(
        ErrorCode.DuplicateLocalVar,
        s"envVar reads \"$name\" of the environment after the script has defined its own \"$name\", which has taken its place",
        "Use the variable that define gave back. If the value of the environment is needed later, define another name, or give it to a " +
          "variable of another name first.",
      )

  /** The script gives a variable of the environment another value, exports it or removes it. */
  private def change(name: String, before: State): Unit =
    changed += name
    if names(name) || before.repeated(name) then taken(name)

  private def taken(name: String): Unit =
    once(
      ErrorCode.DuplicateLocalVar,
      s"the script defines its own \"$name\", and changes the variable \"$name\" of the environment too, and the shell has only one of that name",
      s"Use one of the two: $name := ... on the variable that define gave back, and exportVar if other commands need it. Or choose another " +
        "name in define.",
    )

  /** A variable is there if its definition has run before, in this block or in one around it. */
  private def use(name: String, owner: ScopeId, before: State): Unit =
    if !before.visible.contains((name, owner)) then
      if defined((name, owner)) then
        once(
          ErrorCode.CrossScopeVarLeak,
          s"\"$name\" is defined in a block that has ended, and is used after it. If the block did not run, the shell would take the " +
            "value from the environment",
          s"Define it before the block, and give it another value inside with $name := ...",
        )
      else
        once(
          ErrorCode.CrossScopeVarLeak,
          s"\"$name\" is not defined in this script before it is used here. It belongs to another script, or to a block that was not " +
            "given to this one",
          "Define it in this script. A script gets a value from another one as an argument, or through the environment.",
        )

  private def define(name: String): Unit =
    if !names.add(name) then
      once(
        ErrorCode.DuplicateLocalVar,
        s"\"$name\" is defined twice, and the shell has only one variable of that name, also across blocks",
        s"Give the variable that is there another value with $name := ..., or define the second one under another name. A variable that " +
          "a loop or a helper of Scala sets again and again is defined before it.",
      )
    if changed(name) then taken(name)

  private def status(code: Either[Int, Word], before: State): Unit =
    code.fold(checkStatus, word => words(List(word), before))

  private def checkStatus(code: Int): Unit =
    if code < 0 || code > 255 then
      error(
        ErrorCode.InvalidExitCode,
        s"exit status $code is outside 0 to 255, the range the shell has",
        "Compute a status in that range before it is passed to exit or returnCode.",
      )

  /** Whether the shell surely leaves the script, the function or the loop at the end of these statements. */
  private def terminates(stmts: List[Stmt]): Boolean = stmts.lastOption.exists:
    case Stmt.Exit(code)                  => !code.exists(canFail)
    case Stmt.Return(code)                => !code.exists(canFail)
    case Stmt.Break(_) | Stmt.Continue(_) => true
    // A redirection that fails would skip the branches.
    case Stmt.If(branches, elseBody, Nil) => branches.forall((_, body) => terminates(body)) && terminates(elseBody)
    case Stmt.Match(_, branches, Nil)     =>
      branches.exists(_._1.contains(CasePattern.Glob("*"))) && branches.forall((_, body) => terminates(body))
    case _ => false

  /** Bash skips a command with a division by zero in it, `exit` as well, and leaves every statement that is around it. */
  private def canFail(word: Word): Boolean = Tree.all(List(word)).exists:
    case division: ArithExpr.BinOp => isUncertain(division)
    case _                         => false

  private def isUncertain(expr: ArithExpr.BinOp): Boolean =
    (expr.op == "/" || expr.op == "%") && !expr.right.isInstanceOf[ArithExpr.Lit]

  private def error(code: ErrorCode, message: String, hint: String): Unit =
    errors += ScriptError(code, message, context, hint)

  /** One mistake with a variable shows wherever the variable is used, and is reported for the first use. */
  private def once(code: ErrorCode, message: String, hint: String): Unit =
    val found = ScriptError(code, message, context, hint)
    if !errors.contains(found) then errors += found
