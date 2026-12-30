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
  * @param function the function whose body this is, and None for the statements of the script itself. The variables of a function
  *   get names of their own, so there one of the environment never is one of them
  * @param hidesPipes whether the shell reports only the last command of a pipe
  * @param forAnyCaller whether other shell scripts call the functions, with whatever arguments
  * @param outside where statements stand that are in no function, for the errors
  */
private[compiler] final class Statements(
    function: Option[FnDef],
    hidesPipes: Boolean,
    forAnyCaller: Boolean,
    functions: Functions,
    errors: ListBuffer[ScriptError],
    outside: String = "script:main",
):
  private val context = function.fold(outside)(fn => s"fn:${fn.name}")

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
    * @param canReturn whether the statement is in a function, and not in a subshell inside it, which is a shell of its own
    * @param inTrap whether it is in the action of a trap, which runs when a signal comes, wherever the script is then
    * @param inCopy whether it is in a subshell, which alone ends where Bash gives up on a statement
    */
  private final case class State(
      visible: Map[Handle, Int] = Map.empty,
      unchecked: Map[String, Unchecked] = Map.empty,
      loops: Int = 0,
      outside: Int = 0,
      jobs: Set[Handle] = Set.empty,
      foreign: Set[Handle] = Set.empty,
      repeated: Set[String] = Set.empty,
      canReturn: Boolean = false,
      inTrap: Boolean = false,
      inCopy: Boolean = false,
  )

  /** A text that is being checked: how many loops are around the definition of its variable, and around the check. */
  private final case class Unchecked(definedIn: Int, checkedIn: Int)

  /** Every name that the script has defined so far, in blocks that have ended as well: their variables are still there. */
  private val names   = mutable.Set.empty[String]
  private val defined = mutable.Set.empty[Handle]

  /** The variables of the environment that the script has changed so far. */
  private val changed = mutable.Set.empty[String]

  def check(stmts: List[Stmt]): Unit =
    function.foreach(arguments(_, stmts))
    traps(stmts)
    block(stmts, State(canReturn = function.isDefined))

  /** The action of a trap runs between any two commands, so what it takes for granted must hold at all times. */
  private def traps(body: List[Stmt]): Unit =
    // The variable holds a text while it is checked. The first value of a variable is checked before there can be a trap that
    // reads it, except in a loop, which comes there again, and in a function, which can be called again.
    val inLoops = Tree.all(body).flatMap:
      case Stmt.While(_, inside, _)          => inside
      case Stmt.Until(_, inside, _)          => inside
      case Stmt.ForIn(_, _, _, inside, _, _) => inside
      case _                                 => Nil
    val checked = Tree.all(body).collect { case Stmt.Reassign(name, _, _: AssignRhs.ParseNumRhs) => name }.toSet ++
      Tree.all(if function.isEmpty then inLoops.toList else body).collect {
        case Stmt.Assign(name, _, _: AssignRhs.ParseNumRhs, _) => name
      }
    for case Stmt.Trap(action, _) <- Tree.all(body) do
      val nodes = Tree.all(action).toList
      val read  = nodes.collect:
        case WordPart.VarRef(name, _)  => name
        case ArithExpr.VarRef(name, _) => name
      if function.exists(Transform.hasLocal) then localsIn(nodes)
      for name <- read.distinct if checked(name) do
        error(
          ErrorCode.UncheckedNumRead,
          s"the trap reads \"$name\", and the script gives it a number with parseNum. The signal can come while \"$name\" holds the text " +
            "that is not checked yet, and Bash runs the commands in a text that it calculates with",
          s"Check the text in a variable of its own, as in val checked = define(\"checked\", parseNum(...) orElse exit(1)), and then " +
            s"write $name := checked.",
        )
      val argument = nodes.collectFirst:
        case WordPart.SpecialParam(symbol, _) if isArgument(symbol)  => symbol
        case ArithExpr.SpecialParam(symbol, _) if isArgument(symbol) => symbol
        case ArgItem.AllPositional                                   => "@"
      for symbol <- argument do
        error(
          ErrorCode.CrossScopeVarLeak,
          s"a trap uses $$$symbol. It runs wherever the script is when the signal comes, and in a function $$$symbol is about the " +
            "arguments of that function",
          "Give the value to a variable with define before the trap, and use the variable in it.",
        )
      for call <- moves(action) do
        error(
          ErrorCode.InvalidControlFlow,
          s"$call in a trap would change the arguments of whatever is running when the signal comes",
          "Set a variable in the trap, and let the script look at it and move its arguments itself.",
        )

  /** The variables of a function of Bash end with its call, and a trap that it sets runs when the call has long ended. */
  private def localsIn(action: List[Node]): Unit =
    val own  = function.toList.flatMap(fn => Tree.definitions(fn.body))
    val used = action.collectFirst:
      case WordPart.VarRef(name, Some(owner)) if own.contains((name, owner))      => name
      case ArithExpr.VarRef(name, owner) if own.contains((name, owner))           => name
      case WordPart.ArrayElem(name, owner, _) if own.contains((name, owner))      => name
      case WordPart.ArrayLen(name, owner) if own.contains((name, owner))          => name
      case ArgItem.AllArray(name, owner) if own.contains((name, owner))           => name
      case Pipeline.ReadInto(name, owner, _, _, _) if own.contains((name, owner)) => name
      case stmt: Stmt if Tree.definitions(List(stmt)).nonEmpty                => Tree.definitions(List(stmt)).head._1
      case Stmt.Reassign(name, Some(owner), _) if own.contains((name, owner)) => name
      case Stmt.SaveLastStatus(name, owner, _) if own.contains((name, owner)) => name
      case Stmt.ArrayAppend(name, owner, _) if own.contains((name, owner))    => name
      case Stmt.ArraySet(name, owner, _, _) if own.contains((name, owner))    => name
      case Stmt.ExportVar(name, Some(owner)) if own.contains((name, owner))   => name
    for name <- used do
      error(
        ErrorCode.CrossScopeVarLeak,
        s"a trap in a function uses \"$name\", a variable of the function. It is `local` and ends with the call, and the trap runs " +
          "wherever the script is when the signal comes, or at the end",
        "Set the trap in the script itself, with a variable of the script. Or let the trap call a function, which has variables of its own.",
      )
    val raw = action.collect:
      case Stmt.RawSh(text, _)    => text
      case WordPart.RawExpr(text) => text
    for name <- own.map(_._1).distinct.find(name => !name.forall(_.isDigit) && raw.exists(RawShell.mentions(_, name)))
    do
      error(
        ErrorCode.CrossScopeVarLeak,
        s"raw code in a trap in a function has the word \"$name\", and the function has a variable \"$name\". It is `local` and ends with " +
          "the call, and the trap runs wherever the script is when the signal comes, or at the end",
        "Set the trap in the script itself, with a variable of the script. If the word means something else, choose another name for " +
          "the variable of the function.",
      )

  private def moves(body: List[Stmt]): Option[String] = Tree.all(body).collectFirst:
    case Stmt.Shift(_)         => "shift"
    case Stmt.SetPositional(_) => "setArgs"
    case raw: Stmt.RawSh
        if Invocation.in(raw).exists(c =>
          c.name.contains("shift") || c.name.contains("set") && setsArguments(c.args)
        ) =>
      "unsafeRawSh"
    case cmd: Pipeline.Cmd if Invocation.of(cmd).name.contains("shift") => "cmd(\"shift\")"
    case cmd: Pipeline.Cmd if Invocation.of(cmd).name.contains("set") && setsArguments(Invocation.of(cmd).args) =>
      "cmd(\"set\", ...)"

  /** `$1` is the first argument of the function and not of the script, and stays the parameter only while nothing moves it. */
  private def arguments(fn: FnDef, body: List[Stmt]): Unit =
    val moved = moves(body)
    if !fn.takesMore then
      if fn.fixedArity > 0 then
        for call <- moved do
          error(
            ErrorCode.InvalidControlFlow,
            s"$call changes what $$1 is, and this function has its parameters there: a parameter that is a number could become any text",
            "Write the function with shFnVarargs, whose parameters stay as they are, or go through allArgs with forEach.",
          )
      else if moved.isEmpty then
        val used = Tree.all(body).collectFirst:
          case WordPart.SpecialParam(symbol, None) if isArgument(symbol)  => symbol
          case ArithExpr.SpecialParam(symbol, None) if isArgument(symbol) => symbol
          case ArgItem.AllPositional                                      => "@"
        for symbol <- used do foreignArgument(symbol, "it has none")
      val beyond = Tree.all(body).collectFirst:
        case WordPart.SpecialParam(symbol, None)
            if fn.fixedArity > 0 && symbol.forall(_.isDigit) && symbol != "0" && symbol.toInt > fn.fixedArity => symbol
      for symbol <- beyond do foreignArgument(symbol, s"it has ${fn.fixedArity}")

  private def foreignArgument(symbol: String, has: String): Unit =
    val call = symbol match
      case "#"    => "argCount"
      case "@"    => "allArgs"
      case number => s"arg($number)"
    error(
      ErrorCode.CrossScopeVarLeak,
      s"$call in a function is about the arguments of the function, not of the script, and $has",
      "Give the function a parameter for it, with shFn1 to shFn3, or shFnVarargs for any number of them, and pass the argument in the call.",
    )

  private def isArgument(symbol: String): Boolean = symbol == "#" || (symbol != "0" && symbol.forall(_.isDigit))

  /** `set -x` and `set -o noglob` leave the arguments alone. */
  @tailrec
  private def setsArguments(args: List[ArgItem]): Boolean = args match
    case Nil         => false
    case arg :: rest => arg.literal match
        case Some("-")                                   => rest.nonEmpty
        case Some(text) if text.matches("[-+][A-Za-z]+") =>
          // Each o takes the name of an option from the next argument.
          val names = rest.take(text.count(_ == 'o'))
          names.exists(!_.isInstanceOf[ArgItem.Single]) || setsArguments(rest.drop(names.size))
        case _ => true

  private def block(stmts: List[Stmt], before: State): Unit =
    val _ = run(stmts, before)

  private def run(stmts: List[Stmt], before: State): State =
    unreachable(stmts)
    stmts.foldLeft(before)(statement)

  /** The first statement after one that always leaves the block. */
  private def unreachable(stmts: List[Stmt]): Unit =
    for (stmt, ends) <- stmts.dropRight(1).map(stmt => stmt -> Tree.ends(stmt)).find(_._2.nonEmpty) do
      val names = ends.collect {
        case Stmt.Exit(_)     => "exit"
        case Stmt.Return(_)   => "returnCode"
        case Stmt.Break(_)    => "breakLoop"
        case Stmt.Continue(_) => "continueLoop"
      }.distinct.mkString(" or ")
      if ends.contains(stmt) then
        error(
          ErrorCode.UnreachableStmt,
          s"the statements after $names in the same block never run",
          s"Remove them, or put $names after them. If it is meant for one case only, write it inside when(...).",
        )
      else
        error(
          ErrorCode.UnreachableStmt,
          s"the statements after a group, a when or a matchOn that always ends with $names never run",
          "Remove them, or put them before it. If they are meant for one case only, let the branch for that case go on.",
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
      if !before.canReturn then
        error(
          ErrorCode.InvalidControlFlow,
          if before.inTrap then
            "returnCode stands in a trap, which belongs to no function: it runs wherever the script is when the signal comes"
          else if function.isEmpty then
            "returnCode stands outside of a shell function, where the shells do not agree on what it does"
          else
            "returnCode stands in a subshell, which is a copy of the shell and cannot end the function outside of it"
          ,
          if before.inTrap || function.isEmpty then "Write exit to end the script."
          else "Write exit to end the subshell. The function then ends with that status, if it is not 0.",
        )
      before
    case Stmt.Break(levels) =>
      leaves("breakLoop", levels, before)
      before
    case Stmt.Continue(levels) =>
      leaves("continueLoop", levels, before)
      before
    case Stmt.Assign(name, scopeId, value, _) =>
      val after = assign(name, value, before, before.loops, () => define(name))
      declared(name, scopeId, after)
    case Stmt.Reassign(name, owner, value) =>
      owner.fold(change(name, before))(use(name, _, before))
      val definedIn = owner.flatMap(scope => before.visible.get((name, scope))).getOrElse(before.loops)
      assign(name, value, before, definedIn, () => ())
    case Stmt.ArrayDecl(name, scopeId, items, _) =>
      words(items, before)
      define(name)
      declared(name, scopeId, before.copy(unchecked = before.unchecked - name))
    case Stmt.ArrayAppend(name, owner, items) =>
      use(name, owner, before)
      words(items, before)
      before
    case Stmt.ArraySet(name, owner, index, value) =>
      use(name, owner, before)
      words(List(index, value), before)
      before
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
    case Stmt.While(cond, body, redirects)                    => loop(List(cond), body, redirects, before)
    case Stmt.Until(cond, body, redirects)                    => loop(List(cond), body, redirects, before)
    case Stmt.ForIn(name, scopeId, items, body, redirects, _) =>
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
      block(body, before.copy(outside = before.loops, foreign = before.jobs, canReturn = false, inCopy = true))
      before
    case Stmt.Group(body, redirects) =>
      words(redirects, before)
      block(body, before)
      before
    case Stmt.TempDir(_, name, scopeId) =>
      if !names.add(name) then
        once(
          ErrorCode.DuplicateLocalVar,
          s"mktempDir makes the variable \"$name\", and there is one of that name, also if it is in another block",
          "Give each folder a prefix of its own. If one folder is enough, make it once and use names inside it, as in tmp / \"a\".",
        )
      if function.isEmpty && changed(name) then taken(name)
      declared(name, scopeId, before.copy(unchecked = before.unchecked - name))
    case Stmt.Trap(action, _) =>
      block(action, before.copy(outside = before.loops, canReturn = false, inTrap = true))
      before
    case Stmt.Source(path) =>
      words(List(path), before)
      foreignInFallback(stmt, before)
      before
    case Stmt.RawSh(_, calls) =>
      words(calls, before)
      foreignInFallback(stmt, before)
      before
    case Stmt.ResetTrap(_) => before
    case Stmt.Wait(pids)   =>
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
      case Stmt.Assign(name, _, _, _)         => name
      case Stmt.ArrayDecl(name, _, _, _)      => name
      case Stmt.SaveLastStatus(name, _, true) => name
      case Stmt.Background(_, name, _)        => name
      case Stmt.ForIn(name, _, _, _, _, _)    => name
      case Stmt.TempDir(_, name, _)           => name
    before.copy(loops = before.loops + 1, repeated = before.repeated ++ again)

  /** `break` and `continue` leave as many loops as `levels` says, `continue` all but the body of the last. */
  private def leaves(call: String, levels: Option[Int], before: State): Unit =
    val count = levels.getOrElse(1)
    val here  = before.loops - before.outside
    if count < 1 || count > here then
      val around = here match
        case 0 if before.inTrap =>
          "it stands in a trap, which belongs to no loop: it runs wherever the script is when the signal comes"
        case 0 if before.outside > 0 =>
          "there is no loop around it inside the subshell, and a subshell cannot leave a loop outside of it"
        case 0 => "there is no loop around it"
        case 1 => "there is one loop around it"
        case n => s"there are $n loops around it"
      error(
        ErrorCode.InvalidControlFlow,
        s"$call${levels.fold("")(n => s"($n)")} cannot leave a loop here: $around",
        if here == 0 && before.inTrap then
          "Write exit to end the script. To leave a loop, set a variable in the trap, and ask for it in the condition of the loop."
        else if here == 0 && function.isDefined then
          "Write it inside the body of a loop. A function cannot leave a loop around its call: give a status back with returnCode, and " +
            "ask for it there with when(succeeds(...))."
        else if here == 0 then "Write it inside the body of a loop, or use exit to end the script."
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

  /** What emitsh has not written can divide by zero, and a number would then stay the text that it is while it is checked. */
  private def foreignInFallback(node: Node, before: State): Unit =
    if before.unchecked.nonEmpty && !before.inCopy then
      val what = node match
        case Pipeline.CallFn(fn, _, _)                           => foreignCalls.get(fn.name)
        case WordPart.RawExpr(text) if RawShell.calculates(text) => Some("unsafeRawExpr")
        // A plain command that reads commands stays the author's to answer for.
        case _: Pipeline.Cmd => None
        case _               => Foreign.foreign(node)
      for found <- what do
        val held = before.unchecked.keys.toList.sorted.map(n => s"\"$n\"").mkString(" and ")
        once(
          ErrorCode.NonTerminatingFallback,
          s"the fallback of parseNum runs $found, which ${emitsh.Product.name} has not written. At a division by zero in it Bash would leave the " +
            s"whole fallback and go on after it, and $held would hold a text that is no number",
          "Put it into subshell { ... } there, which alone would end, or run it before the parseNum.",
        )

  private lazy val foreignCalls = Foreign.foreignCalls(functions)

  /** Checks words, commands and the like, and everything inside. */
  private def words(nodes: List[Node], before: State): Unit =
    if before.unchecked.nonEmpty then Runs.shells(nodes)._1.foreach(foreignInFallback(_, before))
    Tree.all(nodes).foreach(word(_, before))

  private def word(node: Node, before: State): Unit = node match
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
    case Pipeline.CallFn(fn, _, _) if before.unchecked.nonEmpty && divides(fn).isDefined =>
      val held = before.unchecked.keys.toList.sorted.map(n => s"\"$n\"").mkString(" and ")
      once(
        ErrorCode.NonTerminatingFallback,
        s"the fallback of parseNum calls \"${fn.name}\", and ${divides(fn).mkString} divides by a number that could be zero. Bash would " +
          s"then leave the whole fallback and go on after it, and $held would hold a text that is no number",
        "Call the function before the parseNum, or leave the division out of it.",
      )
    case pipe: Pipeline.Pipe       => lostReads(pipe)
    case capture: WordPart.Capture =>
      lostReads(capture)
      if hidesPipes && capture.status == PipeStatus.Every then
        for (stages, fn) <- hiding(capture.andOr) do hiddenFailure(stages, fn, "this capture", "a capture")
      // The capture turns pipefail off, also for the functions that it calls, which can count on it.
      else if !hidesPipes && capture.status == PipeStatus.Last then withoutPipefail(capture.andOr)
    case WordPart.ArrayElem(name, owner, _)                                          => read(name, Some(owner), before)
    case WordPart.ArrayLen(name, owner)                                              => read(name, Some(owner), before)
    case ArgItem.AllArray(name, owner)                                               => read(name, Some(owner), before)
    case Pipeline.ReadInto(name, owner, _, _, _)                                     => use(name, owner, before)
    case WordPart.VarRef(name, owner)                                                => read(name, owner, before)
    case ArithExpr.VarRef(name, owner)                                               => read(name, Some(owner), before)
    case WordPart.ParamExpand(WordPart.VarRef(name, None), ParamOp.AssignDefault(_)) => change(name, before)
    case WordPart.SpecialParam(symbol, Some(owner))                                  => parameter(symbol, owner)
    case ArithExpr.SpecialParam(symbol, Some(owner))                                 => parameter(symbol, owner)
    case redirect: Redirect                                                          =>
      redirection(redirect)
      redirect match
        case Redirect.ProcSubIn(_, commands)  => processSubstitution(commands)
        case Redirect.ProcSubOut(_, commands) => processSubstitution(commands)
        case _                                => ()
    case _ => ()

  private def parameter(symbol: String, owner: ScopeId): Unit =
    if !function.exists(_.scopeId == owner) then
      once(
        ErrorCode.CrossScopeVarLeak,
        s"parameter $symbol of a function is used outside of that function, where $$$symbol is another argument",
        "Use a parameter only in the body that gets it. A function gives a value back by printing it: define(\"x\", capture(f(...)) orElse exit(1)).",
      )

  /** Bash forgets the status of these commands, also under `set -e` and `pipefail`, so the script has to say itself what happens when
    * they fail.
    */
  private def processSubstitution(commands: AndOr): Unit =
    lostReads(commands)
    if !ignoresFailure(commands) && endsEarly(commands) then
      val text = Render.commands(commands)
      once(
        ErrorCode.HiddenPipeFailure,
        s"`$text` in a process substitution can end before what || says is run: an exit, or a value that is not there under set -u, ends " +
          "the copy of the shell that runs the commands. Nothing sees that, and the script would go on",
        "Give a value from outside, such as arg(1) or envVar(...), to a variable with define before it, and use the variable, or write " +
          "orDefault. In a function, write returnCode in place of exit. If a failure may be ignored, write || trueCmd.",
      )
    else if !isHandled(commands) then
      val text = Render.commands(commands)
      once(
        ErrorCode.HiddenPipeFailure,
        s"nothing sees the status of `$text` in a process substitution. Were it to fail, the script would go on with what it has printed, " +
          "as if that were all",
        "Say with || what happens then, as in cmd(\"find\", ...) || cmd(\"touch\", failed), and let the script look for the sign. If a " +
          "failure may be ignored, write || trueCmd. To stop before anything is done with a part of the output, write it to a file first, " +
          "with run(...), and read that.",
      )
    // `a | b || c` runs c only when b fails, unless the author wants to hear nothing of a failure anyway.
    else if hidesPipes && !ignoresFailure(commands) then
      for (stages, fn) <- hiding(commands) do
        hiddenFailure(stages, fn, "this process substitution", "a process substitution")

  /** The captures and process substitutions in functions that these commands call, and that ask for every status in a pipe. */
  private def withoutPipefail(commands: AndOr): Unit =
    for
      fn             <- functions.reachable(Tree.calls(List(commands)))
      (asked, where) <- Tree.all(fn.body).collect {
        case WordPart.Capture(inner, PipeStatus.Every)               => inner -> "a capture"
        case Redirect.ProcSubIn(_, inner) if !ignoresFailure(inner)  => inner -> "a process substitution"
        case Redirect.ProcSubOut(_, inner) if !ignoresFailure(inner) => inner -> "a process substitution"
      }.toList
      (stages, in) <- hiding(asked)
    do hiddenFailure(stages, in.orElse(Some(fn)), where, "unsafeLastStatus")

  /** Whether the list says what to do when its commands fail, or none of them can. */
  private def isHandled(commands: AndOr): Boolean = commands match
    case AndOr.Or(_, _)                                                => true
    case AndOr.Single(command) if !command.isInstanceOf[Pipeline.Pipe] => !mayFail(command)
    case _                                                             => false

  /** Whether the copy of the shell can end in the middle of these commands, so that no || after them is reached. */
  private def endsEarly(commands: AndOr): Boolean =
    val called = functions.reachable(Tree.all(List(commands)).collect { case Pipeline.CallFn(fn, _, _) => fn }.toList)
    val nodes  = commands :: called.flatMap(_.body)
    Startup.canStop(nodes, nounset = true) || Tree.all(nodes).exists:
      case Stmt.Exit(_)      => true
      case cmd: Pipeline.Cmd => Invocation.of(cmd).name.exists(Set("exit", "exec"))
      case Pipeline.CallExternFn(_, _, _) | Stmt.RawSh(_, _) | Stmt.Source(_) => true
      case _                                                                  => false

  private def ignoresFailure(commands: AndOr): Boolean = commands match
    case AndOr.Or(_, AndOr.Single(Pipeline.Cmd(Nil, program, Nil, Nil))) => program == OwnCommand.True.word
    case _                                                               => false

  /** The name of the function in which a division could fail, starting from this one. */
  private def divides(fn: FnDef): Option[String] = functions.reachable(List(fn)).find(f =>
    Tree.all(f.body).exists { case division: ArithExpr.BinOp => isUncertain(division); case _ => false }
  ).map(f => s"\"${f.name}\"")

  /** The pipes behind a capture, each as its commands, with the function that has it. A function prints into the capture that
    * calls it, and gives it its status.
    */
  private def hiding(capture: AndOr): List[(List[Pipeline], Option[FnDef])] =
    val seen  = mutable.Set.empty[(String, Boolean)]
    val left  = mutable.Queue((Option.empty[FnDef], List(Ran(capture, prints = true, isAsked = false))))
    val found = ListBuffer.empty[(List[Pipeline], Option[FnDef])]
    while left.nonEmpty do
      val (fn, commands) = left.dequeue()
      for ran <- commands; stages <- pipelines(ran.commands) do
        // What a condition asks counts by what it prints. Its status is an answer, and the function looks at it.
        val prints = ran.prints && !printsElsewhere(redirectsOf(stages.last))
        if prints || !ran.isAsked then
          if stages.sizeIs > 1 then found += stages -> fn
          for case call: Pipeline.CallFn <- stages; called <- functions.get(call.fn.name) do
            val reaches = prints && !printsElsewhere(call.redirects)
            if seen.add((called.name, reaches)) then
              left += Some(called) -> commandsOf(called.body, reaches)
    found.toList

  /** Commands that a function runs: whether their output is that of the function, and whether a condition asks for their status. */
  private final case class Ran(commands: AndOr, prints: Boolean, isAsked: Boolean)

  private def commandsOf(body: List[Stmt], prints: Boolean): List[Ran] = body.flatMap:
    case Stmt.Run(commands)                     => List(Ran(commands, prints, isAsked = false))
    case Stmt.Background(commands, _, _)        => List(Ran(commands, prints, isAsked = false))
    case Stmt.If(branches, elseBody, redirects) =>
      val here = prints && !printsElsewhere(redirects)
      branches.flatMap((cond, inside) => asked(cond, here) ::: commandsOf(inside, here)) ::: commandsOf(elseBody, here)
    case Stmt.While(cond, inside, redirects)       => loopOf(cond, inside, prints && !printsElsewhere(redirects))
    case Stmt.Until(cond, inside, redirects)       => loopOf(cond, inside, prints && !printsElsewhere(redirects))
    case Stmt.ForIn(_, _, _, inside, redirects, _) => commandsOf(inside, prints && !printsElsewhere(redirects))
    case Stmt.Match(_, branches, redirects) => commandsOf(branches.flatMap(_._2), prints && !printsElsewhere(redirects))
    case Stmt.Subshell(inside, redirects)   => commandsOf(inside, prints && !printsElsewhere(redirects))
    case Stmt.Group(inside, redirects)      => commandsOf(inside, prints && !printsElsewhere(redirects))
    case Stmt.Assign(_, _, value, _)        => commandsOf(fallbackOf(value), prints)
    case Stmt.Reassign(_, _, value)         => commandsOf(fallbackOf(value), prints)
    case Stmt.Trap(action, _)               => commandsOf(action, prints)
    case Stmt.ArrayDecl(_, _, _, _) | Stmt.ArrayAppend(_, _, _) | Stmt.ArraySet(_, _, _, _) => Nil
    case Stmt.TempDir(_, _, _) | Stmt.ResetTrap(_) | Stmt.SaveLastStatus(_, _, _)           => Nil
    case Stmt.Source(_) | Stmt.RawSh(_, _)                                                  => Nil
    case Stmt.ExportVar(_, _) | Stmt.UnsetEnv(_) | Stmt.Wait(_) | Stmt.Shift(_)             => Nil
    case Stmt.SetPositional(_) | Stmt.ExecRedirects(_)                                      => Nil
    case Stmt.Break(_) | Stmt.Continue(_) | Stmt.Exit(_) | Stmt.Return(_)                   => Nil

  private def loopOf(cond: Cond, body: List[Stmt], prints: Boolean): List[Ran] = asked(cond, prints) :::
    commandsOf(body, prints)

  private def asked(cond: Cond, prints: Boolean): List[Ran] = cond match
    case Cond.Succeeds(commands) => List(Ran(commands, prints, isAsked = true))
    case Cond.Not(inner)         => asked(inner, prints)
    case Cond.And(left, right)   => asked(left, prints) ::: asked(right, prints)
    case Cond.Or(left, right)    => asked(left, prints) ::: asked(right, prints)
    case Cond.FileTest(_, _) | Cond.StrTest(_, _) | Cond.StrCmp(_, _, _) | Cond.NumCmp(_, _, _) => Nil
    case Cond.BashGlobMatch(_, _) | Cond.BashRegexMatch(_, _)                                   => Nil

  private def fallbackOf(value: AssignRhs): List[Stmt] = value match
    case AssignRhs.WordRhs(_, fallback)                            => fallback
    case AssignRhs.ParseNumRhs(_, _, NumFallback.Abort(body))      => body
    case AssignRhs.ParseNumRhs(_, _, NumFallback.Default(body, _)) => body

  private def redirectsOf(command: Pipeline): List[Redirect] = command match
    case single: Redirectable => single.redirects
    case Pipeline.Pipe(_, _)  => Nil

  /** Whether what is printed surely does not go where it would without these redirections. A copy of a file descriptor other than
    * that of the errors could lead back there, and so could the errors once `2>&1` has sent them there.
    */
  private def printsElsewhere(redirects: List[Redirect]): Boolean = redirects.reverseIterator.collectFirst {
    case Redirect.ToFile(Fd.Stdout, _, _) => true
    case Redirect.Close(Fd.Stdout)        => true
    // What the commands print goes where this would have gone.
    case Redirect.ProcSubOut(Fd.Stdout, _)     => false
    case Redirect.Dup(Fd.Stdout, Fd.Stderr, _) => !redirects.contains(Redirect.Dup(Fd.Stderr, Fd.Stdout))
    case Redirect.Dup(Fd.Stdout, _, _)         => false
  }.contains(true)

  /** The shell runs these commands in a copy of itself, which takes the line with it when it ends. */
  private def lostReads(commands: Node): Unit =
    for case Pipeline.ReadInto(name, _, _, _, _) <- Tree.all(List(commands)) do
      once(
        ErrorCode.ReadInPipeline,
        s"a line is read into \"$name\" inside a pipe, a capture, a process substitution or a background job. The shell runs these in copies of itself, so the " +
          "script would not get the line",
        s"Give the text to a variable, val text = define(\"text\", capture(...) orElse exit(1)), and read it from a here-document: " +
          "when(nonEmpty(text)) { whileRead(\"line\", Redirect.hereDoc(hereDocExpanded(\"EOF\", text))) { line => ... } }. Without the when, " +
          "an empty text would count as one empty line. Or write it to a file, and read that with Redirect.stdinFrom.",
      )

  /** The pipelines of a list, each as its commands, without those of a capture inside it. */
  private def pipelines(commands: AndOr): List[List[Pipeline]] =
    def stages(pipeline: Pipeline): List[Pipeline] = pipeline match
      case Pipeline.Pipe(left, right) => stages(left) ::: stages(right)
      case single                     => List(single)
    @tailrec
    def lists(left: List[AndOr], found: List[Pipeline]): List[Pipeline] = left match
      case Nil                            => found
      case AndOr.Single(pipeline) :: rest => lists(rest, pipeline :: found)
      case AndOr.And(a, b) :: rest        => lists(b :: a :: rest, found)
      case AndOr.Or(a, b) :: rest         => lists(b :: a :: rest, found)
    lists(List(commands), Nil).map(stages)

  /** The first command before the last that can fail. Its failure would show neither in the status nor in the value. `in` is the
    * function that has the pipe, if the capture does not have it itself.
    */
  private def hiddenFailure(stages: List[Pipeline], in: Option[FnDef], here: String, caller: String): Unit =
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
          s"the shell reports only the last command of `${text(stages)}` in ${in.fold(here)(fn =>
              s"the function \"${fn.name}\", which $caller calls"
            )}. Were `$culprit` to end because $why, the script would " +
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
      program == OwnCommand.True.word || (program == OwnCommand.Printf.word && isText)
    case _ => false

  /** A format in which every conversion is `%s`, `%b`, `%c` or `%%`; `%d` fails for a text that is no number. */
  private val TextFormat = "(?s)([^%]|%[-0-9.]*[sbc]|%%)*".r

  /** Whether the shell can stop at this value: under `set -u` at one that is not set. */
  private def maybeNoValue(node: Node): Boolean = node match
    case WordPart.VarRef(_, None)             => true
    case WordPart.SpecialParam(symbol, owner) =>
      // Scala has seen to it that a call has all arguments, unless another shell script makes it.
      symbol != "0" && symbol.forall(_.isDigit) && (owner.isEmpty || forAnyCaller)
    case WordPart.ParamExpand(_, ParamOp.OrFail(_))           => true
    case WordPart.ParamExpand(_, ParamOp.Default(_, word))    => maybeNoValue(word)
    case WordPart.ParamExpand(_, ParamOp.Alt(word))           => maybeNoValue(word)
    case WordPart.ParamExpand(_, ParamOp.AssignDefault(word)) => maybeNoValue(word)
    case WordPart.ArrayElem(_, _, _) | WordPart.BashSource0   => true
    case WordPart.RawExpr(_)                                  => true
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
      case Redirect.HereString(fd, _)            => List(fd)
      case Redirect.ProcSubIn(fd, _)             => List(fd)
      case Redirect.ProcSubOut(fd, _)            => List(fd)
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
    if before.unchecked.contains(name) && (owner.isDefined || function.isEmpty) then
      once(
        ErrorCode.UncheckedNumRead,
        s"the fallback of parseNum reads \"$name\", which holds the text that is no number at that moment, and no longer its old value",
        s"To keep the old value, check the text in a variable of its own, as in val checked = define(\"checked\", parseNum(...) " +
          s"orDefault $name), and then write $name := checked. To print the text, give it to a variable first, as in val text = " +
          "define(\"text\", ...), and read that.",
      )
    else if owner.isEmpty && function.isEmpty && !changed(name) && (names(name) || before.repeated(name)) then
      once(
        ErrorCode.DuplicateLocalVar,
        s"envVar reads \"$name\" of the environment after the script has defined its own \"$name\", which has taken its place",
        "Use the variable that define gave back. If the value of the environment is needed later, define another name, or give it to a " +
          "variable of another name first.",
      )

  /** The script gives a variable of the environment another value, exports it or removes it. */
  private def change(name: String, before: State): Unit =
    changed += name
    if function.isEmpty && (names(name) || before.repeated(name)) then taken(name)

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
          if function.isDefined then
            s"\"$name\" is not defined in this function before it is used here. It belongs to the script or to another function"
          else
            s"\"$name\" is not defined in this script before it is used here. It belongs to a function, to another script, or to a block " +
              "that was not given to this one"
          ,
          if function.isDefined then
            "Give the value to the function as an argument. A function gives a value back by printing it."
          else
            "Define it in this script. A function gives a value back by printing it, define(\"x\", capture(f()) orElse exit(1)), and another " +
              "script gets one as an argument or through the environment."
          ,
        )

  private def define(name: String): Unit =
    if !names.add(name) then
      once(
        ErrorCode.DuplicateLocalVar,
        s"\"$name\" is defined twice, and the shell has only one variable of that name, also across blocks",
        s"Give the variable that is there another value with $name := ..., or define the second one under another name. A variable that " +
          "a loop of Scala sets again and again is defined before it. A helper of Scala that defines a variable writes it anew at every " +
          "call: make the helper a function of the shell, with shFn0 to shFn3 of the target, which can be called again and again.",
      )
    if function.isEmpty && changed(name) then taken(name)

  private def status(code: Either[Int, Word], before: State): Unit =
    code.fold(checkStatus, word => words(List(word), before))

  private def checkStatus(code: Int): Unit =
    if code < 0 || code > 255 then
      error(
        ErrorCode.InvalidExitCode,
        s"exit status $code is outside 0 to 255, the range the shell has",
        "Compute a status in that range before it is passed to exit or returnCode.",
      )

  /** Whether the shell surely leaves the script, the function or the loop, also when Bash skips a statement because of a division by
    * zero in it, and all that follows as well.
    */
  def surelyEnds(stmts: List[Stmt]): Boolean = terminates(stmts) &&
    !Tree.all(stmts).exists { case division: ArithExpr.BinOp => isUncertain(division); case _ => false } &&
    Tree.calls(stmts).forall(divides(_).isEmpty)

  /** Whether the shell surely leaves the script, the function or the loop at the end of these statements. */
  private def terminates(stmts: List[Stmt]): Boolean =
    val ends = Tree.ends(stmts)
    ends.nonEmpty && !Tree.all(ends).exists { case word: Word => canFail(word); case _ => false }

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
