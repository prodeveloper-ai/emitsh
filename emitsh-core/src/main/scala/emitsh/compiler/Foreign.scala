package emitsh.compiler

import scala.annotation.tailrec
import scala.collection.mutable.ListBuffer
import emitsh.ast.*

/** Follows the numbers of a script past code that emitsh has not written: a file that `source` reads, `unsafeRawSh`, and a function
  * of such a file. It runs in the shell of the script and can give any variable any text, and Bash runs the commands in a text that
  * it calculates with. So behind such code a number is none, until it gets a new value or `parseNum` has checked it.
  *
  * @param function the function whose body this is, and None for the script itself
  * @param foreignCalls the functions that run such code, each with which code that is
  * @param rawFunctions the functions that raw code defines. A plain command of such a name runs it
  * @param besideTraps such code in a shell that also has the trap, whose action can come between any two statements there
  */
private[compiler] final class Foreign(
    function: Option[FnDef],
    functions: Functions,
    foreignCalls: Map[String, String],
    rawFunctions: Set[String],
    besideTraps: Stmt.Trap => Option[String],
    errors: ListBuffer[ScriptError],
):
  import Foreign.*

  /** The numbers that are in doubt, each with what could have changed it. */
  private type Doubts = Map[Number, String]

  private var numbers: Set[Number] = Set.empty

  /** What was in doubt where a `break` or a `continue` left a loop. Any code from outside can hold one, and Bash 3.2 lets that of a
    * function leave the loop of its caller.
    */
  private var left: Doubts = Map.empty

  /** @param scriptHasNumbers whether the script or any function of it has a number */
  def check(body: List[Stmt], scriptHasNumbers: Boolean): Unit =
    numbers = numbersOf(function, body)
    val traps = Tree.all(body).collect { case trap: Stmt.Trap => trap }.toList
    if scriptHasNumbers then
      traps.foreach(goesOn)
      if Tree.all(body).exists(goesOnUnseen) then
        error(
          "a trap in shell code can run between any two statements, and the script goes on after it. It could give a number of the script any " +
            "text, and Bash runs the commands in a text that it calculates with",
          "Write it with onTrap(Signal.INT) { ... }, or let it be the name of a function that ends with exit.",
        )
    if numbers.nonEmpty then
      for trap <- traps; what <- besideTraps(trap) do
        val _ = statements(trap.action, numbers.map(_ -> what).toMap)
      val _ = statements(body, Map.empty)

  private def goesOn(trap: Stmt.Trap): Unit =
    if trap.signals.exists(_ != Signal.EXIT) && !endsWithExit(trap.action) then
      first(Runs.shells(trap.action)._1, foreignCalls, rawFunctions).foreach: what =>
        error(
          s"a trap runs $what and the script goes on after it. That is code which ${Product} has not written, and it could give a number of " +
            "the script any text, between any two statements. Bash runs the commands in a text that it calculates with",
          "End the trap with exit, or put the code into subshell { ... }, where it cannot change a variable of the script.",
        )

  /** Whether this sets a trap for a signal with an action that emitsh cannot read, or knows to run code from outside and go on. */
  private def goesOnUnseen(node: Node): Boolean = node match
    case raw: Stmt.RawSh   => Invocation.in(raw).exists(setsForSignal)
    case cmd: Pipeline.Cmd =>
      val call = Invocation.of(cmd)
      setsForSignal(call) &&
      (call.args.filterNot(_.literal.contains("--")).headOption match
        case Some(ArgItem.Single(Word(List(WordPart.FnName(fn))))) =>
          foreignCalls.contains(fn.name) && !Traps.endsScript(fn.body, functions)
        case Some(action) => !action.literal.exists(_.matches("exit( [0-9]+)?"))
        case None         => false)
    case _ => false

  private def setsForSignal(call: Invocation): Boolean =
    call.trap.exists(change => change.sets && change.acts && change.signals.exists(!_.contains(Signal.EXIT.toString)))

  private def endsWithExit(action: List[Stmt]): Boolean = action.lastOption.exists:
    case Stmt.Exit(_) => true
    case _            => false

  private def statements(stmts: List[Stmt], before: Doubts): Doubts = stmts.foldLeft(before)(statement)

  private def statement(before: Doubts, stmt: Stmt): Doubts = stmt match
    case Stmt.Assign(name, _, value, _)         => assigned(name, value, before)
    case Stmt.Reassign(name, _, value)          => assigned(name, value, before)
    case Stmt.ArrayDecl(name, _, items, _)      => nodes(items, before) - Number.Variable(name)
    case Stmt.SaveLastStatus(name, _, _)        => before - Number.Variable(name)
    case Stmt.Background(commands, name, _)     => copied(List(commands), before) - Number.Variable(name)
    case Stmt.If(branches, elseBody, redirects) =>
      val start          = nodes(redirects, before)
      val (asked, after) = branches.foldLeft((start, Map.empty: Doubts)):
        case ((doubts, found), (cond, body)) =>
          val asked = nodes(List(cond), doubts)
          (asked, found ++ statements(body, asked))
      after ++ statements(elseBody, asked)
    case Stmt.While(cond, body, redirects)              => loop(List(cond), None, body, nodes(redirects, before))
    case Stmt.Until(cond, body, redirects)              => loop(List(cond), None, body, nodes(redirects, before))
    case Stmt.ForIn(name, _, items, body, redirects, _) =>
      loop(Nil, Some(name), body, nodes(redirects ::: items, before))
    case Stmt.Match(value, branches, redirects) =>
      val start = nodes(value :: redirects, before)
      branches.foldLeft(start)((found, branch) => found ++ statements(branch._2, start))
    case Stmt.Group(body, redirects)    => statements(body, nodes(redirects, before))
    case Stmt.Subshell(body, redirects) =>
      val start = nodes(redirects, before)
      val outer = left
      val _     = statements(body, start)
      left = outer
      start
    case Stmt.Trap(_, _)                  => before
    case Stmt.Break(_) | Stmt.Continue(_) =>
      left ++= before
      Map.empty
    // Nothing comes after these.
    case Stmt.Exit(code) =>
      val _ = nodes(code.toOption.toList, before)
      Map.empty
    case Stmt.Return(code) =>
      val _ = nodes(code.toOption.toList, before)
      Map.empty
    case Stmt.RawSh(_, _)  => foreign(stmt, rawFunctions).fold(before)(all(before, _, withParams = true))
    case Stmt.Source(path) =>
      val after = nodes(List(path), before)
      foreign(stmt, rawFunctions).fold(after)(all(after, _, withParams = true))
    case other => nodes(Tree.children(other), before)

  /** The body can run again with what it has left behind, so this looks at it until nothing new is in doubt. */
  private def loop(cond: List[Node], name: Option[String], body: List[Stmt], before: Doubts): Doubts =
    val outer = left
    @tailrec
    def turns(start: Doubts): Doubts =
      left = Map.empty
      val asked = nodes(cond, start)
      val next  = start ++ statements(body, asked -- name.map(Number.Variable(_))) ++ left
      if next.keySet == start.keySet then asked ++ left else turns(next)
    val after = turns(before)
    left = outer ++ left
    after

  private def assigned(name: String, value: AssignRhs, before: Doubts): Doubts =
    val variable = Number.Variable(name)
    value match
      case AssignRhs.WordRhs(word, fallback) =>
        val after = nodes(List(word), before) - variable
        after ++ statements(fallback, after)
      case AssignRhs.ParseNumRhs(source, _, onInvalid) =>
        // Its check is what makes a number of it again.
        val read = source.parts.flatMap:
          case WordPart.VarRef(_, _) | WordPart.SpecialParam(_, _) => Nil
          case WordPart.ParamExpand(_, op)                         => Tree.operand(op).toList
          case WordPart.ArrayElem(_, _, index)                     => List(index)
          case part                                                => List(part)
        val after    = nodes(read, before)
        val fallback = onInvalid match
          case NumFallback.Abort(body)             => statements(body, after)
          case NumFallback.Default(prelude, value) => nodes(List(value), statements(prelude, after))
        (after ++ fallback) - variable

  private def copied(inside: List[Node], before: Doubts): Doubts =
    val outer = left
    val _     = nodes(inside, before)
    left = outer
    before

  /** Expressions and commands, in the order in which the shell comes to them. */
  private def nodes(roots: List[Node], before: Doubts): Doubts =
    @tailrec
    def walk(open: List[Node | Leave], doubts: Doubts): Doubts = open match
      case Nil                  => doubts
      case Leave(after) :: rest => walk(rest, after(doubts))
      case (node: Node) :: rest =>
        read(node, doubts)
        val outer = left
        val after = node match
          case WordPart.Capture(_, _) | Pipeline.Pipe(_, _) | Redirect.ProcSubIn(_, _) | Redirect.ProcSubOut(_, _) =>
            Some(Leave { _ => left = outer; doubts })
          case call: Pipeline.CallFn =>
            foreignCalls.get(call.fn.name).map(what => Leave(all(_, what, withParams = false)))
          case _: Pipeline.CallExternFn =>
            foreign(node, rawFunctions).map(what => Leave(all(_, what, withParams = false)))
          case _ => foreign(node, rawFunctions).map(what => Leave(all(_, what, withParams = true)))
        walk(Tree.children(node) ::: after.toList ::: rest, doubts)
    walk(roots, before)

  /** What is in doubt after such code, for what follows it and for where it can take a loop. A function has arguments of its own, and a
    * file that is read or raw code can move those of the function around it.
    */
  private def all(before: Doubts, what: String, withParams: Boolean): Doubts =
    val after = before ++ numbers.filter(number => withParams || !number.isInstanceOf[Number.Param]).map(_ -> what)
    left ++= after
    after

  private def read(node: Node, doubts: Doubts): Unit =
    val number = node match
      case WordPart.VarRef(name, Some(_))         => Some(Number.Variable(name))
      case ArithExpr.VarRef(name, _)              => Some(Number.Variable(name))
      case WordPart.ArrayElem(name, _, _)         => Some(Number.Variable(name))
      case ArgItem.AllArray(name, _)              => Some(Number.Variable(name))
      case WordPart.SpecialParam(symbol, Some(_)) => Some(Number.Param(symbol))
      case ArithExpr.SpecialParam(symbol, _)      => Some(Number.Param(symbol))
      case _                                      => None
    for found <- number; what <- doubts.get(found) do
      val end          = if function.isEmpty then "exit(1)" else "returnCode(1)"
      val (name, hint) = found match
        case Number.Variable(name) => name -> s"Check it again before this: $name := parseNum($name) orElse $end. Or"
        case Number.Param(name)    =>
          s"$$$name" ->
            s"Give the parameter to a variable at the start, and check that before this: n := parseNum(n) orElse $end. Or"
      error(
        s"\"$name\" is a number, and is used after $what. That is code which ${Product} has not written. It runs in the same shell and could " +
          s"have given \"$name\" any text, and Bash runs the commands in a text that it calculates with",
        s"$hint put the code into subshell { ... } or a capture, where it cannot change a variable of the script, or before the number. " +
          "In a loop, check it at the start of the body: such code can also leave the loop, or start its next round.",
      )

  private def error(message: String, hint: String): Unit =
    val found =
      ScriptError(ErrorCode.UncheckedNumRead, message, function.fold("script:main")(f => s"fn:${f.name}"), hint)
    if !errors.contains(found) then errors += found

private[compiler] object Foreign:
  private val Product = emitsh.Product.name

  /** A number that has a name in the shell: a variable, or `$1` of a function. */
  private enum Number:
    case Variable(name: String)
    case Param(symbol: String)

  /** Where the shell comes back from a node, with what is in doubt then. */
  private final case class Leave(after: Map[Number, String] => Map[Number, String])

  def check(script: LinkedScript, errors: ListBuffer[ScriptError]): Unit =
    val byRaw      = rawFunctions(script)
    val calls      = foreignCalls(script.functions, byRaw)
    val bodies     = (Option.empty[FnDef], script.main) :: script.functions.inOrder.map(fn => (Some(fn), fn.body))
    val hasNumbers = bodies.exists((fn, body) => numbersOf(fn, body).nonEmpty)
    val doubtful   = besideTraps(bodies.map(_._2), script.functions, calls, byRaw)
    def beside(trap: Stmt.Trap): Option[String] = doubtful.collectFirst { case (`trap`, what) => what }
    for (fn, body) <- bodies do new Foreign(fn, script.functions, calls, byRaw, beside, errors).check(body, hasNumbers)

  private def rawFunctions(script: LinkedScript): Set[String] =
    Tree.all(script.main ::: script.functions.inOrder.flatMap(_.body)).flatMap {
      case Stmt.RawSh(text, _) => RawShell.statements(text).defined
      case _                   => Nil
    }.toSet

  /** Each trap that shares a shell with such code, or belongs to a copy of such a shell. */
  private def besideTraps(
      bodies: List[List[Stmt]],
      functions: Functions,
      calls: Map[String, String],
      rawFunctions: Set[String],
  ): List[(Stmt.Trap, String)] =
    @tailrec
    def walk(shells: List[List[Node]], found: List[(Stmt.Trap, String)]): List[(Stmt.Trap, String)] = shells match
      case Nil            => found
      case shell :: later =>
        val (own, copies) = Runs.shells(shell)
        val traps         = first(own, calls, rawFunctions).toList.flatMap: what =>
          val called = functions.reachable(Tree.all(shell).collect { case Pipeline.CallFn(fn, _, _) => fn }.toList)
          Tree.all(shell ::: called.flatMap(_.body)).collect { case trap: Stmt.Trap => trap -> what }
        walk(copies ::: later, traps ::: found)
    walk(bodies, Nil)

  /** The first such code among these nodes, also in a function that they call. */
  private def first(nodes: List[Node], calls: Map[String, String], rawFunctions: Set[String]): Option[String] =
    nodes.collectFirst(Function.unlift {
      case Pipeline.CallFn(fn, _, _) => calls.get(fn.name)
      case node                      => foreign(node, rawFunctions)
    })

  private def numbersOf(function: Option[FnDef], body: List[Stmt]): Set[Number] =
    val params = function.toList.filterNot(_.takesMore).flatMap(_.numParams).map(i => Number.Param(s"$i"))
    Tree.numbers(body).map(Number.Variable(_)) ++ params

  /** What a node runs in the shell itself that emitsh has not written and knows nothing about. */
  def foreign(node: Node, rawFunctions: Set[String] = Set.empty): Option[String] = node match
    case Stmt.Source(_)                                   => Some("source")
    case Stmt.RawSh(_, _)                                 => Some("unsafeRawSh")
    case Pipeline.CallExternFn(name, _, _)                => Some(s"the function \"$name\"")
    case WordPart.RawExpr(text) if RawShell.assigns(text) => Some("unsafeRawExpr")
    case cmd: Pipeline.Cmd                                =>
      val call = Invocation.of(cmd)
      call.name.filter(name => Set("eval", ".", "source")(name) || rawFunctions(name) || call.changesByRawCode)
        .map(name => s"cmd(\"$name\", ...)")
    case _ => None

  /** The functions that run such code in the shell that calls them, themselves or through others, and which code that is. */
  def foreignCalls(functions: Functions, rawFunctions: Set[String] = Set.empty): Map[String, String] =
    val here = functions.inOrder.map(fn => fn.name -> Runs.shells(fn.body)._1).toMap
    val own  =
      here.flatMap((name, nodes) => nodes.collectFirst(Function.unlift(foreign(_, rawFunctions))).map(name -> _))
    def called(nodes: List[Node], known: Map[String, String]): Option[String] =
      nodes.collectFirst(Function.unlift { case Pipeline.CallFn(fn, _, _) => known.get(fn.name); case _ => None })
    @tailrec
    def spread(known: Map[String, String]): Map[String, String] =
      val more = (here -- known.keys).flatMap((name, nodes) => called(nodes, known).map(name -> _))
      if more.isEmpty then known else spread(known ++ more)
    spread(own.map((name, what) => name -> s"\"$name\", which runs $what"))
