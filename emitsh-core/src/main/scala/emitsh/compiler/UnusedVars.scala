package emitsh.compiler

import scala.collection.mutable
import emitsh.ast.*

/** The variables that nothing uses and whose value costs nothing to compute, so that the script does the same without them. */
private[compiler] object UnusedVars:
  /** The names of these variables, as the shell has them, in the order of the script. A variable that only another unused one reads
    * is unused too. All functions count for each variable, because the commands in any of them can use it by its name.
    */
  def of(script: Hygienic, functions: Functions): List[String] =
    val status    = new Status(functions)
    val removable = script.bodies.flatMap(lists).flatMap(status.candidates).toMap
    val used      = mutable.Set.empty[String]
    val left      = mutable.Queue.empty[String]
    def use(name: String): Unit = if used.add(name) then left += name
    val nodes = Tree.all(script.bodies.flatten).toList
    if nodes.exists(readsAnything) then Nil
    else
      nodes.foreach:
        case Stmt.Assign(name, _, value, _) if !removable.contains(name) => names(List(value)).foreach(use)
        case Stmt.Assign(_, _, _, _)                                     => ()
        // The value of a variable is part of its assignment, which is looked at above.
        case stmt: Stmt => (changes(stmt) ++ names(operands(stmt))).foreach(use)
        case _          => ()
      while left.nonEmpty do removable.get(left.dequeue()).foreach(value => names(List(value)).foreach(use))
      nodes.collect { case Stmt.Assign(name, _, _, _) if removable.contains(name) && !used(name) => name }

  /** The statements without the assignments of these variables. */
  def without(script: Hygienic, names: List[String]): Hygienic =
    if names.isEmpty then script
    else
      val dropped = names.toSet
      script.copy(
        main = drop(script.main, dropped),
        functions = script.functions.map(f => f.copy(body = drop(f.body, dropped))),
      )

  private def drop(stmts: List[Stmt], names: Set[String]): List[Stmt] = stmts.flatMap:
    case Stmt.Assign(name, _, _, _) if names(name)   => Nil
    case Stmt.Assign(name, scopeId, value, isNumber) => List(Stmt.Assign(name, scopeId, inside(value, names), isNumber))
    case Stmt.Reassign(name, owner, value)           => List(Stmt.Reassign(name, owner, inside(value, names)))
    case Stmt.If(branches, elseBody, redirects)      =>
      List(Stmt.If(branches.map((cond, body) => cond -> drop(body, names)), drop(elseBody, names), redirects))
    case Stmt.While(cond, body, redirects) => List(Stmt.While(cond, drop(body, names), redirects))
    case Stmt.Until(cond, body, redirects) => List(Stmt.Until(cond, drop(body, names), redirects))
    case Stmt.ForIn(name, scopeId, items, body, redirects, isNumber) =>
      List(Stmt.ForIn(name, scopeId, items, drop(body, names), redirects, isNumber))
    case Stmt.Match(value, branches, redirects) =>
      List(Stmt.Match(value, branches.map((p, body) => p -> drop(body, names)), redirects))
    case Stmt.Subshell(body, redirects) => List(Stmt.Subshell(drop(body, names), redirects))
    case Stmt.Group(body, redirects)    => List(Stmt.Group(drop(body, names), redirects))
    case Stmt.Trap(action, signals)     => List(Stmt.Trap(drop(action, names), signals))
    case other                          => List(other)

  private def inside(value: AssignRhs, names: Set[String]): AssignRhs = value match
    case AssignRhs.WordRhs(word, fallback)                            => AssignRhs.WordRhs(word, drop(fallback, names))
    case AssignRhs.ParseNumRhs(source, trim, NumFallback.Abort(body)) =>
      AssignRhs.ParseNumRhs(source, trim, NumFallback.Abort(drop(body, names)))
    case AssignRhs.ParseNumRhs(source, trim, NumFallback.Default(prelude, number)) =>
      AssignRhs.ParseNumRhs(source, trim, NumFallback.Default(drop(prelude, names), number))

  /** Every list of statements in the script. */
  private def lists(main: List[Stmt]): List[List[Stmt]] = main :: Tree.all(main).toList.flatMap:
    case AssignRhs.WordRhs(_, fallback)  => List(fallback)
    case NumFallback.Abort(body)         => List(body)
    case NumFallback.Default(prelude, _) => List(prelude)
    case Stmt.If(branches, elseBody, _)  => elseBody :: branches.map(_._2)
    case Stmt.While(_, body, _)          => List(body)
    case Stmt.Until(_, body, _)          => List(body)
    case Stmt.ForIn(_, _, _, body, _, _) => List(body)
    case Stmt.Match(_, branches, _)      => branches.map(_._2)
    case Stmt.Subshell(body, _)          => List(body)
    case Stmt.Group(body, _)             => List(body)
    case Stmt.Trap(action, _)            => List(action)
    case _                               => Nil

  /** An assignment also sets `$?` to 0, which counts if the next statement uses it, or if the list ends there. */
  private final class Status(functions: Functions):
    def candidates(stmts: List[Stmt]): List[(String, AssignRhs)] = stmts.zip(stmts.drop(1)).collect:
      case (Stmt.Assign(name, _, value @ AssignRhs.WordRhs(word, Nil), _), next)
          if !uses(next) && isOwn(name) && isPure(word) =>
        name -> value

    /** The functions that start with a statement that uses the status of what was before the call. */
    private lazy val atStart: Set[String] =
      functions.inOrder.filter(fn => functions.reachable(List(fn)).exists(_.body.headOption.exists(usesItself)))
        .map(_.name).toSet

    /** Whether this statement can use the `$?` of the one before it: itself, or the first one in a block that keeps the status. */
    private def uses(stmt: Stmt): Boolean = usesItself(stmt) || Tree.calls(List(stmt)).exists(fn => atStart(fn.name))

    private def usesItself(stmt: Stmt): Boolean = stmt match
      case Stmt.SaveLastStatus(_, _, _)    => true
      case Stmt.Group(body, _)             => body.headOption.exists(usesItself)
      case Stmt.Subshell(body, _)          => body.headOption.exists(usesItself)
      case Stmt.Match(_, branches, _)      => branches.exists(_._2.headOption.exists(usesItself))
      case Stmt.ForIn(_, _, _, body, _, _) => body.headOption.exists(usesItself)
      // Without a status of its own, this ends the script or the function with `$?`.
      case Stmt.Run(commands) => Tree.all(List(commands)).exists:
          case cmd: Pipeline.Cmd => Invocation.of(cmd).name.exists(Set("exit", "return"))
          case _                 => false
      case _ => false

  /** Variables that the shell and other programs use have names in capitals, so `PATH` or `LC_ALL` can have an effect without a
    * reader in the script. POSIX leaves names with a small letter to applications; `http_proxy` and its like are the known ones
    * that many programs read.
    */
  def isOwn(name: String): Boolean = name.exists(_.isLower) && !name.endsWith("_proxy")

  /** Whether the script goes on in the same way without computing this. What is not set ends it under `set -u`. */
  private def isPure(word: Word): Boolean = Tree.all(List(word)).forall:
    case WordPart.Capture(_, _) | WordPart.VarRef(_, None) => false
    case WordPart.SpecialParam(symbol, owner) => owner.isDefined || !symbol.forall(_.isDigit) || symbol == "0"
    case WordPart.ParamExpand(_, ParamOp.OrFail(_) | ParamOp.AssignDefault(_)) => false
    case ArithExpr.BinOp(_, "/" | "%", _)                                      => false
    case _                                                                     => true

  private val Identifier = "[A-Za-z_][A-Za-z0-9_]*".r

  /** The variables in these nodes, and every name that is written in a text of theirs: `eval` or `read` could mean a variable. */
  private def names(nodes: List[Node]): Iterator[String] = Tree.all(nodes).flatMap:
    case WordPart.VarRef(name, _)            => List(name)
    case ArithExpr.VarRef(name, _)           => List(name)
    case Pipeline.ReadInto(name, _, _, _, _) => List(name)
    case WordPart.Lit(text)                  => Identifier.findAllIn(text)
    case _                                   => Nil

  /** What a statement holds, apart from statements inside it, which are looked at by themselves. */
  private def operands(stmt: Stmt): List[Node] = stmt match
    case Stmt.Run(commands)                       => List(commands)
    case Stmt.Reassign(_, _, value)               => List(value)
    case Stmt.If(branches, _, redirects)          => branches.map(_._1) ::: redirects
    case Stmt.While(cond, _, redirects)           => cond :: redirects
    case Stmt.Until(cond, _, redirects)           => cond :: redirects
    case Stmt.ForIn(_, _, items, _, redirects, _) => items ::: redirects
    case Stmt.Match(value, _, redirects)          => value :: redirects
    case Stmt.Subshell(_, redirects)              => redirects
    case Stmt.Group(_, redirects)                 => redirects
    case Stmt.Background(commands, _, _)          => List(commands)
    case Stmt.Wait(pids)                          => pids
    case Stmt.Shift(count)                        => count.toList
    case Stmt.SetPositional(args)                 => args
    case Stmt.ExecRedirects(redirects)            => redirects
    case Stmt.Exit(code)                          => code.toOption.toList
    case Stmt.Return(code)                        => code.toOption.toList
    case _                                        => Nil

  private def changes(stmt: Stmt): Option[String] = stmt match
    case Stmt.Reassign(name, _, _)       => Some(name)
    case Stmt.SaveLastStatus(name, _, _) => Some(name)
    case Stmt.ExportVar(name, _)         => Some(name)
    case _                               => None

  /** What these commands read or run can use any variable, and `set -a` exports all of them. */
  private def readsAnything(node: Node): Boolean = node match
    case Pipeline.Cmd(_, program, args, _) =>
      // Among the arguments too: `env` and its like run another command.
      (ArgItem.Single(program) :: args).flatMap(_.literal).exists(Set("eval", ".", "source", "trap", "set"))
    case Pipeline.CallExternFn(_, _, _) => true
    case _                              => false
