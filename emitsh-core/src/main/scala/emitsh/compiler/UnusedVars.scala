package emitsh.compiler

import scala.collection.mutable
import emitsh.ast.*

/** The variables that nothing uses and whose value costs nothing to compute, so that the script does the same without them. */
private[compiler] object UnusedVars:
  /** A variable: its name in the shell, and the scope that defines it. Two functions of Bash can each have one of the same name. */
  type Variable = (String, ScopeId)

  /** These variables, in the order of the script. One that only another unused one reads is unused too. All functions count for each
    * variable, because the commands in any of them can use it by its name.
    */
  def of(script: Hygienic, functions: Functions): List[Variable] =
    val status    = new Status(functions)
    val removable = script.bodies.flatMap(lists).flatMap(status.candidates).toMap
    val byName    = removable.keys.groupBy(_._1)
    val used      = mutable.Set.empty[Variable]
    val left      = mutable.Queue.empty[Variable]
    def use(mentioned: Mentioned): Unit =
      val meant = mentioned.owner.fold(byName.getOrElse(mentioned.name, Nil))(owner => List((mentioned.name, owner)))
      meant.foreach(variable => if used.add(variable) then left += variable)
    val nodes = Tree.all(script.bodies.flatten).toList
    if nodes.exists(readsAnything) then Nil
    else
      nodes.foreach:
        case Stmt.Assign(name, scope, value, _) if !removable.contains((name, scope)) => names(List(value)).foreach(use)
        case Stmt.Assign(_, _, _, _)                                                  => ()
        // The value of a variable is part of its assignment, which is looked at above.
        // What it takes away needs no value before.
        case Stmt.UnsetEnv(_) => ()
        // The statements inside it are looked at by themselves.
        case stmt: Stmt =>
          (mentioned(stmt) ++ names(Tree.children(stmt).filterNot(_.isInstanceOf[Stmt]))).foreach(use)
        case _ => ()
      while left.nonEmpty do removable.get(left.dequeue()).foreach(value => names(List(value)).foreach(use))
      nodes.collect {
        case Stmt.Assign(name, scope, _, _) if removable.contains((name, scope)) && !used((name, scope)) =>
          (name, scope)
      }

  /** The statements without the assignments of these variables. */
  def without(script: Hygienic, unused: List[Variable]): Hygienic =
    if unused.isEmpty then script
    else
      val dropped = unused.toSet
      val rest    = new Rewrite:
        override protected def statement(stmt: Stmt): List[Stmt] = stmt match
          case Stmt.Assign(name, scope, _, _) if dropped((name, scope)) => Nil
          case _                                                        => super.statement(stmt)
      script.copy(
        main = rest.statements(script.main),
        functions = script.functions.map(f => f.copy(body = rest.statements(f.body))),
      )

  /** The lists of statements in the script. The variables of one that is missing here would stay in the script, and nothing else. */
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
    def candidates(stmts: List[Stmt]): List[(Variable, AssignRhs)] = stmts.zip(stmts.drop(1)).collect:
      case (Stmt.Assign(name, scope, value @ AssignRhs.WordRhs(word, Nil), _), next)
          if !uses(next) && isOwn(name) && isPure(word) =>
        (name, scope) -> value

    /** The functions that start with a statement that uses the status of what was before the call. */
    private lazy val atStart: Set[String] =
      functions.inOrder.filter(startsWithStatus(_, functions)).map(_.name).toSet

    /** Whether this statement can use the `$?` of the one before it: itself, or the first one in a block that keeps the status. */
    private def uses(stmt: Stmt): Boolean = usesStatus(stmt) || Tree.calls(List(stmt)).exists(fn => atStart(fn.name))

  /** Whether the function can use the status of the command before its call. */
  def startsWithStatus(fn: FnDef, functions: Functions): Boolean =
    functions.reachable(List(fn)).exists(_.body.headOption.exists(usesStatus))

  /** The variables of loops whose body starts with `$?`. */
  def loopsWithStatus(body: List[Stmt]): List[String] = Tree.all(body).collect {
    case loop @ Stmt.ForIn(name, _, _, _, _, _) if usesStatus(loop) => name
  }.toList

  /** Whether the statement, or the first one inside it, takes the `$?` of the one before. */
  def usesStatus(stmt: Stmt): Boolean = stmt match
    case Stmt.SaveLastStatus(_, _, _) => true
    case Stmt.Group(body, _)          => body.headOption.exists(usesStatus)
    case Stmt.Subshell(body, _)       => body.headOption.exists(usesStatus)
    case Stmt.Match(_, branches, _)   => branches.exists(_._2.headOption.exists(usesStatus))
    // A loop over files asks for each one whether it is there, and that is the status its body finds.
    case Stmt.ForIn(_, _, List(Files(_, _)), _, _, _) => false
    case Stmt.ForIn(_, _, _, body, _, _)              => body.headOption.exists(usesStatus)
    case Stmt.RawSh(snippet, _)                       => snippet.contains("$?") || snippet.contains("${?")
    // Without a status of its own, this ends the script or the function with `$?`.
    case Stmt.Run(commands) => Tree.all(List(commands)).exists:
        case cmd: Pipeline.Cmd => Invocation.of(cmd).name.exists(Set("exit", "return"))
        case _                 => false
    // None of these reads `$?`, and a block of theirs runs after something that sets it.
    case Stmt.Assign(_, _, _, _) | Stmt.Reassign(_, _, _) | Stmt.ArrayDecl(_, _, _, _) | Stmt.ArrayAppend(_, _, _) |
        Stmt.ArraySet(_, _, _, _) | Stmt.ExportVar(_, _) | Stmt.UnsetEnv(_) | Stmt.If(_, _, _) | Stmt.While(_, _, _) |
        Stmt.Until(_, _, _) | Stmt.Background(_, _, _) | Stmt.Wait(_) | Stmt.Shift(_) | Stmt.SetPositional(_) |
        Stmt.ExecRedirects(_) | Stmt.TempDir(_, _, _) | Stmt.Source(_) | Stmt.Trap(_, _) | Stmt.ResetTrap(_) |
        Stmt.Break(_) | Stmt.Continue(_) | Stmt.Exit(_) | Stmt.Return(_) => false

  /** Variables that the shell and other programs use have names in capitals, so `PATH` or `LC_ALL` can have an effect without a
    * reader in the script. POSIX leaves names with a small letter to applications; `http_proxy` and its like are the known ones
    * that many programs read.
    */
  def isOwn(name: String): Boolean = name.exists(_.isLower) && !name.endsWith("_proxy")

  /** Whether the script goes on in the same way without computing this. What is not set ends it under `set -u`. */
  private def isPure(word: Word): Boolean = Tree.all(List(word)).forall:
    case WordPart.Capture(_, _) | WordPart.VarRef(_, None)  => false
    case WordPart.ArrayElem(_, _, _) | WordPart.BashSource0 => false
    case WordPart.RawExpr(_)                                => false
    case WordPart.SpecialParam(symbol, owner) => owner.isDefined || !symbol.forall(_.isDigit) || symbol == "0"
    case WordPart.ParamExpand(_, ParamOp.OrFail(_) | ParamOp.AssignDefault(_))                                  => false
    case WordPart.ParamExpand(_, _) | WordPart.VarRef(_, Some(_)) | WordPart.ArrayLen(_, _) | WordPart.Arith(_) => true
    case WordPart.Lit(_) | WordPart.AnsiC(_) | WordPart.FnName(_)                                               => true
    case ArithExpr.BinOp(_, "/" | "%", _)                                                                       => false
    case ArithExpr.BinOp(_, _, _) | ArithExpr.Expand(_) | ArithExpr.Lit(_)                                      => true
    case ArithExpr.VarRef(_, _) | ArithExpr.SpecialParam(_, _)                                                  => true
    // Of these only a capture could hold any but the word itself.
    case _: (Stmt | AssignRhs | NumFallback | Cond | AndOr | Pipeline | Redirect | ArgItem | Files | Word) => true

  private val Identifier = "[A-Za-z_][A-Za-z0-9_]*".r

  /** A name that something uses, for the variable of one scope, or without a scope for any variable that has it. */
  private final case class Mentioned(name: String, owner: Option[ScopeId])

  /** The variables in these nodes, and every name that is written in a text of theirs: `eval` or `read` could mean a variable. */
  private def names(nodes: List[Node]): Iterator[Mentioned] = Tree.all(nodes).flatMap:
    case WordPart.Lit(text)      => written(text)
    case WordPart.AnsiC(escaped) => written(AnsiC.decode(escaped).getOrElse(escaped))
    case node                    => mentioned(node)

  private def mentioned(node: Node): Iterator[Mentioned] = Tree.variable(node).iterator.map(Mentioned(_, _))

  private def written(text: String): Iterator[Mentioned] = Identifier.findAllIn(text).map(Mentioned(_, None))

  /** What these commands read or run can use any variable, and `set -a` exports all of them. */
  private def readsAnything(node: Node): Boolean = node match
    case Pipeline.Cmd(_, program, args, _) =>
      // Among the arguments too: `env` and its like run another command.
      (ArgItem.Single(program) :: args).flatMap(_.literal).exists(Set("eval", ".", "source", "trap", "set"))
    case Pipeline.CallExternFn(_, _, _) => true
    case stmt: Stmt                     => Foreign.foreign(stmt).isDefined
    case WordPart.RawExpr(_)            => true
    case _                              => false
