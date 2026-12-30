package emitsh.ast

/** Everything a statement is made of. */
private[emitsh] type Node =
  Stmt | AssignRhs | NumFallback | Cond | AndOr | Pipeline | Redirect | ArgItem | Files | Word | WordPart | ArithExpr

private[emitsh] object Tree:
  /** These nodes and all that is inside them, in the order of the script. It keeps its own list of what is left, because a
    * script made by a program can nest deeper than the stack of a thread.
    */
  def all(roots: List[Node]): Iterator[Node] =
    Iterator.unfold(roots):
      case Nil          => None
      case node :: rest => Some((node, children(node) ::: rest))

  /** What a node is made of, one level down. */
  def children(node: Node): List[Node] = node match
    case Stmt.Run(commands)                      => List(commands)
    case Stmt.Assign(_, _, value, _)             => List(value)
    case Stmt.Reassign(_, _, value)              => List(value)
    case Stmt.ArrayDecl(_, _, items, _)          => items
    case Stmt.ArrayAppend(_, _, items)           => items
    case Stmt.ArraySet(_, _, index, value)       => List(index, value)
    case Stmt.SaveLastStatus(_, _, _)            => Nil
    case Stmt.ExportVar(_, _) | Stmt.UnsetEnv(_) => Nil
    case Stmt.If(branches, elseBody, redirects)  =>
      branches.flatMap((cond, body) => cond :: body) ::: elseBody ::: redirects
    case Stmt.While(cond, body, redirects)           => cond :: body ::: redirects
    case Stmt.Until(cond, body, redirects)           => cond :: body ::: redirects
    case Stmt.ForIn(_, _, items, body, redirects, _) => items ::: body ::: redirects
    case Stmt.Match(scrutinee, branches, redirects)  => scrutinee :: branches.flatMap(_._2) ::: redirects
    case Stmt.Subshell(body, redirects)              => body ::: redirects
    case Stmt.Group(body, redirects)                 => body ::: redirects
    case Stmt.Background(commands, _, _)             => List(commands)
    case Stmt.Wait(pids)                             => pids
    case Stmt.Shift(count)                           => count.toList
    case Stmt.SetPositional(args)                    => args
    case Stmt.ExecRedirects(redirects)               => redirects
    case Stmt.TempDir(_, _, _) | Stmt.ResetTrap(_)   => Nil
    case Stmt.Trap(action, _)                        => action
    case Stmt.Break(_) | Stmt.Continue(_)            => Nil
    case Stmt.Source(path)                           => List(path)
    case Stmt.RawSh(_, calls)                        => calls
    case Stmt.Exit(code)                             => code.toOption.toList
    case Stmt.Return(code)                           => code.toOption.toList
    case Cond.FileTest(_, path)                      => List(path)
    case Cond.StrTest(_, word)                       => List(word)
    case Cond.StrCmp(left, _, right)                 => List(left, right)
    case Cond.NumCmp(left, _, right)                 => List(left, right)
    case Cond.BashGlobMatch(value, _)                => List(value)
    case Cond.BashRegexMatch(value, regex)           => List(value, regex)
    case Cond.Succeeds(commands)                     => List(commands)
    case Cond.Not(inner)                             => List(inner)
    case Cond.And(left, right)                       => List(left, right)
    case Cond.Or(left, right)                        => List(left, right)
    case AssignRhs.WordRhs(word, fallback)           => word :: fallback
    case AssignRhs.ParseNumRhs(source, _, onInvalid) => List(source, onInvalid)
    case NumFallback.Abort(body)                     => body
    case NumFallback.Default(prelude, value)         => prelude :+ value
    case AndOr.Single(pipeline)                      => List(pipeline)
    case AndOr.And(left, right)                      => List(left, right)
    case AndOr.Or(left, right)                       => List(left, right)
    case Pipeline.Cmd(env, program, args, redirects) => env.map(_._2) ::: program :: args ::: redirects
    case Pipeline.ReadInto(_, _, _, _, redirects)    => redirects
    case Pipeline.CallFn(_, args, redirects)         => args ::: redirects
    case Pipeline.CallExternFn(_, args, redirects)   => args ::: redirects
    case Pipeline.Pipe(left, right)                  => List(left, right)
    case Redirect.ToFile(_, path, _)                 => List(path)
    case Redirect.FromFile(_, path)                  => List(path)
    case Redirect.Dup(_, _, _) | Redirect.Close(_)   => Nil
    case Redirect.HereDoc(_, _, body)                => body.toOption.toList
    case ArgItem.Single(word)                        => List(word)
    case Redirect.HereString(_, word)                => List(word)
    case Redirect.ProcSubIn(_, commands)             => List(commands)
    case Redirect.ProcSubOut(_, commands)            => List(commands)
    case ArgItem.AllPositional                       => Nil
    case ArgItem.AllArray(_, _)                      => Nil
    case Files(folder, _)                            => List(folder)
    case Word(parts)                                 => parts
    case WordPart.Capture(commands, _)               => List(commands)
    case WordPart.Arith(expr)                        => List(expr)
    case WordPart.ParamExpand(target, op)            =>
      val read: WordPart = target
      read :: operand(op).toList
    case WordPart.ArrayElem(_, _, index)                                                            => List(index)
    case WordPart.Lit(_) | WordPart.VarRef(_, _) | WordPart.SpecialParam(_, _) | WordPart.FnName(_) => Nil
    case WordPart.AnsiC(_) | WordPart.ArrayLen(_, _) | WordPart.BashSource0 | WordPart.RawExpr(_)   => Nil
    case ArithExpr.BinOp(left, _, right)                                                            => List(left, right)
    case ArithExpr.Expand(part)                                                                     => List(part)
    case ArithExpr.Lit(_) | ArithExpr.VarRef(_, _) | ArithExpr.SpecialParam(_, _)                   => Nil

  /** The statement without the statements inside it, and all that is in that. */
  def ofItself(stmt: Stmt): Iterator[Node] =
    def inside(node: Node): List[Node] = children(node).filterNot(_.isInstanceOf[Stmt])
    Iterator.unfold(List[Node](stmt)):
      case Nil          => None
      case node :: rest => Some((node, inside(node) ::: rest))

  /** The word after the operator, if there is one. */
  def operand(op: ParamOp): Option[Word] = op match
    case ParamOp.Default(_, word)                => Some(word)
    case ParamOp.Alt(word)                       => Some(word)
    case ParamOp.OrFail(message)                 => Some(message)
    case ParamOp.AssignDefault(word)             => Some(word)
    case ParamOp.Strip(_, _, _) | ParamOp.Length => None

  /** The functions that these nodes call themselves or give a command by name, and not those that the functions call. */
  def calls(roots: List[Node]): List[FnDef] = all(roots).collect {
    case Pipeline.CallFn(fn, _, _) => fn
    case WordPart.FnName(fn)       => fn
  }.toList

  /** The names of the variables that these statements define as numbers, and of the arrays of numbers. */
  def numbers(stmts: List[Stmt]): Set[String] = Effect.all(stmts).collect {
    case Effect.Defines(name, _, true) => name
  }.toSet

  /** The variables that these statements define, and the scope that each belongs to. */
  def definitions(stmts: List[Stmt]): List[(String, ScopeId)] = Effect.all(stmts).collect {
    case Effect.Defines(name, scopeId, _) => (name, scopeId)
  }.toList

  /** The variable that a node itself reads, changes or exports, with its owner, or without one if it is of the environment. The
    * variables that a statement defines are in [[definitions]].
    */
  def variable(node: Node): Option[(String, Option[ScopeId])] = node match
    case WordPart.VarRef(name, owner)            => Some((name, owner))
    case WordPart.ArrayElem(name, owner, _)      => Some((name, Some(owner)))
    case WordPart.ArrayLen(name, owner)          => Some((name, Some(owner)))
    case ArithExpr.VarRef(name, owner)           => Some((name, Some(owner)))
    case ArgItem.AllArray(name, owner)           => Some((name, Some(owner)))
    case Pipeline.ReadInto(name, owner, _, _, _) => Some((name, Some(owner)))
    case stmt: Stmt                              => Effect.of(stmt) match
        case Effect.Changes(name, owner) => Some((name, owner))
        case Effect.Exports(name, owner) => Some((name, owner))
        case _                           => None
    case WordPart.Lit(_) | WordPart.AnsiC(_) | WordPart.FnName(_) | WordPart.BashSource0 => None
    case WordPart.SpecialParam(_, _) | WordPart.ParamExpand(_, _)                        => None
    case WordPart.Capture(_, _) | WordPart.Arith(_) | WordPart.RawExpr(_)                => None
    case ArithExpr.BinOp(_, _, _) | ArithExpr.Expand(_)                                  => None
    case ArithExpr.Lit(_) | ArithExpr.SpecialParam(_, _)                                 => None
    case ArgItem.Single(_) | ArgItem.AllPositional                                       => None
    case Pipeline.Cmd(_, _, _, _) | Pipeline.Pipe(_, _)                                  => None
    case Pipeline.CallFn(_, _, _) | Pipeline.CallExternFn(_, _, _)                       => None
    case _: (AssignRhs | NumFallback | Cond | AndOr | Redirect | Files | Word)           => None

  /** What a statement holds, by how the shell comes to it: itself and at most once, again and again, or in a copy of itself. */
  final case class Parts(once: List[Node], repeated: List[Node] = Nil, inCopy: List[Node] = Nil)

  def parts(stmt: Stmt): Parts = stmt match
    case Stmt.While(cond, body, redirects)           => Parts(redirects, repeated = cond :: body)
    case Stmt.Until(cond, body, redirects)           => Parts(redirects, repeated = cond :: body)
    case Stmt.ForIn(_, _, items, body, redirects, _) => Parts(items ::: redirects, repeated = body)
    // A signal can come more than once.
    case Stmt.Trap(action, _)            => Parts(Nil, repeated = action)
    case Stmt.Subshell(body, redirects)  => Parts(redirects, inCopy = body)
    case Stmt.Background(commands, _, _) => Parts(Nil, inCopy = List(commands))
    case Stmt.Run(_) | Stmt.Assign(_, _, _, _) | Stmt.Reassign(_, _, _) | Stmt.If(_, _, _) | Stmt.Match(_, _, _) |
        Stmt.Group(_, _) | Stmt.ArrayDecl(_, _, _, _) | Stmt.ArrayAppend(_, _, _) | Stmt.ArraySet(_, _, _, _) |
        Stmt.SaveLastStatus(_, _, _) | Stmt.ExportVar(_, _) | Stmt.UnsetEnv(_) | Stmt.Wait(_) | Stmt.Shift(_) |
        Stmt.SetPositional(_) | Stmt.ExecRedirects(_) | Stmt.TempDir(_, _, _) | Stmt.Source(_) | Stmt.RawSh(_, _) |
        Stmt.ResetTrap(_) | Stmt.Break(_) | Stmt.Continue(_) | Stmt.Exit(_) | Stmt.Return(_) =>
      Parts(children(stmt))

  /** Where the shell surely leaves these statements, so that nothing after them runs: at one of these `exit`, `returnCode`,
    * `breakLoop` or `continueLoop`. It is empty if the shell can come to what follows. A subshell and a loop let it go on, and so
    * does whatever has a redirection: were that to fail, some shells would skip the body.
    *
    * What this does not know is a division by zero in an `exit`, at which Bash goes on.
    */
  def ends(stmts: List[Stmt]): List[Stmt] = stmts.lastOption.toList.flatMap(ends)

  def ends(stmt: Stmt): List[Stmt] =
    // One way that goes on is enough for the shell to go on.
    def each(ways: List[List[Stmt]]): List[Stmt] =
      val found = ways.map(ends)
      if found.exists(_.isEmpty) then Nil else found.flatten
    stmt match
      case Stmt.Exit(_) | Stmt.Return(_) | Stmt.Break(_) | Stmt.Continue(_) => List(stmt)
      case Stmt.Group(body, Nil)                                            => ends(body)
      case Stmt.If(branches, elseBody, Nil)                                 => each(branches.map(_._2) :+ elseBody)
      case Stmt.Match(_, branches, Nil) if branches.exists(_._1.contains(CasePattern.Glob("*"))) =>
        each(branches.map(_._2))
      // The stricter answer for the checks that ask whether a block ends.
      case _ => Nil
