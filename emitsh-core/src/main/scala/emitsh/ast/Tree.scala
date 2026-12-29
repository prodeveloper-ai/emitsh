package emitsh.ast

/** Everything a statement is made of. */
private[emitsh] type Node =
  Stmt | AssignRhs | NumFallback | Cond | AndOr | Pipeline | Redirect | ArgItem | Word | WordPart | ArithExpr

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
    case Stmt.Run(commands)                                => List(commands)
    case Stmt.Assign(_, _, value)                          => List(value)
    case Stmt.Reassign(_, _, value)                        => List(value)
    case Stmt.SaveLastStatus(_, _, _)                      => Nil
    case Stmt.ExportVar(_, _) | Stmt.UnsetEnv(_)           => Nil
    case Stmt.If(branches, elseBody, redirects) =>
      branches.flatMap((cond, body) => cond :: body) ::: elseBody ::: redirects
    case Stmt.While(cond, body, redirects)                 => cond :: body ::: redirects
    case Stmt.Until(cond, body, redirects)                 => cond :: body ::: redirects
    case Stmt.ForIn(_, _, items, body, redirects)          => items ::: body ::: redirects
    case Stmt.Match(scrutinee, branches, redirects)        => scrutinee :: branches.flatMap(_._2) ::: redirects
    case Stmt.Subshell(body, redirects)                    => body ::: redirects
    case Stmt.Group(body, redirects)                       => body ::: redirects
    case Stmt.Background(commands, _, _)                   => List(commands)
    case Stmt.Wait(pids)                                   => pids
    case Stmt.Shift(count)                                 => count.toList
    case Stmt.SetPositional(args)                          => args
    case Stmt.ExecRedirects(redirects)                     => redirects
    case Stmt.Break(_) | Stmt.Continue(_)                  => Nil
    case Stmt.Exit(code)                                   => code.toOption.toList
    case Stmt.Return(code)                                 => code.toOption.toList
    case Cond.FileTest(_, path)                            => List(path)
    case Cond.StrTest(_, word)                             => List(word)
    case Cond.StrCmp(left, _, right)                       => List(left, right)
    case Cond.NumCmp(left, _, right)                       => List(left, right)
    case Cond.Succeeds(commands)                           => List(commands)
    case Cond.Not(inner)                                   => List(inner)
    case Cond.And(left, right)                             => List(left, right)
    case Cond.Or(left, right)                              => List(left, right)
    case AssignRhs.WordRhs(word, fallback)                 => word :: fallback
    case AssignRhs.ParseNumRhs(source, _, onInvalid)       => List(source, onInvalid)
    case NumFallback.Abort(body)                           => body
    case NumFallback.Default(prelude, value)               => prelude :+ value
    case AndOr.Single(pipeline)                            => List(pipeline)
    case AndOr.And(left, right)                            => List(left, right)
    case AndOr.Or(left, right)                             => List(left, right)
    case Pipeline.Cmd(env, program, args, redirects)       => env.map(_._2) ::: program :: args ::: redirects
    case Pipeline.ReadInto(_, _, _, _, redirects)          => redirects
    case Pipeline.CallExternFn(_, args, redirects)         => args ::: redirects
    case Pipeline.Pipe(left, right)                        => List(left, right)
    case Redirect.ToFile(_, path, _)                       => List(path)
    case Redirect.FromFile(_, path)                        => List(path)
    case Redirect.Dup(_, _, _) | Redirect.Close(_)         => Nil
    case Redirect.HereDoc(_, _, body)                      => body.toOption.toList
    case ArgItem.Single(word)                              => List(word)
    case ArgItem.AllPositional                             => Nil
    case Word(parts)                                       => parts
    case WordPart.Capture(commands, _)                     => List(commands)
    case WordPart.Arith(expr)                              => List(expr)
    case WordPart.ParamExpand(target, op)                  =>
      val read = target match
        case variable: WordPart.VarRef => List(variable)
        case _: Int                    => Nil
      read ::: operand(op).toList
    case WordPart.Lit(_) | WordPart.VarRef(_, _) | WordPart.SpecialParam(_) => Nil
    case ArithExpr.BinOp(left, _, right)                   => List(left, right)
    case ArithExpr.Expand(part)                            => List(part)
    case ArithExpr.Lit(_) | ArithExpr.VarRef(_, _) | ArithExpr.SpecialParam(_) => Nil

  /** The word after the operator, if there is one. */
  def operand(op: ParamOp): Option[Word] = op match
    case ParamOp.Default(_, word)                 => Some(word)
    case ParamOp.Alt(word)                        => Some(word)
    case ParamOp.OrFail(message)                  => Some(message)
    case ParamOp.AssignDefault(word)              => Some(word)
    case ParamOp.Strip(_, _, _) | ParamOp.Length => None
