package emitsh.ast

/** Everything a statement is made of. */
private[emitsh] type Node = Stmt | AssignRhs | NumFallback | AndOr | Pipeline | Redirect | ArgItem | Word | WordPart | ArithExpr

private[emitsh] object Tree:
  /** These nodes and all that is inside them, in the order of the script. It keeps its own list of what is left, because a
    * script made by a program can nest deeper than the stack of a thread.
    */
  def all(roots: List[Node]): Iterator[Node] =
    Iterator.unfold(roots):
      case Nil          => None
      case node :: rest => Some((node, children(node) ::: rest))

  private def children(node: Node): List[Node] = node match
    case Stmt.Run(commands)                                => List(commands)
    case Stmt.Assign(_, _, value)                          => List(value)
    case Stmt.Reassign(_, _, value)                        => List(value)
    case Stmt.SaveLastStatus(_, _, _)                      => Nil
    case Stmt.Exit(code)                                   => code.toOption.toList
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
    case ArgItem.Single(word)                              => List(word)
    case ArgItem.AllPositional                             => Nil
    case Word(parts)                                       => parts
    case WordPart.Capture(commands)                        => List(commands)
    case WordPart.Arith(expr)                              => List(expr)
    case WordPart.Lit(_) | WordPart.VarRef(_, _) | WordPart.SpecialParam(_) => Nil
    case ArithExpr.BinOp(left, _, right)                   => List(left, right)
    case ArithExpr.Lit(_) | ArithExpr.VarRef(_, _) | ArithExpr.SpecialParam(_) => Nil
