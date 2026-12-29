package emitsh.ast

/** A copy of statements in which something is changed. By itself it copies everything; a subclass overrides what it changes,
  * so no kind of node is written down twice.
  */
private[emitsh] abstract class Rewrite:
  protected def statement(stmt: Stmt): List[Stmt]                         = List(copy(stmt))
  protected def variable(name: String, owner: ScopeId): (String, ScopeId) = (name, owner)
  protected def owner(function: ScopeId): ScopeId                         = function
  protected def call(call: Pipeline.CallFn): Pipeline                     = call
  protected def mention(name: WordPart.FnName): WordPart                  = name

  final def statements(stmts: List[Stmt]): List[Stmt] = stmts.flatMap(statement)

  /** The statement with a copy of all that is inside it. */
  protected final def copy(stmt: Stmt): Stmt = stmt match
    case Stmt.Run(commands)                        => Stmt.Run(andOr(commands))
    case Stmt.Assign(name, scope, value, isNumber) => named(name, scope)(Stmt.Assign(_, _, assigned(value), isNumber))
    case Stmt.Reassign(name, None, value)          => Stmt.Reassign(name, None, assigned(value))
    case Stmt.Reassign(name, Some(scope), value)   =>
      named(name, scope)((n, s) => Stmt.Reassign(n, Some(s), assigned(value)))
    case Stmt.ArrayDecl(name, scope, items, isNumber) =>
      named(name, scope)(Stmt.ArrayDecl(_, _, items.map(item), isNumber))
    case Stmt.ArrayAppend(name, scope, items)     => named(name, scope)(Stmt.ArrayAppend(_, _, items.map(item)))
    case Stmt.ArraySet(name, scope, index, value) =>
      named(name, scope)(Stmt.ArraySet(_, _, arithmetic(index), word(value)))
    case Stmt.SaveLastStatus(name, scope, isDecl) => named(name, scope)(Stmt.SaveLastStatus(_, _, isDecl))
    case Stmt.ExportVar(name, None)               => stmt
    case Stmt.ExportVar(name, Some(scope))        => named(name, scope)((n, s) => Stmt.ExportVar(n, Some(s)))
    case Stmt.UnsetEnv(_)                         => stmt
    case Stmt.If(branches, elseBody, redirects)   =>
      Stmt.If(branches.map((c, body) => cond(c) -> statements(body)), statements(elseBody), redirects.map(redirect))
    case Stmt.While(c, body, redirects) => Stmt.While(cond(c), statements(body), redirects.map(redirect))
    case Stmt.Until(c, body, redirects) => Stmt.Until(cond(c), statements(body), redirects.map(redirect))
    case Stmt.ForIn(name, scope, items, body, redirects, isNumber) =>
      named(name, scope)(Stmt.ForIn(_, _, items.map(loopItem), statements(body), redirects.map(redirect), isNumber))
    case Stmt.Match(value, branches, redirects) =>
      Stmt.Match(word(value), branches.map((p, body) => p -> statements(body)), redirects.map(redirect))
    case Stmt.Subshell(body, redirects)         => Stmt.Subshell(statements(body), redirects.map(redirect))
    case Stmt.Group(body, redirects)            => Stmt.Group(statements(body), redirects.map(redirect))
    case Stmt.Background(commands, name, scope) => named(name, scope)(Stmt.Background(andOr(commands), _, _))
    case Stmt.Wait(pids)                        => Stmt.Wait(pids.map(word))
    case Stmt.Shift(count)                      => Stmt.Shift(count.map(word))
    case Stmt.SetPositional(args)               => Stmt.SetPositional(args.map(item))
    case Stmt.ExecRedirects(redirects)          => Stmt.ExecRedirects(redirects.map(redirect))
    case Stmt.TempDir(prefix, name, scope)      => named(name, scope)(Stmt.TempDir(prefix, _, _))
    case Stmt.Source(path)                      => Stmt.Source(word(path))
    case Stmt.RawSh(snippet, calls)             => Stmt.RawSh(snippet, calls.map(part))
    case Stmt.Trap(action, signals)             => Stmt.Trap(statements(action), signals)
    case Stmt.ResetTrap(_)                      => stmt
    case Stmt.Break(_) | Stmt.Continue(_)       => stmt
    case Stmt.Exit(code)                        => Stmt.Exit(code.map(word))
    case Stmt.Return(code)                      => Stmt.Return(code.map(word))

  private def named[A](name: String, scope: ScopeId)(make: (String, ScopeId) => A): A =
    make.tupled(variable(name, scope))

  private def assigned(value: AssignRhs): AssignRhs = value match
    case AssignRhs.WordRhs(value, fallback)             => AssignRhs.WordRhs(word(value), statements(fallback))
    case AssignRhs.ParseNumRhs(source, trim, onInvalid) => AssignRhs.ParseNumRhs(
        word(source),
        trim,
        onInvalid match
          case NumFallback.Abort(body)             => NumFallback.Abort(statements(body))
          case NumFallback.Default(prelude, value) => NumFallback.Default(statements(prelude), word(value))
      )

  /** A loop along the left side, because a list that a program made can have thousands of commands. */
  private def andOr(commands: AndOr): AndOr =
    var left  = commands
    var rest  = List.empty[AndOr => AndOr]
    var first = Option.empty[AndOr]
    while first.isEmpty do
      left match
        case AndOr.Single(p) => first = Some(AndOr.Single(pipeline(p)))
        case AndOr.And(l, r) =>
          val right = andOr(r)
          rest ::= (AndOr.And(_, right))
          left = l
        case AndOr.Or(l, r) =>
          val right = andOr(r)
          rest ::= (AndOr.Or(_, right))
          left = l
    rest.foldLeft(first.get)((done, next) => next(done))

  private def pipeline(p: Pipeline): Pipeline = p match
    case Pipeline.Cmd(env, program, args, redirects) =>
      Pipeline.Cmd(env.map((n, v) => n -> word(v)), word(program), args.map(item), redirects.map(redirect))
    case Pipeline.ReadInto(name, scope, rawMode, nulDelimited, redirects) =>
      named(name, scope)(Pipeline.ReadInto(_, _, rawMode, nulDelimited, redirects.map(redirect)))
    case Pipeline.CallFn(fn, args, redirects) =>
      call(new Pipeline.CallFn(fn, args.map(item), redirects.map(redirect)))
    case Pipeline.CallExternFn(name, args, redirects) =>
      Pipeline.CallExternFn(name, args.map(item), redirects.map(redirect))
    case Pipeline.Pipe(left, right) => Pipeline.Pipe(pipeline(left), pipeline(right))

  private def redirect(r: Redirect): Redirect = r match
    case Redirect.ToFile(fd, path, append)         => Redirect.ToFile(fd, word(path), append)
    case Redirect.FromFile(fd, path)               => Redirect.FromFile(fd, word(path))
    case Redirect.Dup(_, _, _) | Redirect.Close(_) => r
    case Redirect.HereDoc(fd, delimiter, body)     => Redirect.HereDoc(fd, delimiter, body.map(word))
    case Redirect.HereString(fd, text)             => Redirect.HereString(fd, word(text))
    case Redirect.ProcSubIn(fd, commands)          => Redirect.ProcSubIn(fd, andOr(commands))
    case Redirect.ProcSubOut(fd, commands)         => Redirect.ProcSubOut(fd, andOr(commands))

  private def item(arg: ArgItem): ArgItem = arg match
    case ArgItem.Single(value)         => ArgItem.Single(word(value))
    case ArgItem.AllPositional         => arg
    case ArgItem.AllArray(name, scope) => named(name, scope)(ArgItem.AllArray(_, _))

  private def loopItem(one: ArgItem | Files): ArgItem | Files = one match
    case Files(folder, pattern) => Files(word(folder), pattern)
    case arg: ArgItem           => item(arg)

  private def cond(c: Cond): Cond = c match
    case Cond.FileTest(flag, path)         => Cond.FileTest(flag, word(path))
    case Cond.StrTest(flag, value)         => Cond.StrTest(flag, word(value))
    case Cond.StrCmp(left, eq, right)      => Cond.StrCmp(word(left), eq, word(right))
    case Cond.NumCmp(left, op, right)      => Cond.NumCmp(word(left), op, word(right))
    case Cond.BashGlobMatch(value, p)      => Cond.BashGlobMatch(word(value), p)
    case Cond.BashRegexMatch(value, regex) => Cond.BashRegexMatch(word(value), parameterOf(regex))
    case Cond.Succeeds(commands)           => Cond.Succeeds(andOr(commands))
    case Cond.Not(inner)                   => Cond.Not(cond(inner))
    case Cond.And(left, right)             => Cond.And(cond(left), cond(right))
    case Cond.Or(left, right)              => Cond.Or(cond(left), cond(right))

  private def word(value: Word): Word = Word(value.parts.map(part))

  private def part(p: WordPart): WordPart = p match
    case WordPart.Lit(_) | WordPart.AnsiC(_) | WordPart.BashSource0 | WordPart.RawExpr(_) => p
    case elem: WordPart.ArrayElem                                                         => element(elem)
    case length: WordPart.ArrayLen                                                        => arrayLength(length)
    case name: WordPart.FnName                                                            => mention(name)
    case v: WordPart.VarRef                                                               => varRef(v)
    case s: WordPart.SpecialParam                                                         => parameter(s)
    case e: WordPart.ParamExpand                                                          => expansion(e)
    case WordPart.Capture(commands, status) => WordPart.Capture(andOr(commands), status)
    case WordPart.Arith(expr)               => WordPart.Arith(arithmetic(expr))

  private def varRef(v: WordPart.VarRef): WordPart.VarRef = v.ownerScopeId match
    case None        => v
    case Some(scope) => named(v.name, scope)((n, s) => new WordPart.VarRef(n, Some(s)))

  private def parameter(s: WordPart.SpecialParam): WordPart.SpecialParam =
    new WordPart.SpecialParam(s.symbol, s.ownerScopeId.map(owner))

  private def element(e: WordPart.ArrayElem): WordPart.ArrayElem =
    named(e.name, e.ownerScopeId)(new WordPart.ArrayElem(_, _, arithmetic(e.index)))

  private def arrayLength(l: WordPart.ArrayLen): WordPart.ArrayLen =
    named(l.name, l.ownerScopeId)(new WordPart.ArrayLen(_, _))

  private def parameterOf(p: WordPart.VarRef | WordPart.SpecialParam): WordPart.VarRef | WordPart.SpecialParam =
    p match
      case v: WordPart.VarRef       => varRef(v)
      case s: WordPart.SpecialParam => parameter(s)

  private def expansion(e: WordPart.ParamExpand): WordPart.ParamExpand =
    val op = e.op match
      case ParamOp.Default(colon, value)           => ParamOp.Default(colon, word(value))
      case ParamOp.Alt(value)                      => ParamOp.Alt(word(value))
      case ParamOp.OrFail(message)                 => ParamOp.OrFail(word(message))
      case ParamOp.AssignDefault(value)            => ParamOp.AssignDefault(word(value))
      case ParamOp.Strip(_, _, _) | ParamOp.Length => e.op
    new WordPart.ParamExpand(parameterOf(e.target), op)

  private def arithmetic(expr: ArithExpr): ArithExpr = expr match
    case ArithExpr.Lit(_)                   => expr
    case ArithExpr.VarRef(name, scope)      => named(name, scope)(ArithExpr.VarRef(_, _))
    case ArithExpr.SpecialParam(symbol, of) => ArithExpr.SpecialParam(symbol, of.map(owner))
    case ArithExpr.Expand(part)             => ArithExpr.Expand(part match
        case e: WordPart.ParamExpand => expansion(e)
        case r: WordPart.RawExpr     => r
        case e: WordPart.ArrayElem   => element(e)
        case l: WordPart.ArrayLen    => arrayLength(l))
    case ArithExpr.BinOp(left, op, right) => ArithExpr.BinOp(arithmetic(left), op, arithmetic(right))
