package emitsh.ast

/** What a statement does to the shell that runs it, apart from what the words, the commands and the statements inside it do.
  *
  * The checks ask here and do not look for the kinds of statements themselves. So the compiler of Scala asks once what a new kind
  * does, and every check then knows it.
  */
private[emitsh] enum Effect:
  /** Nothing that a check has to know, or only what is inside does something. */
  case Plain
  case Defines(name: String, scopeId: ScopeId, isNumber: Boolean)

  /** Gives a variable another value or removes it. Without an owner it is one of the environment. */
  case Changes(name: String, owner: Option[ScopeId])
  case Exports(name: String, owner: Option[ScopeId])

  /** Gives `$1` and the others another value. */
  case MovesArguments(call: String)

  /** @param acts whether something happens at the signal, which then is not ignored */
  case ChangesTraps(call: String, signals: List[Signal], sets: Boolean, acts: Boolean)

  /** Runs code in this shell that emitsh has not written, and that could do anything. */
  case RunsForeign(call: String)

  /** Waits in the shell itself, so that a signal with a trap interrupts it. */
  case Waits

  /** Leaves the function or the loop. */
  case Leaves

  /** Ends the shell, which can be a copy of the one that runs the script. */
  case EndsShell

private[emitsh] object Effect:
  def of(stmt: Stmt): Effect = stmt match
    case Stmt.Assign(name, scopeId, _, isNumber)      => Defines(name, scopeId, isNumber)
    case Stmt.ArrayDecl(name, scopeId, _, isNumber)   => Defines(name, scopeId, isNumber)
    case Stmt.ForIn(name, scopeId, _, _, _, isNumber) => Defines(name, scopeId, isNumber)
    case Stmt.SaveLastStatus(name, scopeId, true)     => Defines(name, scopeId, isNumber = true)
    case Stmt.Background(_, name, scopeId)            => Defines(name, scopeId, isNumber = true)
    case Stmt.TempDir(_, name, scopeId)               => Defines(name, scopeId, isNumber = false)
    case Stmt.SaveLastStatus(name, owner, false)      => Changes(name, Some(owner))
    case Stmt.Reassign(name, owner, _)                => Changes(name, owner)
    case Stmt.ArrayAppend(name, owner, _)             => Changes(name, Some(owner))
    case Stmt.ArraySet(name, owner, _, _)             => Changes(name, Some(owner))
    case Stmt.UnsetEnv(name)                          => Changes(name, None)
    case Stmt.ExportVar(name, owner)                  => Exports(name, owner)
    case Stmt.Shift(_)                                => MovesArguments("shift")
    case Stmt.SetPositional(_)                        => MovesArguments("setArgs")
    case Stmt.Trap(action, signals)                   => ChangesTraps("onTrap", signals, sets = true, action.nonEmpty)
    case Stmt.ResetTrap(signals)                      => ChangesTraps("resetTrap", signals, sets = false, acts = true)
    case Stmt.Source(_)                               => RunsForeign("source")
    case Stmt.RawSh(_, _)                             => RunsForeign("unsafeRawSh")
    case Stmt.Wait(_)                                 => Waits
    case Stmt.Break(_) | Stmt.Continue(_)             => Leaves
    case Stmt.Return(_)                               => Leaves
    case Stmt.Exit(_)                                 => EndsShell
    case Stmt.Run(_) | Stmt.ExecRedirects(_)          => Plain
    case Stmt.If(_, _, _) | Stmt.Match(_, _, _)       => Plain
    case Stmt.While(_, _, _) | Stmt.Until(_, _, _)    => Plain
    case Stmt.Subshell(_, _) | Stmt.Group(_, _)       => Plain

  /** Those of these statements and of all that are inside them. */
  def all(roots: List[Node]): Iterator[Effect] = Tree.all(roots).collect { case stmt: Stmt => of(stmt) }
