package emitsh.ast

import java.util.concurrent.atomic.AtomicLong

/** Identifies a script, a shell function or a block inside one. A variable remembers the scope that
  * declared it, so the compiler can tell when it is used where it does not exist.
  */
private[emitsh] final case class ScopeId(value: Long)

private[emitsh] object ScopeId:
  private val last = AtomicLong()

  /** Only equality counts: the number itself never reaches the output, which stays deterministic. */
  def fresh(): ScopeId = ScopeId(last.incrementAndGet())

/** Integer arithmetic, as it stands inside `$((...))`. */
private[emitsh] enum ArithExpr:
  case Lit(value: String)

  /** Always a variable of the script: what comes from outside is no number until parseNum has checked it. */
  case VarRef(name: String, ownerScopeId: ScopeId)

  /** `ownerScopeId` is the function that `$1` is a parameter of. */
  case SpecialParam(symbol: String, ownerScopeId: Option[ScopeId])

  /** `${#v}`, `${n:-0}`, `${sizes[i]}`: an expansion that gives a number, or raw code of which its author says so. */
  case Expand(part: WordPart.ParamExpand | WordPart.ArrayElem | WordPart.ArrayLen | WordPart.RawExpr)
  case BinOp(left: ArithExpr, op: String, right: ArithExpr)

/** What `${...}` does with a parameter. `colon` treats an empty value as one that is not set. */
private[emitsh] enum ParamOp:
  case Default(colon: Boolean, word: Word)
  case Alt(word: Word)

  /** Ends the shell with this message. */
  case OrFail(message: Word)

  /** Gives the variable the value as well. */
  case AssignDefault(word: Word)
  case Strip(prefix: Boolean, longest: Boolean, pattern: CasePattern)
  case Length

/** A pattern of `case`, and of the expansions that strip a text. */
private[emitsh] enum CasePattern:
  /** `*`, `?` and `[...]` match, and everything else stands for itself. */
  case Glob(pattern: String)
  case Literal(value: String)

/** What a shell word is made of. */
/** What the author of a capture expects of the pipes in it. */
private[emitsh] enum PipeStatus:
  /** A failure of any command counts. */
  case Every

  /** That of the last command counts, whatever the options of the shell say. */
  case Last

  /** None is asked for: the shell may pass over a failure. */
  case Unasked

private[emitsh] enum WordPart:
  case Lit(value: String)

  /** `ownerScopeId` is None for an environment variable, which no scope of the script declares. */
  case VarRef(name: String, ownerScopeId: Option[ScopeId])

  /** `$1`, `$#`, `$$` and the like, without the dollar sign. `ownerScopeId` is the function whose typed parameter this is, and
    * None for what `arg(1)` and `argCount` mean: the arguments of whatever the shell is running.
    */
  case SpecialParam(symbol: String, ownerScopeId: Option[ScopeId])

  /** `target` is a variable or an argument. */
  case ParamExpand(target: WordPart.VarRef | WordPart.SpecialParam, op: ParamOp)

  /** `$(...)` */
  case Capture(andOr: AndOr, status: PipeStatus)
  case Arith(expr: ArithExpr)

  /** `$'...'` of Bash. `escaped` is what stands between the quotes. */
  case AnsiC(escaped: String)

  /** `${name[index]}` of Bash. The index is arithmetic, because Bash calculates with it: a text would run the commands in it. */
  case ArrayElem(name: String, ownerScopeId: ScopeId, index: ArithExpr)

  /** `${#name[@]}` of Bash. */
  case ArrayLen(name: String, ownerScopeId: ScopeId)

  /** `${BASH_SOURCE[0]}` */
  case BashSource0

  /** The name of a function as a text, for a command that will call it. The script holds the function, as if it called it itself. */
  case FnName(fn: FnDef)

  /** Shell code of the author, which stands in the script as it is written here: no quotes are put around it. */
  case RawExpr(snippet: String)

/** One shell word: it reaches a command as one argument, whatever it holds. */
private[emitsh] final case class Word(parts: List[WordPart]):
  /** The parts without empty texts, and with neighbouring texts joined: what the shell will see of them. */
  def normal: List[WordPart] = parts.foldRight(List.empty[WordPart]):
    case (WordPart.FnName(fn), rest) => joined(fn.name, rest)
    case (WordPart.Lit(text), rest)  => joined(text, rest)
    case (part, rest)                => part :: rest

  private def joined(text: String, rest: List[WordPart]): List[WordPart] = rest match
    case WordPart.Lit(next) :: more => WordPart.Lit(text + next) :: more
    case _                          => if text.isEmpty then rest else WordPart.Lit(text) :: rest

  /** The whole word, if it is written in the script. */
  def literal: Option[String] = normal match
    case Nil                      => Some("")
    case List(WordPart.Lit(text)) => Some(text)
    case _                        => None

private[emitsh] object Word:
  def apply(part: WordPart): Word = Word(List(part))

  /** The only way a text of the caller becomes part of a script. dash and BusyBox drop a NUL from a script
    * in silence, and Bash takes the script for a binary file. Half of a surrogate pair would be written as `?`.
    */
  def lit(value: String): Word =
    if value.indexOf('\u0000') >= 0 then
      throw IllegalArgumentException("this text holds a NUL character, which no shell word can contain. Remove it.")
    if hasLoneSurrogate(value) then
      throw IllegalArgumentException(
        "this text holds half of a surrogate pair, which is no character and cannot be written to a file. Was it cut " +
          "in the middle of a character such as an emoji?"
      )
    Word(WordPart.Lit(value))

  private def hasLoneSurrogate(text: String): Boolean =
    text.codePoints.anyMatch(c => c >= Character.MIN_SURROGATE && c <= Character.MAX_SURROGATE)

  /** One word made of several. */
  def concat(words: List[Word]): Word = Word(words.flatMap(_.parts))

/** An entry of an argument list: one word, or an expansion that gives any number of them. */
private[emitsh] enum ArgItem:
  case Single(word: Word)

  /** Every positional argument, each kept as one word. */
  case AllPositional

  /** Every element of an array of Bash, each kept as one word. */
  case AllArray(name: String, ownerScopeId: ScopeId)

  /** The whole argument, if it is written in the script. */
  def literal: Option[String] = this match
    case Single(word)                   => word.literal
    case AllPositional | AllArray(_, _) => None

/** The files of a folder whose names match, which only a loop can go over: where none does, the shell hands over the pattern, and the
  * loop has to leave that out.
  */
private[emitsh] final case class Files(folder: Word, pattern: CasePattern)

private[emitsh] enum Fd:
  case Stdin, Stdout, Stderr
  case Custom(num: Int)

private[emitsh] enum Redirect:
  case ToFile(fd: Fd, path: Word, append: Boolean)
  case FromFile(fd: Fd, path: Word)

  /** `from` becomes a copy of `to`: `2>&1` is Dup(Stderr, Stdout). */
  case Dup(from: Fd, to: Fd, isInput: Boolean = false)
  case Close(fd: Fd)

  /** Left is a text in which nothing is expanded, and Right one in which the values are. */
  case HereDoc(fd: Fd, delimiter: String, body: Either[String, Word])

  /** `<<<word` of Bash. */
  case HereString(fd: Fd, word: Word)

  /** `< <(commands)` and `> >(commands)` of Bash, which runs them in a copy of itself and forgets their status. */
  case ProcSubIn(fd: Fd, andOr: AndOr)
  case ProcSubOut(fd: Fd, andOr: AndOr)

/** A command that can have redirections of its own. */
private[emitsh] sealed trait Redirectable:
  this: Pipeline =>

  /** In the order they were written: the shell applies them left to right. */
  def redirects: List[Redirect]

  /** The same command with one more redirection, after those it has. */
  def redirected(next: Redirect): Pipeline & Redirectable = this match
    case c: Pipeline.Cmd          => c.copy(redirects = redirects :+ next)
    case c: Pipeline.ReadInto     => c.copy(redirects = redirects :+ next)
    case c: Pipeline.CallFn       => c.copy(redirects = redirects :+ next)
    case c: Pipeline.CallExternFn => c.copy(redirects = redirects :+ next)

private[emitsh] enum Pipeline:
  case Cmd(env: List[(String, Word)], program: Word, args: List[ArgItem], redirects: List[Redirect])
      extends Pipeline, Redirectable
  case ReadInto(
      target: String,
      ownerScopeId: ScopeId,
      rawMode: Boolean,
      nulDelimited: Boolean,
      redirects: List[Redirect],
  ) extends Pipeline, Redirectable

  /** Its body is no part of the call: whoever walks the tree reaches it through `fn`, and a recursive one only once. */
  case CallFn(fn: FnDef, args: List[ArgItem], redirects: List[Redirect]) extends Pipeline, Redirectable
  case CallExternFn(name: String, args: List[ArgItem], redirects: List[Redirect]) extends Pipeline, Redirectable
  case Pipe(left: Pipeline, right: Pipeline)

private[emitsh] enum AndOr:
  case Single(p: Pipeline)
  case And(left: AndOr, right: AndOr)
  case Or(left: AndOr, right: AndOr)

/** How `[` compares two numbers. */
private[emitsh] enum NumOp(val flag: String):
  case Eq extends NumOp("-eq")
  case Ne extends NumOp("-ne")
  case Lt extends NumOp("-lt")
  case Le extends NumOp("-le")
  case Gt extends NumOp("-gt")
  case Ge extends NumOp("-ge")

/** What an `if` or a loop asks. */
private[emitsh] enum Cond:
  /** `[ -d path ]`; `flag` holds the dash. */
  case FileTest(flag: String, path: Word)
  case StrTest(flag: String, word: Word)
  case StrCmp(left: Word, eq: Boolean, right: Word)

  case NumCmp(left: Word, op: NumOp, right: Word)

  /** `[[ value == pattern ]]` of Bash. */
  case BashGlobMatch(value: Word, pattern: CasePattern)

  /** `[[ value =~ $regex ]]` of Bash. The regex is a parameter, because Bash takes one that is written in place, or in quotes, for
    * something else.
    */
  case BashRegexMatch(value: Word, regex: WordPart.VarRef | WordPart.SpecialParam)
  case Succeeds(andOr: AndOr)
  case Not(inner: Cond)
  case And(left: Cond, right: Cond)
  case Or(left: Cond, right: Cond)

/** What a variable gets. */
private[emitsh] enum AssignRhs:
  /** `fallback` runs when a command in `word` fails. */
  case WordRhs(word: Word, fallback: List[Stmt])

  /** The text of `source`, if it is an integer. The variable holds the text while it is checked. */
  case ParseNumRhs(source: Word, trim: Boolean, onInvalid: NumFallback)

/** What happens to a text that is no integer. */
private[emitsh] enum NumFallback:
  /** `body` ends the script, so nothing reads the text as a number. */
  case Abort(body: List[Stmt])

  /** After `prelude` the variable gets `value` instead. */
  case Default(prelude: List[Stmt], value: Word)

private[emitsh] enum Stmt:
  case Run(andOr: AndOr)

  /** The first value of a variable, which it declares. `isNumber` says whether it is a `Var[Num]`, which Scala forgets. */
  case Assign(name: String, scopeId: ScopeId, value: AssignRhs, isNumber: Boolean)

  /** A new value for a variable; `ownerScopeId` is the scope that declared it. */
  case Reassign(name: String, ownerScopeId: Option[ScopeId], value: AssignRhs)

  /** `name=(items)` of Bash, which declares the array. `isNumber` is that of [[Assign]], for its elements. */
  case ArrayDecl(name: String, scopeId: ScopeId, items: List[ArgItem], isNumber: Boolean)

  /** `name+=(items)` */
  case ArrayAppend(name: String, ownerScopeId: ScopeId, items: List[ArgItem])

  /** `name[index]=value` */
  case ArraySet(name: String, ownerScopeId: ScopeId, index: ArithExpr, value: Word)

  /** `name=$?`, which declares the variable if `isDecl`. A statement, because every command overwrites `$?`. */
  case SaveLastStatus(name: String, scopeId: ScopeId, isDecl: Boolean)

  /** `export NAME`, apart from any assignment. `ownerScopeId` is None for a variable of the environment. */
  case ExportVar(name: String, ownerScopeId: Option[ScopeId])
  case UnsetEnv(name: String)

  // The redirections of a compound statement stand after the word that closes it.
  case If(branches: List[(Cond, List[Stmt])], elseBody: List[Stmt], redirects: List[Redirect])
  case While(cond: Cond, body: List[Stmt], redirects: List[Redirect])
  case Until(cond: Cond, body: List[Stmt], redirects: List[Redirect])

  /** The variable belongs to the scope of the body, and `isNumber` is that of [[Assign]]. A [[Files]] is the only item of its loop. */
  case ForIn(
      varName: String,
      scopeId: ScopeId,
      items: List[ArgItem | Files],
      body: List[Stmt],
      redirects: List[Redirect],
      isNumber: Boolean,
  )
  case Match(scrutinee: Word, branches: List[(List[CasePattern], List[Stmt])], redirects: List[Redirect])
  case Subshell(body: List[Stmt], redirects: List[Redirect])
  case Group(body: List[Stmt], redirects: List[Redirect])

  /** `commands &`, and `pidVar=$!`, which declares the variable. */
  case Background(andOr: AndOr, pidVar: String, scopeId: ScopeId)
  case Wait(pids: List[Word])
  case Shift(count: Option[Word])
  case SetPositional(args: List[ArgItem])
  case ExecRedirects(redirects: List[Redirect])

  /** A new folder for temporary files, and a variable with its path. Its name is `prefix`, a dot and six random characters. The
    * script removes it when it ends.
    */
  case TempDir(prefix: String, name: String, scopeId: ScopeId)

  /** `. path`, which runs the commands of another file in this shell. */
  case Source(path: Word)

  /** Statements of the author, which stand in the script as they are written here. `calls` are the functions that they call: nothing
    * else would tell that the script needs them.
    */
  case RawSh(snippet: String, calls: List[WordPart])

  /** `action` runs when one of the signals comes. */
  case Trap(action: List[Stmt], signals: List[Signal])
  case ResetTrap(signals: List[Signal])

  /** None is the innermost loop. */
  case Break(levels: Option[Int])
  case Continue(levels: Option[Int])

  /** Left is a status known here, and Right one that the shell knows. */
  case Exit(code: Either[Int, Word])
  case Return(code: Either[Int, Word])
