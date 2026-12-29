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
  case SpecialParam(symbol: String)
  case BinOp(left: ArithExpr, op: String, right: ArithExpr)

/** What a shell word is made of. */
private[emitsh] enum WordPart:
  case Lit(value: String)

  /** `ownerScopeId` is None for an environment variable, which no scope of the script declares. */
  case VarRef(name: String, ownerScopeId: Option[ScopeId])

  /** `$1`, `$#`, `$$` and the like, without the dollar sign. */
  case SpecialParam(symbol: String)
  case Capture(andOr: AndOr)
  case Arith(expr: ArithExpr)

/** One shell word: it reaches a command as one argument, whatever it holds. */
private[emitsh] final case class Word(parts: List[WordPart])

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

private[emitsh] enum Fd:
  case Stdin, Stdout, Stderr
  case Custom(num: Int)

private[emitsh] enum Redirect:
  case ToFile(fd: Fd, path: Word, append: Boolean)
  case FromFile(fd: Fd, path: Word)

  /** `from` becomes a copy of `to`: `2>&1` is Dup(Stderr, Stdout). */
  case Dup(from: Fd, to: Fd, isInput: Boolean = false)
  case Close(fd: Fd)

/** A command that can have redirections of its own. */
private[emitsh] sealed trait Redirectable:
  this: Pipeline =>

  /** In the order they were written: the shell applies them left to right. */
  def redirects: List[Redirect]

  /** The same command with one more redirection, after those it has. */
  def redirected(next: Redirect): Pipeline & Redirectable = this match
    case c: Pipeline.Cmd          => c.copy(redirects = redirects :+ next)
    case c: Pipeline.ReadInto     => c.copy(redirects = redirects :+ next)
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
  case CallExternFn(name: String, args: List[ArgItem], redirects: List[Redirect]) extends Pipeline, Redirectable
  case Pipe(left: Pipeline, right: Pipeline)

private[emitsh] enum AndOr:
  case Single(p: Pipeline)
  case And(left: AndOr, right: AndOr)
  case Or(left: AndOr, right: AndOr)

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

  /** The first value of a variable, which it declares. */
  case Assign(name: String, scopeId: ScopeId, value: AssignRhs)

  /** A new value for a variable; `ownerScopeId` is the scope that declared it. */
  case Reassign(name: String, ownerScopeId: Option[ScopeId], value: AssignRhs)

  /** `name=$?`, which declares the variable if `isDecl`. A statement, because every command overwrites `$?`. */
  case SaveLastStatus(name: String, scopeId: ScopeId, isDecl: Boolean)

  /** Left is a status known here, and Right one that the shell knows. */
  case Exit(code: Either[Int, Word])
