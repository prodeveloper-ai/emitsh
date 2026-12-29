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

/** What a shell word is made of. */
private[emitsh] enum WordPart:
  case Lit(value: String)

  /** `ownerScopeId` is None for an environment variable, which no scope of the script declares. */
  case VarRef(name: String, ownerScopeId: Option[ScopeId])

  /** `$1`, `$#`, `$?` and the like, without the dollar sign. */
  case SpecialParam(symbol: String)
  case Capture(andOr: AndOr)

/** One shell word: it reaches a command as one argument, whatever it holds. */
private[emitsh] final case class Word(parts: List[WordPart])

private[emitsh] object Word:
  def apply(part: WordPart): Word = Word(List(part))
  def lit(value: String): Word    = Word(WordPart.Lit(value))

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

private[emitsh] enum Stmt:
  case Run(andOr: AndOr)
