package emitsh

import emitsh.ast as Ast
import emitsh.macros.Checked
import emitsh.types.{WordExpr, argItem}

/** Values and operations for the suites that see emitsh from outside. They are made here, with the
  * constructors a caller cannot reach, and stand for the parts of the DSL that do not exist yet: each
  * operation has the signature of its kind, so a suite tests the types and not the operation.
  */
object Fixtures:
  private def word[A <: Str](text: String): Expr[A] = new WordExpr(Ast.Word.lit(text))

  val text: Expr[Str]                 = word("some text")
  val number: Expr[Num]               = word("42")
  val file: Expr[Path]                = word("/etc/hosts")
  val firstArg: PositionalParam[Path] = new PositionalParam(1)

  private val scope          = Ast.ScopeId.fresh()
  val textVar: Var[Str]      = new Var("text", scope)
  val numberVar: Var[Num]    = new Var("number", scope)
  val fileVar: Var[Path]     = new Var("file", scope)
  val files: ArrayVar[Path]  = new ArrayVar("files", scope)
  val customFd: RedirectSpec = new RedirectSpec(Ast.Redirect.Dup(Ast.Fd.Custom(3), Ast.Fd.Stdout))

  def unset(target: EnvVar[?]): String                                  = target.name
  def fileTest(path: Expr[Path]): Ast.Word                              = path.word
  def lessThan(left: NumArg, right: NumArg): (Ast.ArgItem, Ast.ArgItem) = (argItem(left), argItem(right))

  /** An operation that needs more than any target gives: it writes one statement. */
  def bashOp(command: AndOr[?])(using b: Builder[Bash32, Capability]): Unit  = b.emit(Ast.Stmt.Run(command.ast))
  def mktempOp(command: AndOr[?])(using b: Builder[Posix2017, Mktemp]): Unit = b.emit(Ast.Stmt.Run(command.ast))

  /** A block combinator, with its parameter lists in the order that ARCHITECTURE.md, section 3.2, requires.
    * It writes what is inside it into the block around it.
    */
  def nested[T <: ShellTarget, C <: Capability](using b: Builder[T, C])(body: Builder[T, C] ?=> Unit): Unit =
    b.block(body).foreach(b.emit)

  /** What a consumer of a token gets, wherever the token comes from. */
  def tokenValue[Rule, V](token: Checked[Rule, V]): V = token.proven
