package emitsh.compiler

import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import emitsh.ast.*

/** Follows the statements of a script in the order in which the shell reaches them, and records what is wrong.
  *
  * A shell knows a variable by its name alone, so the name counts here, and not the Scala value that stands for it: two
  * variables of one name would let text into a `Var[Num]`, and Bash runs the commands in a text that it calculates with.
  */
private[compiler] final class Statements(context: String, errors: ListBuffer[ScriptError]):
  private type Handle = (String, ScopeId)

  /** What holds before a statement: the variables that surely have a value there, and the names whose value is a text that
    * `parseNum` has not found to be a number. What a block changes ends with it, because the block may not run.
    */
  private final case class State(visible: Set[Handle], unchecked: Set[String])

  /** Every name that the script has defined so far, in blocks that have ended as well: their variables are still there. */
  private val names   = mutable.Set.empty[String]
  private val defined = mutable.Set.empty[Handle]

  def check(main: List[Stmt]): Unit =
    val _ = block(main, State(Set.empty, Set.empty))

  private def block(stmts: List[Stmt], before: State): State = stmts.foldLeft(before)(statement)

  private def statement(before: State, stmt: Stmt): State = stmt match
    case Stmt.Run(commands) =>
      words(commands, before)
      before
    case Stmt.Exit(code) =>
      code.fold(checkStatus, words(_, before))
      before
    case Stmt.Assign(name, scopeId, value) =>
      val after = assign(name, value, before, () => define(name))
      declared(name, scopeId, after)
    case Stmt.Reassign(name, owner, value) =>
      owner.foreach(use(name, _, before))
      assign(name, value, before, () => ())
    case Stmt.SaveLastStatus(name, scopeId, isDecl) =>
      if isDecl then define(name) else use(name, scopeId, before)
      val after = before.copy(unchecked = before.unchecked - name)
      if isDecl then declared(name, scopeId, after) else after

  private def declared(name: String, scopeId: ScopeId, after: State): State =
    defined += ((name, scopeId))
    after.copy(visible = after.visible + ((name, scopeId)))

  /** The shell evaluates the value first, so it can still read what had the name before. `define` is called next, when the
    * name stands for the variable of the script.
    */
  private def assign(name: String, value: AssignRhs, before: State, define: () => Unit): State = value match
    case AssignRhs.WordRhs(word, fallback) =>
      words(word, before)
      define()
      val _ = block(fallback, before)
      // Bash skips an assignment that divides by zero, and the variable keeps what it had.
      if canFail(word) then before else before.copy(unchecked = before.unchecked - name)
    case AssignRhs.ParseNumRhs(source, _, onInvalid) =>
      words(source, before)
      define()
      invalid(name, onInvalid, before.copy(unchecked = before.unchecked + name))
      before.copy(unchecked = before.unchecked - name)

  /** Every path through the fallback of `parseNum` must end the script or give the variable a number. */
  private def invalid(name: String, fallback: NumFallback, before: State): Unit = fallback match
    case NumFallback.Abort(body) =>
      val _ = block(body, before)
      if !body.lastOption.exists(ends) then
        error(
          ErrorCode.NonTerminatingFallback,
          s"the script can go on after the orElse of parseNum, and \"$name\" would hold a text that is no number",
          "End the block with exit(1). To go on with another number, use orDefault in place of orElse.",
        )
    case NumFallback.Default(prelude, value) =>
      words(value, block(prelude, before))
      if canFail(value) then
        error(
          ErrorCode.NonTerminatingFallback,
          s"the default of parseNum divides by a number that could be zero. Bash would then skip it, and \"$name\" would hold a text " +
            "that is no number",
          "Give the result of the division to a variable with define first, and use that as the default.",
        )

  /** Checks a word, or commands, and everything inside. */
  private def words(node: Word | AndOr, before: State): Unit = Tree.all(List(node)).foreach:
    case ArithExpr.BinOp(_, "/" | "%", ArithExpr.Lit("0")) =>
      error(
        ErrorCode.DivisionByZero,
        "a number is divided by an Int that is 0",
        "Compute a divisor that is not zero, or leave the division out for a zero.",
      )
    case Pipeline.ReadInto(name, owner, _, _, _) => use(name, owner, before)
    case WordPart.VarRef(name, owner)            => read(name, owner, before)
    case ArithExpr.VarRef(name, owner)           => read(name, Some(owner), before)
    case _                                       => ()

  private def read(name: String, owner: Option[ScopeId], before: State): Unit =
    owner.foreach(use(name, _, before))
    if before.unchecked(name) then
      once(
        ErrorCode.UncheckedNumRead,
        s"the fallback of parseNum reads \"$name\", which holds the text that is no number at that moment, and no longer its old value",
        s"To keep the old value, check the text in a variable of its own, as in val checked = define(\"checked\", parseNum(...) " +
          s"orDefault $name), and then write $name := checked. To print the text, give it to a variable first, as in val text = " +
          "define(\"text\", ...), and read that.",
      )
    else if owner.isEmpty && names(name) then
      once(
        ErrorCode.DuplicateLocalVar,
        s"envVar reads \"$name\" of the environment after the script has defined its own \"$name\", which has taken its place",
        "Use the variable that define gave back. If the value of the environment is needed later, define another name, or give it to a " +
          "variable of another name first.",
      )

  /** A variable is there if its definition has run before, in this block or in one around it. */
  private def use(name: String, owner: ScopeId, before: State): Unit =
    if !before.visible((name, owner)) then
      if defined((name, owner)) then
        once(
          ErrorCode.CrossScopeVarLeak,
          s"\"$name\" is defined in a block that has ended, and is used after it. If the block did not run, the shell would take the " +
            "value from the environment",
          s"Define it before the block, and give it another value inside with $name := ...",
        )
      else
        once(
          ErrorCode.CrossScopeVarLeak,
          s"\"$name\" is not defined in this script before it is used here. It belongs to another script, or to a block that was not " +
            "given to this one",
          "Define it in this script. A script gets a value from another one as an argument, or through the environment.",
        )

  private def define(name: String): Unit =
    if !names.add(name) then
      once(
        ErrorCode.DuplicateLocalVar,
        s"\"$name\" is defined twice, and the shell has only one variable of that name, also across blocks",
        s"Give the variable that is there another value with $name := ..., or define the second one under another name. A variable that " +
          "a loop or a helper of Scala sets again and again is defined before it.",
      )

  private def checkStatus(code: Int): Unit =
    if code < 0 || code > 255 then
      error(
        ErrorCode.InvalidExitCode,
        s"exit status $code is outside 0 to 255, the range the shell has",
        "Compute a status in that range before it is passed to exit.",
      )

  private def ends(stmt: Stmt): Boolean = stmt match
    case Stmt.Exit(Right(code)) => !canFail(code)
    case Stmt.Exit(Left(_))     => true
    case _                      => false

  /** Bash skips a command with a division by zero in it, `exit` as well, and goes on. */
  private def canFail(word: Word): Boolean = Tree.all(List(word)).exists:
    case ArithExpr.BinOp(_, "/" | "%", divisor) => !divisor.isInstanceOf[ArithExpr.Lit]
    case _                                      => false

  private def error(code: ErrorCode, message: String, hint: String): Unit = errors += ScriptError(code, message, context, hint)

  /** One mistake with a variable shows wherever the variable is used, and is reported for the first use. */
  private def once(code: ErrorCode, message: String, hint: String): Unit =
    val found = ScriptError(code, message, context, hint)
    if !errors.contains(found) then errors += found
