package emitsh.compiler

import scala.annotation.tailrec
import emitsh.Product
import emitsh.ast.*
import emitsh.macros.IdentMacro
import emitsh.target.TargetId

/** Stage 4: writes a script as shell text. It decides nothing: every construct has one form. */
private[emitsh] object Render:
  private[compiler] def apply(script: LinkedScript, config: CompileConfig): String =
    val renderer = new Render(config.indentWidth)
    val header   = List(script.targetId.shebang) ++ portability(script, config) ++ options(script, config)
    val body     = renderer.statements(script.main)
    (header ++ (if body.isEmpty then Nil else "" :: body)).map(_ + "\n").mkString

  private def portability(script: LinkedScript, config: CompileConfig): Option[String] =
    val caps = if script.caps.ids.isEmpty then "" else script.caps.ids.mkString(" caps=", ",", "")
    Option.when(config.emitPortabilityHeader)(s"${Product.headerPrefix}target=${script.targetId.headerId}$caps")

  private def options(script: LinkedScript, config: CompileConfig): Option[String] =
    val chosen   = config.protectiveOptions
    val pipefail = chosen.pipefail.getOrElse(script.targetId != TargetId.Posix2017)
    val letters  = (if chosen.errexit then "e" else "") + (if chosen.nounset then "u" else "") + (if pipefail then "o" else "")
    Option.when(letters.nonEmpty)(s"set -$letters${if pipefail then " pipefail" else ""}")

  /** A text that means itself to the shell, wherever a word stands except as the name of a command. */
  private val Inert = "[A-Za-z0-9_./:@%+,=-]+".r

  /** A text as one word: bare when the shell sees nothing special in it, else in single quotes. */
  def literal(text: String): String = if Inert.matches(text) then text else singleQuoted(text)

  private def singleQuoted(text: String): String = "'" + text.replace("'", "'\\''") + "'"

  /** The same for the name of a command, where `a=b` would assign a variable and `if` start a statement. */
  private def commandName(text: String): String =
    if text.contains('=') || IdentMacro.ReservedWords(text) then singleQuoted(text) else literal(text)

  /** With these, the script would keep the variable of `NAME=value command` in dash, BusyBox or `bash --posix`:
    * POSIX has it so for its special builtins, BusyBox adds `source`, and dash and BusyBox add `local`.
    */
  private val KeepsEnv = IdentMacro.SpecialBuiltins ++ Set(":", ".", "source", "local")

  /** The part of a list that stands first, and the others with the operator before each. A loop, because a list
    * that a program made can have thousands of commands.
    */
  @tailrec
  private def chain(commands: AndOr, rest: List[(String, AndOr)]): (Pipeline, List[(String, AndOr)]) = commands match
    case AndOr.Single(p)        => (p, rest)
    case AndOr.And(left, right) => chain(left, ("&&", right) :: rest)
    case AndOr.Or(left, right)  => chain(left, ("||", right) :: rest)

private final class Render(indentWidth: Int):
  import Render.*

  /** One entry for each statement line. A quoted text can hold newlines of its own, and must stay as it is, so
    * an entry is indented at its start only.
    */
  def statements(stmts: List[Stmt]): List[String] = stmts.flatMap(statement)

  private def statement(stmt: Stmt): List[String] = stmt match
    case Stmt.Run(commands)              => List(andOr(commands))
    case Stmt.Assign(name, _, value)     => assign(name, value)
    case Stmt.Reassign(name, _, value)   => assign(name, value)
    case Stmt.SaveLastStatus(name, _, _) => List(s"$name=$$?")
    case Stmt.Exit(Left(code))           => List(s"exit $code")
    case Stmt.Exit(Right(code))          => List(s"exit ${argument(code)}")

  private def assign(name: String, value: AssignRhs): List[String] = value match
    case AssignRhs.WordRhs(word, orElse)                => fallback(assignment(name, word), orElse)
    case AssignRhs.ParseNumRhs(source, trim, onInvalid) => read(name, source) :: trimmed(name, trim) ::: check(name, onInvalid)

  /** A capture that fails must not leave what it printed: `12` before an error is no answer. */
  private def read(name: String, source: Word): String =
    val captures = Tree.all(List(source)).exists { case WordPart.Capture(_) => true; case _ => false }
    assignment(name, source) + (if captures then s" || $name=''" else "")

  /** Drops the longest run of blanks at the start, and then at the end. */
  private def trimmed(name: String, trim: Boolean): List[String] =
    if trim then List(s"$name=$${$name#\"$${$name%%[![:blank:]]*}\"}", s"$name=$${$name%\"$${$name##*[![:blank:]]}\"}") else Nil

  /** The digits are listed, because `[!0-9]` lets digits of other scripts through where Bash 5 sorts by the locale. */
  private def check(name: String, onInvalid: NumFallback): List[String] =
    val pattern = "''|*[!0123456789]*|0?*)"
    val stmts = onInvalid match
      case NumFallback.Abort(body)             => body.map(Left(_))
      case NumFallback.Default(prelude, value) => prelude.map(Left(_)) :+ Right(assignment(name, value))
    val arm = stmts match
      case List(Right(line))                        => List(s"$pattern $line ;;")
      case List(Left(single)) if isOneLine(single) => List(s"$pattern ${statement(single).mkString} ;;")
      case several =>
        val body = several.flatMap(_.fold(statement, List(_)))
        pattern :: (body :+ ";;").map(" " * indentWidth + _)
    s"case \"$${$name#-}\" in" :: arm.map(" " * indentWidth + _) ::: List("esac")

  /** Whether a statement is one simple command, so that it can follow `||` without braces. */
  private def isOneLine(stmt: Stmt): Boolean = stmt match
    case Stmt.Exit(_) | Stmt.Run(AndOr.Single(_)) | Stmt.SaveLastStatus(_, _, _) => true
    case Stmt.Assign(_, _, AssignRhs.WordRhs(_, Nil))                            => true
    case Stmt.Reassign(_, _, AssignRhs.WordRhs(_, Nil))                          => true
    case _                                                                       => false

  /** `name=$(...) || fallback`. The shell gives `&&` and `||` the same precedence, so only a single command can
    * follow without braces: in `x=$(a) || b && c`, c would also run when a succeeds.
    */
  private def fallback(assignment: String, stmts: List[Stmt]): List[String] = stmts match
    case Nil => List(assignment)
    case List(single) if isOneLine(single) => List(s"$assignment || ${statement(single).mkString}")
    case several => s"$assignment || {" :: block(several) ::: List("}")

  private def block(stmts: List[Stmt]): List[String] = statements(stmts).map(" " * indentWidth + _)

  /** The shell neither splits the value of an assignment nor expands `*` in it, so a single expansion needs no
    * quotes: `dir=$(pwd -P)`.
    */
  private def assignment(name: String, value: Word): String = normal(value) match
    case List(part) if !part.isInstanceOf[WordPart.Lit] => s"$name=${expansion(part, None)}"
    case _                                              => s"$name=${argument(value)}"

  // Commands ------------------------------------------------------------------------------------------------

  /** The shell reads `&&` and `||` from left to right with one precedence, so what is grouped on the left needs
    * no braces, and a list on the right does.
    */
  private def andOr(commands: AndOr): String =
    val (first, rest) = chain(commands, Nil)
    (pipeline(first) :: rest.map((op, right) => s"$op ${rightOperand(right)}")).mkString(" ")

  private def rightOperand(commands: AndOr): String = commands match
    case AndOr.Single(p) => pipeline(p)
    case list            => s"{ ${andOr(list)}; }"

  private def pipeline(p: Pipeline): String = p match
    case Pipeline.Pipe(left, right) => s"${pipeline(left)} | ${pipeline(right)}"
    case Pipeline.Cmd(env, program, args, redirects) =>
      val name = normal(program) match
        case Nil                       => literal("")
        case List(WordPart.Lit(text)) => commandName(text)
        // All of it in quotes: in a="$x" the bare start would make it an assignment.
        case parts => doubleQuoted(parts)
      val plain = if env.nonEmpty && keepsEnv(program) then List("command", name) else List(name)
      line(env.map(assignment) ::: plain ::: args.map(item), redirects)
    case Pipeline.CallExternFn(name, args, redirects) => line(name :: args.map(item), redirects)
    case Pipeline.ReadInto(target, _, rawMode, nulDelimited, redirects) =>
      val read = if rawMode then List("read") else List("IFS=", "read", "-r")
      line(read ::: (if nulDelimited then List("-d", "''") else Nil) ::: List(target), redirects)

  private def keepsEnv(program: Word): Boolean = normal(program) match
    case List(WordPart.Lit(text)) => KeepsEnv(text)
    case _                        => false

  private def line(words: List[String], redirects: List[Redirect]): String = (words ::: redirects.map(redirect)).mkString(" ")

  private def item(arg: ArgItem): String = arg match
    case ArgItem.Single(word) => argument(word)
    // "$@" alone fails under set -u in some old shells when there are no arguments.
    case ArgItem.AllPositional => "${1+\"$@\"}"

  private def redirect(r: Redirect): String = r match
    case Redirect.ToFile(fd, path, append)  => s"${number(fd, Fd.Stdout)}${if append then ">>" else ">"}${argument(path)}"
    case Redirect.FromFile(fd, path)        => s"${number(fd, Fd.Stdin)}<${argument(path)}"
    case Redirect.Dup(from, to, isInput)    => s"${number(from, default(isInput))}${if isInput then "<&" else ">&"}${number(to)}"
    case Redirect.Close(fd)                 => s"${number(fd, Fd.Stdout)}>&-"

  private def default(isInput: Boolean): Fd = if isInput then Fd.Stdin else Fd.Stdout

  /** The number of a file descriptor, left out where it is the one the operator stands for. */
  private def number(fd: Fd, default: Fd): String = if fd == default then "" else number(fd)

  private def number(fd: Fd): String = fd match
    case Fd.Stdin       => "0"
    case Fd.Stdout      => "1"
    case Fd.Stderr      => "2"
    case Fd.Custom(num) => num.toString

  // Words ---------------------------------------------------------------------------------------------------

  /** The parts without empty texts, and with neighbouring texts joined. */
  private def normal(word: Word): List[WordPart] =
    word.parts.foldRight(List.empty[WordPart]):
      case (WordPart.Lit(""), rest)                    => rest
      case (WordPart.Lit(a), WordPart.Lit(b) :: rest) => WordPart.Lit(a + b) :: rest
      case (part, rest)                                => part :: rest

  /** A word that the shell neither splits nor expands as a pattern. A plain start stays outside the quotes, as
    * people write it: `--add-dir="$dir/sub"`.
    */
  private def argument(word: Word): String = normal(word) match
    case Nil                                           => literal("")
    case List(WordPart.Lit(text))                      => literal(text)
    case WordPart.Lit(start) :: rest if Inert.matches(start) => start + doubleQuoted(rest)
    case parts                                         => doubleQuoted(parts)

  private def doubleQuoted(parts: List[WordPart]): String =
    val following = parts.drop(1).map {
      case WordPart.Lit(text) => text.headOption
      case _                  => None
    } :+ None
    parts.zip(following).map(expansion(_, _)).mkString("\"", "", "\"")

  /** One part as it stands inside double quotes. `next` is the character after it, when it is a literal one. */
  private def expansion(part: WordPart, next: Option[Char]): String = part match
    case WordPart.Lit(text)            => text.flatMap(c => if "\\$`\"".contains(c) then s"\\$c" else c.toString)
    case WordPart.VarRef(name, _)      => if next.exists(extendsName) then s"$${$name}" else s"$$$name"
    case WordPart.SpecialParam(symbol) => special(symbol, next)
    case WordPart.Capture(commands)    => s"$$(${andOr(commands)})"
    case WordPart.Arith(expr)          => s"$$((${arithmetic(expr)}))"

  /** POSIX names are ASCII, but a shell that asks its locale may take any letter for a part of the name. */
  private def extendsName(c: Char): Boolean = c == '_' || c.isLetterOrDigit || c > 127

  private def special(symbol: String, next: Option[Char]): String =
    val braces = symbol match
      // $10 is $1 and a zero.
      case number if number.forall(_.isDigit) => number.length > 1 || next.exists(c => c >= '0' && c <= '9')
      // Bash looks for the end of ${, $( and $[ before it sees that the dollar belongs to $$.
      case "$" => next.exists("{([".contains(_))
      case _   => false
    if braces then s"$${$symbol}" else s"$$$symbol"

  private def arithmetic(expr: ArithExpr): String = expr match
    case ArithExpr.BinOp(left, op, right) => s"${arithmeticOperand(left)} $op ${arithmeticOperand(right)}"
    case ArithExpr.Lit(value)             => value
    // By its name the value counts as one operand, also when it is negative.
    case ArithExpr.VarRef(name, _)       => name
    case ArithExpr.SpecialParam(symbol)  => special(symbol, None)

  private def arithmeticOperand(expr: ArithExpr): String = expr match
    case ArithExpr.BinOp(_, _, _) => s"(${arithmetic(expr)})"
    case single                   => arithmetic(single)
