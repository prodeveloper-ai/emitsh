package emitsh.dsl

import scala.annotation.{implicitNotFound, targetName}
import scala.util.NotGiven
import emitsh.ast as Ast
import emitsh.ast.{ArithExpr, WordPart}
import emitsh.macros.{Checked, IdentMacro, LiteralMacro, TypeMacro}
import emitsh.types.*

/** A path written here, such as `path("/etc/hosts")`. */
def path(text: String): Expr[Path] = new WordExpr(Ast.Word.lit(text))

extension (sc: StringContext)
  /** One word made of texts and values: `str"--add-dir=$dir"`. Whatever the values hold, it stays one word.
    *
    * Not to be confused with `s"..."` of Scala, which knows no value of a script, and throws.
    */
  def str(args: Arg*): Expr[Str] =
    val texts = sc.parts.map(part => Ast.Word.lit(StringContext.processEscapes(part))).toList
    new WordExpr(Ast.Word.concat(texts.head :: args.toList.map(wordOf).zip(texts.tail).flatMap((a, t) => List(a, t))))

extension (dir: Expr[Path])
  /** A path inside this one: `dir / "sub"`. */
  @targetName("child")
  def /(name: Arg): Expr[Path] =
    // Two slashes at the start of a path are not one on every system: //x is a network share in Git Bash.
    val slash = dir.word.parts.lastOption match
      case Some(WordPart.Lit(text)) if text.endsWith("/") => Nil
      case _                                              => List(Ast.Word.lit("/"))
    new WordExpr(Ast.Word.concat(dir.word :: slash ::: List(wordOf(name))))

/** `$0`: the path the script was started by, as the caller wrote it.
  *
  * Its folder is not always the one the script is in. Started through a symbolic link to the file, the script sees
  * the folder of the link. Started as `bash name.sh`, with Bash finding name.sh on PATH, it sees no folder at all, and
  * `dirname(scriptPath)` is the current directory of the caller.
  */
val scriptPath: Expr[Path] = special("0")

/** `$#`: how many arguments the script or function got. */
val argCount: Expr[Num] = special("#")

/** Never compiles: it only explains what to write instead. A value that means `$?` could be used after another command,
  * and give the status of that one.
  */
inline def lastStatus: Expr[Num] = scala.compiletime.error(
  "$? is no value that can be kept: every command overwrites it. Save it with a statement, right after the command: " +
    "val status = defineLastStatus(\"status\"), or saveLastStatus(status) for a variable that is there already (FR-2)."
)

/** `$$`: the process id of the shell that runs the script, also inside a capture or a pipe. */
val shellPid: Expr[Num] = special("$")

private def special[A <: Str](symbol: String): Expr[A] = new WordExpr(Ast.Word(WordPart.SpecialParam(symbol, None)))

/** `$1`, `$2` and so on: an argument of the script. The type is the author's claim: the caller can pass anything.
  * So it cannot be a number, which is read as `parseNum(arg[Str](1)) orElse exit(1)`.
  * With `set -u` the script ends with an error when the argument is missing.
  */
inline def arg[A <: Str](index: Int): PositionalParam[A] = checkedArg(TypeMacro.checkReadable[A]("arg"), index)

/** What [[arg]] expands to in the caller's code; only its check can make the token. */
def checkedArg[A <: Str](claim: Checked[TypeMacro.Readable[A], String], index: Int): PositionalParam[A] =
  claim.proven
  if index < 1 then
    throw IllegalArgumentException(
      s"there is no argument $index: arguments are counted from 1. For the path of the script use scriptPath."
    )
  new PositionalParam(index)

/** A variable that the script takes from its environment, with the type the author expects (SR-4). The type is a
  * claim, as in [[arg]], and with `set -u` the script ends with an error when the variable is not set.
  */
inline def envVar[A <: Str](inline name: String)(using
    // An EnvVar is invariant, so without this the compiler would take a type that was left out for Str.
    @implicitNotFound(
      "envVar needs the type of the variable: write envVar[Str](\"NAME\") for any text, or a more exact type such as envVar[Path](\"HOME\")."
    )
    stated: NotGiven[A =:= Nothing]
): EnvVar[A] =
  checkedEnvVar(TypeMacro.checkReadable[A]("envVar"), IdentMacro.checkEnvVarName(name))

/** What [[envVar]] expands to in the caller's code; only its checks can make the tokens. */
def checkedEnvVar[A <: Str](
    claim: Checked[TypeMacro.Readable[A], String],
    name: Checked[IdentMacro.EnvVarName, String],
): EnvVar[A] =
  claim.proven
  new EnvVar(name.proven)

/** Checks in the script that a text is an integer: `define("port", parseNum(envVar[Str]("PORT")) orElse exit(1))`.
  *
  * An integer is `0`, or digits that do not start with 0, with or without one `-` before them. So `010` is refused, which
  * the shell would read as 8, and so are `+5` and an empty text. With `trim` spaces and tabs around the integer are
  * dropped, as `wc -l` prints them on macOS. How large the integer is, is not checked.
  *
  * A capture that fails counts as no integer, whatever it printed. Its exit status is not known to the fallback.
  */
def parseNum(value: Expr[Str] | Capture[Str], trim: Boolean = false): NumCheck = value match
  case expr: Expr[?]       => new NumCheck(expr.word, trim)
  case capture: Capture[?] => new NumCheck(capture.word, trim)

/** What commands print, as one word without the trailing newlines: `$(...)`. It is the whole value of a variable, as in
  * `define("here", capture(pwd()) orElse exit(1))`, because only there does the shell look at the exit status.
  *
  * The status of a pipe is that of its last command, unless `pipefail` is on, as it is by default for Bash. So
  * `capture(cmd("cat", file) | cmd("sort"))` is refused where a failure of `cat` would go unnoticed. Take what `cat` prints into a
  * variable, and feed `sort` with `echo(variable) | cmd("sort")`; or write [[Capture.unsafeLastStatus]].
  */
def capture[A <: Str](commands: AndOr[A]): Capture[A] =
  HereDoc.checkCaptured(commands.ast)
  new Capture(commands.ast, anyPipe = false)

/** A pattern as the shell knows it: `*` is any text, `?` any character, `[abc]` or `[a-z]` one of these, and `[!abc]` any
  * other. Every other character stands for itself, a backslash too. What a range such as `[a-z]` holds depends on the locale;
  * `[[:lower:]]` says it, and so does a list of the characters. dash takes a letter such as é for two characters.
  */
def glob(pattern: String): Pattern =
  val _ = Ast.Word.lit(pattern)
  val _ = Pattern.pieces(pattern)
  new Pattern(Ast.CasePattern.Glob(pattern))

/** A pattern that matches this text and nothing else, `*` and `?` included. */
def lit(text: String): Pattern =
  val _ = Ast.Word.lit(text)
  new Pattern(Ast.CasePattern.Literal(text))

// Integer arithmetic, written `$((...))`. Division drops the fraction, and a leading zero means octal, as
// everywhere in the shell. A divisor is a number written here, or a NonZero.
extension (left: Expr[Num])
  def +(right: NumArg): Expr[Num] = arithmetic(left, "+", right)
  def -(right: NumArg): Expr[Num] = arithmetic(left, "-", right)
  def *(right: NumArg): Expr[Num] = arithmetic(left, "*", right)
  @targetName("divide")
  inline def /(inline right: NumArg): Expr[Num] = checkedDivision(left, "/", LiteralMacro.checkDivisor(right))
  inline def %(inline right: NumArg): Expr[Num] = checkedDivision(left, "%", LiteralMacro.checkDivisor(right))

extension (left: Int)
  @targetName("plus") def +(right: Expr[Num]): Expr[Num]                  = arithmetic(left, "+", right)
  @targetName("minus") def -(right: Expr[Num]): Expr[Num]                 = arithmetic(left, "-", right)
  @targetName("times") def *(right: Expr[Num]): Expr[Num]                 = arithmetic(left, "*", right)
  @targetName("divided") inline def /(inline right: Expr[Num]): Expr[Num] =
    checkedDivision(left, "/", LiteralMacro.checkDivisor(right))
  @targetName("modulo") inline def %(inline right: Expr[Num]): Expr[Num] =
    checkedDivision(left, "%", LiteralMacro.checkDivisor(right))

/** What `/` and `%` expand to in the caller's code; only their check can make `right`. */
def checkedDivision(left: NumArg, op: "/" | "%", right: Checked[LiteralMacro.Divisor, NumArg]): Expr[Num] =
  arithmetic(left, op, right.proven)

private def arithmetic(left: NumArg, op: String, right: NumArg): Expr[Num] =
  new WordExpr(Ast.Word(WordPart.Arith(ArithExpr.BinOp(operand(left), op, operand(right)))))

private def operand(value: NumArg): ArithExpr =
  wordOf(value).parts match
    case List(WordPart.Lit(text))                   => ArithExpr.Lit(text)
    case List(WordPart.VarRef(name, Some(owner)))   => ArithExpr.VarRef(name, owner)
    case List(WordPart.SpecialParam(symbol, owner)) => ArithExpr.SpecialParam(symbol, owner)
    case List(WordPart.Arith(expr))                 => expr
    case List(part: WordPart.ParamExpand)           => ArithExpr.Expand(part)
    // Text from outside, captures, and words of several parts are no numbers.
    case parts => throw IllegalStateException(s"this is no number: $parts")
