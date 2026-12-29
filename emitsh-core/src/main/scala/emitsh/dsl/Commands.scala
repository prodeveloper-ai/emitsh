package emitsh.dsl

import emitsh.ast as Ast
import emitsh.ast.WordPart
import emitsh.types.*

/** Any program with any arguments. Each argument reaches the program as it is written here, as one word. */
def cmd(program: String | Expr[Path], args: WordArg*): Command[Str] = Command.of(wordOf(program), args)

/** Goes to a directory: `CDPATH='' cd -- dir`.
  *
  * With CDPATH set, `cd` looks a relative path up in other directories first, and prints where it went.
  *
  * A path that is only known when the script runs is taken as `cd` takes it: `-` is the previous directory, and
  * an empty path changes nothing.
  */
def cd(dir: Expr[Path]): Command[Silent] =
  val target = dir.word.parts match
    case List(WordPart.Lit("-")) => path("./-")
    case _                       => dir
  Command.of[Silent](Ast.Word.lit("cd"), Seq("--", target)).withEnv("CDPATH", "")

/** The current directory, with symbolic links resolved: `pwd -P`. */
def pwd(): Command[Path] = Command.of(Ast.Word.lit("pwd"), Seq("-P"))

/** The directory part of a path: `dirname -- path`. In a capture, a name that ends in a newline loses it. */
def dirname(path: Expr[Path]): Command[Path] = Command.of(Ast.Word.lit("dirname"), Seq("--", path))

/** The last part of a path: `basename -- path`. */
def basename(path: Expr[Path]): Command[Str] = Command.of(Ast.Word.lit("basename"), Seq("--", path))

/** Prints its arguments as `format` says: `printf("%s\n", name)`. The format is a text of the script's author,
  * because the shell would read `%` and `\` in a value from outside as instructions.
  *
  * A newline or a tab in the format is written `\n` or `\t`, which `printf` reads as the same.
  */
def printf(format: String, args: WordArg*): Command[Str] =
  Command.of(Ast.Word.lit("printf"), operands(oneLine(format)) ++ args)

private def oneLine(format: String): String =
  val out     = StringBuilder()
  var escaped = false // The character follows a backslash that belongs to it.
  for c <- format do
    c match
      case '\n' if !escaped => out ++= "\\n"
      case '\t' if !escaped => out ++= "\\t"
      case _                => out += c
    escaped = c == '\\' && !escaped
  out.result()

/** Prints its arguments, with spaces between them and a newline at the end.
  *
  * It is written with `printf`, because the `echo` of dash reads backslashes in its arguments and the one of Bash
  * does not.
  */
def echo(args: Arg*): Command[Str] =
  val line = args.map(wordOf).toList match
    case Nil           => Ast.Word.lit("")
    case first :: rest => Ast.Word.concat(first :: rest.flatMap(word => List(Ast.Word.lit(" "), word)))
  printf("%s\n", new WordExpr(line))

/** Succeeds. */
val trueCmd: Command[Silent] = Command.of(Ast.Word.lit("true"), Nil)

/** Fails with status 1. */
val falseCmd: Command[Silent] = Command.of(Ast.Word.lit("false"), Nil)

/** Succeeds when the shell finds a command of this name, and prints nothing: `command -v name >/dev/null 2>&1`.
  *
  * It takes no path, because dash and BusyBox find any file or directory there. For one use
  * `cmd("test", "-f", file) && cmd("test", "-x", file)`.
  */
def commandCheck(name: Arg): SilencedCmd =
  if wordOf(name).parts.exists { case WordPart.Lit(text) => text.contains('/'); case _ => false } then
    throw IllegalArgumentException(
      "commandCheck takes the name of a command, and this is a path: dash and BusyBox find any file or directory there, " +
        "one that cannot run too. To check a path, write cmd(\"test\", \"-f\", file) && cmd(\"test\", \"-x\", file)."
    )
  Command.of[Str](Ast.Word.lit("command"), "-v" +: operands(name)).discardAll

/** `--` before an operand that could be taken for an option, which a literal without a dash cannot. */
private def operands(first: Arg): Seq[WordArg] = wordOf(first).parts match
  case List(WordPart.Lit(text)) if !text.startsWith("-") => Seq(first)
  case _                                                 => Seq("--", first)
