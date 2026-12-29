package emitsh.dsl

import emitsh.ast as Ast
import emitsh.ast.{RawShell, Stmt, WordPart}
import emitsh.macros.{Checked, TypeMacro}
import emitsh.target.{Capability, Posix2017}
import emitsh.types.{Expr, Path, Str, WordExpr}

/** Runs the commands of another file in this shell: `. path`. The functions and variables that it defines are there afterwards, and
  * [[ExternShFn]] calls such a function.
  *
  * A path without a slash is taken from the current folder, as `./lib.sh`. The shell would look for it in PATH. If only the running
  * script knows the path, it is one variable or argument, or has a slash that is written here, as in `dir / "lib.sh"`.
  *
  * The file can do anything to the script, so do this before the script has a number: one that was there is a text afterwards, until
  * `parseNum` has checked it again. If the file is missing the script ends, whatever stands around the call. The file runs with the
  * options of the script, so a variable that is not set, or a command that fails, can end the script in the file.
  */
def source(file: Expr[Path])(using b: Builder[Posix2017, Capability]): Unit =
  def refuse(why: String): Nothing = throw IllegalArgumentException(s"source cannot read this path: $why")

  val parts    = file.word.normal
  val hasSlash = parts.exists { case WordPart.Lit(text) => text.contains('/'); case _ => false }
  val isFolder = parts.lastOption.exists { case WordPart.Lit(text) => text.endsWith("/"); case _ => false }
  val path     = parts match
    case Nil           => refuse("it is empty.")
    case _ if isFolder =>
      refuse("it ends with a slash, so it is a folder. dash and BusyBox would read nothing, without a word.")
    // With a dash at its start it would be an option.
    case WordPart.Lit(start) :: _ if !hasSlash || start.startsWith("-") => Ast.Word(WordPart.Lit("./") :: parts)
    case _ if hasSlash                                                  => Ast.Word(parts)
    case List(WordPart.VarRef(_, _) | WordPart.SpecialParam(_, _))      => Ast.Word(parts)
    case _                                                              =>
      refuse(
        "nothing in it says in which folder the file is, and without a slash the shell looks in PATH. Write the folder, as in " +
          "path(\"./lib\") / name, or give the path to a variable with define first, and use that."
      )
  b.emit(Stmt.Source(path))

/** Statements in shell code, for what emitsh has no words for. They stand in the script exactly as they are written here, after the
  * comment `# emitsh:raw`, and nothing checks what they do or whether the target has it.
  *
  * They must be complete: an open quote or an `if` without `fi` would take in what comes after them, and is refused here. A number
  * that was there before them is a text afterwards, until `parseNum` has checked it again.
  *
  * In a function for POSIX shells the variable `dir` of a function `f` is `_f_dir`. A function fails when the last of the raw
  * commands does.
  *
  * @param calls the functions of the script that the raw code calls by their names. A script holds only what it knows of
  */
def unsafeRawSh(snippet: String, calls: ShFn[?, ?, ?, ?]*)(using b: Builder[Posix2017, Capability]): Unit =
  val text = snippet.dropWhile(_ == '\n').reverse.dropWhile(_ == '\n').reverse
  val _    = RawShell.statements(text)
  b.emit(Stmt.RawSh(text, calls.map(fn => WordPart.FnName(fn.fnDef)).toList))

/** A part of a word in shell code, such as `unsafeRawExpr[Str]("${name^^}")`. It stands in the script exactly as it is written here,
  * without quotes around it: put them into the text, or the shell splits the value and looks for files that match it.
  *
  * What it gives is what the author says. As a `Num` it must be a number whatever happens: Bash runs the commands in a text that it
  * calculates with.
  */
inline def unsafeRawExpr[A <: Str](snippet: String): Expr[A] =
  checkedRawExpr(TypeMacro.checkRaw[A]("unsafeRawExpr"), snippet)

/** What [[unsafeRawExpr]] expands to in the caller's code; only its check can make `kind`. */
def checkedRawExpr[A <: Str](kind: Checked[TypeMacro.Raw[A], String], snippet: String): Expr[A] =
  val _ = kind.proven
  RawShell.checkExpression(snippet)
  new WordExpr(Ast.Word(WordPart.RawExpr(snippet)))
