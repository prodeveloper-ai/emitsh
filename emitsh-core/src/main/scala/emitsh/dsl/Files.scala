package emitsh.dsl

import emitsh.ast as Ast
import emitsh.ast.{CasePattern, ParamOp, Stmt, WordPart}
import emitsh.macros.{Checked, IdentMacro}
import emitsh.target.{Capability, Posix2017, ShellTarget}
import emitsh.types.*

/** `for name in folder/pattern; do ... done`: goes over the files of a folder whose names match.
  * {{{
  *   forEachFile("file", folder, glob("*.log")): file =>
  *     run(cmd("gzip", "--", file))
  * }}}
  * The variable has the path of the file, which starts with the folder. A file is anything that has a name there: a folder and a link
  * that leads nowhere too. As everywhere in the shell, a name that starts with a dot is left out, unless the pattern starts with one;
  * `.` and `..` always are. A pattern is about the names in this one folder, so it has no slash. Ask with `isFile(file)` for plain files.
  *
  * If no file matches, the body does not run. The same goes for a folder that is not there or cannot be read, so ask with
  * `isDir(folder)` first if that would be a mistake. A folder whose path is empty, or starts with an empty value, ends the script, or
  * the subshell around the loop.
  *
  * A body that goes to another folder with `cd` stands in `subshell()`, unless the folder of the loop is absolute: from there a relative
  * path of the next file would lead nowhere.
  *
  * The shell looks for the files once, before the first round, and a file that is gone when its turn comes is left out. Their order is
  * that of the locale in Bash, and of the bytes in dash and BusyBox. At the start of a round `$?` is 0. A redirection after the pattern
  * is one of the whole loop.
  */
inline def forEachFile[T <: ShellTarget, C <: Capability](
    inline name: String,
    folder: Expr[Path],
    pattern: Pattern,
    redirects: RedirectSpec*
)(using b: Builder[T, C])(body: Builder[T, C] ?=> Var[Path] => Unit): Unit =
  checkedForEachFile(IdentMacro.checkVarName[Posix2017](name), folder, pattern, redirects*)(body)

/** What [[forEachFile]] expands to in the caller's code; only its check can make `name`. */
def checkedForEachFile[T <: ShellTarget, C <: Capability](
    name: Checked[IdentMacro.VarName, String],
    folder: Expr[Path],
    pattern: Pattern,
    redirects: RedirectSpec*
)(using b: Builder[T, C])(body: Builder[T, C] ?=> Var[Path] => Unit): Unit =
  val variable = name.proven
  val files    = Ast.Files(neverEmpty(folder.word), namesOnly(pattern.node))
  var scope = b.scopeId
  val stmts = b.block { inner ?=>
    scope = inner.scopeId
    body(new Var(variable, scope))
  }
  b.emit(Stmt.ForIn(variable, scope, List(files), stmts, redirects.map(_.node).toList, isNumber = false))

private def namesOnly(pattern: CasePattern): CasePattern =
  val (text, isGlob) = pattern match
    case CasePattern.Glob(text)    => (text, Pattern.pieces(text).exists(!_.isInstanceOf[Pattern.Piece.Text]))
    case CasePattern.Literal(text) => (text, false)
  if text.contains('/') then
    throw IllegalArgumentException(
      s"the pattern \"$text\" of forEachFile has a slash, and it is matched with the names in one folder, which have none. Put the " +
        "folder into the path, as in forEachFile(\"file\", dir / \"sub\", glob(\"*.log\")). For all folders in a folder, write one loop in another."
    )
  if !isGlob then
    throw IllegalArgumentException(
      s"\"$text\" in forEachFile is one name and no pattern: it has no *, ? or [...]. For one file, write when(exists(dir / \"name\")) { ... }."
    )
  // With its option globstar, Bash goes into subfolders for two stars.
  CasePattern.Glob(text.replaceAll("\\*+", "*"))

/** The path, which ends the script where it would be empty: with the slash after it, that is the root folder. A longer path that starts
  * with an empty value begins there as well.
  */
private def neverEmpty(folder: Ast.Word, isAll: Boolean = true): Ast.Word =
  def refuse(why: String) = throw IllegalArgumentException(
    s"the folder of forEachFile $why, and the path would then start at the root folder. Give the whole path to a variable with " +
      "define first, and use that: the script then ends only if the whole path is empty."
  )
  folder.normal match
    case Nil if isAll                                                => refuse("can be an empty text")
    case WordPart.Lit(_) :: _                                        => folder
    case WordPart.SpecialParam("0", _) :: _                          => folder
    case (target: (WordPart.VarRef | WordPart.SpecialParam)) :: rest =>
      Ast.Word(WordPart.ParamExpand(target, ParamOp.OrFail(Ast.Word(Nil))) :: rest)
    case WordPart.ParamExpand(_, ParamOp.OrFail(_)) :: _                   => folder
    case WordPart.ParamExpand(target, ParamOp.Default(true, word)) :: rest =>
      Ast.Word(WordPart.ParamExpand(target, ParamOp.Default(true, neverEmpty(word, isAll && rest.isEmpty))) :: rest)
    case WordPart.ParamExpand(target, ParamOp.AssignDefault(word)) :: rest =>
      Ast.Word(WordPart.ParamExpand(target, ParamOp.AssignDefault(neverEmpty(word, isAll && rest.isEmpty))) :: rest)
    case _ => refuse("starts with a value that could be empty")
