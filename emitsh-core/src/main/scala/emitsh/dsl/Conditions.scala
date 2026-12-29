package emitsh.dsl

import scala.annotation.targetName
import emitsh.ast as Ast
import emitsh.ast.NumOp
import emitsh.types.*

// Tests of files. All but isSymlink follow a symbolic link, and none of them tells "no" from "not allowed to look".

/** There is a directory at this path: `[ -d path ]`. */
def isDir(path: Expr[Path]): Cond = fileTest("-d", path)

/** There is a regular file at this path: `[ -f path ]`. */
def isFile(path: Expr[Path]): Cond = fileTest("-f", path)

/** There is something at this path: `[ -e path ]`. A symbolic link that leads nowhere does not count. */
def exists(path: Expr[Path]): Cond = fileTest("-e", path)

/** `[ -r path ]` */
def isReadable(path: Expr[Path]): Cond = fileTest("-r", path)

/** `[ -w path ]` */
def isWritable(path: Expr[Path]): Cond = fileTest("-w", path)

/** `[ -x path ]`. For a directory it means that one can go into it. */
def isExecutable(path: Expr[Path]): Cond = fileTest("-x", path)

/** There is a file at this path, and it is not empty: `[ -s path ]`. */
def isNonEmptyFile(path: Expr[Path]): Cond = fileTest("-s", path)

/** There is a symbolic link at this path, wherever it leads: `[ -L path ]`. */
def isSymlink(path: Expr[Path]): Cond = fileTest("-L", path)

private def fileTest(flag: String, path: Expr[Path]): Cond = new Cond(Ast.Cond.FileTest(flag, path.word))

/** `[ -z text ]` */
def isEmpty(text: Arg): Cond = new Cond(Ast.Cond.StrTest("-z", wordOf(text)))

/** `[ -n text ]` */
def nonEmpty(text: Arg): Cond = new Cond(Ast.Cond.StrTest("-n", wordOf(text)))

/** The commands end with status 0. Any other status counts as "no", also that of a command that does not exist. */
def succeeds(commands: AndOr[?]): Cond = new Cond(Ast.Cond.Succeeds(commands.ast))

extension (left: Expr[Str])
  /** The texts are the same: `[ left = right ]`. Two numbers are compared as numbers. */
  def ===(right: Arg): Cond = new Cond(Ast.Cond.StrCmp(left.word, eq = true, wordOf(right)))

  /** The texts differ: `[ left != right ]`. Two numbers are compared as numbers.
    *
    * Beside `&&` and `||` it needs parentheses, `isFile(a) && (b !== c)`: its name ends in an equals sign, so Scala reads it last.
    */
  def !==(right: Arg): Cond = new Cond(Ast.Cond.StrCmp(left.word, eq = false, wordOf(right)))

// Comparisons of numbers. The shell has 64 bits for them: with a larger number `[` prints an error, and the condition does not hold.
extension (left: Expr[Num])
  @targetName("equalNumber") def ===(right: NumArg): Cond    = compare(left, NumOp.Eq, right)
  @targetName("notEqualNumber") def !==(right: NumArg): Cond = compare(left, NumOp.Ne, right)
  def <(right: NumArg): Cond                                 = compare(left, NumOp.Lt, right)
  def <=(right: NumArg): Cond                                = compare(left, NumOp.Le, right)
  def >(right: NumArg): Cond                                 = compare(left, NumOp.Gt, right)
  def >=(right: NumArg): Cond                                = compare(left, NumOp.Ge, right)

extension (left: Int)
  @targetName("intEqual") def ===(right: Expr[Num]): Cond       = compare(left, NumOp.Eq, right)
  @targetName("intNotEqual") def !==(right: Expr[Num]): Cond    = compare(left, NumOp.Ne, right)
  @targetName("intLess") def <(right: Expr[Num]): Cond          = compare(left, NumOp.Lt, right)
  @targetName("intLessEqual") def <=(right: Expr[Num]): Cond    = compare(left, NumOp.Le, right)
  @targetName("intGreater") def >(right: Expr[Num]): Cond       = compare(left, NumOp.Gt, right)
  @targetName("intGreaterEqual") def >=(right: Expr[Num]): Cond = compare(left, NumOp.Ge, right)

private def compare(left: NumArg, op: NumOp, right: NumArg): Cond =
  new Cond(Ast.Cond.NumCmp(wordOf(left), op, wordOf(right)))
