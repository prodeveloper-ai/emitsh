package emitsh.compiler

import scala.annotation.tailrec
import scala.collection.mutable
import emitsh.ast.*
import emitsh.target.TargetId

/** Stage 2: rewrites what the target shell cannot take as it was written.
  *
  * A shell without `local` has one variable of a name for all functions, so each function gets names of its own: the variable
  * `dir` of `git_root` becomes `_git_root_dir` (AR-4). A function that is written for Bash keeps its names, and declares each `local`.
  */
private[compiler] object Transform:
  def apply(script: LinkedScript): Hygienic =
    val functions = script.functions.inOrder.map(fn => HygienicFn(fn, new Named(fn).statements(fn.body)))
    Hygienic(script.main, functions, tempDirs(script.main, functions))

  /** The temporary folders in the order in which the script makes them: where it calls a function, those of the function come. */
  private def tempDirs(main: List[Stmt], functions: List[HygienicFn]): List[Stmt.TempDir] =
    val bodies = functions.map(f => f.fn.name -> f.body).toMap
    val seen   = mutable.Set.empty[String]
    def bodyOnce(fn: FnDef): List[Stmt] = if seen.add(fn.name) then bodies.getOrElse(fn.name, Nil) else Nil
    @tailrec
    def dirs(left: List[Node], found: List[Stmt.TempDir]): List[Stmt.TempDir] = left match
      case Nil                             => found.reverse
      case (dir: Stmt.TempDir) :: rest     => dirs(rest, dir :: found)
      case (call: Pipeline.CallFn) :: rest => dirs(Tree.children(call) ::: bodyOnce(call.fn) ::: rest, found)
      case node :: rest                    => dirs(Tree.children(node) ::: rest, found)
    val made = dirs(main, Nil)
    // Those of functions that nothing calls, which an author can ask for.
    made ::: dirs(functions.flatMap(f => bodyOnce(f.fn)), Nil)

  /** What the variable of a function is called in the shell. */
  def nameOf(fn: FnDef, variable: String): String =
    // A parameter that a function has moved to a variable is a number, which is no name.
    if hasLocal(fn) && !variable.forall(_.isDigit) then variable else s"_${fn.name}_$variable"

  /** Whether a variable of the function belongs to the running call alone. */
  def hasLocal(fn: FnDef): Boolean = fn.targetId != TargetId.Posix2017

  private final class Named(fn: FnDef) extends Rewrite:
    private val scopes = Tree.definitions(fn.body).map(_._2).toSet

    override protected def variable(name: String, scope: ScopeId): (String, ScopeId) =
      (if scopes(scope) then nameOf(fn, name) else name, scope)

/** The statements of a unit with the names that the shell will see. */
private[compiler] final case class Hygienic(
    main: List[Stmt],
    functions: List[HygienicFn],
    tempDirs: List[Stmt.TempDir]
):
  def bodies: List[List[Stmt]] = main :: functions.map(_.body)

private[compiler] final case class HygienicFn(fn: FnDef, body: List[Stmt])
