package emitsh.compiler

import emitsh.ast.*

/** Stage 2: rewrites what the target shell cannot take as it was written.
  *
  * A shell without `local` has one variable of a name for all functions, so each function gets names of its own: the variable
  * `dir` of `git_root` becomes `_git_root_dir` (AR-4).
  */
private[compiler] object Transform:
  def apply(script: LinkedScript): Hygienic =
    Hygienic(script.main, script.functions.inOrder.map(fn => HygienicFn(fn, new Prefixed(fn).statements(fn.body))))

  /** What the variable of a function is called in the shell. */
  def nameOf(fn: FnDef, variable: String): String = s"_${fn.name}_$variable"

  private final class Prefixed(fn: FnDef) extends Rewrite:
    private val scopes = Tree.definitions(fn.body).map(_._2).toSet

    override protected def variable(name: String, scope: ScopeId): (String, ScopeId) =
      (if scopes(scope) then nameOf(fn, name) else name, scope)

/** The statements of a unit with the names that the shell will see. */
private[compiler] final case class Hygienic(main: List[Stmt], functions: List[HygienicFn]):
  def bodies: List[List[Stmt]] = main :: functions.map(_.body)

private[compiler] final case class HygienicFn(fn: FnDef, body: List[Stmt])
