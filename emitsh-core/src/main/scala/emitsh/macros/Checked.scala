package emitsh.macros

import scala.quoted.*
import emitsh.Product

/** A value that passed the check named by `Rule`, such as `Checked[IdentMacro.VarName, String]`. Only the
  * macros of this package make one, so a method that takes it knows that the check was made. `Rule` is
  * invariant: a value checked by one rule proves nothing about another.
  */
opaque type Checked[Rule, V] = V

object Checked:
  /** Called by a macro once it has checked `value`. It exists only while code compiles, so no caller can
    * make a token when the program runs.
    */
  private[macros] def certify[Rule, V](value: Expr[V]): Expr[Checked[Rule, V]] = value

  extension [Rule, V](checked: Checked[Rule, V])
    /** The value, and the only way to it. Any type of Scala also has the value null, as in
      * `val t: Checked[...] = t`, which passed no check; it is refused here, for every token alike.
      */
    private[emitsh] def proven: V =
      if checked.asInstanceOf[AnyRef] eq null then
        throw IllegalArgumentException(
          s"a value that ${Product.name} checks while compiling is null, so it was never checked: write it as a literal in the " +
            "call, and do not pass a token of emitsh.macros around by hand"
        )
      else checked
