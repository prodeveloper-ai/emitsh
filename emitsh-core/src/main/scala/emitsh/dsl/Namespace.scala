package emitsh.dsl

import emitsh.macros.{Checked, IdentMacro}

/** What stands before the names of the functions of a library, so that two libraries fit into one script (AR-5):
  * {{{
  *   object git:
  *     given Namespace = Namespace("git")
  *     val fetch = Target.Posix2017.shFn0[Silent]("fetch"): // the shell knows it as git_fetch
  *       run(cmd("git", "fetch", "--quiet").discardAll)
  * }}}
  */
final class Namespace private[emitsh] (prefix: Option[String]):
  private[emitsh] def nameOf(function: String): String = prefix.fold(function)(p => s"${p}_$function")

object Namespace:
  /** For functions that belong to no library. It is found where no other `given Namespace` is. */
  given none: Namespace = new Namespace(None)

  inline def apply(inline prefix: String): Namespace = checkedNamespace(IdentMacro.checkNamespace(prefix))

  /** What [[apply]] expands to in the caller's code; only its check can make `prefix`. */
  def checkedNamespace(prefix: Checked[IdentMacro.NamespacePrefix, String]): Namespace =
    new Namespace(Some(prefix.proven))
