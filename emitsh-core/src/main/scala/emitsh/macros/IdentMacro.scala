package emitsh.macros

import scala.quoted.*
import emitsh.Product
import emitsh.ast.OwnCommand
import emitsh.target.{Capability, Caps, ShellTarget}

/** Checks of names while the caller's code compiles. */
object IdentMacro:
  // The rules a name can be Checked by.
  sealed trait VarName
  sealed trait EnvVarName
  sealed trait CommandEnvName
  sealed trait FnName
  sealed trait NamespacePrefix

  /** Names the capability it was checked for, so the id cannot declare another. */
  sealed trait CapId[C <: Capability]

  /** The name of a shell variable that a script assigns. The names it refuses are the same for every
    * target so far; `T` is the target they are refused for.
    */
  inline def checkVarName[T <: ShellTarget](inline name: String): Checked[VarName, String] = ${ varName('name) }

  /** The name of a variable that a script only reads from its environment. One that is read-only for a
    * script is as good as any other.
    */
  inline def checkEnvVarName(inline name: String): Checked[EnvVarName, String] = ${ envVarName('name) }

  /** The name of a variable set for one command, as in `PWD=/x command`. The shell itself does not use
    * the value, so a name that a script cannot assign for itself can be fine here.
    */
  inline def checkCommandEnvName(inline name: String): Checked[CommandEnvName, String] = ${ commandEnvName('name) }

  /** The name of a shell function. */
  inline def checkFnName[T <: ShellTarget](inline name: String): Checked[FnName, String] = ${ fnName('name) }

  /** The prefix that a namespace puts before the names of its functions. */
  inline def checkNamespace(inline prefix: String): Checked[NamespacePrefix, String] = ${ namespace('prefix) }

  /** The name of a capability in the portability header. */
  inline def checkCapId[C <: Capability](inline id: String): Checked[CapId[C], String] = ${ capId[C]('id) }

  private val Identifier   = "[A-Za-z_][A-Za-z0-9_]*".r
  private val CapabilityId = "[a-z0-9][a-z0-9._-]*".r

  /** Read-only in Bash, with `--posix` as well. dash and BusyBox would let a script assign them, but `sh`
    * is Bash on macOS, and a POSIX library can be used in a Bash script.
    */
  private[emitsh] val ReadOnly = Set("PPID", "UID", "EUID", "BASH_VERSINFO", "BASHOPTS", "SHELLOPTS")

  /** Assigning these succeeds, and then the shell sets another value: at once, at the next command, or as a
    * matter of course in a script, as `cd` does with PWD. In dash, BusyBox or Bash from 3.2 on; Bash sets
    * LINES and COLUMNS only on a terminal. PIPESTATUS keeps the value, but no longer holds what it is for.
    */
  private[emitsh] val NotKept = Set(
    "_", "BASHPID", "BASH_ARGC", "BASH_ARGV", "BASH_COMMAND", "BASH_LINENO", "BASH_REMATCH", "BASH_SOURCE",
    "BASH_SUBSHELL", "COLUMNS", "DIRSTACK", "EPOCHREALTIME", "EPOCHSECONDS", "FUNCNAME", "GROUPS", "HISTCMD",
    "LINENO", "LINES", "OLDPWD", "OPTIND", "PIPESTATUS", "PWD", "RANDOM", "SECONDS", "SRANDOM",
  )

  /** Bash runs `NAME=value command` with these, and the command does not get the value: Bash sets `_` to the
    * path of the command, and leaves out the others, which are arrays of its own.
    */
  private val NotPassed = Set("_", "BASH_ARGC", "BASH_ARGV", "BASH_LINENO", "BASH_SOURCE", "FUNCNAME", "GROUPS")

  /** `coproc` is a reserved word since Bash 4.0, and a Bash 3.2 script must run there too. */
  private[emitsh] val ReservedWords = Set(
    "if", "then", "else", "elif", "fi", "do", "done", "case", "esac", "while", "until", "for", "in",
    "function", "select", "time", "coproc",
  )
  private[emitsh] val SpecialBuiltins = Set(
    "break", "continue", "eval", "exec", "exit", "export", "readonly", "return", "set", "shift", "times",
    "trap", "unset",
  )

  /** Bash from 4.0 on calls a function of this name in place of every command that it does not find. */
  private[emitsh] val NotFoundHandler = "command_not_found_handle"
  private val DeclarationBuiltins     = Set("local", "declare", "typeset")

  def varName(name: Expr[String])(using Quotes): Expr[Checked[VarName, String]] =
    val n = identifier(name, "shell variable name")
    if ReadOnly(n) then
      refuse(
        s"\"$n\" cannot be a shell variable name: it is read-only in Bash, so assigning it fails. Choose another name.",
        name
      )
    if NotKept(n) then
      refuse(
        s"\"$n\" cannot be a shell variable name: the shell sets it for its own use, so a script cannot rely " +
          "on the value it assigns. Choose another name.",
        name,
      )
    Checked.certify(Expr(n))

  def envVarName(name: Expr[String])(using Quotes): Expr[Checked[EnvVarName, String]] =
    Checked.certify(Expr(identifier(name, "name for an environment variable")))

  def commandEnvName(name: Expr[String])(using Quotes): Expr[Checked[CommandEnvName, String]] =
    val n = identifier(name, "name for an environment variable")
    if ReadOnly(n) then
      refuse(
        s"\"$n\" cannot be set for a command: it is read-only in Bash, which then does not run the command as " +
          "written. To set it all the same, run the command through env, as in cmd(\"env\", \"" + n + "=...\", ...).",
        name,
      )
    if NotPassed(n) then
      refuse(
        s"\"$n\" cannot be set for a command: Bash uses the name itself and does not pass the value on. Choose another name.",
        name
      )
    Checked.certify(Expr(n))

  def fnName(name: Expr[String])(using Quotes): Expr[Checked[FnName, String]] =
    val n = identifier(name, "shell function name")
    refuseReservedStem(n, "shell function name", name)
    val kind =
      if ReservedWords(n) then Some("a reserved word of the shell")
      else if SpecialBuiltins(n) then Some("a special builtin of POSIX, which the shell runs instead of a function")
      else if DeclarationBuiltins(n) then Some("a builtin that Bash uses to declare variables")
      else if n == "source" then Some("a builtin that bash --posix, the sh of macOS, runs instead of a function")
      else if n == NotFoundHandler then Some("the function that Bash calls for every command that it does not find")
      else if OwnCommand.names(n) then
        Some(s"a command that ${Product.name} writes into scripts, and the function would run in its place")
      else None
    kind.foreach(k => refuse(s"\"$n\" cannot be a shell function name: it is $k. Choose another name.", name))
    Checked.certify(Expr(n))

  def namespace(prefix: Expr[String])(using Quotes): Expr[Checked[NamespacePrefix, String]] =
    val p = identifier(prefix, "namespace")
    refuseReservedStem(p, "namespace", prefix)
    // The function f of this namespace would be _emitsh_f.
    if p + "_" == Product.reservedPrefix then refuseReserved(p, "namespace", prefix)
    Checked.certify(Expr(p))

  def capId[C <: Capability: Type](id: Expr[String])(using Quotes): Expr[Checked[CapId[C], String]] =
    TypeMacro.customCapability[C]
    val i = Literals.string(id, "capability id")
    if !CapabilityId.matches(i) then
      refuse(
        s"\"$i\" is not a valid capability id: it is written into the header of the script, so it must start with " +
          "a lowercase letter or a digit, and contain only those, dots, underscores and hyphens.",
        id,
      )
    if Caps.builtin.exists(_.ids.contains(i)) then
      refuse(
        s"\"$i\" is a capability of ${Product.name}: opt in to it with Caps.$i, or choose another id for your own.",
        id
      )
    Checked.certify(Expr(i))

  private def identifier(name: Expr[String], what: String)(using Quotes): String =
    val n = Literals.string(name, what)
    if !Identifier.matches(n) then
      refuse(
        s"\"$n\" is not a valid $what: it must start with a letter or an underscore, and contain only letters, " +
          "digits and underscores.",
        name,
      )
    if n.startsWith(Product.reservedPrefix) then refuseReserved(n, what, name)
    n

  /** The local variable x of a function f becomes _f_x, so `emitsh` and what starts with `emitsh_` would
    * lead to a name of generated code.
    */
  private def refuseReservedStem(name: String, what: String, at: Expr[String])(using Quotes): Unit =
    if name == Product.name || name.startsWith(s"${Product.name}_") then refuseReserved(name, what, at)

  private def refuseReserved(name: String, what: String, at: Expr[String])(using Quotes): Nothing =
    refuse(
      s"\"$name\" cannot be a $what: it is, or leads to, a name that starts with ${Product.reservedPrefix}, and those are " +
        s"reserved for code that ${Product.name} generates. Choose another name.",
      at,
    )

  private def refuse(message: String, at: Expr[Any])(using Quotes): Nothing =
    quotes.reflect.report.errorAndAbort(message, at)
