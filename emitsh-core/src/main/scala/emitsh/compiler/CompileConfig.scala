package emitsh.compiler

/** The options that a script sets for its shell at the start (CR-5). */
final case class ProtectiveOptions(
    /** `-e`: the script ends when a command fails. */
    errexit: Boolean = true,
    /** `-u`: the script ends when it reads a variable that is not set. */
    nounset: Boolean = true,
    /** A pipe fails when any of its commands does. None is on for Bash, and off for POSIX, which has no such
      * option.
      */
    pipefail: Option[Boolean] = None,
)

/** How the generated shell looks. */
final case class CompileConfig(
    indentWidth: Int = 2,
    /** The comment that names the target and the capabilities: `# emitsh: target=posix-2017` (PR-2). */
    emitPortabilityHeader: Boolean = true,
    protectiveOptions: ProtectiveOptions = ProtectiveOptions(),
)

object CompileConfig:
  val default: CompileConfig = CompileConfig()
