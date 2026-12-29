package emitsh.compiler

import emitsh.target.TargetId

/** The options that a script sets for its shell at the start (CR-5). */
final case class ProtectiveOptions(
    /** `-e`: the script ends when a command fails. */
    errexit: Boolean = true,
    /** `-u`: the script ends when it reads a variable that is not set. */
    nounset: Boolean = true,
    /** A pipe fails when any of its commands does. None is on for Bash, and off for POSIX, which has no such
      * option.
      *
      * A command that still writes when its reader has ended is stopped by a signal, which counts as a failure. So
      * `succeeds(cmd("seq", 1, 200000) | cmd("grep", "-q", "^5$"))` is "no" although `grep` has found the line, and with less
      * output it can be "yes". Do not pipe into a program that may stop early, such as `head` or `grep -q`: capture the output first and
      * give it to the program with `hereString`, let `sed` read to the end, or write `capture(...).unsafeLastStatus`.
      */
    pipefail: Option[Boolean] = None,
):
  private[compiler] def hasPipefail(target: TargetId): Boolean = pipefail.getOrElse(target != TargetId.Posix2017)

/** How the generated shell looks. */
final case class CompileConfig(
    indentWidth: Int = 2,
    /** The comment that names the target and the capabilities: `# emitsh: target=posix-2017` (PR-2). */
    emitPortabilityHeader: Boolean = true,
    protectiveOptions: ProtectiveOptions = ProtectiveOptions(),
    /** Leaves out the variables that nothing reads, unless giving them their value does something. None is on for a script. */
    deadCodeElimination: Option[Boolean] = None,
    /** Refuses a script with such a variable. */
    failOnUnusedPureVars: Boolean = false,
    /** Lets a script begin with a look for the programs that it names, and end with status 127 when one is missing. A program
      * whose name is a path, or is known only when the script runs, is not looked for.
      */
    emitCommandGuard: Boolean = false,
    /** Lets a script begin with the `startupCheck` of each capability, and end with status 127 when one fails (FR-29). */
    emitCapabilityGuard: Boolean = false,
    /** Writes the comment `# emitsh:raw` on the line before `unsafeRawSh`, and before a statement with an `unsafeRawExpr`, so that
      * whoever reads only the script sees what emitsh has not checked (IR-3).
      */
    emitRawOptOutMarkers: Boolean = true,
    /** The audits that this script does without (CR-4). */
    suppressedAudits: Set[AuditRule] = Set.empty,
):
  private[compiler] def indent: String = " " * indentWidth

object CompileConfig:
  val default: CompileConfig = CompileConfig()
