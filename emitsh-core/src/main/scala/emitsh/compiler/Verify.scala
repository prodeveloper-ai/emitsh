package emitsh.compiler

import scala.collection.mutable.ListBuffer
import emitsh.target.TargetId

/** Stage 3: what Scala's types cannot refuse. It records every error and changes nothing. */
private[compiler] object Verify:
  def apply(script: LinkedScript, config: CompileConfig, errors: ListBuffer[ScriptError]): Unit =
    options(script, config, errors)
    Statements("script:main", errors).check(script.main)

  private def options(script: LinkedScript, config: CompileConfig, errors: ListBuffer[ScriptError]): Unit =
    if script.targetId == TargetId.Posix2017 && config.protectiveOptions.pipefail.contains(true) then
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        "the option pipefail is on, and a POSIX.1-2017 shell need not have it: dash 0.5.12-6, the sh of Ubuntu " +
          "24.04, stops with an error",
        "config:protectiveOptions",
        "Write the script for Target.Bash32, or leave ProtectiveOptions.pipefail out.",
      )
