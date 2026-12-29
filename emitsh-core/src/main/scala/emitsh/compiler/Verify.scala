package emitsh.compiler

import scala.collection.mutable.ListBuffer
import emitsh.target.TargetId

/** Stage 3: what Scala's types cannot refuse. It records every error and changes nothing. */
private[compiler] object Verify:
  /** `unused` are the variables that will be left out. They are still there, so an error in one of them shows. */
  def apply(script: LinkedScript, unused: List[String], config: CompileConfig, errors: ListBuffer[ScriptError]): Unit =
    boundary(script, config, errors)
    val options = config.protectiveOptions
    Statements("script:main", hidesPipes = !options.hasPipefail(script.targetId), errors).check(script.main)
    if config.failOnUnusedPureVars then
      for name <- unused do
        errors += ScriptError(
          ErrorCode.UnusedPureVar,
          s"nothing uses the variable \"$name\"",
          "script:main",
          "Remove its definition, or use it. If a command reads it from the environment, pass it on with exportVar.",
        )

  private def boundary(script: LinkedScript, config: CompileConfig, errors: ListBuffer[ScriptError]): Unit =
    if script.targetId == TargetId.Posix2017 && config.protectiveOptions.pipefail.contains(true) then
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        "the option pipefail is on, and a POSIX.1-2017 shell need not have it: dash 0.5.12-6, the sh of Ubuntu " +
          "24.04, stops with an error",
        "config:protectiveOptions",
        "Write the script for Target.Bash32, or leave ProtectiveOptions.pipefail out.",
      )
