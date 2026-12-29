package emitsh.test

/** Whether this machine is thrown away after the tests, so that a script which removes the wrong folder harms nobody. A job in CI says so
  * with a variable of its own, and it counts only where GitHub Actions has set its variable too: set by mistake on somebody's own
  * computer, it does nothing.
  */
private[test] object ThrowawayMachine:
  val Variable = "EMITSH_THROWAWAY_MACHINE"

  val isThis: Boolean = isNamedIn(sys.env)

  def isNamedIn(env: Map[String, String]): Boolean =
    env.get(Variable).contains("yes") && env.get("GITHUB_ACTIONS").contains("true")
