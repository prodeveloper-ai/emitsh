package emitsh.types

/** A part of a script that is no text for Scala. `s"--dir=$dir"` and `"--dir=" + dir` would put the name and the
  * address of a Scala object into the script, another one at every run. No type can refuse that, because Scala
  * turns anything into a text, so it throws.
  */
private[emitsh] trait NoText:
  final override def toString: String =
    throw UnsupportedOperationException(
      "a value or command of a script has no text in Scala: the shell knows it only when the script runs. To put a value " +
        "in a text, use the interpolator str: str\"...\" in place of s\"...\" or +."
    )
