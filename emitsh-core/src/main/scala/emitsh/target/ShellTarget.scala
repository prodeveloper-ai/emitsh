package emitsh.target

/** The shells a script can be written for, as types. A richer target is a subtype of a stricter one,
  * so what is written for the stricter target also fits the richer one, and never the reverse.
  */
sealed trait ShellTarget
sealed trait Posix2017 extends ShellTarget
sealed trait Bash32    extends Posix2017

/** Reserved for v1.1: nothing in v1 is written for it. */
sealed trait Bash44 extends Bash32

/** A target as a value: the token of the portability header (PR-2) and the shebang. */
enum TargetId private[emitsh] (val headerId: String, val shebang: String):
  case Posix2017 extends TargetId("posix-2017", "#!/bin/sh")
  case Bash32    extends TargetId("bash-3.2+", "#!/usr/bin/env bash")
  case Bash44    extends TargetId("bash-4.4+", "#!/usr/bin/env bash")
