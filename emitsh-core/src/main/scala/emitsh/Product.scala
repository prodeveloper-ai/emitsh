package emitsh

/** The name of this product where it reaches generated shell or guards it, in one place. */
private[emitsh] object Product:
  val name = "emitsh"

  /** What the names of generated variables and functions start with. No script may use it (SR-5). */
  val reservedPrefix: String = s"_${name}_"

  /** The start of the comment that states what a script needs (PR-2). */
  val headerPrefix: String = s"# $name: "
