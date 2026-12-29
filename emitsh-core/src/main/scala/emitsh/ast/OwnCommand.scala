package emitsh.ast

/** The commands that emitsh itself writes into a script. A shell looks for a function before it looks for most builtins and
  * for any program, so a function of one of these names would run in its place. This is the only list of them: the DSL and the
  * renderer take the names from here, and no function can have one.
  */
private[emitsh] enum OwnCommand(val text: String):
  // The operations of the DSL.
  case Cd extends OwnCommand("cd")
  case Pwd extends OwnCommand("pwd")
  case Dirname extends OwnCommand("dirname")
  case Basename extends OwnCommand("basename")
  case Printf extends OwnCommand("printf")
  case True extends OwnCommand("true")
  case False extends OwnCommand("false")

  // What stands for a statement or a condition.
  case Test extends OwnCommand("[")
  case Nothing extends OwnCommand(":")
  case Command extends OwnCommand("command")
  case Read extends OwnCommand("read")
  case Wait extends OwnCommand("wait")
  case Export extends OwnCommand("export")
  case Unset extends OwnCommand("unset")
  case Shift extends OwnCommand("shift")
  case Set extends OwnCommand("set")
  case Exec extends OwnCommand("exec")
  case Break extends OwnCommand("break")
  case Continue extends OwnCommand("continue")
  case Exit extends OwnCommand("exit")
  case Return extends OwnCommand("return")
  case Source extends OwnCommand(".")
  case Local extends OwnCommand("local")

  // Making and removing temporary directories.
  case Mktemp extends OwnCommand("mktemp")
  case Rm extends OwnCommand("rm")
  case Trap extends OwnCommand("trap")
  case Kill extends OwnCommand("kill")

  def word: Word = Word.lit(text)

private[emitsh] object OwnCommand:
  val names: collection.immutable.Set[String] = values.map(_.text).toSet
