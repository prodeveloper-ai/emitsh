//> using scala 3.3.9
//> using dep ai.prodeveloper::emitsh-core:0.1.0-SNAPSHOT
// They warn about a command that is written but never given to run.
//> using options -Wnonunit-statement -Wvalue-discard
// A `when` without `otherwise` gives a value that no one needs.
//> using options "-Wconf:msg=type .*WhenBranch:s"

import emitsh.*
import emitsh.bash32.*

/** A script for Bash in one file, `scala-cli run Logs.scala`. It prints the files of a folder that have the ending `.log`, whatever their names hold, and ends if
  * `find` fails.
  */
val logs = Target.Bash32.script:
  val dir   = define("dir", arg[Path](1))
  val found = defineArray[Str]("found")
  val all   = define("all", 0)
  whileReadNul("file", procSubIn(cmd("find", dir, "-type", "f", "-print0") || cmd("kill", shellPid))): file =>
    when(file.matchesGlob(glob("*.log")))(found.append(file.stripLongestPrefix(glob("*/"))))
    all := all + 1
  run(printf("%s of %s files are logs\n", found.length, all))
  forEach("name", found.all)(name => run(printf("<%s>\n", name)))

@main def printLogs(): Unit =
  EmitSh.compile(logs) match
    case Right(shell) => print(shell)
    case Left(errors) => sys.error(errors.toList.mkString("\n"))
