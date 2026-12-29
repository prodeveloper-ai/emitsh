//> using scala 3.3.9
//> using dep ai.prodeveloper::emitsh-core:0.1.0-SNAPSHOT
// They warn about a command that is written but never given to run.
//> using options -Wnonunit-statement -Wvalue-discard

import emitsh.*

/** A shell script in one file. `scala-cli run Greet.scala` prints it. */
val greet = Target.Posix2017.script:
  val name = define("name", capture(cmd("id", "-un")) orElse exit(1))
  run(printf("%s\n", str"Hello, $name!", allArgs))

@main def printGreet(): Unit =
  EmitSh.compile(greet) match
    case Right(shell) => print(shell)
    case Left(errors) => sys.error(errors.toList.mkString("\n"))
