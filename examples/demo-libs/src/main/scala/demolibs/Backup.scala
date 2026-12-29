package demolibs

import java.nio.file.{Files, Path as File}
import emitsh.*

/** Benchmark 4 for POSIX shells: a script made of two libraries that do not know each other. */
object Backup:
  val script = Target.Posix2017.script:
    when(argCount !== 2):
      run(echo(str"usage: $scriptPath SOURCE TARGET").stdoutToStderr)
      exit(64)
    val source = define("source", arg[Path](1))
    val name   = define("name", capture(Archive.nameOf(source)) orElse exit(1))
    val packed = define("packed", capture(Archive.pack(source, arg[Path](2), name)) orElse exit(1))
    run(Checksum.save(packed))
    when(!succeeds(Checksum.verify(packed))):
      run(echo(str"$packed has changed while it was written").stdoutToStderr)
      exit(1)
    val sum = define("sum", capture(Checksum.of(packed)) orElse exit(1))
    run(echo(str"$packed $sum"))

/** The generated files, by their names. */
val outputs: List[(String, CompilationUnit[?, ?])] =
  List(
    "backup.sh"     -> Backup.script,
    "backup-all.sh" -> BackupAll.script,
    "archive.sh"    -> Archive.library,
    "checksum.sh"   -> Checksum.library,
  )

/** Writes the scripts and the two libraries: `sbt "demoLibs/run examples/demo-libs/generated"`. */
@main def writeAll(folder: String): Unit =
  for (name, unit) <- outputs do
    EmitSh.compile(unit) match
      case Right(shell) => Files.write(File.of(folder, name), shell.getBytes("UTF-8"))
      case Left(errors) => sys.error(errors.toList.mkString("\n"))
