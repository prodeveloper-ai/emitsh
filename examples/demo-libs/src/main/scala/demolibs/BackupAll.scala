package demolibs

import emitsh.*
import emitsh.bash32.*

/** Benchmark 4 for Bash: the two libraries for POSIX shells in a script for Bash, which packs many folders. */
object BackupAll:
  /** Its variables have the names of those in the libraries, and are its own. */
  private val one = Target.Bash32.shFn2[Path, Path, Str]("backup_one"): (source, target) =>
    val name = define("name", capture(Archive.nameOf(source)) orElse returnCode(1))
    val file = define("file", capture(Archive.pack(source, target, name)) orElse returnCode(1))
    run(Checksum.save(file))
    val sum = define("sum", capture(Checksum.of(file)) orElse returnCode(1))
    run(echo(str"$file $sum"))

  val script = Target.Bash32.script:
    when(argCount < 2):
      run(echo(str"usage: $scriptPath TARGET SOURCE...").stdoutToStderr)
      exit(64)
    val target = define("target", arg[Path](1))
    shift()
    val failed = defineArray[Path]("failed")
    loopWhile(argCount > 0):
      when(!succeeds(one(arg[Path](1), target)))(failed.append(arg[Path](1)))
      shift()
    when(failed.length > 0):
      run(printf("no backup of %s\n", failed.all).stdoutToStderr)
      exit(1)
