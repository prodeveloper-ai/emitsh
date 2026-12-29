package interop

import java.nio.file.{Files, Path as File}
import emitsh.*

/** The functions of `legacy/log.sh`, with the types that its authors never wrote down. */
object Log:
  val info       = Target.Posix2017.externShFn1[Str, Str]("log_info")
  val countLines = Target.Posix2017.externShFn1[Path, Str]("count_lines")

/** Benchmark 5: the script that takes the place of `legacy/summarize.sh`. It still uses the old functions, so that the other old scripts
  * and this one write the same log.
  */
object Summary:
  val script = Target.Posix2017.script:
    when(argCount !== 2):
      run(echo(str"usage: $scriptPath FOLDER REPORT").stdoutToStderr)
      exit(64)
    val here = define("here", capture(dirname(scriptPath)) orElse exit(1))
    source(here / "log.sh")

    val from   = define("from", arg[Path](1))
    val report = define("report", arg[Path](2))
    when(!isDir(from)):
      run(echo(str"no folder $from").stdoutToStderr)
      exit(1)
    // The old functions run in this shell and could change its variables. emitsh has no words to forbid that.
    unsafeRawSh("readonly from report")

    run(Log.info(str"reading $from"))
    val total = define("total", 0)
    group(Redirect.stdoutTo(report)):
      forEachFile("file", from, glob("*.log")): file =>
        when(isFile(file)):
          val name  = define("name", capture(basename(file)) orElse exit(1))
          val lines = define("lines", parseNum(capture(Log.countLines(file)), trim = true) orElse exit(1))
          run(echo(name.stripSuffix(glob(".log")), lines))
          total := total + lines
      run(echo("total", total))
    run(Log.info(str"wrote $report"))

/** The generated files, by their names. */
val outputs: List[(String, CompilationUnit[?, ?])] = List("summary.sh" -> Summary.script, "names.sh" -> Names.library)

/** Writes the script and the library: `sbt "benchmarkInterop/run examples/benchmark-interop/generated"`. */
@main def writeAll(folder: String): Unit =
  for (name, unit) <- outputs do
    EmitSh.compile(unit) match
      case Right(shell) => Files.write(File.of(folder, name), shell.getBytes("UTF-8"))
      case Left(errors) => sys.error(errors.toList.mkString("\n"))
