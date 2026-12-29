package launcher

import java.nio.file.{Files, Path as File}
import emitsh.*

/** Benchmark 1: a launcher that starts a tool with files that lie beside it, from wherever it is called. */
object Launcher:
  val script: Script[Posix2017, Capability] = Target.Posix2017.script:
    val scriptDir = define("scriptDir", capture(dirname(scriptPath)) orElse exit(1))
    val here      = define("here", capture(cd(scriptDir) && pwd()) orElse exit(1))
    val project   = define("project", capture(cd(here / "..") && pwd()) orElse exit(1))
    run(claude(addDir = here / "shared", settings = project / "config/settings.json", allArgs))

  /** The tool as its caller sees it: an option that names a file takes a path and nothing else. */
  private def claude(addDir: Expr[Path], settings: Expr[Path], more: WordArg*): Command[Str] =
    cmd("claude", (str"--add-dir=$addDir" +: str"--settings=$settings" +: more)*)

/** Writes the launcher to a file: `sbt "benchmarkLauncher/run examples/benchmark-launcher/generated/launch.sh"`. */
@main def writeLauncher(file: String): Unit =
  EmitSh.compile(Launcher.script) match
    case Right(shell) => Files.write(File.of(file), shell.getBytes("UTF-8"))
    case Left(errors) => sys.error(errors.toList.mkString("\n"))
