package emitsh.test

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Comparator
import java.util.concurrent.TimeUnit
import scala.util.Using

/** What a run of a program gave back. */
final case class ExecResult(exitCode: Int, stdout: String, stderr: String)

private[test] object Exec:
  /** A script that waits for input or loops must fail its test, not block the suite. */
  val TimeLimitSeconds = 60L

  def run(command: List[String], cwd: Path, env: Map[String, String], stdin: String): ExecResult =
    TempDir("emitsh-io") { io =>
      val (in, out, err) = (io.resolve("in"), io.resolve("out"), io.resolve("err"))
      Files.write(in, stdin.getBytes(UTF_8))
      val builder = ProcessBuilder(command*)
        .directory(cwd.toFile)
        .redirectInput(in.toFile)
        .redirectOutput(out.toFile)
        .redirectError(err.toFile)
      env.foreach((name, value) => builder.environment().put(name, value))
      val process = builder.start()
      if !process.waitFor(TimeLimitSeconds, TimeUnit.SECONDS) then
        process.destroyForcibly().waitFor()
        throw AssertionError(s"no end after $TimeLimitSeconds s: ${command.mkString(" ")}")
      ExecResult(process.exitValue(), String(Files.readAllBytes(out), UTF_8), String(Files.readAllBytes(err), UTF_8))
    }

object TempDir:
  /** The folder new temporary directories are made in. The pinned shells run in containers that see
    * only this folder of the host, under the same path.
    */
  private def base: Path =
    Path.of(sys.env.getOrElse("EMITSH_WORK", System.getProperty("java.io.tmpdir")))

  /** Runs `f` with a new temporary directory, given by its real path, and then deletes it. */
  def apply[A](prefix: String)(f: Path => A): A =
    val dir = Files.createTempDirectory(base, prefix).toRealPath()
    try f(dir)
    finally
      Using.resource(Files.walk(dir)) { paths =>
        paths.sorted(Comparator.reverseOrder()).forEach(p => Files.delete(p))
      }
