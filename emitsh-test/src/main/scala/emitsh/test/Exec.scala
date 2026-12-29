package emitsh.test

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import java.util.Comparator
import java.util.concurrent.TimeUnit
import scala.util.Using

/** What a run of a program gave back, and the calls of its stubs in the order they started. */
final case class ExecResult(exitCode: Int, stdout: String, stderr: String, stubInvocations: List[StubInvocation] = Nil)

/** One call of a stub of [[ShRunner]]. */
final case class StubInvocation(program: String, args: List[String])

private[test] object Exec:
  /** A script that waits for input or loops must fail its test, not block the suite. */
  val TimeLimitSeconds = 60L

  /** Linux refuses to run a file that any process has open for writing ("Text file busy"), and a process that starts
    * while another thread writes a file holds that file open for a moment. So no process starts during such a write.
    */
  def writeProgram(file: Path, text: String): Path =
    synchronized(Files.write(file, text.getBytes(UTF_8)))
    Files.setPosixFilePermissions(file, PosixFilePermissions.fromString("rwxr-xr-x"))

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
      val process = synchronized(builder.start())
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
