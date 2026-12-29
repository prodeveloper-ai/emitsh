package emitsh.test

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import java.util.Comparator
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*
import scala.util.Using
import emitsh.ast.Signal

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

  /** Every process of this library starts here, for the sake of [[writeProgram]]. */
  def start(builder: ProcessBuilder): Process = synchronized(builder.start())

  /** `inOwnGroup` gives the command a process group of its own, if there is a way to do so. `during` gets the process while it runs. */
  def run(
      command: List[String],
      cwd: Path,
      env: Map[String, String],
      stdin: String,
      inOwnGroup: Boolean = false,
      during: Running => Unit = _ => (),
  ): ExecResult =
    TempDir("emitsh-io") { io =>
      val (in, out, err) = (io.resolve("in"), io.resolve("out"), io.resolve("err"))
      Files.write(in, stdin.getBytes(UTF_8))
      val leads   = if inOwnGroup then OwnGroup.command(command) else None
      val builder = ProcessBuilder(leads.getOrElse(command)*)
        .directory(cwd.toFile)
        .redirectInput(in.toFile)
        .redirectOutput(out.toFile)
        .redirectError(err.toFile)
      (env ++ (if leads.isDefined then OwnGroup.env else Map.empty)).foreach((name, value) =>
        builder.environment().put(name, value)
      )
      val process = start(builder)
      // What the command has started would go on without it, and write into a folder that is about to be deleted.
      def end(): Unit =
        val all = process.toHandle :: process.descendants.iterator.asScala.toList
        all.foreach(one => { val _ = one.destroyForcibly() })
        val _ = process.waitFor()
      def send(signal: String): Unit =
        val _ = run(List("kill", s"-$signal", process.pid.toString), cwd, Map.empty, "")
      try
        during(Running(
          List(out, err),
          () => process.isAlive,
          () => Some(process.pid),
          (signal, to) =>
            if signal == Signal.QUIT && leads.isEmpty then
              throw IllegalArgumentException(
                "QUIT does not reach a script that Java starts on this machine: Java holds that signal back for itself, and for " +
                  "what it starts. Run the test through ci/run-matrix.sh."
              )
            if to == SignalTo.Group && !(leads.isDefined && ThrowawayMachine.isThis) then
              throw IllegalArgumentException(
                "a signal goes to the whole process group only in a container, where it can reach nothing but the script. Run the test " +
                  "through ci/run-matrix.sh, or send the signal to the shell alone."
              )
            if to == SignalTo.Group then OwnGroup.signal(process, signal.toString) else send(signal.toString)
        ))
      catch
        case failure: Throwable =>
          end()
          throw failure
      if !process.waitFor(TimeLimitSeconds, TimeUnit.SECONDS) then
        end()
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
