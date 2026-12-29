package emitsh.test

import java.io.BufferedReader
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, TimeUnit, TimeoutException}
import java.util.concurrent.atomic.AtomicLong
import scala.collection.concurrent.TrieMap
import emitsh.compiler.Render

/** Runs commands in one container, each in a process of its own, through a single `podman exec` that stays open.
  *
  * An exec of its own for every command takes about a second when many tests run at the same time, and the command itself a few
  * milliseconds. Here `xargs` in the container reads the paths of jobs from the open exec and starts them side by side. It is not a
  * shell loop with `&`, because a shell starts such a job with SIGINT and SIGQUIT ignored, and a script cannot trap a signal that was
  * ignored when it started.
  */
private[test] final class ContainerJobs(container: Container):
  private val waiting = TrieMap.empty[String, CompletableFuture[Int]]
  private val numbers = AtomicLong()

  private val process: Process =
    // Each job writes one short line when it ends, which a pipe keeps in one piece.
    val command = List(
      container.engine, "exec", "-i", container.name, "xargs", "-n", "1", "-P", ContainerJobs.AtOnce.toString, "sh"
    )
    ProcessBuilder(command*).redirectError(ProcessBuilder.Redirect.INHERIT).start()

  private val reader = Thread(() => readEnds(process.inputReader(UTF_8)), s"jobs in ${container.name}")
  reader.setDaemon(true)
  reader.start()

  private def readEnds(ends: BufferedReader): Unit =
    try
      Iterator.continually(ends.readLine()).takeWhile(_ != null).foreach: line =>
        line.split(" ") match
          case Array(id, status) => waiting.remove(id).foreach(_.complete(status.toInt))
          case _                 => ()
    finally
      val gone = AssertionError(
        s"${container.name} takes no more commands: is it running, and does it have xargs, env and setsid?"
      )
      waiting.values.foreach(_.completeExceptionally(gone))

  def run(command: List[String], cwd: Path, env: Map[String, String], stdin: String): ExecResult =
    TempDir("emitsh-io") { io =>
      val (in, out, err) = (io.resolve("in"), io.resolve("out"), io.resolve("err"))
      Files.write(in, stdin.getBytes(UTF_8))
      val id  = numbers.incrementAndGet().toString
      val job = Files.write(io.resolve("job"), text(id, command, cwd, env, in, out, err).getBytes(UTF_8))
      val end = CompletableFuture[Int]()
      waiting.put(id, end)
      submit(job)
      val status =
        try end.get(Exec.TimeLimitSeconds, TimeUnit.SECONDS)
        catch
          case _: TimeoutException =>
            throw AssertionError(s"no end after ${Exec.TimeLimitSeconds} s: ${command.mkString(" ")}")
        finally waiting.remove(id)
      ExecResult(status, String(Files.readAllBytes(out), UTF_8), String(Files.readAllBytes(err), UTF_8))
    }

  private def submit(job: Path): Unit = synchronized {
    // Quoted for xargs, which splits at blanks.
    process.getOutputStream.write(s"\"$job\"\n".getBytes(UTF_8))
    process.getOutputStream.flush()
  }

  /** `env` keeps the variables of this small script from the command. `setsid` puts it into a process group of its own, so that a
    * `kill 0` in it reaches no other job.
    */
  private def text(
      id: String,
      command: List[String],
      cwd: Path,
      env: Map[String, String],
      in: Path,
      out: Path,
      err: Path
  ): String =
    def word(value: Any) = Render.literal(value.toString)
    val variables = env.toList.sorted.map((name, value) => word(s"$name=$value"))
    val words     = "env" :: List("PWD", "OLDPWD", "SHLVL", "_").flatMap(List("-u", _)) ::: variables ::: "setsid" ::
      command.map(word)
    s"""cd ${word(cwd)} && ${words.mkString(" ")} <${word(in)} >${word(out)} 2>${word(err)}
       |echo ${word(id)} $$?
       |""".stripMargin

private[test] object ContainerJobs:
  /** How many commands of one container run at the same time. The others wait for their turn. */
  private val AtOnce = 16

  private val open = TrieMap.empty[Container, ContainerJobs]

  def of(container: Container): ContainerJobs =
    open.synchronized(open.getOrElseUpdate(container, ContainerJobs(container)))
