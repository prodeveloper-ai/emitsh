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
    Exec.start(ProcessBuilder(command*).redirectError(ProcessBuilder.Redirect.INHERIT))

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

  /** `during` gets the command while it runs. */
  def run(
      command: List[String],
      cwd: Path,
      env: Map[String, String],
      stdin: String,
      during: Option[Running => Unit] = None,
  ): ExecResult =
    TempDir("emitsh-io") { io =>
      val (in, out, err) = (io.resolve("in"), io.resolve("out"), io.resolve("err"))
      Files.write(in, stdin.getBytes(UTF_8))
      val id  = numbers.incrementAndGet().toString
      val pid = io.resolve("pid")
      // The shell that writes its number becomes the command, so the number stays that of the command, and of its process group.
      val started =
        if during.isEmpty then command else List("sh", "-c", "echo $$ >\"$0\" && exec \"$@\"", pid.toString) ++ command
      val job = Files.write(io.resolve("job"), text(id, started, cwd, env, in, out, err).getBytes(UTF_8))
      val end = CompletableFuture[Int]()
      waiting.put(id, end)
      submit(job)
      for observe <- during do
        def number() =
          if Files.exists(pid) then Some(Files.readString(pid)).filter(_.endsWith("\n")).map(_.trim) else None
        val running = Running(
          List(out, err),
          () => !end.isDone,
          () => number().flatMap(_.toLongOption),
          (signal, to) => ContainerJobs.signal(container, command, number(), signal.toString, to)
        )
        try observe(running)
        catch
          case failure: Throwable =>
            if !end.isDone && number().isDefined then
              try ContainerJobs.signal(container, command, number(), "KILL", SignalTo.Group)
              catch case _: AssertionError => () // It has ended in the meantime.
            throw failure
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

  private val besides = TrieMap.empty[Container, ContainerJobs]

  /** For what is done to a command while it runs, such as a signal. All other places may be taken by commands that wait for one. */
  def extra(container: Container): ContainerJobs =
    besides.synchronized(besides.getOrElseUpdate(container, ContainerJobs(container)))

  /** Sends a signal to a command that [[run]] has started. The number of a process that has ended can go to another one, so this looks
    * whether the process still is that command.
    */
  private def signal(
      container: Container,
      command: List[String],
      pid: Option[String],
      signal: String,
      to: SignalTo
  ): Unit =
    val number = pid.filter(
      _.matches("[1-9][0-9]*")
    ).filter(_ != "1").getOrElse(throw AssertionError("the script has not started yet"))
    val script =
      """case $(tr '\0' ' ' <"/proc/$1/cmdline") in "$2 "*) kill "-$3" "$4$1" ;; *) exit 1 ;; esac"""
    val sent = extra(container).run(
      List("sh", "-c", script, "sh", number, command.mkString(" "), signal, if to == SignalTo.Group then "-" else ""),
      Path.of("/"),
      Map.empty,
      "",
    )
    if sent.exitCode != 0 then
      throw AssertionError(s"the script had ended before it got $signal: ${command.mkString(" ")}\n${sent.stderr}")
