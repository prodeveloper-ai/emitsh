package emitsh.test

import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.nio.file.{Files, Path}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.{DynamicVariable, Try, Using}

/** The processes that belong to a folder: those that have a path in it among their environment or their arguments, or run in it. So a
  * script is found with all that it has started, also after its own end, and nothing else is, as long as the folder is one that was made
  * for the script.
  *
  * It reads `/proc`. Where there is none, as on macOS, `ps` shows no environment and no folder. There the script gets a process group of
  * its own, and what is in the group belongs to it, beside those that have a path in the folder among their arguments.
  */
private[test] final class FolderProcesses(shell: Shell, folder: Path):
  /** With the slash, so that `old` is not taken for `older`. */
  private val inFolder = s"$folder/"

  /** Whether the script has to run in a process group of its own to be found with all that it has started. */
  val wantsGroup: Boolean = shell.container.isEmpty && FolderProcesses.withPs.value

  /** The number of the script's process, which is that of its group if it has one. */
  @volatile var group: Option[Long] = None

  /** Waits until none is left, up to the given `System.nanoTime`, and tells whether that has come in time. */
  def await(limit: Long): Boolean =
    // Twice, because a process that starts another one and ends can escape one look.
    @tailrec
    def look(): Boolean =
      if find(thenEnd = false).isEmpty && find(thenEnd = false).isEmpty then true
      else if System.nanoTime() > limit then false
      else
        Thread.sleep(20)
        look()
    look()

  /** Ends all of them, each by its own number. */
  def end(): Unit =
    val limit = System.nanoTime() + 5000000000L
    while find(thenEnd = true).nonEmpty && System.nanoTime() < limit do Thread.sleep(20)

  private def find(thenEnd: Boolean): List[Long] = shell.container match
    case Some(container) => inContainer(container, thenEnd)
    case None            => here(thenEnd)

  private def here(thenEnd: Boolean): List[Long] =
    val belongs  = if wantsGroup then isOfScript else (pid: Long) => isOfFolder(Path.of("/proc", pid.toString))
    val possible = if wantsGroup then FolderProcesses.list().filter(isLikely).map(_.pid) else numbered()
    possible.filter(_ != ProcessHandle.current.pid).filter: pid =>
      // The handle knows when its process has started, so it never ends another one that has got the number since.
      val handle = ProcessHandle.of(pid)
      val found  = belongs(pid)
      if found && thenEnd then handle.ifPresent(process => { val _ = process.destroyForcibly() })
      found

  private def numbered(): List[Long] =
    Using.resource(Files.list(Path.of("/proc")))(_.iterator.asScala.flatMap(_.getFileName.toString.toLongOption).toList)

  private def isLikely(process: FolderProcesses.Listed): Boolean =
    group.contains(process.group) || process.command.contains(inFolder)

  /** Asks for this process alone, because an argument with a newline in it can look like a line for another one. */
  private def isOfScript(pid: Long): Boolean = FolderProcesses.list(Some(pid)).headOption.exists: process =>
    // The number of a group is free again when the group is empty. A new one has its first process, and that of the script has ended.
    val isGroup = group.contains(process.group) && FolderProcesses.list(group).isEmpty
    process.pid == pid && (isGroup || process.command.contains(inFolder))

  private def isOfFolder(process: Path): Boolean =
    def text(name: String) = Try(String(Files.readAllBytes(process.resolve(name)), ISO_8859_1)).getOrElse("")
    val wanted = String(inFolder.getBytes(UTF_8), ISO_8859_1)
    text("environ").contains(wanted) || text("cmdline").contains(wanted) ||
    Try(s"${Files.readSymbolicLink(process.resolve("cwd"))}/").toOption.exists(_.startsWith(inFolder))

  private def inContainer(container: Container, thenEnd: Boolean): List[Long] =
    // The folder stands in a file, because this shell would find itself if it were an argument.
    TempDir("emitsh-look") { dir =>
      val wanted = Files.writeString(dir.resolve("folder"), inFolder)
      val action = if thenEnd then "end" else "look"
      val found  = ContainerJobs.extra(container).run(
        List("sh", "-c", FolderProcesses.Look, "sh", wanted.toString, action),
        Path.of("/"),
        Map.empty,
        ""
      )
      found.stdout.linesIterator.flatMap(_.toLongOption).toList
    }

private[test] object FolderProcesses:
  /** Whether to ask `ps`, as on a machine without `/proc`. A test can choose that way on any machine. */
  val withPs: DynamicVariable[Boolean] = DynamicVariable(!Files.isDirectory(Path.of("/proc")))

  private final case class Listed(pid: Long, group: Long, command: String)

  private val Line = "\\s*(\\d+)\\s+(\\d+)\\s+(\\S+)\\s+(.*)".r

  /** The processes that `ps` lists, without those that have ended and wait for their parent to see it. For one process the command is
    * all that it says, and in the list of all only the first line.
    */
  private def list(only: Option[Long] = None): List[Listed] =
    // Each has an option of its own: on macOS a comma after "pid=" can belong to the title of the column.
    val fields = List("pid=", "pgid=", "state=", "args=").flatMap(List("-o", _))
    val which  = only.fold(List("-A"))(pid => List("-p", pid.toString))
    val result = Exec.run("ps" :: "-ww" :: which ::: fields, Path.of("/"), Map.empty, "")
    val lines  = if only.isEmpty then result.stdout.linesIterator.toList else List(result.stdout.replace('\n', ' '))
    lines.collect {
      case Line(pid, group, state, command) if !state.startsWith("Z") => Listed(pid.toLong, group.toLong, command)
    }

  private val Look =
    """{
      |  grep -lsF -f "$1" /proc/[0-9]*/environ /proc/[0-9]*/cmdline
      |  ls -l /proc/[0-9]*/cwd 2>/dev/null | grep -F -f "$1"
      |} | sed -n 's|^.*/proc/\([0-9][0-9]*\)/.*|\1|p' | sort -u | while read -r pid; do
      |  [ "$pid" -gt 1 ] || continue
      |  echo "$pid"
      |  [ "$2" = look ] || kill -KILL "$pid" 2>/dev/null
      |done
      |""".stripMargin
