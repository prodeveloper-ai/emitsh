package emitsh.test

import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.nio.file.{Files, Path}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** The processes that belong to a folder: those that have a path in it among their environment or their arguments, or run in it. So a
  * script is found with all that it has started, also after its own end, and nothing else is, as long as the folder is one that was made
  * for the script.
  *
  * It reads `/proc`. Where there is none, as on macOS, it finds nothing.
  */
private[test] final class FolderProcesses(shell: Shell, folder: Path):
  /** With the slash, so that `old` is not taken for `older`. */
  private val inFolder = s"$folder/"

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
    val proc = Path.of("/proc")
    if !Files.isDirectory(proc) then Nil
    else
      val numbers =
        Using.resource(Files.list(proc))(_.iterator.asScala.flatMap(_.getFileName.toString.toLongOption).toList)
      numbers.filter(_ != ProcessHandle.current.pid).filter: pid =>
        // The handle knows when its process has started, so it never ends another one that has got the number since.
        val handle  = ProcessHandle.of(pid)
        val belongs = isOfFolder(proc.resolve(pid.toString))
        if belongs && thenEnd then handle.ifPresent(process => { val _ = process.destroyForcibly() })
        belongs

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

private object FolderProcesses:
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
