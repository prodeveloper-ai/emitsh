package emitsh.test

import java.nio.file.{Files, Path}
import scala.collection.concurrent.TrieMap
import scala.jdk.CollectionConverters.*

/** A shell to run scripts in.
  *
  * @param id the name the matrix gives it, such as `dash-ubuntu`
  * @param tiers the target header tokens it is an oracle for, such as `posix-2017`
  * @param program the command that starts it, such as `bash --posix`
  * @param versionProbe a `sh` command line that prints its version, and the version that is pinned
  * @param container the container it runs in, or None for a shell of this machine
  */
final case class Shell(
    id: String,
    tiers: Set[String],
    program: List[String],
    versionProbe: Option[(String, String)],
    container: Option[Container],
):
  /** Whether a script can do no harm here: in a container, or on a machine of CI that is thrown away after the tests. Test a cleanup that
    * could remove the wrong folder, and a signal to a whole process group, only where this is so.
    */
  def isIsolated: Boolean = container.isDefined || ThrowawayMachine.isThis

  /** Runs the shell with these arguments, such as the path of a script and the script's own arguments. */
  def run(args: List[String], cwd: Path, env: Map[String, String] = Map.empty, stdin: String = ""): ExecResult =
    exec(program ++ args, cwd, env, stdin)

  /** The same, with a look at the shell while it runs.
    *
    * @param inOwnGroup whether the shell gets a process group of its own on this machine as well. In a container it always has one
    */
  private[test] def runWhile(
      args: List[String],
      cwd: Path,
      env: Map[String, String],
      stdin: String,
      inOwnGroup: Boolean = false
  )(
      during: Running => Unit
  ): ExecResult = container match
    case None    => Exec.run(program ++ args, cwd, env, stdin, inOwnGroup || ThrowawayMachine.isThis, during)
    case Some(c) => ContainerJobs.of(c).run(program ++ args, cwd, env, stdin, Some(during))

  /** The version the shell reports, when the matrix pins one. */
  def reportedVersion: Option[String] =
    versionProbe.map((probe, _) =>
      TempDir("emitsh-version")(d => exec(List("sh", "-c", probe), d, Map.empty, "").stdout.trim)
    )

  /** PATH as the shell has it, which in a container is not the one of this machine. */
  private[test] lazy val searchPath: String = ask("printf %s \"$PATH\"")

  private val withoutPath = TrieMap.empty[String, Boolean]

  /** Whether the shell runs this command itself. `command -v` prints a path for any other. */
  private[test] def runsWithoutPath(name: String): Boolean =
    withoutPath.getOrElseUpdate(name, ask("command -v -- \"$1\" || :", name).headOption.exists(_ != '/'))

  private def ask(script: String, args: String*): String =
    TempDir("emitsh-ask")(d => exec(program ::: "-c" :: script :: "sh" :: args.toList, d, Map.empty, "").stdout.trim)

  private def exec(command: List[String], cwd: Path, env: Map[String, String], stdin: String): ExecResult =
    container match
      case None    => Exec.run(command, cwd, env, stdin, ThrowawayMachine.isThis)
      case Some(c) => ContainerJobs.of(c).run(command, cwd, env, stdin)

/** A running container, and the program that reaches it: podman or docker. */
final case class Container(engine: String, name: String)

/** The shells the tests run in (VR-4): the pinned ones, when `ci/run-matrix.sh` has started them, and
  * otherwise those found on this machine, whose versions nobody pins.
  */
object ShellMatrix:
  lazy val shells: List[Shell] =
    sys.env.get("EMITSH_MATRIX").fold(local)(file =>
      pinned(Path.of(file), sys.env.getOrElse("EMITSH_ENGINE", "podman"))
    )

  def isPinned: Boolean = sys.env.contains("EMITSH_MATRIX")

  def forTier(headerId: String): List[Shell] = shells.filter(_.tiers(headerId))

  /** Reads `ci/shells.tsv`; its first line names the columns. */
  private[test] def pinned(file: Path, engine: String): List[Shell] =
    Files.readAllLines(file).asScala.toList.filterNot(l => l.isBlank || l.startsWith("#")).map { line =>
      line.split("\t").toList match
        case List(id, tiers, service, _, program, version, probe) =>
          Shell(
            id,
            tiers.split(",").toSet,
            program.split(" ").toList,
            Some((probe, version)),
            Some(Container(engine, s"emitsh-$service"))
          )
        case other => throw IllegalArgumentException(s"$file: ${other.size} columns instead of 7: $line")
    }

  private def local: List[Shell] =
    List(
      Shell("dash", Set("posix-2017"), List("dash"), None, None),
      Shell("bash-posix", Set("posix-2017"), List("bash", "--posix"), None, None),
      Shell("busybox", Set("posix-2017"), List("busybox", "sh"), None, None),
      Shell("bash", Set("bash-3.2+"), List("bash"), None, None),
    ).filter(s => onPath(s.program.head))

  private[test] def onPath(program: String): Boolean =
    sys.env.getOrElse("PATH", "").split(java.io.File.pathSeparator).exists(d =>
      d.nonEmpty && Files.isExecutable(Path.of(d, program))
    )
