package emitsh.test

import java.util.concurrent.ConcurrentHashMap
import emitsh.ast.CompilationUnit
import emitsh.target.TargetId

/** shfmt, which many projects run on all their shell files. A generated script has to do the same after it (NFR-6). `ci/run-matrix.sh`
  * runs the tests of the examples a second time with `EMITSH_SHFMT_IMAGE`, and [[ShRunner]] then runs what shfmt makes of each script.
  */
private[test] object Shfmt:
  private val image = sys.env.get("EMITSH_SHFMT_IMAGE")

  /** Whether the scripts of this test run are formatted. */
  def isOn: Boolean = image.nonEmpty

  private val done = ConcurrentHashMap[(TargetId, String), String]()

  /** The compiled text of `unit`, formatted in the style that shfmt has without options, or unchanged when there is no image. */
  def apply(unit: CompilationUnit[?, ?], text: String): String =
    image.fold(text)(name => done.computeIfAbsent((unit.targetId, text), _ => format(name, unit.targetId, text)))

  private def format(image: String, target: TargetId, text: String): String =
    val engine  = sys.env.getOrElse("EMITSH_ENGINE", "podman")
    val dialect = if target == TargetId.Posix2017 then "posix" else "bash"
    val command = List(engine, "run", "--rm", "-i", "--network=none", image, "-ln", dialect, "-")
    val result  = TempDir("emitsh-shfmt")(dir => Exec.run(command, dir, Map.empty, text))
    if result.exitCode != 0 || result.stdout.isEmpty then
      throw AssertionError(s"shfmt does not take this script: ${result.stderr}\n$text")
    result.stdout
