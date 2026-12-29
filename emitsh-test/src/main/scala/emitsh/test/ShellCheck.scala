package emitsh.test

import java.nio.file.Path

/** ShellCheck, the secondary hygiene check (VR-5). It is not an oracle for POSIX.1-2017: with `-s sh`
  * it lets `pipefail`, `$'...'` and the `-nt` family pass. The shells of [[ShellMatrix]] decide that.
  */
object ShellCheck:
  /** The pinned image when `ci/run-matrix.sh` runs the tests, else a `shellcheck` on the PATH, if any. */
  private def program(dir: Path): Option[List[String]] =
    sys.env.get("EMITSH_SHELLCHECK_IMAGE") match
      case Some(image) =>
        val engine = sys.env.getOrElse("EMITSH_ENGINE", "podman")
        Some(List(engine, "run", "--rm", "--network=none", "-v", s"$dir:$dir:ro", image))
      case None => if ShellMatrix.onPath("shellcheck") then Some(List("shellcheck")) else None

  def isAvailable: Boolean = program(Path.of("/")).nonEmpty

  /** The version ShellCheck reports, or None when there is no ShellCheck. */
  def version: Option[String] =
    TempDir("emitsh-shellcheck") { dir =>
      program(dir).map(p => Exec.run(p :+ "--version", dir, Map.empty, "").stdout)
        .flatMap(_.linesIterator.collectFirst { case s"version: $v" => v })
    }

  /** What it says about a file that a script reads: that it does not look into it. Such a file is there only when the script runs. */
  private val SourcedFile = "--exclude=SC1090,SC1091"

  /** Checks scripts that lie in one directory, as `dialect`, `sh` or `bash`; None when there is no ShellCheck. */
  def check(dialect: String, scripts: Path*): Option[ExecResult] =
    val dir = scripts.head.getParent
    program(dir).map(p =>
      Exec.run(p ++ List("-s", dialect, SourcedFile) ++ scripts.map(_.toString), dir, Map.empty, "")
    )
