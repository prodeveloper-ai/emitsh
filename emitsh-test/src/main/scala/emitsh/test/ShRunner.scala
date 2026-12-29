package emitsh.test

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import emitsh.ast.Script
import emitsh.compiler.{CompileConfig, Render}

/** Runs scripts in a real shell, with stand-ins for the programs they call (VR-3).
  *
  * `stubs` maps the name of a program to the body of a shell script that takes its place, `""` for one that does
  * nothing and succeeds. The result lists every call of a stub with its arguments. A stub is found through PATH,
  * and a command that the shell runs without looking there cannot have one: a builtin such as `printf`, and in
  * some builds of BusyBox every applet, `dirname` and `mktemp` among them. Such a stub is refused, because the
  * test would run the real command in silence.
  */
object ShRunner:
  /** Compiles a script and runs it in a new empty directory. */
  def runScript(
      script: Script[?, ?],
      shell: Shell,
      args: List[String] = Nil,
      env: Map[String, String] = Map.empty,
      stdin: String = "",
      stubs: Map[String, String] = Map.empty,
      config: CompileConfig = CompileConfig.default,
  ): ExecResult =
    TempDir("emitsh run") { dir =>
      val file = write(dir.resolve("script.sh"), HostAssert.assertCompiles(script, config))
      runFile(file.toString, shell, Files.createDirectory(dir.resolve("work")), args, env, stdin, stubs)
    }

  /** Runs a script that is already in a file. `file` is the path as the caller of the script writes it, which the
    * script sees as `$0`: it can be relative to `cwd`.
    */
  def runFile(
      file: String,
      shell: Shell,
      cwd: Path,
      args: List[String] = Nil,
      env: Map[String, String] = Map.empty,
      stdin: String = "",
      stubs: Map[String, String] = Map.empty,
  ): ExecResult =
    if stubs.isEmpty then shell.run(file :: args, cwd, env, stdin)
    else
      stubs.keys.toList.sorted.foreach(checkStub(_, shell))
      TempDir("emitsh-stubs") { dir =>
        val programs = Files.createDirectory(dir.resolve("programs"))
        val calls    = Files.createDirectory(dir.resolve("calls"))
        for (name, body) <- stubs do
          writeProgram(programs.resolve(name), stub(name, body, calls))
        val path = s"$programs:${env.getOrElse("PATH", shell.searchPath)}"
        shell.run(file :: args, cwd, env + ("PATH" -> path), stdin).copy(stubInvocations = invocations(calls))
      }

  /** Writes a file that can be run as a program. Tests that run at the same time do not disturb it. */
  def writeProgram(file: Path, text: String): Path = Exec.writeProgram(file, text)

  private def checkStub(name: String, shell: Shell): Unit =
    if name.isEmpty || name.contains('/') then
      throw IllegalArgumentException(s"\"$name\" cannot be a stub: the shell looks up only names without a slash.")
    if shell.runsWithoutPath(name) then
      throw IllegalArgumentException(
        s"\"$name\" cannot be a stub in ${shell.id}: that shell has the command built in and never looks for it on PATH. " +
          "Run this test in another shell, or stub a program that is not built in."
      )

  /** A stub notes its call before it does anything else. Every call gets a file of its own, because the commands of
    * a pipe run at the same time; `set -C` makes the shell refuse to create a file that is already there.
    */
  private def stub(name: String, body: String, calls: Path): String =
    val call = s"${Render.literal(calls.toString)}/$$n"
    s"""#!/bin/sh
       |(
       |  n=1
       |  until (set -C; : >$call) 2>/dev/null; do
       |    n=$$((n + 1))
       |    [ "$$n" -lt 10000 ] || exit 1
       |  done
       |  printf '%s\\0' ${Render.literal(name)} "$$@" >>$call
       |) || exit 125
       |""".stripMargin + body + "\n"

  private def invocations(calls: Path): List[StubInvocation] =
    calls.toFile.list.toList.sortBy(_.toInt).map { n =>
      String(Files.readAllBytes(calls.resolve(n)), UTF_8).split("\u0000", -1).toList.dropRight(1) match
        case program :: args => StubInvocation(program, args)
        case Nil             => throw AssertionError(s"the stub of call $n was stopped before it noted its arguments")
    }

  private def write(file: Path, text: String): Path = Files.write(file, text.getBytes(UTF_8))
