package emitsh.test

import java.nio.charset.Charset
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import emitsh.ast.{AndOr, ArgItem, CompilationUnit, FnDef, Pipeline, ScopeId, Script, Stmt}
import emitsh.compiler.{CompileConfig, Render}
import emitsh.dsl.ShFn
import emitsh.target.{Capability, ShellTarget, Target}

/** Runs scripts in a real shell, with stand-ins for the programs they call (VR-3).
  *
  * `stubs` maps the name of a program to the body of a shell script that takes its place, `""` for one that does
  * nothing and succeeds. The result lists every call of a stub with its arguments. A stub is found through PATH,
  * and a command that the shell runs without looking there cannot have one: a builtin such as `printf`, and in
  * some builds of BusyBox every applet, `dirname` and `mktemp` among them. Such a stub is refused, because the
  * test would run the real command in silence.
  */
object ShRunner:
  /** The text of a script or a library as the tests run it, for a test that writes the file itself: what it compiles to. When the
    * environment variable `EMITSH_SHFMT_IMAGE` names a container image of shfmt, it is what shfmt makes of that. A test that compares
    * the text itself takes it from [[HostAssert.assertCompiles]], which never changes it.
    */
  def shellText(unit: CompilationUnit[?, ?], config: CompileConfig = CompileConfig.default): String =
    Shfmt(unit, HostAssert.assertCompiles(unit, config))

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
      val file = write(dir.resolve("script.sh"), shellText(script, config))
      runFile(file.toString, shell, Files.createDirectory(dir.resolve("work")), args, env, stdin, stubs)
    }

  /** Runs a script as [[runScript]] does, and calls `during` while it runs, to send it signals:
    * {{{
    *   val result = ShRunner.runWhile(script, shell): running =>
    *     running.awaitOutput("ready")
    *     running.send(Signal.INT, SignalTo.Group)
    *   assert(result.exitCode == 130)
    * }}}
    * The result is what the script has done until its end. If `during` fails, the script is killed.
    */
  def runWhile(
      script: Script[?, ?],
      shell: Shell,
      args: List[String] = Nil,
      env: Map[String, String] = Map.empty,
      stdin: String = "",
      stubs: Map[String, String] = Map.empty,
      config: CompileConfig = CompileConfig.default,
  )(during: Running => Unit): ExecResult =
    TempDir("emitsh run") { dir =>
      val file = write(dir.resolve("script.sh"), shellText(script, config))
      val work = Files.createDirectory(dir.resolve("work"))
      withStubs(stubs, shell, env)(shell.runWhile(file.toString :: args, work, _, stdin)(during))
    }

  /** Runs one function with these arguments, in a script of `target` that holds nothing but the function, those that it calls, and
    * the call. The result is what the function prints and the status that it ends with.
    *
    * In a script Scala checks every call. Here the arguments are any texts, so their number and the numbers among them are checked
    * before the shell sees them.
    */
  def runFn[T <: ShellTarget, C <: Capability](
      fn: ShFn[T, C, ?, ?],
      target: Target[T, C],
      shell: Shell,
      args: List[String] = Nil,
      env: Map[String, String] = Map.empty,
      stdin: String = "",
      stubs: Map[String, String] = Map.empty,
      config: CompileConfig = CompileConfig.default,
  ): ExecResult =
    checkArguments(fn.fnDef, args)
    val call   = Pipeline.CallFn(fn.fnDef, List(ArgItem.AllPositional), Nil)
    val script = new Script[T, C](target.targetId, target.caps, ScopeId.fresh(), List(Stmt.Run(AndOr.Single(call))))
    val shown  = HostAssert.assertCompiles(script, config)
    for name <- stubs.keys.toList.sorted if shown.linesIterator.contains(s"$name() {") do
      throw IllegalArgumentException(
        s"\"$name\" cannot be a stub: it is a function that this test runs, and the shell would never look for the stub."
      )
    runScript(script, shell, args, env, stdin, stubs, config)

  private def checkArguments(fn: FnDef, args: List[String]): Unit =
    val wanted = if fn.takesMore then s"${fn.fixedArity} or more" else s"${fn.fixedArity}"
    if args.size < fn.fixedArity || (args.size > fn.fixedArity && !fn.takesMore) then
      throw IllegalArgumentException(
        s"the function \"${fn.name}\" takes $wanted arguments, and this test gives it ${args.size}."
      )
    for i <- fn.numParams.toList.sorted; text = args(i - 1) if !text.matches("-?(0|[1-9][0-9]*)") do
      throw IllegalArgumentException(
        s"parameter $i of the function \"${fn.name}\" is a number, and this test gives it \"$text\", which no script could do."
      )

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
  ): ExecResult = withStubs(stubs, shell, env)(shell.run(file :: args, cwd, _, stdin))

  /** Calls `start` with an environment in which the stubs take the place of the programs. An argument is any bytes, and `charset` makes
    * a text of them.
    */
  private[test] def withStubs(
      stubs: Map[String, String],
      shell: Shell,
      env: Map[String, String],
      charset: Charset = UTF_8
  )(
      start: Map[String, String] => ExecResult
  ): ExecResult =
    if stubs.isEmpty then start(env)
    else
      stubs.keys.toList.sorted.foreach(checkStub(_, shell))
      TempDir("emitsh-stubs") { dir =>
        val programs = Files.createDirectory(dir.resolve("programs"))
        val calls    = Files.createDirectory(dir.resolve("calls"))
        for (name, body) <- stubs do
          writeProgram(programs.resolve(name), stub(name, body, calls))
        val path = s"$programs:${env.getOrElse("PATH", shell.searchPath)}"
        start(env + ("PATH" -> path)).copy(stubInvocations = invocations(calls, charset))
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

  private def invocations(calls: Path, charset: Charset): List[StubInvocation] =
    calls.toFile.list.toList.sortBy(_.toInt).map { n =>
      String(Files.readAllBytes(calls.resolve(n)), charset).split("\u0000", -1).toList.dropRight(1) match
        case program :: args => StubInvocation(program, args)
        case Nil             => throw AssertionError(s"the stub of call $n was stopped before it noted its arguments")
    }

  private def write(file: Path, text: String): Path = Files.write(file, text.getBytes(UTF_8))
