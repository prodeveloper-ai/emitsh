package emitsh.test

import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.ast.{AndOr as AndOrNode, ArgItem, Pipeline as PipelineNode, ScopeId, Stmt, Word}

/** Running scripts with stubs (VR-3), and what needs a program of any name to test. */
class ShRunnerSuite extends AnyFunSuite, ParallelTestExecution:
  import ShRunnerSuite.*

  for shell <- ShellMatrix.shells do
    test(s"a script runs with its arguments, environment and input in an empty directory (${shell.id})"):
      val result = ShRunner.runScript(reports, shell, List("a b"), Map("V" -> "x  y"), "typed in\n")
      assert(result.exitCode == 7 && result.stderr == "" && result.stubInvocations == Nil, result)
      assert(result.stdout.startsWith("a b\nx  y\ntyped in\n") && result.stdout.trim.endsWith("/work"), result)
      assert(ShRunner.runScript(listsFolder, shell) == ExecResult(0, "", ""))

    test(s"a stub takes the place of a program, and its calls are recorded in order (${shell.id})"):
      val result = ShRunner.runScript(callsTools, shell, stubs = Map("git" -> "echo \"stub $1\"", "tool-x" -> "exit 5"))
      assert(result.stdout == "got stub first\nstatus 5\n", result)
      assert(
        result.stubInvocations == List(
          StubInvocation("git", List("first", "", "a b", "two\nlines\n", "*")),
          StubInvocation("tool-x", Nil),
        )
      )

    test(s"more than ten calls stay in order (${shell.id})"):
      val result = ShRunner.runScript(callsOften, shell, stubs = Map("tool-x" -> ""))
      assert(result.stubInvocations == (1 to 12).toList.map(n => StubInvocation("tool-x", List(n.toString))))

    test(s"stubs at both ends of a pipe are both recorded (${shell.id})"):
      val result = ShRunner.runScript(pipesTools, shell, stubs = Map("tool-a" -> "echo out", "tool-b" -> "cat"))
      assert(result.stdout == "out\n", result)
      assert(result.stubInvocations.map(_.program).sorted == List("tool-a", "tool-b"))

    test(s"a stub for a command that the shell has built in is refused (${shell.id})"):
      val said =
        intercept[IllegalArgumentException](ShRunner.runScript(reports, shell, stubs = Map("printf" -> ""))).getMessage
      assert(said.contains(s"\"printf\" cannot be a stub in ${shell.id}") &&
        said.contains("Run this test in another shell"))
      assert(intercept[IllegalArgumentException](ShRunner.runScript(
        reports,
        shell,
        stubs = Map("a/b" -> "")
      )).getMessage.contains("without a slash"))

    test(s"CR-6: a program can have the name of a reserved word, or one that looks like an assignment (${shell.id})"):
      TempDir("emitsh-names") { dir =>
        // A BusyBox of the machine can have `time` as an applet that it runs without a look at PATH.
        val names = oddNames.filterNot(name => name == "time" && shell.id == "busybox" && !ShellMatrix.isPinned)
        for name <- names do
          ShRunner.writeProgram(dir.resolve(name), "#!/bin/sh\necho \"program $1\"\n")
        val result =
          ShRunner.runScript(runsOddNames(names), shell, List(dir.toString), Map("PATH" -> s"$dir:${shell.searchPath}"))
        assert(result == ExecResult(0, (names ++ names).map(n => s"program $n\n").mkString + "program linked\n", ""))
      }

    test(s"the nodes that no operation makes yet are written as shell (${shell.id})"):
      val result = ShRunner.runScript(
        laterNodes,
        shell,
        stdin = "  a \\ line  \n b \\\\ c \n",
        stubs = Map("legacy" -> "echo \"legacy $1\"")
      )
      assert(result ==
        ExecResult(0, "<  a \\ line  >\n<b \\ c>\nlegacy x y\n", "", List(StubInvocation("legacy", List("x y")))))

object ShRunnerSuite:
  def listsFolder = Target.Posix2017.script(run(cmd("ls", "-A")))
  def callsOften  = Target.Posix2017.script(for n <- 1 to 12 do run(cmd("tool-x", n)))

  def reports = Target.Posix2017.script:
    run(printf("%s\n", arg[Str](1), envVar[Str]("V")))
    run(cmd("cat"))
    run(pwd())
    exit(7)

  def callsTools = Target.Posix2017.script:
    val got = define("got", capture(cmd("git", "first", "", "a b", "two\nlines\n", "*")))
    run(echo("got", got))
    val status = define("status", 0)
    define("nothing", capture(cmd("tool-x")) orElse saveLastStatus(status))
    run(echo("status", status))

  def pipesTools = Target.Posix2017.script(run(cmd("tool-a") | cmd("tool-b")))

  /** The words that start a statement in some shell, and names that need quotes for other reasons. */
  val oddNames: List[String] = emitsh.macros.IdentMacro.ReservedWords.toList.sorted ++
    List("{", "}", "!", "]]", "a=b", "=", "x y", "*", "~", "it's", "#c", "-x", "$x")

  def runsOddNames(names: List[String]) = Target.Posix2017.script:
    val dir = define("dir", arg[Path](1))
    for name <- names do run(cmd(name, name))
    // A path makes a word of several parts, whose start must not look like an assignment either.
    for name <- names do run(cmd(dir / name, name))
    // Here the start is known when the script is written, and looks like an assignment by itself.
    val file = define("file", "x")
    run(cmd("mkdir", "a=") && cmd("ln", "-s", dir / "if", "a=/x"))
    run(cmd(path("a=") / file, "linked"))

  def laterNodes =
    val scope = ScopeId.fresh()
    def read(raw: Boolean) = Stmt.Run(AndOrNode.Single(PipelineNode.ReadInto("line", scope, raw, false, Nil)))
    val first = Stmt.Assign("line", scope, ast.AssignRhs.WordRhs(Word.lit(""), Nil), isNumber = false)
    val line  = Word(ast.WordPart.VarRef("line", Some(scope)))
    val show  = Stmt.Run(AndOrNode.Single(PipelineNode.Cmd(
      Nil,
      Word.lit("printf"),
      List(Word.lit("<%s>\\n"), line).map(ArgItem.Single(_)),
      Nil
    )))
    val call =
      Stmt.Run(AndOrNode.Single(PipelineNode.CallExternFn("legacy", List(ArgItem.Single(Word.lit("x y"))), Nil)))
    new Script[Posix2017, Capability](
      TargetId.Posix2017,
      Caps.none,
      scope,
      List(first, read(false), show, read(true), show, call)
    )
