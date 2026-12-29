package externalcaller

import java.nio.file.Files
import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.test.{HostAssert, ShellCheck, ShellMatrix, TempDir}

/** What scripts compile to, and what the compiler refuses: CR-1, CR-2, CR-5, CR-6, PR-2. */
class CompileSuite extends AnyFunSuite:
  import CompileSuite.*

  for golden <- Goldens.all do
    test(s"golden: ${golden.name}"):
      HostAssert.assertSnapshot(golden.script(), golden.shell, golden.config)

    test(s"CR-6: the same bytes every time: ${golden.name}"):
      HostAssert.assertDeterministic(golden.script(), golden.config)

  test("VR-5: ShellCheck finds nothing in the golden scripts"):
    assume(ShellMatrix.isPinned || ShellCheck.isAvailable, "there is no ShellCheck on this machine")
    TempDir("emitsh-golden") { dir =>
      // `commands` has what ShellCheck suspects, on purpose: a redirection order, a program called `if`, a
      // printf without values. And it advises against `read` without -r, which readLineRaw is for. ExecutionSuite and ShRunnerSuite run these forms.
      // It does not look into the text of a trap for the first value of a variable. It advises to write an element in a sum without ${},
      // where Bash takes one that is not there for 0, also under set -u. Raw code does what emitsh never writes.
      val scripts =
        Goldens.all.filterNot(g =>
          Set(
            "commands", "reading with backslashes", "traps", "sums of elements", "raw code", "raw code of Bash"
          )(g.name)
        )
      for (dialect, chosen) <- scripts.groupBy(g => if g.shell.contains("target=bash") then "bash" else "sh") do
        val files = chosen.map(g => Files.write(dir.resolve(s"${g.name}.sh"), g.shell.getBytes("UTF-8")))
        val found = ShellCheck.check(dialect, files*).get
        assert(found.exitCode == 0, found.stdout + found.stderr)
    }

  test("SR-9: a computed exit status outside 0 to 255 is refused, wherever it stands"):
    val errors = HostAssert.assertFailsWith(badStatuses(300, -1), ErrorCode.InvalidExitCode, ErrorCode.InvalidExitCode)
    assert(errors.map(_.message.take(18)) == List("exit status 300 is", "exit status -1 is "))
    assert(errors.forall(_.context == "script:main"))
    HostAssert.assertHint(errors, ErrorCode.InvalidExitCode, "Compute a status in that range")
    HostAssert.assertCompiles(badStatuses(255, 0))

  test("PR-6: pipefail is refused for POSIX, and the author is told what to do"):
    val pipefail = CompileConfig(protectiveOptions = ProtectiveOptions(pipefail = Some(true)))
    val errors   = HostAssert.assertFailsWith(badStatuses(0, 0), pipefail, ErrorCode.TargetBoundaryViolation)
    HostAssert.assertHint(errors, ErrorCode.TargetBoundaryViolation, "Target.Bash32")
    HostAssert.assertCompiles(Goldens.bash, pipefail)

  test("CR-2: one error does not hide another"):
    val pipefail = CompileConfig(protectiveOptions = ProtectiveOptions(pipefail = Some(true)))
    val errors   = HostAssert.assertFailsWith(
      badStatuses(256, 1000),
      pipefail,
      ErrorCode.InvalidExitCode,
      ErrorCode.InvalidExitCode,
      ErrorCode.TargetBoundaryViolation,
    )
    // The errors of the script come in the order of its lines.
    assert(errors.map(_.message.take(16)).tail == List("exit status 256 ", "exit status 1000"))

  test("a text with a NUL character is refused where it is written, as no shell can hold it"):
    def refused(code: => Any): Unit =
      assert(intercept[IllegalArgumentException](code).getMessage.contains("holds a NUL character"))
    refused(cmd("a\u0000b"))
    refused(cmd("ls", "a\u0000b"))
    refused(path("\u0000"))
    refused(str"a\u0000${argCount}")
    refused(printf("\u0000"))
    refused(Target.Posix2017.script(define("x", "\u0000")))

  /** A variable of some script, outside of it. */
  private def variable[A](make: Builder[Posix2017, Capability] ?=> A): A =
    var made: Option[A] = None
    val _ = Target.Posix2017.script { made = Some(make) }
    made.get

  private def refusal(code: => Any): String = intercept[RuntimeException](code).getMessage

  test("SR-7: a helper that holds the Builder of the block around it is refused, and told what it needs"):
    val said = refusal(Target.Posix2017.script {
      def fail(message: String) = { emitsh.run(echo(message).stdoutToStderr); exit(1) }
      define("here", capture(pwd()) orElse fail("no folder"))
    })
    assert(said.contains("inside another block") && said.contains("(using Builder[Posix2017, Capability])"))
    // The same helper is right where no other block is open.
    HostAssert.assertSnapshot(
      Target.Posix2017.script { def fail(status: Int) = exit(status); fail(1) },
      "#!/bin/sh\n# emitsh: target=posix-2017\nset -eu\n\nexit 1\n",
    )

  test("a block opened with the Builder of a block around it is refused as well"):
    val said = refusal(Target.Posix2017.script {
      def value = capture(pwd()) orElse exit(1)
      define("a", capture(pwd()) orElse { define("b", value); () })
    })
    assert(said.contains("inside another block"))

  test("two levels down, the Builder of the script is still refused, and that of the block between them too"):
    def nested(level: Int) = Target.Posix2017.script {
      val outer = summon[Builder[Posix2017, Capability]]
      define(
        "a",
        capture(pwd()) orElse {
          val middle = summon[Builder[Posix2017, Capability]]
          define("b", capture(pwd()) orElse exit(1)(using if level == 0 then outer else middle))
          ()
        }
      )
    }
    assert(refusal(nested(0)).contains("inside another block"))
    assert(refusal(nested(1)).contains("inside another block"))

  test("what writes after its script or block is complete is refused, not lost"):
    var late: () => Unit = () => ()
    Target.Posix2017.script { late = () => exit(1) }
    assert(refusal(late()).contains("already complete"))
    val said = refusal(Target.Posix2017.script {
      define("a", capture(pwd()) orElse { late = () => exit(2) })
      late()
    })
    assert(said.contains("already complete"))

  test("a body that throws leaves the block around it usable"):
    HostAssert.assertSnapshot(
      Target.Posix2017.script {
        try define("a", capture(pwd()) orElse sys.error("stop"))
        catch case _: RuntimeException => ()
        exit(1)
      },
      "#!/bin/sh\n# emitsh: target=posix-2017\nset -eu\n\nexit 1\n",
    )

  test("FR-6: a variable for a command that depends on an earlier one is refused, as shells read it differently"):
    val home = envVar[Path]("HOME")
    // The value of the script's own N, which a command can get another value for as well.
    val n    = variable(define("number", 1))
    val base = cmd("tool").withEnv("HOME", "/tmp/fake").withEnv("number", 2)
    for value <- List[Arg](home, str"$home/.config", n + 1, 2 * (3 - n)) do
      val said = refusal(base.withEnv("CFG", value))
      assert(said.contains("which this command sets before it") && said.contains("define"), said)
    // Every program in a capture gets the variable, without a sign of it in the script.
    for value <- List[Arg](capture(cmd("env")).unsafeInline, str"a${capture(home.printed).unsafeInline}") do
      assert(refusal(base.withEnv("CFG", value)).contains("a capture"))
    HostAssert.assertCompiles(Target.Posix2017.script {
      emitsh.run(cmd("tool").withEnv(
        "CFG",
        str"$home/.config"
      ).withEnv("HOME", "/tmp/fake").withEnv("X", envVar[Str]("Y")))
      emitsh.run(cmd("tool").withEnv("CFG", capture(cmd("env")).unsafeInline).withEnv("HOME", "/tmp/fake"))
    })

  test("SR-10: a here-document that reads a variable of its command is refused, as Bash 3.2 gives it the new value"):
    def script(body: Var[Num] => Builder[Posix2017, Capability] ?=> Any) =
      HostAssert.assertCompiles(Target.Posix2017.script {
        val n = define("n", 1); val _ = body(n); emitsh.run(cmd("a", n))
      })
    def tool                 = cmd("cat").withEnv("X", "1").withEnv("n", arg[Str](1))
    def doc(text: Expr[Str]) = hereDocExpanded("EOF", text)
    val reads = List[Var[Num] => Expr[Str]](
      n => n,
      n => n + 1,
      n => str"a $n",
      n => n.length,
      n => n.orDefault(2),
      n => arg[Str](2).orDefault(n)
    )
    for text <- reads do
      for use <- List[Expr[Str] => Any](
          t => tool.hereDoc(doc(t)),
          t => tool.redirectFd(Redirect.hereDoc(doc(t))),
          t => tool.redirectFd(Redirect.hereDoc(3, doc(t))),
          t => tool.discardAll.hereDoc(doc(t)),
          t => tool.stderrToStdout.hereDoc(doc(t)),
          t => tool.stderrToStdout.redirectFd(Redirect.hereDoc(doc(t))),
          t => tool.discardAll.redirectFd(Redirect.hereDoc(doc(t))),
          t => tool.stdinFrom(path("f")).hereDoc(doc(t)),
        )
      do
        val said = refusal(script(n => use(text(n))))
        assert(said.contains("the here-document of this command reads \"n\"") && said.contains("define"), said)
      script(n => emitsh.run(cmd("cat").withEnv("m", arg[Str](1)).hereDoc(doc(text(n)))))
      script(n => emitsh.run(cmd("cat").hereDoc(doc(text(n)))))
    // Every program in a capture gets the variable, in Bash 3.2 only.
    val inside = capture(cmd("env")).unsafeInline
    assert(refusal(tool.hereDoc(doc(inside))).contains("holds a capture"))
    assert(refusal(tool.redirectStdout(path("/") / inside)).contains("holds a capture"))
    assert(refusal(tool.redirectFd(Redirect.write(3, path("/") / inside))).contains("holds a capture"))
    script(n => emitsh.run(tool.redirectStdout(path("/") / n)))
    script(_ => emitsh.run(cmd("cat").hereDoc(doc(inside)).redirectStdout(path("/") / inside)))

  test("a here-document of readLine that depends on IFS is refused, as Bash 3.2 has it empty there"):
    val line = variable(define("text", ""))
    val all  = capture(cmd("a", allArgs)).unsafeInline
    assert(refusal(readLine(line).hereDoc(hereDocExpanded("EOF", envVar[Str]("IFS")))).contains("reads \"IFS\""))
    readLineRaw(line).hereDoc(hereDocExpanded("EOF", envVar[Str]("IFS")))
    readLine(line).hereDoc(hereDocExpanded("EOF", all))
    readLine(line).hereDoc(hereDocExpanded("EOF", arg[Str](1)))

  test("FR-6: a variable for `builtin` is refused, as nothing stops it from staying in the script"):
    assert(refusal(cmd("builtin", "eval", ":").withEnv("V", "x")).contains("bash --posix"))
    assert(refusal(cmd("command", "-p", "builtin", "eval", ":").withEnv("V", "x")).contains("bash --posix"))
    assert(refusal(cmd("builtin", scriptPath).withEnv("V", "x")).contains("bash --posix"))

  test("a command whose name starts with % is refused, as Bash takes it for a job"):
    for program <- List[String | Expr[Path]]("%x", "%", path("%x"), path("%dir") / "x") do
      val said = refusal(cmd(program))
      assert(said.contains("job") && said.contains("./%"), said)
    HostAssert.assertCompiles(Target.Posix2017.script(emitsh.run(cmd("./%x", "%x") && cmd("a%"))))

  test("half of a surrogate pair is refused, as no encoding has bytes for it"):
    for text <- List("a\ud83d", "\ude00", "\ude00\ud83d", "\ud83d\ud83d\ude00") do
      assert(refusal(cmd("ls", text)).contains("half of a surrogate pair"))
    HostAssert.assertCompiles(Target.Posix2017.script(emitsh.run(cmd("ls", "\ud83d\ude00"))))

  test("AR-7: commandCheck refuses a path, and says how to check one"):
    for name <- List[Arg]("/tmp", "./tool", path("/usr") / "bin", str"${envVar[Str]("HOME")}/x") do
      val said = refusal(commandCheck(name))
      assert(said.contains("""cmd("test", "-x", file)"""), said)

  test("an expression in a text of Scala is refused, not written as the name of an object"):
    val v = envVar[Str]("V")
    for text <- List[() => String](
        () => s"--x=$v",
        () => "--x=" + v,
        () => s"${capture(pwd())}",
        () => s"$allArgs",
        () => s"${v.name.length} ${argCount + 1}",
        () => s"${cmd("ls")}"
      )
    do
      assert(refusal(text()).contains("str\"...\""))

  test("an expression that is nested too deeply is refused with what to do"):
    def deep = Target.Posix2017.script(emitsh.run(printf("%s", (1 to 200000).foldLeft(argCount)(_ + _))))
    assert(refusal(EmitSh.compile(deep)).contains("nested too deeply"))

  test("arguments are counted from 1"):
    assert(intercept[IllegalArgumentException](arg[Path](0)).getMessage.contains("scriptPath"))

  test("every error code has an id of its own, in order"):
    assert(ErrorCode.values.map(_.id).toList == (1 to 23).map(n => f"ES$n%03d").toList)

object CompileSuite:
  extension (e: Expr[Str]) private def printed = printf("%s", e)

  def badStatuses(first: Int, second: Int) = Target.Posix2017.script:
    val x = define(
      "x",
      capture(pwd()) orElse {
        x2(first)
      }
    )
    x := capture(pwd()) orElse exit(second)

  private def x2(status: Int)(using Builder[Posix2017, Capability]): Unit =
    define("y", capture(pwd()) orElse exit(status))
