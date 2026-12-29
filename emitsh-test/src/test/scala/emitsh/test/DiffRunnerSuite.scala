package emitsh.test

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}

/** What two scripts can do differently, and what is no difference (IR-4). */
class DiffRunnerSuite extends AnyFunSuite, ParallelTestExecution:
  import DiffRunnerSuite.*

  private def inEveryShell(name: String)(check: Shell => Unit): Unit =
    for shell <- ShellMatrix.shells do test(s"$name (${shell.id})")(check(shell))

  /** For what a script leaves running: on a machine that has `/proc`, also in the way that macOS needs. */
  private def inEveryWay(name: String)(check: Shell => Unit): Unit =
    for
      shell  <- ShellMatrix.shells
      withPs <- if shell.container.isDefined then List(false) else List(FolderProcesses.withPs.value, true).distinct
    do
      test(
        s"$name (${shell.id}${if withPs then ", with ps" else ""})"
      )(FolderProcesses.withPs.withValue(withPs)(check(shell)))

  /** Calls `use` with a file that holds this script. */
  private def old[A](text: String)(use: File => A): A =
    TempDir("emitsh old")(dir => use(Files.writeString(dir.resolve("job.sh"), text)))

  private def report(legacy: String, migrated: String, shell: Shell): DiffReport =
    old(legacy)(DiffRunner.run(_, raw(migrated), shell, config = Unaudited))

  private def failure(code: => Any): String = intercept[AssertionError](code).getMessage

  inEveryShell("IR-4: two scripts that do the same are equivalent"): shell =>
    val text = "echo \"$1\" \"$V\"; cat; echo oops >&2; tool-x a \"b c\"; mkdir d; echo x >d/f; ln -s d/f l; exit 3"
    val run  = old(text): file =>
      DiffRunner.run(file, raw(text), shell, List("a  *"), Map("V" -> "v"), "typed\n", Map("tool-x" -> "echo stub"))
    run.assertEquivalent()
    assert(run.differences == Nil && run.legacy == run.migrated)
    assert(run.legacy ==
      ExecResult(3, "a  * v\ntyped\nstub\n", "oops\n", List(StubInvocation("tool-x", List("a", "b c")))))

  inEveryShell("IR-4: each thing that a script does counts"): shell =>
    for (before, after, aspect) <- differing do
      val found = report(before, after, shell)
      assert(found.differences.map(_.aspect) == List(aspect), (before, after, found))
      assert(failure(found.assertEquivalent()).contains(s"$aspect"), after)

  inEveryShell("IR-4: what differs in every run is no difference"): shell =>
    for text <- noise do
      val found = report(text, text, shell)
      assert(found.legacy.exitCode == 0, (text, found))
      found.assertEquivalent()
    report("echo a >f", "echo a >f; touch -t 200001010000 f", shell).assertEquivalent()

  inEveryShell("IR-4: messages of the shell differ in their text and not in their lines"): shell =>
    val found = report("missing-tool || :\n", "\n\n\nmissing-tool || :\n", shell)
    assert(found.legacy.stderr.contains("missing-tool") && found.legacy.stderr != found.migrated.stderr)
    found.assertEquivalent()
    assert(report("missing-a || :", "missing-b || :", shell).differences.map(_.aspect) == List(Aspect.Stderr))

  inEveryShell("IR-4: arguments of stubs, names and links are compared as bytes"): shell =>
    def run(text: String) = old(s"b=$$(printf 'a\\377'); $text"): file =>
      DiffRunner.run(
        file,
        raw(s"b=$$(printf 'a\\376'); $text"),
        shell,
        stubs = Map("tool-x" -> "")
      ).differences.map(_.aspect)
    assert(run("tool-x \"$b\"") == List(Aspect.StubCalls("tool-x")))
    assert(run("ln -s \"$b\" l") == List(Aspect.File("l")) && run("ln -s \"/$b\" l") == List(Aspect.File("l")))
    // The file system of macOS refuses a name that is no text.
    if TempDir("emitsh name")(shell.run(List("-c", ": >\"$(printf 'a\\377')\""), _)).exitCode == 0 then
      assert(run("echo a >\"$b\"").size == 2)
    val same = old("tool-x ü; echo a >ü; ln -s ü l")(DiffRunner.run(
      _,
      raw("tool-x ü; echo a >ü; ln -s ü l"),
      shell,
      stubs = Map("tool-x" -> "")
    ))
    same.assertEquivalent()
    assert(same.legacy.stubInvocations == List(StubInvocation("tool-x", List("ü"))))

  inEveryShell("IR-4: where the stubs are is no difference"): shell =>
    val text = "command -v tool-x; echo \"$PATH\" >f; tool-x \"$PATH\""
    old(text)(DiffRunner.run(_, raw(text), shell, stubs = Map("tool-x" -> ""))).assertEquivalent()

  inEveryShell("IR-4: the calls of stubs count, and their order if it can"): shell =>
    def run(a: String, b: String, order: Boolean = true) = old(a): file =>
      DiffRunner.run(
        file,
        raw(b),
        shell,
        stubs = Map("tool-x" -> "", "tool-y" -> ""),
        stubOrder = order
      ).differences.map(_.aspect)
    assert(run("tool-x 'a b'", "tool-x a b") == List(Aspect.StubCalls("tool-x")))
    assert(run("tool-x a; tool-x b", "tool-x b; tool-x a", order = false) == List(Aspect.StubCalls("tool-x")))
    assert(run("tool-x", ":") == List(Aspect.StubCalls("tool-x")))
    assert(run("tool-x; tool-y", "tool-y; tool-x") == List(Aspect.StubOrder))
    assert(run("tool-x; tool-y", "tool-y; tool-x", order = false) == Nil)
    assert(run("tool-x \"$PWD/a\"", "tool-x \"$PWD/a\"") == Nil)

  inEveryShell("IR-4: harden on migrate wants every difference named, and every name true"): shell =>
    val found =
      report("cat gone 2>/dev/null; echo done", "cat gone 2>/dev/null || { echo 'no file' >&2; exit 1; }", shell)
    found.assertHardened(Aspect.ExitCode, Aspect.Stdout, Aspect.Stderr)
    assert(found.migrated == ExecResult(1, "", "no file\n"))
    assert(failure(found.assertEquivalent()).contains("ExitCode\n    old: 0\n    new: 1"))
    val more = failure(found.assertHardened(Aspect.ExitCode, Aspect.Stderr))
    assert(more.contains("in more than was said") && more.contains("Stdout") && !more.contains("ExitCode"), more)
    val less = failure(found.assertHardened(Aspect.ExitCode, Aspect.Stdout, Aspect.Stderr, Aspect.File("x")))
    assert(less.contains("the same as the old one in this") && less.contains("File(x)"), less)
    val same = report("echo a", "echo a", shell)
    assert(failure(same.assertHardened(Aspect.Stdout)).contains("Stdout"))
    assert(intercept[IllegalArgumentException](same.assertHardened()).getMessage.contains("assertEquivalent"))

  inEveryShell("IR-4: a new script that leaves temporary files is never better"): shell =>
    val leaves = "f=$(mktemp \"$TMPDIR/work.XXXXXX\")"
    val found  = report(s"$leaves; rm -f \"$$f\"", leaves, shell)
    assert(found.differences == List(Difference(Aspect.LeftBehind, "", "<folder>/tmp/work.******")))
    assert(failure(found.assertEquivalent()).contains("LeftBehind"))
    intercept[IllegalArgumentException](found.assertHardened(Aspect.LeftBehind))
    report(leaves, s"$leaves; rm -f \"$$f\"", shell).assertEquivalent()
    report(leaves, leaves, shell).assertEquivalent()
    assert(report(leaves, s"$leaves; $leaves", shell).differences.map(_.aspect) == List(Aspect.LeftBehind))

  inEveryShell("IR-4: only the outputs that are named count, and a name that no script makes is an error"): shell =>
    def run(outputs: String*) = old("mkdir out; echo 1 >out/a; echo 1 >log"): file =>
      DiffRunner.run(
        file,
        raw("mkdir out; echo 1 >out/a; echo 2 >log"),
        shell,
        outputs = outputs.toList
      ).differences.map(_.aspect)
    assert(run() == List(Aspect.File("log")))
    assert(run("out") == Nil && run("out/a") == Nil)
    assert(run("out", "log") == List(Aspect.File("log")) && run("./log") == List(Aspect.File("log")))
    assert(run(".") == List(Aspect.File("log")))
    assert(failure(run("ou")).contains("neither script has made \"ou\""))
    for wrong <- List("", "/etc", "../x", "a/../../x") do
      assert(intercept[IllegalArgumentException](run(wrong)).getMessage.contains("is no path in the folder"), wrong)

  inEveryShell("IR-4: both start in the same folder, beside the same files and under the same name"): shell =>
    TempDir("emitsh beside") { dir =>
      val lib   = Files.writeString(dir.resolve("lib.sh"), "greet() { echo \"hello $1\"; }\n")
      val text  = ". \"${0%/*}/lib.sh\"; greet \"${0##*/}\"; ls; cat 'a b'; cd; echo more >>'a b'"
      val file  = Files.writeString(dir.resolve("job.sh"), text)
      val found = DiffRunner.run(
        file,
        raw(text),
        shell,
        beside = List(lib),
        prepare = d => { Files.writeString(d.resolve("a b"), "x\n"); () }
      )
      found.assertEquivalent()
      assert(found.legacy.stdout == "hello job.sh\na b\nx\n")
      assert(Files.readString(file) == text)
      intercept[IllegalArgumentException](DiffRunner.run(file, raw(text), shell, beside = List(file)))
      intercept[IllegalArgumentException](DiffRunner.run(dir.resolve("gone"), raw(text), shell))
    }

  inEveryShell("IR-4: a script that never ends fails the test, and it says which one"): shell =>
    val forever = "echo started; while :; do :; done"
    def run(a: String, b: String) = failure(old(a)(DiffRunner.run(_, raw(b), shell, timeLimitSeconds = 1)))
    val first = run(forever, "echo a")
    assert(first.contains("the old script has not ended after 1 s") && first.contains("started"), first)
    val closed = s"mkdir d; echo a >d/f; chmod 0 d; $forever"
    assert(run(closed, "echo a").contains("the old script has not ended after 1 s"))
    assert(run("echo a", forever).contains("the new script has not ended after 1 s"))

  inEveryWay("IR-4: what goes on in the background belongs to the script"): shell =>
    val late = "(sleep 1; echo x >late; echo y) >&2 &"
    assert(report(late, ":", shell).differences.map(_.aspect) == List(Aspect.Stderr, Aspect.File("late")))
    val both = report(late, late, shell)
    both.assertEquivalent()
    assert(both.legacy.stderr == "y\n")
    // One that has gone into a session of its own, and one whose parent has ended before it.
    if ShellMatrix.isPinned then
      report("setsid sh -c 'sleep 1; echo x >late' &", "sh -c '(sleep 1; echo x >late) & :'", shell).assertEquivalent()

  inEveryWay("IR-4: a process in the background is found by its folder, its environment or its arguments"): shell =>
    for start <- List(
        "env -i /bin/sh -c 'sleep 1; echo x >late' &",
        "(cd / && exec sh -c 'sleep 1; echo x >\"$HOME/late\"') &",
        "d=$PWD; (cd / && exec env -i /bin/sh -c 'sleep 1; echo x >\"$0\"' \"$d/late\") &",
      )
    do assert(report(start, ":", shell).differences.map(_.aspect) == List(Aspect.File("late")), start)

  inEveryWay("IR-4: a process that has left the group of its script is found by its arguments"): shell =>
    assume(OwnGroup.command(List("sh")).isDefined, "there is no Perl on this machine")
    val leaves = "perl -e 'use POSIX; setsid(); exec @ARGV' /bin/sh -c 'sleep 1; echo x >\"$0\"' \"$PWD/late\" &"
    if shell.container.isEmpty then
      assert(report(leaves, ":", shell).differences.map(_.aspect) == List(Aspect.File("late")))

  inEveryWay("IR-4: only what belongs to a script is ended"): shell =>
    if shell.container.isEmpty then
      TempDir("emitsh other") { dir =>
        def start(more: String*) =
          val command = List("sh", "-c", "sleep 30; :", "sh") ++ more
          ProcessBuilder(OwnGroup.command(command).getOrElse(command)*).start()
        // The arguments of the second one look as if the first one had a line with the folder in it.
        val other = start()
        val own   = start(s"a\n${other.pid} ${other.pid} S $dir/a/")
        try
          val processes = FolderProcesses(shell, dir.resolve("a"))
          // As if the number of the script's group had gone to another program.
          processes.group = Some(other.pid)
          assert(!processes.await(System.nanoTime()))
          processes.end()
          assert(!own.isAlive && other.isAlive)
        finally
          for process <- List(other, own) do
            process.descendants.forEach(child => { val _ = child.destroyForcibly() })
            val _ = process.destroyForcibly()
      }

  inEveryWay("IR-4: nothing of a script goes on after its test has failed"): shell =>
    TempDir("emitsh beat") { dir =>
      val beat = s"n=0; while [ $$n -lt 100 ]; do n=$$((n + 1)); echo a >>'$dir/beat'; sleep 0.1; done"
      def ends(legacy: String, message: String) =
        val said = failure(old(legacy)(DiffRunner.run(_, raw("echo a"), shell, timeLimitSeconds = 1)))
        assert(said.contains(message), said)
        val size = Files.size(dir.resolve("beat"))
        Thread.sleep(500)
        assert(size > 0 && Files.size(dir.resolve("beat")) == size, legacy)
      ends(s"($beat) & wait", "the old script has not ended after 1 s")
      ends(s"($beat) & :", "still runs after 1 s. Give a stub")
    }

  inEveryShell("IR-4: the mode of a file with another name stays as it is"): shell =>
    TempDir("emitsh victim") { dir =>
      val victim = Files.writeString(dir.resolve("victim"), "a")
      Files.setPosixFilePermissions(victim, java.util.Set.of())
      val text  = "ln \"$1/victim\" f"
      val found = old(text)(DiffRunner.run(_, raw(text), shell, List(dir.toString)))
      assert(Files.getPosixFilePermissions(victim).isEmpty)
      assert(found.differences.map(_.aspect) == List(Aspect.File("f")))
      assert(found.differences.head.show.contains("not compared"))
    }

  inEveryShell("IR-4: a name in TMPDIR that the script was given is no chance"): shell =>
    val words = List("$1", "$2", "$V", "$(cat)", "$(cut -c 4-9 f)", "$(ls d)")
    for (word, other) <- words.zip(words.drop(1)) do
      val found = old(s"echo \"$$TMPDIR/report.$word\"")(DiffRunner.run(
        _,
        raw(s"echo \"$$TMPDIR/report.$other\""),
        shell,
        List("monday", "friday"),
        Map("V" -> "sunday"),
        "august",
        prepare = d => {
          Files.writeString(d.resolve("f"), "at winter.")
          Files.createFile(Files.createDirectory(d.resolve("d")).resolve("spring")); ()
        }
      ))
      assert(found.differences.map(_.aspect) == List(Aspect.Stdout), word)

  inEveryShell("IR-4: what a script writes beside its folder is seen as far as the folder of the test goes"): shell =>
    assert(report(":", "echo a >../x", shell).differences.map(_.aspect) == List(Aspect.File("../x")))
    assert(report(":", "echo a >../tmpx", shell).differences.map(_.aspect) == List(Aspect.File("../tmpx")))
    assert(report(":", "echo '# a' >>\"$0\"", shell).differences.map(_.aspect) == List(Aspect.File("../bin/job.sh")))
    assert(failure(report(":", "echo a >../../x", shell)).contains("outside of its folder: ../../x"))

  for (name, legacy) <- List("posix-2017" -> "f() { x=1; }; f; echo $x", "bash-3.2+" -> "a=(1 2); echo ${#a[@]}") do
    test(s"IR-4: the old script can run in a shell of its own ($name)"):
      val bash = ShellMatrix.forTier("bash-3.2+").head
      for shell <- ShellMatrix.forTier("posix-2017") do
        val expected = if name == "posix-2017" then "1" else "2"
        old(legacy)(DiffRunner.run(_, raw(s"echo $expected"), shell, legacyShell = Some(bash))).assertEquivalent()

object DiffRunnerSuite:
  /** Some of the texts here leave files of `mktemp` behind, to see that this is noticed. */
  val Unaudited = CompileConfig(suppressedAudits = Set(AuditRule.TempDirWithoutCleanup))

  /** A script that does what this text says, without the options of emitsh. */
  def raw(text: String): Script[Posix2017, Capability] = Target.Posix2017.script:
    sh(cmd("set", "+eu"))
    unsafeRawSh(text)

  val differing: List[(String, String, Aspect)] = List(
    ("exit 0", "exit 4", Aspect.ExitCode),
    ("echo a; echo b", "echo b; echo a", Aspect.Stdout),
    ("echo a", "printf a", Aspect.Stdout),
    ("echo a", "echo 'a '", Aspect.Stdout),
    ("printf '\\377'", "printf '\\376'", Aspect.Stdout),
    ("printf 'a\\0b'", "printf 'ab'", Aspect.Stdout),
    ("echo a >&2", ":", Aspect.Stderr),
    ("echo 1: a >&2", "echo 2: a >&2", Aspect.Stderr),
    ("echo \"$0: 404: gone\" >&2", "echo \"$0: 500: gone\" >&2", Aspect.Stderr),
    ("echo \"$0: 1: gone\" >&2", "echo \"$0: 2: gone\" >&2", Aspect.Stderr),
    ("echo \"$0: 404: not found\" >&2", "echo \"$0: 500: not found\" >&2", Aspect.Stderr),
    ("echo \"$TMPDIR/report.january\"", "echo \"$TMPDIR/report.february\"", Aspect.Stdout),
    ("echo \"$TMPDIR/report.1\"", "echo \"$TMPDIR/report.2\"", Aspect.Stdout),
    ("echo \"$TMPDIR/report.20240101\"", "echo \"$TMPDIR/report.20250101\"", Aspect.Stdout),
    ("echo \"$TMPDIR/report.$(printf 2024)0101\"", "echo \"$TMPDIR/report.$(printf 2025)0101\"", Aspect.Stdout),
    ("echo a >\"$TMPDIR/left\"", "echo b >\"$TMPDIR/left\"", Aspect.File("../tmp/left")),
    ("echo a >\"$TMPDIR/left\"", "echo a >\"$TMPDIR/left\"; chmod 600 \"$TMPDIR/left\"", Aspect.File("../tmp/left")),
    ("echo a >\"$TMPDIR/job.$$\"", "echo b >\"$TMPDIR/job.$$\"", Aspect.File("../tmp/job.<pid>")),
    ("mkdir \"$TMPDIR/d\"; echo a >\"$TMPDIR/d/f\"", "mkdir \"$TMPDIR/d\"", Aspect.File("../tmp/d/f")),
    (":", "chmod 700 \"$TMPDIR\"", Aspect.File("../tmp")),
    ("mkdir d; chmod 755 d", "mkdir d; chmod 1755 d", Aspect.File("d")),
    ("echo a >f; chmod 755 f", "echo a >f; chmod 2755 f", Aspect.File("f")),
    (":", "echo a >f", Aspect.File("f")),
    ("echo a >f", ":", Aspect.File("f")),
    ("echo a >f", "echo b >f", Aspect.File("f")),
    ("printf '\\377' >f", "printf '\\376' >f", Aspect.File("f")),
    ("echo a >f", "echo a >f; chmod 600 f", Aspect.File("f")),
    ("echo a >f; chmod 755 f", "echo a >f; chmod 4755 f", Aspect.File("f")),
    ("echo a >f; chmod 0 f", "echo b >f; chmod 0 f", Aspect.File("f")),
    ("mkdir d", "mkdir -m 0 d", Aspect.File("d")),
    ("mkdir d", "echo >d; chmod 755 d", Aspect.File("d")),
    (":", "mkdir -p .hidden", Aspect.File(".hidden")),
    ("ln -s a l", "ln -s b l", Aspect.File("l")),
    ("echo a >f; ln -s f l", "echo a >f; echo a >l", Aspect.File("l")),
    ("mkfifo p", ":", Aspect.File("p")),
    ("mkdir d; echo a >d/f; chmod 0 d", "mkdir d; echo b >d/f; chmod 0 d", Aspect.File("d/f")),
    ("echo a >'two\nlines'", ":", Aspect.File("two\nlines")),
    ("echo \"$TMPDIR/a.txt\"", "echo \"$TMPDIR/b.txt\"", Aspect.Stdout),
    ("echo \"$TMPDIR/work.abcdef\"", "echo \"$TMPDIR/other.abcdef\"", Aspect.Stdout),
    (":", "chmod 700 .", Aspect.File(".")),
  )

  val noise = List(
    "pwd; echo \"$HOME\" \"$0\" \"$TMPDIR\"",
    "cd `dirname $0` && ls >/dev/null",
    "pwd >f; ln -s \"$PWD/f\" l; pwd >&2",
    "d=$(mktemp -d \"$TMPDIR/work.XXXXXX\"); echo \"$d\" \"$d/x\"; echo \"$d\" >f; rm -r \"$d\"",
    "echo a >\"$TMPDIR/job.$$\"; echo \"$TMPDIR/job.$$\"",
    "mkdir -m 0 closed",
    "echo a >f; ln f g; ls missing || :",
  )
