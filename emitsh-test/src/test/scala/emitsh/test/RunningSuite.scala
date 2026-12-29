package emitsh.test

import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.*

/** Scripts that get a signal while they run (VR-3). */
class RunningSuite extends AnyFunSuite, ParallelTestExecution:
  import RunningSuite.*

  for shell <- ShellMatrix.shells do
    test(s"a signal reaches the shell alone (${shell.id})"):
      val result = ShRunner.runWhile(turns, shell): running =>
        running.awaitOutput("ready")
        running.send(Signal.TERM, SignalTo.Shell)
      assert(result.exitCode == 143 && result.stdout == "ready\n", result)

    test(s"a signal reaches all that the shell has started (${shell.id})"):
      assume(shell.isIsolated, "a signal goes to a process group only in the containers of ci/run-matrix.sh")
      val result = ShRunner.runWhile(sleeps, shell): running =>
        running.awaitOutput("ready")
        running.send(Signal.INT, SignalTo.Group)
      assert(result.exitCode == 130 && result.stdout == "ready\n", result)

    test(s"a test that fails does not wait for its script (${shell.id})"):
      val start = System.nanoTime()
      val said  = intercept[IllegalArgumentException]:
        ShRunner.runWhile(sleeps, shell): running =>
          running.awaitOutput("ready")
          running.send(Signal.EXIT, SignalTo.Shell)
      assert(said.getMessage.contains("no signal"))
      assert(System.nanoTime() - start < 15e9)

    test(s"a script that ends too early is told with what it has printed (${shell.id})"):
      val said = intercept[AssertionError](ShRunner.runWhile(prints, shell)(_.awaitOutput("more"))).getMessage
      assert(said.contains("the script has ended without the text \"more\"") && said.contains("this is all"), said)

  test("what a signal cannot do safely, or at all, on this machine is refused"):
    val turns = List("sh", "-c", "echo ready; while :; do :; done")
    def said(signal: Signal, to: SignalTo) = TempDir("emitsh refused"): dir =>
      val refusal = intercept[IllegalArgumentException]:
        Exec.run(
          turns,
          dir,
          Map.empty,
          "",
          during = running => { running.awaitOutput("ready"); running.send(signal, to) },
        )
      refusal.getMessage
    assert(said(Signal.INT, SignalTo.Group).contains("only in a container"))
    assert(said(Signal.QUIT, SignalTo.Shell).contains("Java holds that signal back"))

  test("a program can have a process group of its own, and is the same in all else"):
    assume(OwnGroup.command(List("sh")).isDefined, "there is no Perl on this machine")
    TempDir("emitsh group") { dir =>
      val script =
        "ps -o pgid= -p $$ | tr -d ' '; echo $$ \"$0\" \"$V\" \"${PERL_BADLANG-unset}\" \"$PATH\"; for s in INT QUIT HUP; do " +
          "trap \"echo $s\" $s; kill -s $s $$; done; exit 7"
      val env = Map("V" -> "a  b", "LC_ALL" -> "xx_XX", "PATH" -> s"/usr/bin:/bin:$dir")
      var pid = Option.empty[Long]
      val result =
        Exec.run(List("sh", "-c", script, "a name"), dir, env, "", inOwnGroup = true, running => pid = running.pid)
      val number = pid.get
      assert(result.stdout == s"$number\n$number a name a  b unset ${env("PATH")}\nINT\nQUIT\nHUP\n", result)
      assert(result.exitCode == 7 && !result.stderr.contains("perl"), result)
      // The shell is found as Java finds it, whatever PATH it gets.
      assert(Exec.run(List("sh", "-c", "echo a"), dir, Map("PATH" -> "/nowhere"), "", inOwnGroup = true).stdout ==
        "a\n")
    }

  test("a machine is a throwaway one only if its variable and that of GitHub Actions say so"):
    val both = Map("EMITSH_THROWAWAY_MACHINE" -> "yes", "GITHUB_ACTIONS" -> "true")
    assert(ThrowawayMachine.isNamedIn(both))
    for name <- both.keys; value <- List(None, Some(""), Some("1"), Some("no")) do
      assert(!ThrowawayMachine.isNamedIn(both - name ++ value.map(name -> _)), (name, value))
end RunningSuite

object RunningSuite:
  private def turns = Target.Posix2017.script:
    run(echo("ready"))
    loopWhile(succeeds(trueCmd))(run(trueCmd))

  private def sleeps = Target.Posix2017.script(run(cmd("sh", "-c", "echo ready; exec sleep 20")))
  private def prints = Target.Posix2017.script(run(echo("this is all")))
