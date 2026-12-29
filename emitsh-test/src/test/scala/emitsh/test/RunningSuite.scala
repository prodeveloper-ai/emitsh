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
      assume(shell.container.isDefined, "a signal goes to a process group only in the containers of ci/run-matrix.sh")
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
    val shell = Shell("sh", Set("posix-2017"), List("sh"), None, None)
    def said(signal: Signal, to: SignalTo) =
      val refusal = intercept[IllegalArgumentException]:
        ShRunner.runWhile(turns, shell): running =>
          running.awaitOutput("ready")
          running.send(signal, to)
      refusal.getMessage
    assert(said(Signal.INT, SignalTo.Group).contains("only in a container"))
    assert(said(Signal.QUIT, SignalTo.Shell).contains("Java holds that signal back"))
end RunningSuite

object RunningSuite:
  private def turns = Target.Posix2017.script:
    run(echo("ready"))
    loopWhile(succeeds(trueCmd))(run(trueCmd))

  private def sleeps = Target.Posix2017.script(run(cmd("sh", "-c", "echo ready; exec sleep 20")))
  private def prints = Target.Posix2017.script(run(echo("this is all")))
