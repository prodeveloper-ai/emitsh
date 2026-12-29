package emitsh.test

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.annotation.tailrec
import emitsh.ast.Signal

/** Who gets a signal. */
enum SignalTo:
  /** The shell alone, as from `kill` with its number. While it waits for a program, it runs a trap only after that has ended. */
  case Shell

  /** The shell and all that it has started, as from Ctrl-C at a terminal. This works in the pinned shells, which run in containers. */
  case Group

/** A script while it runs, for [[ShRunner.runWhile]]. */
final class Running private[test] (
    outputs: List[Path],
    isAlive: () => Boolean,
    number: () => Option[Long],
    deliver: (Signal, SignalTo) => Unit
):
  /** The number of its process, which is `$$` in the script. */
  private[test] def pid: Option[Long] = number()

  /** What the script has printed so far, on the standard output and then on the one for errors. */
  def output: String = outputs.filter(Files.exists(_)).map(file => String(Files.readAllBytes(file), UTF_8)).mkString

  /** Waits until the script has printed this text. Wait for a sign and not for a time: a script on a busy machine can be late. */
  def awaitOutput(text: String): Unit = await(s"the text \"$text\"")(output.contains(text))

  /** Waits until something is so. It fails when the script ends before that, or nothing happens for a long time. */
  def await(what: String)(condition: => Boolean): Unit =
    val limit = System.nanoTime() + Exec.TimeLimitSeconds * 1000000000L / 2
    @tailrec
    def look(): Unit =
      // Asked first, because what the script does last can be what is awaited.
      val alive = isAlive()
      if !condition then
        if !alive then throw AssertionError(s"the script has ended without $what. It has printed:\n$output")
        if System.nanoTime() > limit then
          throw AssertionError(s"the script runs, and there is still no $what. It has printed:\n$output")
        Thread.sleep(5)
        look()
    look()

  /** Waits for the end of the script, and tells whether it has come in time. */
  private[test] def hasEnded(seconds: Int): Boolean =
    val limit = System.nanoTime() + seconds * 1000000000L
    while isAlive() && System.nanoTime() < limit do Thread.sleep(5)
    !isAlive()

  /** What the script has printed, as bytes: the standard output and the one for errors. */
  private[test] def rawOutputs: List[Array[Byte]] = outputs.map(Files.readAllBytes)

  /** Sends a signal. */
  def send(signal: Signal, to: SignalTo): Unit =
    if signal == Signal.EXIT then
      throw IllegalArgumentException("EXIT is the end of the script and no signal, so nothing can send it.")
    deliver(signal, to)
