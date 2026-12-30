package externalcaller

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.Files
import scala.util.Random
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.test.{Shell, ShellMatrix, TempDir}

/** Texts that are put together at random: whatever `unsafeRawSh` accepts, the shell comes to the line after it, or says that there is
  * an error. The seed is fixed, so a failure can be repeated.
  */
class RawFuzzSuite extends AnyFunSuite, ParallelTestExecution:
  import RawFuzzSuite.*

  for shell <- ShellMatrix.shells do
    test(s"IR-3: no raw text takes in the line after it (${shell.id})"):
      assert(accepted.sizeIs > 300)
      val swallowed = swallowedBy(shell, accepted).map((text, why) => s"${text.replace("\n", "\\n")}   $why")
      assert(swallowed.isEmpty, swallowed.sortBy(_.length).mkString("\n", "\n", "\n"))

object RawFuzzSuite:
  private val Tries = 6000

  private val pieces = Vector(
    "echo ", "a", " b ", "'", "\"", "`", "$(", "${x", "${x:-", "${x#", "}", ")", "(", "\n", ";", " ; ", "#", " #c",
    "\\", "\\\n", " \\\n",
    " <<E", "<<E\n", "<<'E'\n", "<<-E\n", "\nE\n", "if ", "then ", "fi", "do ", "done", "case x in ", "x)", "(x)", ";;",
    "esac", "{ ",
    "; }", "[[ ", " ]]", "$((", "((", "))", "$", " | ", " && ", "&", " >f", " <", "! ", "f()", "$'", "\\'", "x=", "=",
    "a=(", "for i in ",
    "else ", "E", "\t", "$x", "?", "*", " in ", "${#x}", "$[", "]", "1", "<(", "$\"", "[", "@(",
  )

  /** Whole constructs, so that the texts get deeper than chance alone would make them. */
  private val frames = Vector[String => String](
    t => s"echo \"$t\"",
    t => s"echo $$($t)",
    t => s"echo \"$$($t)\"",
    t => s"echo `$t`",
    t => s"echo \"`$t`\"",
    t => s": <<E\n$t\nE",
    t => s": <<'E'\n$t\nE",
    t => s"echo $${x:-$t}",
    t => s"echo \"$${x#$t}\"",
    t => s"if a; then $t; fi",
    t => s"{ $t\n}",
    t => s"($t)",
    t => s"echo $$'$t'",
    t => s"case x in (x) $t ;; esac",
    t => s"[[ $t ]]",
    t => s"echo $$(($t))",
  )

  private lazy val accepted: Vector[String] =
    val random = Random(162)
    def pick[A](from: Vector[A]) = from(random.nextInt(from.size))
    def text(depth: Int): String =
      val flat = Vector.fill(1 + random.nextInt(5))(pick(pieces)).mkString
      if depth > 0 && random.nextInt(3) > 0 then
        pick(frames)(text(depth - 1)) + (if random.nextBoolean() then flat else "")
      else flat
    Vector.fill(Tries)(text(3)).distinct.filter: text =>
      try
        val _ = Target.Posix2017.script(unsafeRawSh(text))
        true
      catch case _: IllegalArgumentException => false

  /** What the shells say when they have looked for the end of something in all that follows. */
  private val Open = "(?i)end of file|(?<!expecting )EOF|here-document|unterminated|looking for matching".r

  /** One shell runs the file of each text in turn. Nothing in the texts is a program that exists, and PATH leads nowhere. A text that
    * waits for something is ended after 5 seconds, by Perl where there is no `timeout`, as on macOS.
    */
  private val Driver =
    """count=$1
      |shift
      |tool=$(command -v "$1")
      |shift
      |if limit=$(command -v timeout); then
      |  set -- "$limit" 5 "$tool" "$@"
      |else
      |  limit=$(command -v perl) || exit 3
      |  set -- "$limit" -e 'alarm shift; exec @ARGV' 5 "$tool" "$@"
      |fi
      |mkdir work
      |cd work
      |i=0
      |while [ "$i" -lt "$count" ]; do
      |  PATH=/nowhere "$@" "../$i.sh" </dev/null >"../$i.out" 2>"../$i.err"
      |  echo "$?" >"../$i.status"
      |  i=$((i + 1))
      |done
      |""".stripMargin

  /** The texts after which the shell has not come to the next line, and has not said why. In groups, because a slow machine does not
    * get through all of them in the time that one run has.
    */
  private def swallowedBy(shell: Shell, texts: Vector[String]): Vector[(String, String)] =
    texts.grouped(150).flatMap(swallowedOf(shell, _)).toVector

  private def swallowedOf(shell: Shell, texts: Vector[String]): Vector[(String, String)] =
    TempDir("emitsh-fuzz") { dir =>
      for (text, i) <- texts.zipWithIndex do
        Files.writeString(dir.resolve(s"$i.sh"), s"$text\necho \"end $$((40 + 2))\"\n")
      val driver = Files.writeString(dir.resolve("driver"), Driver).toString
      val result = shell.copy(program = List("sh")).run(driver :: s"${texts.size}" :: shell.program, dir)
      assert(result.exitCode == 0, result)
      def read(i: Int, what: String) = String(Files.readAllBytes(dir.resolve(s"$i.$what")), ISO_8859_1)
      // If the shell was never started, no text could fail.
      assert(texts.indices.exists(read(_, "out").contains("end 42\n")), read(0, "err"))
      texts.zipWithIndex.flatMap: (text, i) =>
        val (out, err, status) = (read(i, "out"), read(i, "err"), read(i, "status").trim)
        val isFine             = out.contains("end 42\n") || status != "0" && Open.findFirstIn(err).isEmpty
        Option.when(!isFine)(text -> s"status $status, $err")
    }
