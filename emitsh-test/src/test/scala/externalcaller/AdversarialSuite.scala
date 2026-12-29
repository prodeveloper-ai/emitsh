package externalcaller

import java.nio.file.{Files, Path as File}
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.bash32.*
import emitsh.test.{Adversarial, ExecResult, HostAssert, Shell, ShellMatrix, ShRunner, TempDir}

/** The texts of `Adversarial` on every way that a value can take through a script (VR-6), with the options of a shell on and off. */
class AdversarialSuite extends AnyFunSuite, ParallelTestExecution:
  import AdversarialSuite.*

  private def inEveryMode(
      name: String,
      shells: List[Shell] = ShellMatrix.shells
  )(check: Shell => CompileConfig => Unit): Unit =
    for shell <- shells; (mode, config) <- NumbersSuite.modes do
      test(s"$name (${shell.id}, $mode)")(check(shell)(config))

  /** Runs a script in a folder, where no text may have been run as a command afterwards. */
  private def in(
      dir: File,
      script: Script[?, ?],
      shell: Shell,
      config: CompileConfig,
      args: List[String],
      env: Map[String, String] = Map.empty,
      stdin: String = "",
  ): ExecResult = TempDir("emitsh script") { place =>
    val file   = Files.writeString(place.resolve("main.sh"), HostAssert.assertCompiles(script, config))
    val result = ShRunner.runFile(file.toString, shell, dir, args, env, stdin)
    Adversarial.assertUntouched(dir)
    result
  }

  inEveryMode("VR-6: a value stays as it is on every way through a script"): shell =>
    config =>
      TempDir("emitsh values") { dir =>
        val result   = in(dir, everyWay, shell, config, Adversarial.values)
        val expected = Adversarial.values.map: value =>
          s"$value|" * 5 + s"<$value>|-$value|$value|${value.length > 1000}\n"
        assert(result == ExecResult(0, expected.mkString, ""))
      }

  inEveryMode("VR-6: a value comes from the environment as it is, and matches itself"): shell =>
    config =>
      TempDir("emitsh values") { dir =>
        for value <- Adversarial.values.filter(_.length < 100) do
          val result = in(dir, fromEnvironment, shell, config, List(value), Map("V" -> value))
          assert(result == ExecResult(0, s"$value|same|matches\n", ""), value)
      }

  inEveryMode("VR-6: files and folders of any name are made, read, entered and removed"): shell =>
    config =>
      TempDir("emitsh files") { dir =>
        val others = Files.createDirectory(dir.resolve("others"))
        Files.writeString(others.resolve("kept"), "")
        val result = in(dir, files, shell, config, Adversarial.fileNames)
        assert(result == ExecResult(0, Adversarial.fileNames.map(n => s"in $n\n$dir/$n\n").mkString, ""))
        assert(dir.toFile.list.toList == List("others") && others.toFile.list.toList == List("kept"))
      }

  inEveryMode("VR-6: cd goes to the folder of the script, whatever CDPATH says"): shell =>
    config =>
      TempDir("emitsh cdpath") { dir =>
        for name <- Adversarial.fileNames.filter(_ != "-") do
          val _      = Files.createDirectories(dir.resolve(name))
          val result = in(dir, goes, shell, config, List(name), Adversarial.poisonedCdpath(dir.resolve("decoy"), name))
          assert(result == ExecResult(0, s"$dir/$name\n", ""), name)
      }

  inEveryMode("VR-6: lists of arguments keep their number and their words, also when there are none"): shell =>
    config =>
      TempDir("emitsh lists") { dir =>
        for list <- Adversarial.argumentLists do
          val all = s"${list.size}:${list.map(a => s"<$a>").mkString}\n"
          assert(in(dir, passesOn, shell, config, list) == ExecResult(0, all * 3, ""), list)
      }

  inEveryMode("VR-6: an array keeps any elements, also none", ShellMatrix.forTier("bash-3.2+")): shell =>
    config =>
      TempDir("emitsh arrays") { dir =>
        for list <- Adversarial.argumentLists do
          val all = s"${list.size}:${list.map(a => s"<$a>").mkString}\n"
          assert(in(dir, arrays, shell, config, list) == ExecResult(0, all * 2, ""), list)
      }

  inEveryMode("VR-6: records that end with a NUL hold any text", ShellMatrix.forTier("bash-3.2+")): shell =>
    config =>
      TempDir("emitsh records") { dir =>
        val result = in(dir, records, shell, config, Nil, stdin = Adversarial.nulDelimited(Adversarial.values))
        assert(result == ExecResult(0, Adversarial.values.map(v => s"<$v>").mkString, ""))
      }

  inEveryMode("VR-6: lines hold any text without a newline"): shell =>
    config =>
      TempDir("emitsh lines") { dir =>
        val lines  = Adversarial.values.filterNot(_.contains('\n'))
        val result = in(dir, reads, shell, config, Nil, stdin = lines.mkString("\n"))
        assert(result == ExecResult(0, lines.map(v => s"<$v>").mkString, ""))
      }

  inEveryMode("VR-6: only an integer becomes a number, on every way to one"): shell =>
    config =>
      TempDir("emitsh numbers") { dir =>
        import Adversarial.{integers, notIntegers, paddedIntegers}
        def outcome(texts: List[String]) = in(dir, numbers, shell, config, texts).stdout.linesIterator.toList
        assert(outcome(integers) == integers.map(n => s"$n ${n.toInt + 1} ${n.toInt + 1} $n"))
        assert(outcome(paddedIntegers) == paddedIntegers.map(n => s"no no no ${n.trim}"))
        val inBlanks = paddedIntegers ++ List("5\r")
        assert(outcome(notIntegers.filterNot(t => inBlanks.contains(t) || t.trim.matches("5"))).forall(_ ==
          "no no no no"))
        assert(outcome(notIntegers).forall(_.startsWith("no no no ")))
      }

  // The scripts here remove a folder, and a name that is read wrongly could lead them to another one.
  inEveryMode("VR-6: a temporary folder is made in a TMPDIR of any name, and goes", ShellMatrix.shells): shell =>
    config =>
      assume(ShellMatrix.isPinned, "this runs only in the containers of ci/run-matrix.sh")
      TempDir("emitsh tmpdir") { dir =>
        for name <- Adversarial.fileNames do
          val place  = Files.createDirectories(dir.resolve(name))
          val result = in(dir, temporary, shell, config, Nil, Map("TMPDIR" -> place.toString))
          assert(result == ExecResult(0, "made\n", "") && place.toFile.list.isEmpty, name)
        val closed = Files.createDirectory(dir.resolve("closed"))
        val _      = closed.toFile.setWritable(false)
        for bad <- List(closed.toString, dir.resolve("gone").toString) do
          val result = in(dir, temporary, shell, config, Nil, Map("TMPDIR" -> bad))
          assert(result.exitCode == 1 && result.stdout.isEmpty && result.stderr.nonEmpty, bad)
      }

object AdversarialSuite:
  private val P = Target.Posix2017
  private val B = Target.Bash32

  private val echoes = P.shFn1[Str, Str]("echoes")(text => sh(printf("%s", text)))
  private val legacy = P.externShFn1[Str, Str]("legacy")

  def everyWay = P.script:
    unsafeRawSh("legacy() { printf %s \"$1\"; }")
    loopWhile(argCount > 0):
      val value = define("value", arg[Str](1))
      sh(printf("%s|", value))
      sh(printf("%s|", arg[Str](1)))
      sh(echoes(value))
      sh(printf("|"))
      sh(legacy(value))
      sh(printf("|"))
      sh(cmd("sh", "-c", "printf '%s|' \"$V\"").withEnv("V", value))
      sh(printf("%s|", str"<$value>"))
      sh(printf("%s", str"-$value"))
      // A here-document ends with a newline of its own, which goes into the text of the next capture and is dropped there.
      val doc = define("doc", capture(cmd("cat").hereDoc(hereDocExpanded("EOF", str"|$value|x"))) orElse exit(1))
      sh(printf("%s", doc.stripSuffix(glob("x"))))
      when(value.length > 1000)(sh(echo("true"))).otherwise(sh(echo("false")))
      shift()

  def fromEnvironment = P.script:
    val v = envVar[Str]("V")
    sh(printf("%s|", v))
    when(v === arg[Str](1))(sh(printf("same|"))).otherwise(sh(printf("other|")))
    val copy = define("copy", v)
    when(copy === v && !(copy !== v))(sh(echo("matches")))

  def files = P.script:
    loopWhile(argCount > 0):
      val name = define("name", path(".") / arg[Str](1))
      sh(echo(str"in ${arg[Str](1)}").redirectStdout(name))
      sh(cmd("cat").stdinFrom(name))
      when(isFile(name))(sh(cmd("rm", name)))
      sh(cmd("mkdir", name))
      val there = define("there", capture(cd(name) && pwd()) orElse exit(1))
      sh(echo(there))
      sh(cmd("rmdir", name))
      shift()

  def goes = P.script:
    sh(cd(arg[Path](1)) || cmd("exit", 1))
    sh(pwd())

  private val counts = P.shFnVarargs[Str]("counts"):
    sh(printf("%s:", argCount))
    when(argCount > 0)(sh(printf("<%s>", allArgs)))
    sh(echo(""))

  def passesOn = P.script:
    sh(counts(allArgs))
    subshell()(sh(counts(allArgs)))
    setArgs(allArgs)
    sh(counts(allArgs))

  def arrays = B.script:
    val list = defineArray[Str]("list")
    forEach("one", allArgs)(one => list.append(one))
    sh(counts(list.all))
    val copy = defineArray("copy", list.all)
    sh(counts(copy.all))

  def records = B.script(whileReadNul("record")(record => sh(printf("<%s>", record))))
  def reads   = P.script(whileRead("line")(line => sh(printf("<%s>", line))))

  private val next = P.shFn1[Str, Str]("next"): text =>
    val n = define("n", parseNum(text) orElse { sh(printf("no")); returnCode(0) })
    sh(printf("%s", n + 1))

  def numbers = P.script:
    val total = define("total", 0)
    loopWhile(argCount > 0):
      define("ok", "yes")
      val text = arg[Str](1)
      val n    = define("n", parseNum(text) orDefault -99)
      when(n === -99)(sh(printf("no "))).otherwise(sh(printf("%s ", n)))
      sh(next(text))
      total := parseNum(capture(next(text))) orDefault 0
      when(total === 0 && n === -99)(sh(printf(" no "))).otherwise(sh(printf(" %s ", total)))
      val trimmed = define("trimmed", parseNum(text, trim = true) orDefault -99)
      when(trimmed === -99)(sh(echo("no"))).otherwise(sh(echo(trimmed)))
      shift()

  def temporary = P.withCaps(Caps.mktemp).script:
    val tmp = mktempDir("work")
    sh(cmd("touch", tmp / "-rf", tmp / "*"))
    when(isDir(tmp))(sh(echo("made")))
