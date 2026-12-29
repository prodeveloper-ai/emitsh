package externalcaller

import java.nio.file.Files
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.bash32.*
import emitsh.test.{ExecResult, HostAssert, Shell, ShellMatrix, ShRunner, TempDir}

/** What only Bash has, run by every Bash of the matrix with values that break careless scripts. */
class BashSuite extends AnyFunSuite, ParallelTestExecution:
  import BashSuite.*
  import ExecutionScripts.values

  private def inEveryBash(name: String)(check: Shell => Unit): Unit =
    for shell <- ShellMatrix.forTier(Target.Bash32.targetId.headerId) do test(s"$name (${shell.id})")(check(shell))

  private def gives(shell: Shell, body: Body, args: List[String] = Nil, stdin: String = "")(expected: Any*): Unit =
    val result = ShRunner.runScript(bash(body), shell, args, stdin = stdin)
    assert(result == ExecResult(0, expected.map(v => s"<$v>\n").mkString, ""))

  private def yesNo(answers: List[Boolean]): List[String] = answers.map(if _ then "yes" else "no")

  /** Bash 3.2 doubles two characters in `name=(...)`, and a text that is written there with one of them is refused. */
  private val elements = values.filterNot(v => v.contains('\u0001') || v.contains('\u007f'))

  inEveryBash("FR-18, SR-10: an element is one word, whatever it holds, however it gets into the array"): shell =>
    def body: Body =
      val written = defineArray("written", elements*)
      sh(show(written.length, written.all))
      val v    = define("v", "")
      val more = defineArray[Str]("more")
      for text <- values do
        v := text
        more.append(v, str"$v+")
      sh(show(more.length, more.all))
      for (text, i) <- values.zipWithIndex do more(i) = text
      for i <- values.indices do sh(show(more(i), str"${more(i)}x"))
      sh(show(str"${more.length}1"))
    gives(shell, body)(
      (elements.size :: elements) ::: (values.size * 2 :: values.flatMap(v => List(v, s"$v+"))) :::
        values.flatMap(v => List(v, s"${v}x")) ::: List(s"${values.size * 2}1")*
    )

  inEveryBash("SR-11: an empty array gives no word under set -u, and an empty element gives one"): shell =>
    def body: Body =
      val none = defineArray[Str]("none")
      sh(show("a", none.all, "b", none.length))
      forEach("i", none.all)(i => sh(show("never", i)))
      val same = defineArray("same", none.all)
      sh(show(same.length))
      val one = defineArray("one", "")
      sh(show("a", one.all, "b", one.length))
      same.append(none.all, one.all, "x")
      sh(show(same.all))
    gives(shell, body)("a", "b", 0, 0, "a", "", "b", 1, "", "x")

  inEveryBash("SR-11: the arguments of a script become elements as they are"): shell =>
    val args = List("a b", "", "*", "-rf", "$HOME", "it's \"q\"", "two\nlines", "\\", "[5]=x")
    def body: Body =
      val all = defineArray("all", "first", allArgs)
      sh(show(all.all))
      setArgs(all.all)
      sh(show(argCount))
    gives(shell, body, args)("first" :: args ::: List(args.size + 1)*)
    gives(shell, body)("first", 1)

  inEveryBash("FR-18: a gap in an array counts for nothing"): shell =>
    def body: Body =
      val some = defineArray("some", "a")
      some(5) = "f"
      sh(show(some.length, some.all))
      forEach("i", "0", some.all)(i => sh(show(i)))
    gives(shell, body)(2, "a", "f", 0, "a", "f")

  inEveryBash("SR-10: an index is calculated, and a text from outside never is"): shell =>
    TempDir("emitsh bash") { dir =>
      val mark = dir.resolve("run")
      def body: Body =
        val items = defineArray("items", "a", "b", "c", "d")
        val n     = define("n", 1)
        sh(show(items(n), items(n + 1), items(items.length - 1), items((n + 1) * 2 - 1)))
        items(n + 1) = str"${items(n)}!"
        val numbers = defineArray("numbers", 1, n + 1, 3)
        n := numbers(2) - numbers(0) + numbers.length
        sh(show(n, items(numbers(1)), n + numbers(0) * 2))
        val outside = define("outside", parseNum(arg[Str](1)) orDefault 0)
        sh(show(items(outside)))
        when(numbers(1) === 2)(sh(show("two")))
      gives(shell, body, List(s"x[$$(touch '$mark')]"))("b", "c", "d", "d", 5, "b!", 7, "a", "two")
      assert(!Files.exists(mark))
    }

  inEveryBash("FR-18: an element that is not there ends the script, also in a function that a condition calls"):
    shell =>
      val get = Target.Bash32.shFn1[Num, Str]("get") { i =>
        val items = defineArray("items", "a")
        sh(show(items(i)))
        sh(show("went on"))
      }
      val bodies = List[Body](
        { val items = defineArray("items", "a"); sh(show(items(1))) },
        { val items = defineArray("items", "a"); define("x", items(3)); () },
        { val sizes = defineArray("sizes", 1); sh(show(sizes(1) + 1)) },
        { val sizes = defineArray("sizes", 1); sizes(sizes(1)) = 2 },
        when(succeeds(get(4)))(sh(show("yes"))),
      )
      for body <- bodies do
        val result = ShRunner.runScript(bash { body; sh(show("went on")) }, shell)
        assert(result.exitCode != 0 && result.stdout == "" && result.stderr.nonEmpty, result)

  inEveryBash("FR-20: a pattern is one and a text is not, whatever it holds"): shell =>
    def texts: Body =
      val v = define("v", "")
      for text <- values do
        v := text
        answer(v.matchesGlob(lit(text)))
        answer(v.matchesGlob(lit(s"${text}x")))
        answer(!v.matchesGlob(lit(text)))
        answer(word(text).matchesGlob(glob("*")))
    gives(shell, texts)(values.flatMap(_ => List("yes", "no", "no", "yes"))*)
    def patterns: Body = for (text, pattern, _) <- globs do answer(word(text).matchesGlob(glob(pattern)))
    gives(shell, patterns)(yesNo(globs.map(_._3))*)

  inEveryBash("FR-20: a regular expression comes from a variable, and an invalid one matches nothing"): shell =>
    def body: Body =
      val text  = define("text", "")
      val regex = define("regex", "")
      for (value, expression, _) <- regexes do
        text  := value
        regex := expression
        answer(text.matchesRegex(regex))
        answer(!text.matchesRegex(regex))
    gives(shell, body)(yesNo(regexes.flatMap((_, _, matches) => List(matches, !matches)))*)

  inEveryBash("FR-20: conditions of all kinds group as they are written"): shell =>
    val cases = for a <- List(true, false); b <- List(true, false); c <- List(true, false) yield (a, b, c)
    def is(value: Boolean)(using Builder[Bash32, Capability]): Cond =
      word(if value then "x" else "").matchesGlob(glob("?"))
    def body: Body =
      for (a, b, c) <- cases; inBash <- List(true, false) do
        val last = if inBash then is(c) else succeeds(if c then trueCmd else falseCmd)
        answer((is(a) || is(b)) && last)
        answer(is(a) || is(b) && last)
        answer(is(a) && (is(b) || last))
        answer(!(is(a) && is(b)) || last)
        answer(!(is(a) || last) && !is(b))
    val expected = cases.flatMap: (a, b, c) =>
      val once = List((a || b) && c, a || b && c, a && (b || c), !(a && b) || c, !(a || c) && !b)
      once ::: once
    gives(shell, body)(yesNo(expected)*)

  inEveryBash("FR-19: ansiC gives the characters that its escapes name, wherever it stands"): shell =>
    def body: Body =
      val unset = envVar[Str]("UNSET")
      val v     = define("v", ansiC("it\\'s\\ta\\\\b\\n"))
      sh(show(v, ansiC("\\x1b[0m"), ansiC("\\033x"), str"$v${ansiC("\\t")}2", str"a${ansiC("\\t")}b"))
      sh(show(unset.orDefault(str"a${ansiC("\\t")}b"), v.alt(ansiC("\\\"\\t"))))
      sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"<${ansiC("$v\\t`")}>\n")))
      val items = defineArray("items", ansiC("\\t"), str"x${ansiC("\\n")}y")
      sh(show(items.all))
      answer(ansiC("\\t").matchesGlob(glob("?")))
    gives(shell, body)(
      "it's\ta\\b\n",
      "\u001b[0m",
      "\u001bx",
      "it's\ta\\b\n\t2",
      "a\tb",
      "a\tb",
      "\"\t",
      "$v\t`",
      "\t",
      "x\ny",
      "yes",
    )

  inEveryBash("FR-19: a here-string is the text and a newline, whatever the text holds"): shell =>
    def body: Body =
      val v = define("v", "")
      for text <- values do
        v := text
        sh(cmd("cat").hereString(v))
        sh(cmd("cat").hereString(str"$text|$v"))
        group(hereString(3, text))(sh(cmd("sh", "-c", "cat <&3")))
    val result = ShRunner.runScript(bash(body), shell)
    assert(result == ExecResult(0, values.map(v => s"$v\n$v|$v\n$v\n").mkString, ""))

  inEveryBash("FR-21: records end with NUL and keep every other character, and the loop is in the script itself"):
    shell =>
      val texts = values ::: List("a\n\nb", " ")
      def loop: Body =
        val seen = defineArray[Str]("seen")
        whileReadNul("record")(record => seen.append(record))
        sh(show(seen.length, seen.all))
      val input = texts.map(_ + "\u0000").mkString + "last"
      gives(shell, loop, stdin = input)((texts.size + 1) :: texts ::: List("last")*)
      def two: Body =
        val first = defineReadNul("first")
        val next  = define("next", "")
        sh(readNul(next))
        sh(show(first, next))
      gives(shell, two, stdin = "a b\n\u0000*\u0000")("a b\n", "*")

  inEveryBash("FR-21, SR-8: names of files that hold anything reach the script"): shell =>
    TempDir("emitsh bash") { dir =>
      val names = List("a b", "*", "-rf", "two\nlines", "it's \"q\"", "$HOME", " x ", "\\")
      names.foreach(name => Files.writeString(dir.resolve(name), ""))
      def body: Body =
        val files = defineArray[Str]("files")
        whileReadNul("file", procSubIn(cmd("find", path(dir.toString), "-type", "f", "-print0") || trueCmd)): file =>
          files.append(file.stripLongestPrefix(glob("*/")))
        sh(printf("%s|", files.all))
      val result = ShRunner.runScript(bash(body), shell)
      assert(result.exitCode == 0 && result.stdout.split('|').sorted.toList == names.sorted, result)
    }

  inEveryBash("FR-21: bashSource0 is the file that holds the line, also in a library that a script reads"): shell =>
    TempDir("emitsh source") { dir =>
      val where   = Target.Bash32.shFn0[Str]("where")(sh(show(bashSource0)))
      val library = Files.writeString(dir.resolve("a lib.sh"), HostAssert.assertCompiles(Target.Bash32.library(where)))
      val reader  = Files.writeString(dir.resolve("reader.sh"), s"set -eu\n. '$library'\nwhere\n")
      assert(ShRunner.runFile(reader.toString, shell, dir) == ExecResult(0, s"<$library>\n", ""))
      def body: Body = { sh(show(bashSource0)); sh(where()) }
      val script = Files.writeString(dir.resolve("a script.sh"), HostAssert.assertCompiles(bash(body)))
      assert(ShRunner.runFile(script.toString, shell, dir) == ExecResult(0, s"<$script>\n" * 2, ""))
    }

  inEveryBash("FR-21: a sign tells that the commands of a process substitution have failed"): shell =>
    def body: Body =
      whileReadNul("x", procSubIn(cmd("sh", "-c", "printf 'a\\0'; exit 3") || cmd("touch", "failed")))(x => sh(show(x)))
      when(exists(path("failed")))(sh(show("failed")))
    gives(shell, body)("a", "failed")

  inEveryBash("FR-21: a command reads from a process substitution, also on another descriptor"): shell =>
    def body: Body =
      sh(cmd("cat").stdinFromProcess(show("a b") || trueCmd))
      group(procSubIn(3, show("three") || trueCmd))(sh(cmd("sh", "-c", "cat <&3")))
    gives(shell, body)("a b", "three")

  inEveryBash("FR-22, AR-4: every call has its own local variables, also when it calls itself"): shell =>
    lazy val down: ShFn[Bash32, Capability, Num *: EmptyTuple, Str] = Target.Bash32.shFn1[Num, Str]("down") { n =>
      val mine = define("mine", n * 10)
      val list = defineArray("list", mine, "x")
      when(n > 0)(sh(down(n - 1)))
      sh(show(mine, list.all))
    }
    val outer = Target.Bash32.shFn0[Str]("outer") {
      val mine = define("mine", 7)
      sh(down(2))
      sh(show(mine))
    }
    gives(
      shell, {
        val mine = define("mine", "script")
        sh(outer())
        sh(show(mine))
      }
    )(0, 0, "x", 10, 10, "x", 20, 20, "x", 7, "script")

  inEveryBash("SR-7: a failure in a local variable, an array or a here-string is not passed over"): shell =>
    val fails = cmd("sh", "-c", "exit 5")
    def inFn(body: Body) = Target.Bash32.shFn0[Str]("f") { body; sh(show("went on")) }
    val bodies = List[(String, Body)](
      "define"        -> { define("x", capture(fails)); () },
      "define a pipe" -> { define("x", capture(fails | cmd("cat"))); () },
      "a pipe"        -> sh(fails | cmd("cat")),
      "a loop"        -> { val a = defineArray("a", "x"); forEach("i", a.all)(_ => sh(fails)) },
      "an element"    -> { val a = defineArray("a", "x"); val x = define("x", capture(fails)); a.append(x) },
      "a new array"   -> { defineArray("a", "x", capture(fails).unsafeInline); () },
      "append"        -> { val a = defineArray("a", "x"); a.append(capture(fails).unsafeInline) },
      "a(0) ="        -> { val a = defineArray("a", "x"); a(0) = capture(fails).unsafeInline },
      "a here-string" -> { val x = define("x", capture(fails)); sh(cmd("cat").hereString(x)) },
      "its command"   -> sh(cmd("sh", "-c", "cat >/dev/null; exit 5").hereString("x")),
    )
    for (name, body) <- bodies do
      val expected = ExecResult(5, "", "")
      assert(ShRunner.runScript(bash { body; sh(show("went on")) }, shell) == expected, name)
      assert(ShRunner.runScript(bash { sh(inFn(body)()); sh(show("went on")) }, shell) == expected, name)
      // Here Bash ignores set -e, and the function has to stop by itself.
      val asked = bash(when(succeeds(inFn(body)()))(sh(show("yes"))).otherwise(sh(show("no"))))
      assert(ShRunner.runScript(asked, shell) == ExecResult(0, "<no>\n", ""), name)

  inEveryBash("FR-21: a command and a block print into a process substitution, which prints where they would have"):
    shell =>
      // Bash does not wait for these commands, and what they print after the end of the script could be lost.
      def marks(n: Int) = cmd("sh", "-c", s"sed 's/^/$n /'; : >done$n") || trueCmd
      def waits(n: Int)(using Builder[Bash32, Capability]): Unit =
        loopUntil(exists(path(s"done$n")))(sh(cmd("sleep", "0.01")))
      def body: Body =
        val text = define("text", "a *\nb")
        sh(show(text).stdoutToProcess(marks(1)))
        waits(1)
        group(procSubOut(marks(2))) { sh(show(text)); sh(show("end")) }
        waits(2)
      val result = ShRunner.runScript(bash(body), shell)
      assert(result.exitCode == 0 && result.stderr.isEmpty, result)
      assert(result.stdout.linesIterator.toList.sorted == List("1 <a *", "1 b>", "2 <a *", "2 <end>", "2 b>"), result)

  inEveryBash("FR-18: a subshell and a capture have a copy of an array, and a trap has the array itself"): shell =>
    def body: Body =
      val a = defineArray("a", "x y", "")
      onTrap(Signal.EXIT) { a.append("*"); sh(show(a.length, a.all)) }
      subshell() { a(0) = "changed"; a.append("new"); sh(show(a.all)) }
      sh(show(capture(show(a.all)).unsafeInline))
      a(1) = "last"
    gives(shell, body)("changed", "", "new", "<x y>\n<>", 3, "x y", "last", "*")

  inEveryBash("AR-4: a function for POSIX keeps its variables apart from those of the script and of other functions"):
    shell =>
      val posix = Target.Posix2017.shFn1[Str, Str]("posix") { x =>
        val mine = define("mine", str"posix $x"); val i = define("i", 1); sh(show(mine, i))
      }
      val local = Target.Bash32.shFn1[Str, Str]("local_ones") { x =>
        val mine = defineArray("mine", x, x); forEach("i", mine.all)(i => sh(posix(i))); sh(show(mine.all))
      }
      gives(
        shell, {
          val mine = define("mine", "script"); val i = define("i", "*")
          sh(local("a b"))
          sh(posix(mine))
          sh(show(mine, i))
        }
      )("posix a b", 1, "posix a b", 1, "a b", "a b", "posix script", 1, "script", "*")

  inEveryBash("CR-5: a program that only a process substitution or a here-string calls is looked for at the start"):
    shell =>
      val guard = CompileConfig(emitCommandGuard = true)
      val ways  = List[Body](
        sh(cmd("cat").stdinFromProcess(cmd("not-there") || trueCmd)),
        sh(cmd("cat").stdoutToProcess(cmd("not-there") || trueCmd)),
        sh(cmd("cat").hereString(capture(cmd("not-there")).unsafeInline)),
        { val a = defineArray[Str]("a"); a.append(capture(cmd("not-there")).unsafeInline) },
      )
      for (way, i) <- ways.zipWithIndex do
        val result = ShRunner.runScript(bash { sh(show("started")); way }, shell, config = guard)
        assert(result.exitCode == 127 && result.stdout.isEmpty && result.stderr.contains("not-there"), (i, result))

  inEveryBash("SR-7: unsafeLastStatus counts the last command of a pipe only, although pipefail is on"): shell =>
    val fails = cmd("sh", "-c", "echo part; exit 5")
    val inFn  = Target.Bash32.shFn0[Str]("in_fn")(sh(fails | cmd("cat")))
    type Asked = Builder[Bash32, Capability] ?=> Capture[Str]
    def body(capture: Asked): Body = { val x = define("x", capture orElse exit(9)); sh(show(x)) }
    gives(shell, body(capture(fails | cmd("cat")).unsafeLastStatus))("part")
    gives(shell, body(capture(inFn()).unsafeLastStatus))("part")
    // The signal that ends `yes` is no failure here.
    gives(shell, body(capture(cmd("yes") | cmd("head", "-n", 1)).unsafeLastStatus))("y")
    for asked <- List[Asked](
        capture(fails | cmd("cat")),
        capture(inFn()),
        capture(cmd("cat") | fails).unsafeLastStatus,
        capture(cmd("yes") | cmd("head", "-n", 1)),
      )
    do assert(ShRunner.runScript(bash(body(asked)), shell) == ExecResult(9, "", ""))
    // pipefail is off in the capture only.
    val after = bash { body(capture(fails | cmd("cat")).unsafeLastStatus); sh(fails | cmd("cat")); sh(show("went on")) }
    assert(ShRunner.runScript(after, shell) == ExecResult(5, "<part>\npart\n", ""))

  inEveryBash("FR-17: a reader that stops early makes a pipe fail, and what docs/refusals.md says in its place works"):
    shell =>
      val many = cmd("seq", 1, 200000)
      def says(cond: Cond): Body = when(cond)(sh(show("yes"))).otherwise(sh(show("no")))
      gives(shell, says(succeeds(many | cmd("grep", "-q", "^5$"))))("no")
      gives(
        shell, {
          val all = define("all", capture(many) orElse exit(1))
          says(succeeds(cmd("grep", "-q", "^5$").hereString(all)))
          says(succeeds(cmd("grep", "-q", "^x$").hereString(all)))
          sh(many | cmd("sed", "-n", "s/^5$/<five>/p"))
        }
      )("yes", "no", "five")

  inEveryBash("FR-2: a loop in a function gets the status of the command before it"): shell =>
    val f = Target.Bash32.shFn0[Str]("f") {
      val x = define(
        "x",
        capture(cmd("sh", "-c", "exit 5")) orElse {
          forEach("i", 1, 2) { i =>
            val status = defineLastStatus("status"); sh(show(i, status))
          }
        }
      )
      sh(show(x))
    }
    gives(shell, sh(f()))(1, 5, 2, 0, "")

  inEveryBash("SR-10: what is still allowed for a text from outside runs nothing in it"): shell =>
    for text <- List("a[$(echo RAN >&2)]", "-va[$(echo RAN >&2)]", "($(echo RAN >&2))", "-v", "-i", "-a", "") do
      def body: Body =
        val x = arg[Str](1)
        sh(cmd("test", x, "=", text))
        sh(cmd("test", "!", "-f", x))
        sh(cmd("printf", "--", x) && echo("|"))
        sh(cmd("printf", "<%s>\n", x, x))
        sh(cmd("declare", str"n=$x"))
        sh(cmd("export", str"m=$x"))
        sh(show(envVar[Str]("n"), envVar[Str]("m")))
      val shown = s"<$text>\n"
      assert(ShRunner.runScript(bash(body), shell, List(text)) == ExecResult(0, s"$text|\n${shown * 4}", ""), text)

  inEveryBash("SR-7: a capture stops at its first failure, although Bash turns set -e off there"): shell =>
    val f      = Target.Bash32.shFn0[Str]("f") { sh(cmd("sh", "-c", "exit 5")); sh(show("went on")) }
    val script = bash { val x = define("x", capture(f()) orElse exit(9)); sh(show(x)) }
    assert(ShRunner.runScript(script, shell) == ExecResult(9, "", ""))
end BashSuite

object BashSuite:
  type Body = Builder[Bash32, Capability] ?=> Unit

  def bash(body: Body): Script[Bash32, Capability] = Target.Bash32.script(body)

  def show(args: WordArg*): Command[Str] = printf("<%s>\n", args*)

  def answer(cond: Cond)(using Builder[Bash32, Capability]): Unit =
    when(cond)(sh(show("yes"))).otherwise(sh(show("no")))

  /** A text as an expression. */
  def word(text: String): Expr[Str] = str"$text"

  val globs: List[(String, String, Boolean)] = List(
    ("file.txt", "*.txt", true),
    ("filextxt", "*.txt", false),
    ("a/b", "*", true),
    (".hidden", "*n", true),
    ("two\nlines", "two*", true),
    ("", "?", false),
    ("-x", "-?", true),
    ("a b", "a b", true),
    ("b1", "[a-c][[:digit:]]", true),
    ("x1", "[!a-c][[:digit:]]", true),
    ("(a)", "(a)", true),
  )

  val regexes: List[(String, String, Boolean)] = List(
    ("v1.20", "^v[0-9]+[.][0-9]+$", true),
    ("v1.x", "^v[0-9]+[.][0-9]+$", false),
    ("a b", "a b", true),
    ("a\nb", "^a.b$", true),
    ("a.c", "a\\.c", true),
    ("abc", "a\\.c", false),
    ("", "^$", true),
    ("-f", "^-f$", true),
    ("x", "(", false),
    ("a'\"$x", "'\"[$]x$", true),
  )
end BashSuite
