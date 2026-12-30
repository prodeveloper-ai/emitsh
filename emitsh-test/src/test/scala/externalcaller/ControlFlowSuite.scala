package externalcaller

import java.nio.file.Files
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.{ExecResult, HostAssert, Shell, ShellMatrix, ShRunner, TempDir}

/** Conditions, loops, branches, redirections, here-documents and reading, run by every shell with the values that break
  * careless scripts.
  */
class ControlFlowSuite extends AnyFunSuite, ParallelTestExecution:
  import ControlFlowSuite.*
  import ExecutionScripts.values

  private def inEveryShell(name: String)(check: Shell => Unit): Unit =
    for shell <- ShellMatrix.shells do test(s"$name (${shell.id})")(check(shell))

  private def printed(values: Seq[Any]): ExecResult = ExecResult(0, values.map(v => s"<$v>\n").mkString, "")

  /** Names the first value that differs, as the whole output is too long to read. */
  private def assertPrinted(result: ExecResult, values: Seq[Any]): Unit =
    assert(result.stderr == "" && result.exitCode == 0)
    var rest = result.stdout
    for (value, i) <- values.zipWithIndex do
      assert(rest.startsWith(s"<$value>\n"), s"value $i is [$value] and not the start of [${rest.take(60)}]")
      rest = rest.drop(s"<$value>\n".length)
    assert(rest == "")

  /** A script that goes through all of `cases`, and what it must print. */
  private def same(shell: Shell, cases: Seq[Case], args: List[String] = Nil): Unit =
    assertPrinted(ShRunner.runScript(posix(cases.foreach(_.write())), shell, args), cases.flatMap(_.expected))

  inEveryShell("FR-4: a default, an alternative and a stripped text arrive as they were written")(same(
    _,
    braces ::: expansions
  ))

  inEveryShell("FR-4: assignDefault gives the variable the word, and only when it has no value"): shell =>
    val script = posix:
      val v = define("v", "")
      for word <- values do
        v := ""
        sh(cmd(":", v.assignDefault(word)))
        sh(show(v, v.assignDefault("other")))
        sh(cmd(":", envVar[Str]("UNSET_ONE").assignDefault(word)))
        sh(show(envVar[Str]("UNSET_ONE")))
        unsetEnv(envVar[Str]("UNSET_ONE"))
    assertPrinted(ShRunner.runScript(script, shell), values.flatMap(w => List(w, if w.isEmpty then "other" else w, w)))

  inEveryShell("FR-4: orFail gives the value, or ends the script with the message"): shell =>
    val script  = posix { sh(show(envVar[Str]("NAME").orFail("no * 'name'"))); sh(show("after")) }
    val results =
      runAll(shell, Run(script, env = Map("NAME" -> " a  * ")), Run(script), Run(script, env = Map("NAME" -> "")))
    assert(results.head == printed(List(" a  * ", "after")))
    for result <- results.tail do
      assert(result.exitCode != 0 && result.stdout == "" && result.stderr.contains("no * 'name'"), result)

  inEveryShell("FR-4: a pattern matches the same characters everywhere")(same(_, patterns))

  inEveryShell("FR-13: a branch for a text takes that text only, and a pattern what it matches")(same(_, branches))

  inEveryShell("FR-13: without a branch that matches, the script goes on"): shell =>
    val script = posix { matchOn(arg[Str](1))(caseOf(lit("a"))(exit(1))); sh(show("after")) }
    assert(ShRunner.runScript(script, shell, List("b")) == printed(List("after")))

  inEveryShell("FR-10: texts are compared as texts, whatever they look like")(same(_, comparisons))

  inEveryShell("FR-10: numbers are compared as numbers, in every order")(same(_, numbers))

  inEveryShell("FR-10: && || and ! group as in Scala, for every condition of three tests")(same(_, truthTable))

  inEveryShell("FR-10: file tests"): shell =>
    TempDir("emitsh files") { dir =>
      val file   = Files.writeString(dir.resolve("a file"), "x")
      val empty  = Files.createFile(dir.resolve("-empty *"))
      val tool   = ShRunner.writeProgram(dir.resolve("tool"), "#!/bin/sh\n")
      val link   = Files.createSymbolicLink(dir.resolve("link"), dir.resolve("nowhere"))
      val all    = List(dir, file, empty, tool, link, dir.resolve("missing")).map(_.toString)
      val script = posix:
        forEach("text", allArgs): text =>
          val p = define("p", path("/") / text.stripPrefix(lit("/")))
          for test <- List(isDir(p), isFile(p), exists(p), isReadable(p), isWritable(p), isExecutable(p),
              isNonEmptyFile(p), isSymlink(p))
          do
            when(test)(sh(printf("1"))).otherwise(sh(printf("0")))
          sh(echo(""))
      val found = ShRunner.runScript(script, shell, all).stdout.linesIterator.toList
      // Whether a folder counts as empty depends on the file system.
      assert(found.head.patch(6, "", 1) == "1011110")
      assert(found.tail == List("01111010", "01111000", "01111110", "00000001", "00000000"))
    }

  inEveryShell("FR-10: a condition that cannot be asked counts as no, and the script goes on"): shell =>
    val script = posix:
      when(succeeds(cmd("no-such-command").discardAll))(sh(show("yes"))).otherwise(sh(show("no")))
      when(!succeeds(cmd("no-such-command").discardAll))(sh(show("not")))
    assert(ShRunner.runScript(script, shell) == printed(List("no", "not")))

  inEveryShell("SR-7: a failure in the body of a branch, a loop, a group or a subshell ends the script"): shell =>
    val bodies = List[Body](
      when(succeeds(trueCmd))(fails),
      when(succeeds(falseCmd))(()).elif(succeeds(trueCmd))(fails),
      when(succeeds(falseCmd))(()).otherwise(fails),
      loopWhile(succeeds(trueCmd))(fails),
      loopUntil(succeeds(falseCmd))(fails),
      forEach("i", 1, 2)(_ => fails),
      matchOn(arg[Str](1))(caseOf(glob("*"))(fails)),
      group()(fails),
      subshell()(fails),
      subshell(Redirect.stderrToStdout)(subshell()(fails)),
      subshell()(exit(7)),
      whileRead("line", Redirect.hereDoc(hereDocLiteral("EOF", "a")))(_ => fails),
    )
    val runs = bodies.map(body => Run(posix { body; sh(show("after")) }, List("a")))
    for (result, i) <- runAll(shell, runs*).zipWithIndex do assert(result == ExecResult(7, "", ""), s"body $i")

  inEveryShell("FR-11: every item of a loop is one word"): shell =>
    val script = posix:
      forEach("item", values*)(item => sh(show(item)))
      forEach("item2", allArgs, "end")(item => sh(show(item)))
      forEach("item3", allArgs, Redirect.stdoutTo(path("/dev/null")))(item => sh(show(item)))
    assert(runAll(shell, Run(script, values), Run(script)) ==
      List(printed(values ++ values :+ "end"), printed(values :+ "end")))

  inEveryShell("FR-11: break and continue leave as many loops as they say"): shell =>
    val script = posix:
      val a = define("a", 0)
      val b = define("b", 0)
      val c = define("c", 0)
      def twice(n: Var[Num])(body: Body)(using Builder[Posix2017, Capability]): Unit =
        n := 0
        loopWhile(n < 2):
          n := n + 1
          body
      for (levels, isBreak) <- jumps do
        twice(a):
          twice(b):
            twice(c):
              sh(show(str"$a$b$c"))
              when(a === 1 && b === 1 && c === 1)(if isBreak then breakLoop(levels) else continueLoop(levels))
            sh(show("end of c"))
          sh(show("end of b"))
    assert(ShRunner.runScript(script, shell) == printed(jumps.flatMap(jumped)))

  inEveryShell("ES020: a check that leaves a loop lets no text take the place of a number"): shell =>
    val hostile = List("4", "n[$(echo RAN >&2)]", "", "5 ", "-7", "08", "x", "9")
    val script  = posix:
      forEach("text", allArgs): text =>
        val n = define("n", parseNum(text) orElse continueLoop())
        sh(show(n + 1))
        when(n === 9)(breakLoop())
      forEach("other", allArgs): other =>
        val m = define(
          "m",
          parseNum(other) orElse {
            when(isEmpty(other))(continueLoop()).otherwise(breakLoop())
          }
        )
        sh(show(m * 2))
    assert(ShRunner.runScript(script, shell, hostile :+ "3") == printed(List(5, -6, 10, 8)))

  inEveryShell("ES020: a group that ends the script lets no text take the place of a number"): shell =>
    val script = posix:
      val n = define("n", parseNum(arg[Str](1)) orElse group() { sh(show("none")); exit(3) })
      sh(show(n + 1))
    assert(runAll(shell, Run(script, List("4")), Run(script, List("n[$(echo RAN >&2)]"))) ==
      List(printed(List(5)), printed(List("none")).copy(exitCode = 3)))

  inEveryShell("FR-8: redirections apply from left to right"): shell =>
    val both   = cmd("sh", "-c", "echo out; echo err >&2")
    val script = posix:
      sh(both.redirectStdout(path("file 1")).stderrToStdout)
      sh(both.stderrToStdout.redirectStdout(path("file 2")))
      group(Redirect.stdoutTo(path("file 3")), Redirect.stderrToStdout)(sh(both))
      group(Redirect.stderrToStdout, Redirect.stdoutTo(path("file 4")))(sh(both))
      for i <- 1 to 4 do sh(cmd("sed", s"s/^/$i /", s"file $i"))
    assert(ShRunner.runScript(script, shell) ==
      ExecResult(0, "err\nerr\n1 out\n1 err\n2 out\n3 out\n3 err\n4 out\n", ""))

  inEveryShell("FR-8: file descriptors of a script, for all of it and for one statement"): shell =>
    val script = posix:
      execRedirects(Redirect.write(3, path("three")), Redirect.append(9, path("nine *")), Redirect.duplicate(4, 1))
      sh(show("to three").redirectFd(Redirect.duplicate(1, 3)))
      sh(show("to nine").redirectFd(Redirect.duplicate(1, 9)))
      sh(show("to four").redirectFd(Redirect.duplicate(1, 4)).redirectStderr(path("/dev/null")))
      execRedirects(Redirect.close(3), Redirect.close(9), Redirect.read(5, path("three")))
      val line = define("line", "")
      sh(readLine(line).redirectFd(Redirect.duplicateInput(0, 5)))
      sh(show(line))
      sh(cmd("cat", "nine *"))
      when(succeeds(cmd(
        "sh",
        "-c",
        "echo x >&3"
      ).redirectStderr(path("/dev/null"))))(sh(show("open"))).otherwise(sh(show("closed")))
      loopWhile(succeeds(readLine(line)), Redirect.read(6, path("three")), Redirect.duplicateInput(0, 6)):
        sh(show(line))
      execRedirects(Redirect.stdoutTo(path("rest")))
      sh(show("not seen"))
    assert(ShRunner.runScript(script, shell)
      == ExecResult(0, "<to four>\n<<to three>>\n<to nine>\n<closed>\n<<to three>>\n", ""))

  inEveryShell("SR-7: a file that cannot be opened ends the script, for a command, exec and a subshell"): shell =>
    val missing = path("missing/file")
    val bodies  = List[Body](
      sh(show("in").redirectStdout(missing)),
      execRedirects(Redirect.stdoutTo(missing)),
      execRedirects(Redirect.read(3, missing)),
      subshell(Redirect.stdinFrom(missing))(sh(show("in"))),
    )
    for result <- runAll(shell, bodies.map(body => Run(posix { body; sh(show("after")) }))*) do
      assert(result.exitCode != 0 && result.stdout == "" && result.stderr.nonEmpty, result)

  inEveryShell("SR-7: a loop with a file that cannot be opened runs no turn; two shells go on after it, as documented"):
    shell =>
      val script = posix { whileRead("line", Redirect.stdinFrom(path("missing")))(l => sh(show(l))); sh(show("after")) }
      // The way that the documentation shows.
      val safe = posix:
        execRedirects(Redirect.read(3, path("missing")))
        whileRead("line", Redirect.duplicateInput(0, 3))(l => sh(show(l)))
        sh(show("after"))
      val List(result, ended) = runAll(shell, Run(script), Run(safe)): @unchecked
      assert(result.stderr.nonEmpty)
      if ShellMatrix.isPinned then
        val goesOn = shell.id.startsWith("busybox") || shell.id.contains("3.2") || shell.id.contains("32")
        assert((result.stdout == "<after>\n") == goesOn, result)
      assert(ended.exitCode != 0 && ended.stdout == "", ended)

  inEveryShell("FR-9: a here-document says what was written, literally or with values"): shell =>
    val script = posix:
      val v = define("v", "")
      val w = define("w", "")
      for (text, i) <- values.zipWithIndex do
        v := text
        w := str"${text}rest"
        sh(show(i))
        sh(cmd("cat").hereDoc(hereDocLiteral("EOF", text)))
        sh(cmd("cat").hereDoc(hereDocExpanded("EOF", v)))
        sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"a $v|${v}_$i\n")))
        if !text.contains('\u0001') then sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"$text$v$text")))
        if !text.exists("\"\u0001".contains(_)) then
          sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"<${envVar[Str]("UNSET").orDefault(text)}>")))
        sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"<${w.stripPrefix(lit(text))}>")))
    val expected = values.zipWithIndex.map: (text, i) =>
      val ended = if text.isEmpty || text.endsWith("\n") then text else s"$text\n"
      val line  = if text.endsWith("\n") && !text.contains('\u0001') then s"$text$text$text" else s"$text$text$text\n"
      List(
        s"<$i>\n",
        ended,
        s"$text\n",
        s"a $text|${text}_$i\n",
        if text.contains('\u0001') then "" else line,
        if text.exists("\"\u0001".contains(_)) then "" else s"<$text>\n",
        "<rest>\n",
      ).mkString
    val result = ShRunner.runScript(script, shell)
    assert(result.stderr == "" && result.exitCode == 0)
    assert(result.stdout == expected.mkString)

  inEveryShell("FR-9: a backslash at the end of a line stays, in a pattern and in a default"): shell =>
    val text   = "a\\\nb"
    val script = posix:
      val v = define("v", str"$text$text.")
      val x = envVar[Str]("UNSET")
      sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"$text|${v.stripPrefix(lit(text))}|${x.orDefault(text)}")))
      sh(show(v.stripPrefix(lit(text)), x.orDefault(text)))
      matchOn(v)(caseOf(glob(s"$text*"))(sh(show("yes"))))
    assert(ShRunner.runScript(script, shell) == ExecResult(0, s"$text|$text.|$text\n<$text.>\n<$text>\n<yes>\n", ""))

  inEveryShell("FR-9: a value cannot end a here-document, or run in it"): shell =>
    val attack = "x\nEOF\necho RAN\n$(echo RAN)`echo RAN`\n\\"
    val script = posix:
      sh(cmd("cat").hereDoc(hereDocExpanded("EOF", arg[Str](1))))
      val text = define("text", capture(cmd("cat").hereDoc(hereDocExpanded("EOF", arg[Str](1)))))
      sh(show(text))
    assert(ShRunner.runScript(script, shell, List(attack)) == ExecResult(0, s"$attack\n<$attack>\n", ""))

  inEveryShell("FR-9: here-documents in every place where a command stands"): shell =>
    val script = posix:
      val v   = define("v", "value")
      val doc = hereDocExpanded("EOF", str"  $v\n\tEOF \n")
      sh(cmd("cat").hereDoc(doc) && (cmd("cat").hereDoc(hereDocLiteral("END", "$v")) | cmd("sed", "s/^/2/")))
      when(succeeds(cmd("grep", "-q", "value").hereDoc(doc))):
        loopUntil(succeeds(cmd("grep", "-q", "value").hereDoc(doc)))(())
        whileRead("line", Redirect.hereDoc(doc))(line =>
          sh(cmd("cat", "-").hereDoc(hereDocExpanded("E", str"[$line]")))
        )
      group(Redirect.hereDoc(doc))(sh(cmd("cat")))
      subshell(Redirect.hereDoc(doc))(sh(cmd("cat")))
      matchOn(v, Redirect.hereDoc(doc))(caseOf(lit("value"))(sh(cmd("cat"))))
      when(nonEmpty(v), Redirect.hereDoc(doc))(sh(cmd("cat")))
      forEach("i", 1, Redirect.hereDoc(doc))(_ => sh(cmd("cat")))
      val inner = define(
        "inner",
        capture(cmd("cat").hereDoc(
          hereDocExpanded(
            "EOF",
            str"a ${capture(cmd("cat").hereDoc(hereDocExpanded("INNER", str"b $v c"))).unsafeInline} d"
          )
        )) orElse exit(1)
      )
      sh(show(inner))
      val job = background("job", cmd("cat").hereDoc(doc))
      waitFor(job)
    val doc = "  value\n\tEOF \n"
    assert(ShRunner.runScript(script, shell)
      == ExecResult(0, s"${doc}2$$v\n[  value]\n[\tEOF ]\n${doc * 5}<a b value c d>\n$doc", ""))

  inEveryShell("FR-9: here-documents with exec, with read, and on both sides of a fallback"): shell =>
    val script = posix:
      execRedirects(
        Redirect.hereDoc(3, hereDocLiteral("EOF", "  three")),
        Redirect.hereDoc(4, hereDocLiteral("END", "four"))
      )
      val line = define("line", "")
      sh(readLine(line).redirectFd(Redirect.duplicateInput(0, 3)))
      sh(show(line) && cmd("cat").redirectFd(Redirect.duplicateInput(0, 4)))
      sh(readLine(line).hereDoc(hereDocLiteral("EOF", " own")))
      sh(show(line))
      line := capture(cmd("grep", "x").hereDoc(hereDocLiteral("ONE", "y"))) orElse
        sh(cmd("cat").hereDoc(hereDocLiteral("TWO", "$it's")))
      line := capture(cmd("cat").hereDoc(hereDocLiteral("ONE", "")) &&
        (cmd("cat").hereDoc(hereDocLiteral("TWO", "a")) | cmd("cat", "-"))).unsafeLastStatus
      sh(show(line))
      define(
        "n",
        parseNum(line) orElse {
          sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"no number: $line")))
          exit(0)
        }
      )
    assert(ShRunner.runScript(script, shell) ==
      ExecResult(0, "<  three>\nfour\n< own>\n$it's\n<a>\nno number: a\n", ""))

  inEveryShell("SR-10: the files of a command are named by the script, whatever the command itself gets"): shell =>
    val script = posix:
      val n    = define("n", 1)
      val tool = cmd("sh", "-c", "echo \"$n\"").withEnv("n", arg[Str](1))
      sh(cmd("mkdir", "a"))
      sh(tool.redirectStdout(path("a") / n))
      sh(tool.redirectStdout(path("a") / (n + 1)))
      sh(tool.redirectStdout(path("a") / str"${n.orDefault(5)}${n.length}${n.stripPrefix(lit("x"))}"))
      sh(cmd("cat", "a/1", "a/2", "a/111"))
    val hostile = "n[$(echo RAN >&2)]"
    assert(ShRunner.runScript(script, shell, List(hostile)) == ExecResult(0, s"$hostile\n" * 3, ""))

  inEveryShell("FR-30: whileRead gives every line, with and without a newline at the end"): shell =>
    def script(loop: Body) = posix { loop; sh(show("end")) }
    val plain    = script(whileRead("line")(line => sh(show(line))))
    val raw      = script(whileReadRaw("line")(line => sh(show(line))))
    val changing = script(whileRead("line") { line => sh(show(line)); line := "changed" })
    val leaving  = script(whileRead("line") { line =>
      when(line === "skip")(continueLoop()).elif(line === "stop")(breakLoop())
      sh(show(line))
    })
    // A folder can be opened, but not read; Bash then leaves the variable as it was.
    val folder = script(whileRead("line", Redirect.stdinFrom(path(".")))(line => sh(show(line))))
    val inputs = List("", "\n", "a", "a\n", "a\n\n\nb", "a\n\nb\n", "\n\n", " a \n ", "a\\\nb", "a\\")
    def lines(text: String) = text.split("\n", -1).toList match
      case all if all.last.isEmpty => all.init
      case all                     => all
    val runs = inputs.flatMap(text => List(Run(plain, stdin = text), Run(changing, stdin = text))) ++
      List("a\nskip\nb\nstop\nc", "a\nskip", "a\nstop", "skip\n\nstop\n").map(text => Run(leaving, stdin = text)) ++
      List("  a\\b \nc\\\nd", "a\\", "a\n  ").map(text => Run(raw, stdin = text)) :+ Run(folder)
    val expected = inputs.flatMap(text => List.fill(2)(lines(text))) ++
      List(List("a", "b"), List("a"), List("a"), List("")) ++ List(List("ab", "cd"), List("a"), List("a")) :+ Nil
    for ((result, wanted), i) <- runAll(shell, runs*).zip(expected).zipWithIndex do
      assert(result.copy(stderr = "") == printed(wanted :+ "end"), s"run $i, [${runs(i).stdin}]")

  inEveryShell("FR-30: defineRead takes a last line without a newline, and ends the script where there is none"):
    shell =>
      val script = posix { sh(show(defineRead("line"))); sh(show(defineReadRaw("raw"))) }
      val asked  = posix:
        val line = define("line", "kept")
        when(succeeds(readLine(line)))(sh(show("yes", line))).otherwise(sh(show("no", line)))
      val runs = List("a\n b\\c", "a\n\n", "a\n", "", " a").map(text => Run(script, stdin = text)) ++
        List("a\n", "a", "").map(text => Run(asked, stdin = text))
      val a = printed(List("a")).stdout
      assert(runAll(shell, runs*) == List(
        printed(List("a", "bc")),
        printed(List("a", "")),
        ExecResult(1, a, ""),
        ExecResult(1, "", ""),
        ExecResult(1, printed(List(" a")).stdout, ""),
        printed(List("yes", "a")),
        printed(List("no", "a")),
        printed(List("no", "")),
      ))

  inEveryShell("CR-4: a status that the next block saves is that of the definition before it"): shell =>
    val blocks = List[Body => Body](
      b => group()(b),
      b => subshell()(b),
      b => matchOn(argCount)(caseOf(glob("*"))(b)),
      b => forEach("i", 1)(_ => b),
      b => group()(subshell()(b)),
    )
    val off  = CompileConfig(protectiveOptions = ProtectiveOptions(errexit = false))
    val runs = blocks.map(block =>
      Run(
        posix {
          sh(falseCmd)
          define("unused", 1)
          block { val s = defineLastStatus("s"); sh(show(s)) }
        },
        config = off
      )
    )
    for result <- runAll(shell, runs*) do assert(result == printed(List(0)))

  inEveryShell("FR-2: the arguments arrive as they are, also none of them, whatever IFS is"): shell =>
    val each =
      for ifs <- List(None, Some(""), Some(":x"), Some("*?")) yield posix:
        ifs.foreach(envVar[Str]("IFS") := _)
        sh(show("-", allArgs, "-"))
        forEach("item", allArgs)(item => sh(show(item)))
        setArgs(allArgs)
        sh(show(argCount, allArgs))
        setArgs("a", allArgs, "b")
        sh(show(argCount, allArgs))
    val arguments = List(Nil, List(""), List("", ""), List("a:b x", "", "*", "c"), values)
    val runs      = for one <- each; args <- arguments yield Run(one, args)
    val wanted    =
      for _ <- each; args <- arguments
      yield printed(("-" :: args) ::: "-" :: args ::: (args.size :: args) ::: (args.size + 2) :: "a" :: args :::
        List("b"))
    for ((result, expected), i) <- runAll(shell, runs*).zip(wanted).zipWithIndex do
      assert(result == expected, s"run $i")

  inEveryShell("SR-7: a value that ends the printf before a pipe goes unnoticed, which is why it is refused"): shell =>
    val script = posix:
      val lost = define("lost", capture(echo(arg[Str](1)) | cmd("cat")).unsafeLastStatus orElse exit(9))
      val also = define("also", capture(cmd("cat", "/missing") | cmd("cat")).unsafeLastStatus orElse exit(9))
      sh(show(lost, also))
      val seen = define("seen", capture(cmd("cat", "/missing")) orElse exit(9))
      sh(show(define("out", capture(echo(seen) | cmd("cat")))))
    val result = ShRunner.runScript(script, shell)
    assert(result.exitCode == 9 && result.stdout == printed(List("", "")).stdout, result)

  inEveryShell("FR-30: a line arrives as it is"): shell =>
    val texts  = values.filterNot(_.exists("\n\r".contains(_)))
    val script = posix:
      whileRead("line")(line => sh(show(line)))
    val withLast = posix:
      val line = define("line", "")
      loopWhile(succeeds(readLine(line)) || nonEmpty(line))(sh(show(line)))
    val text = texts.map(_ + "\n").mkString
    assert(runAll(shell, Run(script, stdin = text), Run(withLast, stdin = text)) ==
      List(printed(texts), printed(texts)))

  inEveryShell("FR-30: readLineRaw reads as the shell does, and defineRead ends the script at the end of the input"):
    shell =>
      val script = posix:
        val a = defineReadRaw("a")
        val b = defineRead("b")
        sh(show(a, b))
        whileReadRaw("c", Redirect.hereDoc(hereDocLiteral("EOF", " x\\\ty \n")))(c => sh(show(c)))
        val d = defineRead("d")
        sh(show(d))
      val result = ShRunner.runScript(script, shell, stdin = "  a\\\\b\\\nc  \n  a\\\\b\\  \n")
      assert(result == ExecResult(1, "<a\\bc>\n<  a\\\\b\\  >\n<x\ty>\n", ""))

  inEveryShell("FR-30: a line of input is a text, and becomes a number only through parseNum"): shell =>
    val script = posix:
      val total = define("total", 0)
      whileRead("line"): line =>
        val n = define("n", parseNum(line) orDefault 0)
        total := total + n
      sh(show(total))
    assert(ShRunner.runScript(script, shell, stdin = "1\nn[$(echo RAN >&2)]\ntotal\n2\n") == printed(List(3)))

  inEveryShell("FR-16: a subshell keeps its changes to itself, and a group does not"): shell =>
    val script = posix:
      val v = define("v", "outer")
      subshell() { v := "inner"; sh(show(v)) }
      sh(show(v))
      group()(v := "group")
      sh(show(v))
    assert(ShRunner.runScript(script, shell) == printed(List("inner", "outer", "group")))

  inEveryShell("FR-16: waitFor sees the failure of every job"): shell =>
    def script(first: Int, second: Int) = posix:
      val a = background("a", cmd("sh", "-c", s"exit $first"))
      val b = background("b", cmd("sh", "-c", s"exit $second"))
      waitFor(a, b)
      sh(show("after"))
    assert(runAll(shell, Run(script(0, 0)), Run(script(3, 0)), Run(script(0, 4)))
      == List(printed(List("after")), ExecResult(3, "", ""), ExecResult(4, "", "")))

  inEveryShell("FR-12: shift and setArgs"): shell =>
    val script = posix:
      shift(2)
      sh(show(arg[Str](1), argCount))
      shift(define("n", 1))
      setArgs(allArgs, "-e", "a  b", "*")
      sh(show(allArgs))
      setArgs()
      sh(show(argCount))
      shift(1)
      sh(show("after"))
    val result = ShRunner.runScript(script, shell, List("1", "2", " three ", "", "-n"))
    assert(
      result.exitCode != 0 && result.stdout == printed(List(" three ", 3, "", "-n", "-e", "a  b", "*", 0)).stdout,
      result
    )

  inEveryShell("FR-14: exportVar and unsetEnv change what a command sees"): shell =>
    val see    = cmd("sh", "-c", "printf '<%s>\\n' \"${MINE-none}\" \"${GIVEN-none}\"")
    val script = posix:
      val mine = define("MINE", "it's *")
      sh(see)
      exportVar(mine)
      envVar[Str]("GIVEN") := " new\n"
      sh(see)
      mine := "later"
      unsetEnv(envVar[Str]("GIVEN"))
      sh(see)
      envVar[Str]("GIVEN") := "back"
      exportVar(envVar[Str]("GIVEN"))
      sh(see)
    assert(ShRunner.runScript(script, shell, env = Map("GIVEN" -> "old"))
      == printed(List("none", "old", "it's *", " new\n", "later", "none", "later", "back")))

  inEveryShell("the goldens for options and a backup do what they say"): shell =>
    val options = ControlFlowGoldens.options
    assert(runAll(shell, Run(options, List("-v", "--verbose", "--", "-x", "a b")), Run(options, List("-v", "-x")))
      == List(ExecResult(0, "first\n-x\na b\nit's\n2\n", ""), ExecResult(2, "", "unknown option -x\n")))
    // BusyBox runs its own tar, and never looks for a stub.
    val hasTar = shell.id.startsWith("busybox")
    TempDir("emitsh backup") { dir =>
      Files.writeString(dir.resolve("list"), "one\n\n two \nthree\nfour\n")
      val to     = Files.createDirectory(dir.resolve("to"))
      val result = ShRunner.runScript(
        ControlFlowGoldens.backup,
        shell,
        List(dir.toString),
        Map("BACKUP_DIR" -> to.toString, "KEEP" -> "3"),
        stubs = if hasTar then Map.empty else Map("tar" -> "")
      )
      assert(result.stdout == s"keeping 3 in $to\n1 one\n2  two \n3 files\n" && result.exitCode == 0, result)
      if !hasTar then
        assert(result.stubInvocations.map(_.args) == List(List("-cf", s"$to/${dir.getFileName}.tar", ".")))
    }

object ControlFlowSuite:
  type Body = Builder[Posix2017, Capability] ?=> Unit

  def posix(body: Body) = Target.Posix2017.script(body)

  def show(args: WordArg*): Command[Str] = printf("<%s>\n", args*)

  def fails: Body = sh(cmd("sh", "-c", "exit 7"))

  /** One run of a script. */
  final case class Run(
      script: Script[?, ?],
      args: List[String] = Nil,
      env: Map[String, String] = Map.empty,
      stdin: String = "",
      config: CompileConfig = CompileConfig.default
  )

  /** Runs them all, each in an empty folder. One script starts them, because starting a command in a container takes longer than
    * running it.
    */
  def runAll(shell: Shell, runs: Run*): List[ExecResult] = TempDir("emitsh all") { dir =>
    def quoted(text: String) = s"'${text.replace("'", "'\\''")}'"
    val starts =
      for (run, i) <- runs.zipWithIndex yield
        Files.createDirectory(dir.resolve(s"$i"))
        Files.writeString(dir.resolve(s"$i.sh"), HostAssert.assertCompiles(run.script, run.config))
        Files.writeString(dir.resolve(s"$i.in"), run.stdin)
        val env = run.env.map((name, value) => s"$name=${quoted(value)} ").mkString
        s"(cd $i && $env${shell.program.mkString(" ")} ../$i.sh ${run.args.map(quoted).mkString(" ")} <../$i.in >../$i.out 2>../$i.err; echo $$? >../$i.status)\n"
    val all = Files.writeString(dir.resolve("all"), starts.mkString)
    assert(ShRunner.runFile(all.toString, shell, dir) == ExecResult(0, "", ""))
    def read(i: Int, kind: String) = Files.readString(dir.resolve(s"$i.$kind"))
    runs.indices.map(i => ExecResult(read(i, "status").trim.toInt, read(i, "out"), read(i, "err"))).toList
  }

  /** Statements, and the values that they must print. */
  final class Case(val expected: List[Any], val write: () => Builder[Posix2017, Capability] ?=> Unit)

  import ExecutionScripts.{ascii, values}

  def expansions: List[Case] =
    val v     = envVar[Str]("V")
    val unset = envVar[Str]("UNSET")
    for (text, i) <- values.zipWithIndex yield
      val word    = values((i + 1) % values.size)
      val value   = values(values.size - 1 - i)
      val used    = if value.isEmpty then text else value
      val isAscii = text.forall(_ < 128)
      new Case(
        List(
          text,
          text,
          "",
          used,
          value,
          if value.isEmpty then "" else text,
          s"$text+${if value.isEmpty then word else value}",
          word,
          s"$word."
        )
          ++ List(word, word, text, text) ++ (if isAscii then List(text.length, text.length + 1) else Nil),
        () =>
          v := value
          sh(show(unset.orDefault(text), unset.orDefaultUnset(text), unset.alt(text), v.orDefault(text),
            v.orDefaultUnset(text), v.alt(text)))
          sh(show(str"${unset.orDefault(text)}+${v.orDefault(word)}", unset.orDefault(unset.orDefaultUnset(word))))
          sh(show(capture(printf("%s.", unset.orDefault(word))).unsafeInline))
          v := str"$text$word"
          sh(show(
            v.stripPrefix(lit(text)),
            v.stripLongestPrefix(lit(text)),
            v.stripSuffix(lit(word)),
            v.stripLongestSuffix(lit(word))
          ))
          if isAscii then
            v := text
            sh(show(v.length, v.length + 1)),
      )

  /** Bash looks for `{a,b}` before it looks at `${...}`. */
  def braces: List[Case] =
    val unset = envVar[Str]("UNSET")
    val b     = "{a,b}{1..3}"
    List(new Case(
      List(b, s"$b$b", s"x$b", s"{,$b}", "{a,b}", s"$b,$b}"),
      () =>
        sh(show(
          unset.orDefault(unset.orDefault(b)),
          str"$b${unset.orDefault(b)}",
          unset.orDefault(str"x${unset.orDefaultUnset(unset.orDefault(b))}"),
          unset.orDefault(str"{,${unset.orDefault(b)}}"),
          str"${unset.orDefault("{")}a,b}",
          unset.orDefault(str"${unset.orDefault(b)},${capture(printf("%s", unset.orDefault(b))).unsafeInline}}"),
        ))
    ))

  def patterns: List[Case] =
    def strips(text: String, pattern: String, expected: String*) = new Case(
      expected.toList,
      () => {
        val v = envVar[Str]("V")
        v := text
        val p = glob(pattern)
        sh(show(v.stripPrefix(p), v.stripLongestPrefix(p), v.stripSuffix(p), v.stripLongestSuffix(p)))
      }
    )
    val table = List(
      strips("a.b.c", "*.", "b.c", "c", "a.b.c", "a.b.c"),
      strips("a.b.c", ".*", "a.b.c", "a.b.c", "a.b", "a"),
      strips("abc", "", "abc", "abc", "abc", "abc"),
      strips("abc", "?", "bc", "bc", "ab", "ab"),
      strips("abc", "*", "abc", "", "abc", ""),
      strips("a1b2", "[a-c]", "1b2", "1b2", "a1b2", "a1b2"),
      strips("12ab34", "[[:digit:]_-]", "2ab34", "2ab34", "12ab3", "12ab3"),
      strips("ab12", "[![:digit:]]", "b12", "b12", "ab12", "ab12"),
      strips("a b  c", "* ", "b  c", "c", "a b  c", "a b  c"),
    )
    val texts =
      ascii.filterNot("*?[".contains(_)).map(c => strips(s"${c}a$c", s"$c", s"a$c", s"a$c", s"${c}a", s"${c}a"))
    val sets =
      ascii.filterNot("!^".contains(_)).map(c => strips(s"${c}q$c", s"[$c]", s"q$c", s"q$c", s"${c}q", s"${c}q"))
    val others = ascii.filter(_ != 'q').map(c => strips(s"q$c", s"[!$c]", s"$c", s"$c", s"q$c", s"q$c"))
    // A caret or an exclamation mark that is not the first member.
    val late = List('!', '^', '-', ']').map(c =>
      strips(s"${c}q", if c == ']' then "[]a]" else s"[a$c]", "q", "q", s"${c}q", s"${c}q")
    )
    table ::: texts ::: sets ::: others ::: late

  def branches: List[Case] =
    def check(text: String, pattern: Pattern, matches: Boolean) = new Case(
      List(if matches then "yes" else "no"),
      () => {
        val v = envVar[Str]("V")
        v := text
        matchOn(v)(caseOf(pattern, lit("never"))(sh(show("yes"))), caseOf(glob("*"))(sh(show("no"))))
      }
    )
    val texts = "esac" :: values
    texts.flatMap(t => List(check(t, lit(t), true), check(s"${t}x", lit(t), false)))
      ::: texts.zip(texts.tail).map((a, b) => check(a, lit(b), false))
      // BusyBox takes some characters with quotes in a set for a backslash as well.
      ::: ascii.filterNot("!^\\".contains(_)).flatMap(c =>
        List(check(s"$c", glob(s"[$c]"), true), check("\\", glob(s"[$c]"), false))
      )
      ::: List(
        check("-x", glob("-?*"), true),
        check("-", glob("-?*"), false),
        check("two\nlines", glob("two*"), true),
        check("", glob("?"), false),
        check("file.txt", glob("*.txt"), true),
        check("filextxt", glob("*.txt"), false),
        check("a b", glob("a b"), true),
        check("esac", glob("esac"), true),
      )

  private def answers(expected: List[Boolean], conditions: => List[Cond]): Case =
    new Case(
      expected.map(if _ then "yes" else "no"),
      () => conditions.foreach(c => when(c)(sh(show("yes"))).otherwise(sh(show("no"))))
    )

  def comparisons: List[Case] =
    val texts = List("-a", "-o", "=", "!=", "-eq", "-f", "-z") ::: values
    val v     = envVar[Str]("V")
    for (text, i) <- texts.zipWithIndex yield
      val other = texts((i + 1) % texts.size)
      val asked = answers(
        List(true, false, false, true, text.isEmpty, text.nonEmpty, text.isEmpty),
        List(v === text, v === other, v !== text, v !== other, isEmpty(v), nonEmpty(v), isEmpty(text)),
      )
      new Case(asked.expected, () => { v := text; asked.write() })

  def numbers: List[Case] = List(new Case(
    for a <- List(-10, 0, 9); b <- List(-10, 0, 9); holds <- List(a == b, a != b, a < b, a <= b, a > b, a >= b)
    yield if holds then "yes yes" else "no no",
    () =>
      val n = define("n", 0)
      for a <- List(-10, 0, 9); b <- List(-10, 0, 9) do
        n := a
        val left = List(n === b, n !== b, n < b, n <= b, n > b, n >= b)
        n := a
        val m = envVar[Str]("M")
        for (x, i) <- left.zipWithIndex do
          when(x)(m := "yes").otherwise(m := "no")
          val e       = n + 0
          val flipped = List(
            a === (e - a + b),
            a !== (e - a + b),
            a < (e - a + b),
            a <= (e - a + b),
            a > (e - a + b),
            a >= (e - a + b)
          )
          when(flipped(i))(sh(show(str"$m yes"))).otherwise(sh(show(str"$m no"))),
  ))

  def truthTable: List[Case] =
    val bits = List(true, false)
    def test(b: Boolean): Cond = if b then nonEmpty("x") else succeeds(falseCmd)
    for
      x    <- bits; y        <- bits; z    <- bits; firstAnd <- bits; secondAnd <- bits; onTheLeft <- bits
      notX <- bits; notInner <- bits; nots <- List(0, 1, 2)
    yield
      def cond(a: Cond, b: Cond, isAnd: Boolean)       = if isAnd then a && b else a || b
      def bool(a: Boolean, b: Boolean, isAnd: Boolean) = if isAnd then a && b else a || b
      val cx               = if notX then !test(x) else test(x)
      val bx               = x != notX
      val (innerC, innerB) = if onTheLeft then (cond(cx, test(y), firstAnd), bool(bx, y, firstAnd))
      else (cond(test(y), test(z), secondAnd), bool(y, z, secondAnd))
      val (ic, ib) = if notInner then (!innerC, !innerB) else (innerC, innerB)
      val (c, b)   = if onTheLeft then (cond(ic, test(z), secondAnd), bool(ib, z, secondAnd))
      else (cond(cx, ic, firstAnd), bool(bx, ib, firstAnd))
      answers(List(if nots == 1 then !b else b), List(nots match { case 0 => c; case 1 => !c; case _ => !(!c) }))

  /** Every way to leave loops: how many of them, and whether for good. */
  val jumps: List[(Int, Boolean)] = for levels <- List(1, 2, 3); isBreak <- List(true, false) yield (levels, isBreak)

  private object Jump extends RuntimeException

  /** What three loops of two turns print if the first turn of all three jumps. */
  def jumped(levels: Int, isBreak: Boolean): List[String] =
    val out = List.newBuilder[String]
    def twice(depth: Int)(body: Int => Unit): Unit =
      var n = 0
      while n < 2 do
        n += 1
        try body(n)
        catch case Jump if depth == 4 - levels => if isBreak then n = 2
    twice(1): a =>
      twice(2): b =>
        twice(3): c =>
          out += s"$a$b$c"
          if a == 1 && b == 1 && c == 1 then throw Jump
        out += "end of c"
      out += "end of b"
    out.result()
