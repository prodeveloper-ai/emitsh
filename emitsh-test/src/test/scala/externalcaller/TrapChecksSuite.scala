package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.HostAssert

/** What the compiler of scripts refuses about traps, temporary folders and capabilities, each with an accepted twin. */
class TrapChecksSuite extends AnyFunSuite:
  import ErrorCode.*

  private val P  = Target.Posix2017
  private val mk = P.withCaps(Caps.mktemp)
  private type Body = Builder[Posix2017, Mktemp] ?=> Unit
  private type Fn0  = ShFn[Posix2017, Mktemp, Unit, Str]

  private def script(body: Body): Script[Posix2017, Mktemp] = mk.script(body)

  private def check(unit: CompilationUnit[?, ?], context: String, codes: ErrorCode*)(says: String*): Unit =
    val errors = HostAssert.assertFailsWith(unit, codes*)
    assert(errors.forall(e => e.hint.nonEmpty && e.context == context), errors)
    for text <- says do assert(errors.exists(e => s"${e.message} ${e.hint}".contains(text)), s"no \"$text\" in $errors")

  private def refused(body: Body, codes: ErrorCode*)(says: String*): Unit =
    check(script(body), "script:main", codes*)(says*)
  private def accepted(body: Body): String = HostAssert.assertCompiles(script(body))

  private def f(body: Body): Fn0 = mk.shFn0[Str]("f")(body)
  private def g(body: Body): Fn0 = mk.shFn0[Str]("g")(body)
  private val yes = succeeds(trueCmd)
  private def temp: Body = { mktempDir("a"); () }

  test("FR-28: a prefix that could leave the folder, or be read as something else, is refused at once"):
    for bad <- List("", "a/b", "../a", "a b", "a\nb", "$HOME", "`id`", "*", "a'b", "é", "a\"") do
      val said = intercept[IllegalArgumentException](script { mktempDir(bad); () }).getMessage
      assert(said.contains("mktempDir takes the start of a name") && said.contains("TMPDIR"), bad)
    for good <- List("a", "-rf", ".", "..", "a.b-c_1", "9") do accepted { mktempDir(good); () }

  test("ES014: two folders of one name are refused, and the error says what to do"):
    refused(
      { mktempDir("a"); mktempDir("a"); () },
      DuplicateLocalVar
    )("mktempDir makes the variable \"tmp_a\"", "prefix of its own")
    refused({ mktempDir("a-b"); mktempDir("a.b"); () }, DuplicateLocalVar)("tmp_a_b")
    refused({ define("tmp_a", 1); mktempDir("a"); () }, DuplicateLocalVar)()
    accepted { mktempDir("a"); mktempDir("b"); () }

  test("ES004: a trap belongs to no loop and no function"):
    refused(
      loopWhile(yes)(onTrap(Signal.INT)(breakLoop())),
      InvalidControlFlow
    )("it stands in a trap", "set a variable")
    refused(loopWhile(yes)(onTrap(Signal.INT)(when(yes)(continueLoop()))), InvalidControlFlow)("it stands in a trap")
    refused(onTrap(Signal.INT)(returnCode(1)), InvalidControlFlow)("returnCode stands in a trap", "Write exit")
    check(script(sh(f(onTrap(Signal.INT)(returnCode(1)))())), "fn:f", InvalidControlFlow)("returnCode stands in a trap")
    accepted(onTrap(Signal.INT)(loopWhile(yes)(breakLoop())))
    accepted(sh(f { onTrap(Signal.INT)(exit(1)); returnCode(1) }()))

  test("ES003: nothing runs after exit in a trap, and the script goes on after the trap"):
    refused(onTrap(Signal.INT) { exit(1); sh(trueCmd) }, UnreachableStmt)("after exit")
    accepted { onTrap(Signal.INT)(exit(1)); sh(trueCmd) }

  test("SR-9: a status in a trap is checked"):
    refused(onTrap(Signal.INT)(exit(List(256).head)), InvalidExitCode)()
    accepted(onTrap(Signal.INT)(exit(List(255).head)))

  test("ES007: a trap does not use the arguments, which are those of whatever is running"):
    refused(onTrap(Signal.EXIT)(sh(echo(arg[Str](1)))), CrossScopeVarLeak)("a trap uses $1", "define before the trap")
    refused(onTrap(Signal.EXIT)(sh(echo(argCount))), CrossScopeVarLeak)("a trap uses $#")
    refused(onTrap(Signal.EXIT)(sh(cmd("a", allArgs))), CrossScopeVarLeak)("a trap uses $@")
    accepted { val a = define("a", arg[Str](1)); onTrap(Signal.EXIT)(sh(echo(a, shellPid, scriptPath))) }

  test("ES004: a trap does not move the arguments"):
    refused(onTrap(Signal.INT)(shift(1)), InvalidControlFlow)("shift in a trap")
    refused(onTrap(Signal.INT)(setArgs("a")), InvalidControlFlow)("setArgs in a trap")
    refused(onTrap(Signal.INT)(sh(cmd("shift"))), InvalidControlFlow)("shift")
    accepted { onTrap(Signal.INT)(exit(1)); shift(1) }

  test("ES022: a trap does not calculate with a number while its text is not checked yet"):
    refused(
      {
        val n = define("n", 1)
        onTrap(Signal.INT)(sh(echo(n + 1)))
        n := parseNum(arg[Str](1)) orElse exit(1)
      },
      UncheckedNumRead
    )("the trap reads \"n\"", "variable of its own")
    refused(
      loopWhile(yes) {
        val n = define("n", parseNum(arg[Str](1)) orElse exit(1))
        onTrap(Signal.INT)(sh(echo(n + 1)))
      },
      UncheckedNumRead
    )()
    val again = f {
      val n = define("n", parseNum(envVar[Str]("X")) orElse returnCode(1))
      onTrap(Signal.INT)(sh(echo(n + 1)))
    }
    check(script { sh(again()); sh(again()) }, "fn:f", UncheckedNumRead)()
    accepted {
      val n = define("n", parseNum(arg[Str](1)) orElse exit(1))
      onTrap(Signal.INT)(sh(echo(n + 1)))
      val m = define("m", parseNum(arg[Str](2)) orElse exit(1))
      n := m
    }

  test("ES005: a trap that goes on does not call a function that it may be in the middle of"):
    val own  = P.shFn0[Str]("own") { val x = define("x", 1); sh(echo(x)) }
    val via  = P.shFn0[Str]("via")(sh(own()))
    val none = P.shFn0[Str]("none")(sh(echo("x")))
    val last = P.shFn0[Str]("last") { val x = define("x", 1); sh(echo(x)); exit(1) }
    refused(onTrap(Signal.TERM)(sh(own())), RecursivePosixLocals)("a trap calls \"own\" and the script goes on", "exit")
    refused(onTrap(Signal.TERM)(sh(via())), RecursivePosixLocals)()
    refused(onTrap(Signal.TERM) { sh(own()); when(yes)(exit(1)) }, RecursivePosixLocals)()
    refused(sh(cmd("trap", own.name, "TERM")), RecursivePosixLocals)()
    refused(onTrap(Signal.TERM) { sh(own()); exit(shellPid / unsafeNonZero(argCountOf)) }, RecursivePosixLocals)()
    accepted(onTrap(Signal.TERM) { sh(own()); exit(1) })
    accepted(onTrap(Signal.TERM)(sh(none())))
    accepted(onTrap(Signal.EXIT)(sh(own())))
    accepted(sh(cmd("trap", own.name, "EXIT")))
    accepted(sh(cmd("trap", last.name, "TERM")))

  private def argCountOf(using Builder[Posix2017, Capability]) = define("zero", 0)

  test("ES009: one trap for each signal"):
    refused(
      { onTrap(Signal.INT)(exit(1)); onTrap(Signal.INT)(exit(2)) },
      TrapConflict
    )("onTrap sets a trap for INT", "Write one onTrap")
    refused({ onTrap(Signal.INT)(exit(1)); onTrap(Signal.TERM, Signal.INT)(exit(2)) }, TrapConflict)("for INT")
    refused({ onTrap(Signal.INT)(exit(1)); subshell()(onTrap(Signal.INT)(exit(2))) }, TrapConflict)()
    for name <- List("INT", "SIGINT", "int", "2") do
      refused({ onTrap(Signal.INT)(exit(1)); sh(cmd("trap", "exit", name)) }, TrapConflict)("cmd(\"trap\", ...)")
      refused({ onTrap(Signal.INT)(exit(1)); sh(cmd("command", "trap", "exit", name)) }, TrapConflict)()
      refused({ onTrap(Signal.INT)(exit(1)); sh(cmd("trap", "--", "exit", name)) }, TrapConflict)()
    refused(
      { onTrap(Signal.INT)(exit(1)); sh(cmd("trap", "exit", envVar[Str]("X"))) },
      TrapConflict
    )("only the running script")
    refused({ onTrap(Signal.INT)(exit(1)); sh(cmd("trap", allArgs)) }, TrapConflict)()
    val sets = f(onTrap(Signal.INT)(exit(1)))
    check(script { onTrap(Signal.INT)(exit(1)); sh(sets()) }, "fn:f", TrapConflict)()
    accepted { onTrap(Signal.INT)(exit(1)); onTrap(Signal.TERM)(exit(2)); resetTrap(Signal.INT) }
    accepted { onTrap(Signal.INT)(exit(1)); sh(cmd("trap", "-", "INT")); sh(cmd("trap")); sh(cmd("trap", "-p")) }
    accepted { onTrap(Signal.INT)(exit(1)); sh(cmd("trap", "exit", "TERM")); sh(cmd("echo", "trap", "x", "INT")) }

  test("ES009: a temporary folder has the traps for EXIT, HUP, INT and TERM for itself"):
    for signal <- List(Signal.EXIT, Signal.HUP, Signal.INT, Signal.TERM) do
      refused(
        { temp; onTrap(signal)(exit(1)) },
        TrapConflict
      )(s"onTrap changes the trap for $signal", "into that folder")
      refused({ onTrap(signal)(exit(1)); temp }, TrapConflict)()
      refused({ temp; resetTrap(signal) }, TrapConflict)(s"resetTrap changes the trap for $signal")
      refused({ temp; sh(cmd("trap", "-", signal.toString)) }, TrapConflict)()
      refused({ temp; sh(cmd("trap", signal.number.toString)) }, TrapConflict)()
      refused({ temp; sh(cmd("trap", "echo mine", s"0${signal.number}")) }, TrapConflict)(s"for $signal")
      refused({ temp; sh(cmd("command", "trap", "", signal.toString)) }, TrapConflict)()
    refused({ temp; sh(cmd("trap", "", envVar[Str]("X"))) }, TrapConflict)()
    check(script { temp; sh(f(onTrap(Signal.INT)(exit(1)))()) }, "fn:f", TrapConflict)()
    check(script { sh(f(temp)()); onTrap(Signal.INT)(exit(1)) }, "script:main", TrapConflict)()
    accepted { temp; onTrap(Signal.QUIT)(exit(1)); resetTrap(Signal.QUIT); sh(cmd("trap")) }

  test("ES009: a library sets no traps and makes no temporary folder"):
    val library = List[Body](onTrap(Signal.INT)(exit(1)), resetTrap(Signal.INT), temp, sh(cmd("trap", "exit", "INT")))
    for body <- library do
      check(mk.library(f(body)), "fn:f", TrapConflict)("of the shell script that reads this library", "as an argument")
      check(mk.library(g(sh(f(body)()))), "fn:f", TrapConflict)()
    HostAssert.assertCompiles(mk.library(f(sh(cmd("trap")))))

  test("ES012: mktemp without a trap for EXIT is refused, until the author switches the audit off"):
    val off     = CompileConfig(suppressedAudits = Set(AuditRule.TempDirWithoutCleanup))
    val leaving = List[AndOr[?]](
      cmd("mktemp"),
      cmd("command", "mktemp", "-d"),
      cmd("builtin", "mktemp"),
      cmd("/bin/mktemp"),
      cmd("ls") | cmd("mktemp")
    )
    for command <- leaving do
      refused(sh(command), TempDirWithoutCleanup)("mktemp makes a file or a folder", "mktempDir", "suppressedAudits")
      HostAssert.assertCompiles(script(sh(command)), off)
      check(script(sh(f(sh(command))())), "fn:f", TempDirWithoutCleanup)()
      accepted { onTrap(Signal.EXIT)(sh(trueCmd)); sh(command) }
      accepted { sh(cmd("trap", ":", "0")); sh(command) }
      accepted { temp; sh(command) }
    refused({ define("x", capture(cmd("mktemp"))); () }, TempDirWithoutCleanup)()
    refused({ onTrap(Signal.INT)(exit(1)); sh(cmd("mktemp")) }, TempDirWithoutCleanup)()
    refused({ resetTrap(Signal.EXIT); sh(cmd("mktemp")) }, TempDirWithoutCleanup)()
    refused(onTrap(Signal.INT) { sh(cmd("mktemp")); exit(1) }, TempDirWithoutCleanup)()
    accepted(sh(cmd("echo", "mktemp")))

  test("ES012: only a trap for EXIT that does something, in the shell that needs it, removes what mktemp makes"):
    refused({ sh(cmd("trap", "", "EXIT")); sh(cmd("mktemp")) }, TempDirWithoutCleanup)("every end")
    refused({ onTrap(Signal.EXIT)(()); sh(cmd("mktemp")) }, TempDirWithoutCleanup)()
    refused({ subshell()(onTrap(Signal.EXIT)(sh(trueCmd))); sh(cmd("mktemp")) }, TempDirWithoutCleanup)()
    val sets  = f(onTrap(Signal.EXIT)(sh(trueCmd)))
    val makes = g(sh(cmd("mktemp")))
    refused({ subshell()(sh(sets())); sh(cmd("mktemp")) }, TempDirWithoutCleanup)()
    check(script { subshell() { sh(sets()); sh(makes()) }; sh(makes()) }, "fn:g", TempDirWithoutCleanup)()
    check(script(sh(cmd("ls") | makes())), "fn:g", TempDirWithoutCleanup)()
    accepted(subshell() { onTrap(Signal.EXIT)(sh(trueCmd)); sh(cmd("mktemp")) })
    accepted(subshell() { sh(sets()); sh(makes()) })
    accepted { sh(sets()); define("x", capture(makes())); () }
    accepted { sh(sets()); subshell()(sh(cmd("mktemp"))) }

  test("ES012: the hint names what removes the folder in every shell"):
    val errors = HostAssert.assertFailsWith(script(sh(cmd("mktemp"))), TempDirWithoutCleanup)
    HostAssert.assertHint(
      errors,
      TempDirWithoutCleanup,
      "in dash and BusyBox, INT, TERM and HUP need a trap with exit as well"
    )

  test("ES009: a trap that goes on is refused beside what a signal interrupts"):
    val own    = P.shFn0[Str]("own")(sh(echo("x")))
    val ending = P.shFn0[Str]("ending")(exit(1))
    val waits  = List[(String, Body)](
      "waits for a job" -> { val j = background("j", trueCmd); waitFor(j) },
      "waits for a job" -> sh(cmd("wait")),
      "waits for a job" -> { sh(f { val j = background("j", trueCmd); waitFor(j) }()) },
      "reads lines"     -> { defineRead("line"); () },
      "reads lines"     -> whileRead("line")(l => sh(echo(l))),
      "reads lines"     -> sh(cmd("command", "read", "-r", "answer")),
    )
    for (what, wait) <- waits do
      refused(
        { onTrap(Signal.TERM)(sh(trueCmd)); wait },
        TrapConflict
      )("goes on after its trap for TERM", what, "with exit")
      refused({ onTrap(Signal.TERM)(()); wait }, TrapConflict)()
      refused({ onTrap(Signal.EXIT, Signal.HUP)(sh(trueCmd)); wait }, TrapConflict)("for HUP")
      refused({ sh(cmd("trap", own.name, "TERM")); wait }, TrapConflict)()
      accepted { onTrap(Signal.TERM)(exit(1)); wait }
      accepted { onTrap(Signal.EXIT)(sh(trueCmd)); wait }
      accepted { sh(cmd("trap", ending.name, "TERM")); wait }
      accepted { sh(cmd("trap", "", "TERM")); wait }
    accepted { onTrap(Signal.TERM)(sh(trueCmd)); define("x", capture(cmd("cat"))); () }

  test("AR-8: a script that makes PATH readonly has no cleanup that could set it"):
    def makes(lock: Command[?]) = script { mktempDir("a"); sh(lock) }
    for lock <- List(cmd("readonly", "PATH"), cmd("readonly", "PATH=/bin"), cmd("command", "readonly", "PATH")) do
      check(makes(lock), "script:main", TrapConflict)("makes PATH readonly", "find rm at the end")
      HostAssert.assertCompiles(script(sh(lock)))
    def inBash(lock: Command[?]) = Target.Bash32.withCaps(Caps.mktemp).script { mktempDir("a"); sh(lock) }
    for lock <- List(cmd("declare", "-r", "PATH"), cmd("typeset", "-xr", "PATH=/bin")) do
      check(inBash(lock), "script:main", TrapConflict)("makes PATH readonly")
    HostAssert.assertCompiles(inBash(cmd("declare", "-x", "PATH=/bin")))
    HostAssert.assertCompiles(makes(cmd("readonly", "other")))
    HostAssert.assertCompiles(makes(cmd("export", "PATH=/bin")))

  test("CR-5: emitCommandGuard is refused where the script changes PATH, and does without what it cannot judge"):
    val guard   = CompileConfig(emitCommandGuard = true)
    val here    = envVar[Str]("PATH")
    val inFn    = P.shFn0[Str]("f")(here := "/bin")
    val changes = List[Body](
      { define("PATH", "/bin"); () },
      here := "/bin",
      unsetEnv(here),
      sh(cmd(":", here.assignDefault("/bin"))),
      sh(cmd("export", "PATH=/bin")),
      sh(cmd("read", "-r", "PATH")),
      sh(inFn()),
    )
    for change <- changes do
      val errors = HostAssert.assertFailsWith(script { change; sh(cmd("tool")) }, guard, TargetBoundaryViolation)
      assert(errors.head.context == "config:emitCommandGuard" && errors.head.hint.contains("commandCheck"))
      accepted { change; sh(cmd("tool")) }
    val unjudged = List[AndOr[?]](
      cmd("time", "ls"),
      cmd("select"),
      cmd("coproc"),
      cmd("command", "-p", "tool"),
      cmd("tool").withEnv("PATH", "/x"),
      cmd("exec"),
      cmd("exec", "./tool"),
      cmd("command", "-v", "tool"),
    )
    for command <- unjudged do
      assert(
        !HostAssert.assertCompiles(script(sh(command)), guard).contains("needs the command"),
        command.getClass.toString
      )
    assert(HostAssert.assertCompiles(
      script { sh(cmd("exec", "-a", "x", "tool")) },
      guard
    ).contains("'needs the command tool'"))

  test("ES012: exec does not take the place of a shell that has a folder to remove"):
    val off = CompileConfig(suppressedAudits = Set(AuditRule.TempDirWithoutCleanup))
    refused({ temp; sh(cmd("exec", "ls")) }, TempDirWithoutCleanup)("exec puts another program")
    check(script { temp; sh(f(sh(cmd("exec", "ls")))()) }, "fn:f", TempDirWithoutCleanup)()
    HostAssert.assertCompiles(script { temp; sh(cmd("exec", "ls")) }, off)
    accepted(sh(cmd("exec", "ls")))
    accepted { temp; subshell()(sh(cmd("exec", "ls"))) }

  test("ES015: a folder is made once, and no configuration changes that"):
    val off   = CompileConfig(suppressedAudits = AuditRule.values.toSet)
    val loops = List[Body](
      loopWhile(yes)(temp),
      loopUntil(yes)(temp),
      forEach("i", "a", "b")(_ => temp),
      forEachFile("f", path("/"), glob("*"))(_ => temp),
      loopWhile(yes)(when(yes)(temp)),
      whileRead("line")(_ => temp),
      onTrap(Signal.QUIT)(temp),
    )
    for body <- loops do
      refused(body, RepeatedPosixTempDir)("mktempDir(\"a\") stands in a loop", "names inside it")
      HostAssert.assertFailsWith(script(body), off, RepeatedPosixTempDir)
    val made = f(temp)
    check(
      script { sh(made()); sh(made()) },
      "fn:f",
      RepeatedPosixTempDir
    )("the function \"f\", which can be called more than once")
    check(script(loopWhile(yes)(sh(made()))), "fn:f", RepeatedPosixTempDir)()
    check(script { sh(g(sh(made()))()); sh(made()) }, "fn:f", RepeatedPosixTempDir)()
    val twice = g(sh(made()))
    check(script { sh(twice()); sh(twice()) }, "fn:f", RepeatedPosixTempDir)()
    check(script(sh(cmd("eval", made.name))), "fn:f", RepeatedPosixTempDir)()
    lazy val again: Fn0 = f { temp; when(yes)(sh(again())) }
    check(script(sh(again())), "fn:f", RecursivePosixLocals, RepeatedPosixTempDir)()
    accepted { temp; loopWhile(yes)(sh(trueCmd)); sh(twice2()) }
    accepted(when(yes)(temp))

  private val inner  = f { mktempDir("b"); () }
  private val twice2 = g(sh(inner()))

  test("ES016: a folder is made by the script itself, not by a copy of the shell"):
    val made   = f(temp)
    val copies = List[Body](
      subshell()(sh(made())),
      sh(made() | cmd("cat")),
      sh(cmd("ls") | made()),
      { define("x", capture(made())); () },
      { background("j", made()); () },
      sh(echo(capture(made()).unsafeInline)),
      sh(g(subshell()(sh(made())))()),
      subshell()(sh(g(sh(made()))())),
    )
    for body <- copies do
      check(script(body), "fn:f", SubshellTempDir)(
        "runs in a subshell, a capture, a pipe or a background job",
        "as an argument"
      )
    // Also where the script calls the function by itself before.
    val calls = g(sh(made()))
    check(script { sh(calls()); subshell()(sh(calls())) }, "fn:f", RepeatedPosixTempDir, SubshellTempDir)()
    refused(subshell()(temp), SubshellTempDir)()
    refused(group()(subshell()(when(yes)(temp))), SubshellTempDir)()
    refused(define("x", capture(pwd()) orElse subshell()(temp)): Unit, SubshellTempDir)()
    accepted(define("x", capture(pwd()) orElse temp): Unit)
    accepted(group()(sh(made() && trueCmd)))

  test("CR-2: all of these are reported at once"):
    HostAssert.assertFailsWith(
      script { loopWhile(yes)(subshell()(temp)); onTrap(Signal.INT)(returnCode(1)); resetTrap(Signal.EXIT) },
      InvalidControlFlow,
      TrapConflict,
      TrapConflict,
      RepeatedPosixTempDir,
      SubshellTempDir,
    )

  test("ES019: names that emitsh keeps for itself are safe from commands that set variables"):
    for command <-
        List(cmd("read", "-r", "_emitsh_tmp_1"), cmd("unset", "_emitsh_tmp_1"), cmd("export", "_emitsh_tmp_1=/"))
    do
      val errors = EmitSh.compile(script { temp; sh(command) }).left.map(_.toList).swap.getOrElse(Nil)
      assert(errors.exists(_.message.contains("_emitsh_tmp_1")), errors)

  test("FR-15: a variable that only a trap reads stays, also where unused ones go"):
    val shell = HostAssert.assertCompiles(
      script { val lock = define("lock", "x"); onTrap(Signal.EXIT)(sh(echo(lock))) },
      CompileConfig(failOnUnusedPureVars = true),
    )
    assert(shell.contains("lock=x\n"), shell)
    val unused = script(onTrap(Signal.INT) { define("gone", "x"); exit(1) })
    assert(!HostAssert.assertCompiles(unused).contains("gone"))

  test("FR-15: a function that only a trap calls is in the script"):
    val shell = accepted(onTrap(Signal.EXIT)(sh(f(sh(g(sh(echo("deep")))()))())))
    assert(shell.contains("f() {") && shell.contains("g() {"), shell)

  test("CR-5: a program whose name starts with a dash is looked for by that name"):
    val shell = HostAssert.assertCompiles(script(sh(cmd("-odd"))), CompileConfig(emitCommandGuard = true))
    assert(shell.contains("command -v -- -odd >/dev/null 2>&1 || _emitsh_missing 'needs the command -odd'\n"), shell)

  test("AR-8: a script that every way leaves with exit gets no line after them"):
    def marks(end: Body) =
      accepted { val tmp = mktempDir("a"); sh(echo(tmp, arg[Str](1))); end }.contains("\n_emitsh_ended=$?\n")
    val branch: Body = when(yes)(exit(1)).otherwise(group()(exit(2)))
    for end <- List[Body](exit(0), branch, matchOn(arg[Str](1))(caseOf(glob("a*"))(exit(1)), caseOf(glob("*"))(branch)))
    do assert(!marks(end))
    for end <- List[Body](sh(trueCmd), when(yes)(exit(1)), matchOn(arg[Str](1))(caseOf(glob("a*"))(exit(1)))) do
      assert(marks(end))

  test("AR-8: a value that may not be set is noticed inside an expansion too"):
    def marks(word: Expr[Str]) = accepted { val tmp = mktempDir("a"); sh(echo(tmp, word)) }.contains("_emitsh_ended")
    val value = envVar[Str]("GIVEN")
    assert(marks(value) && marks(value.stripSuffix(glob("*.a"))) && !marks(value.orDefault("x")))

  test("CR-5, FR-29: a library gets no checks at the start, and a script gets none unasked"):
    val guards = CompileConfig(emitCommandGuard = true, emitCapabilityGuard = true)
    assert(!HostAssert.assertCompiles(mk.library(f(sh(cmd("git")))), guards).contains("missing"))
    assert(!accepted(sh(cmd("git"))).contains("missing"))

  test("AR-4: a trap in a function reads the variable of the function"):
    val shell = accepted(sh(f { val lock = define("lock", "x"); onTrap(Signal.EXIT)(sh(cmd("rm", lock))) }()))
    assert(shell.contains("trap 'rm \"$_f_lock\"' EXIT\n"), shell)

  test("FR-15: a function that a trap can call names the status it returns, and others do not"):
    val steps: Body = { sh(cmd("a")); sh(cmd("b")) }
    for body <- List[Body](sh(cmd("trap", f(steps).name, "EXIT")), onTrap(Signal.EXIT)(sh(f(steps)()))) do
      assert(accepted(body).contains("  a || return \"$?\"\n  b\n"))
    assert(accepted(sh(f(steps)())).contains("  a || return\n  b\n"))

  test("ES023: a pipe in a trap of a function prints into the capture of the function"):
    def prints(action: Body) = mk.shFn0[Str]("p")(onTrap(Signal.EXIT)(action))
    refused({ define("x", capture(prints(sh(cmd("a") | cmd("b")))()) orElse exit(9)); () }, HiddenPipeFailure)()
    accepted { define("x", capture(prints(sh(cmd("a")))()) orElse exit(9)); () }

  test("SR-3, ES006: a check at the start uses no variable of another script, and no name of a function"):
    trait Tool extends Capability
    val guard  = CompileConfig(emitCapabilityGuard = true)
    val deploy = P.shFn0[Str]("deploy")(sh(trueCmd))
    var foreign = Option.empty[Var[Str]]
    val _ = P.script { foreign = Some(define("x", "a")) }
    def unit(check: AndOr[?]) =
      P.withCaps(ext.declareCapability[Tool]("tool", Some(check))).script(sh(deploy()))
    val leak = HostAssert.assertFailsWith(unit(cmd("test", foreign.get)), guard, CrossScopeVarLeak)
    assert(leak.head.context == "capability:tool")
    HostAssert.assertFailsWith(unit(cmd("deploy")), guard, HygieneCollision)
    HostAssert.assertCompiles(unit(cmd("command", "deploy")), guard)

  test("PR-2: a check at the start is checked like the script"):
    trait Tool extends Capability
    val guard = CompileConfig(emitCapabilityGuard = true)
    val bash  = Target.Bash32.shFn0[Str]("probe")(sh(trueCmd))
    var check = Option.empty[AndOr[?]]
    val _     = Target.Bash32.script { check = Some(bash()) }
    val unit  = P.withCaps(ext.declareCapability[Tool]("tool", check)).script(sh(trueCmd))
    val found = HostAssert.assertFailsWith(unit, guard, TargetBoundaryViolation)
    assert(found.head.context == "fn:probe")
    HostAssert.assertCompiles(unit)
    val args = P.withCaps(ext.declareCapability[Tool]("tool", Some(cmd("exit", "300")))).script(sh(trueCmd))
    HostAssert.assertCompiles(args)
end TrapChecksSuite
