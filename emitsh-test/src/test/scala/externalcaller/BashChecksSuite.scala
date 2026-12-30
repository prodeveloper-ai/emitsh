package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.bash32.*
import emitsh.test.HostAssert

/** What the compiler refuses in scripts for Bash, each with an accepted twin that differs in the offending part only. */
class BashChecksSuite extends AnyFunSuite:
  import BashChecksSuite.*
  import BashSuite.{Body, bash, show}
  import ErrorCode.*

  private def check(unit: CompilationUnit[?, ?], context: String, codes: ErrorCode*)(says: String*): Unit =
    val errors = HostAssert.assertFailsWith(unit, codes*)
    assert(errors.forall(e => e.hint.nonEmpty && e.context == context), errors)
    for text <- says do assert(errors.exists(e => s"${e.message} ${e.hint}".contains(text)), s"no \"$text\" in $errors")

  private def refused(body: Body, codes: ErrorCode*)(says: String*): Unit =
    check(bash(body), "script:main", codes*)(says*)

  private def accepted(body: Body): String = HostAssert.assertCompiles(bash(body))

  private def thrown(body: Body)(says: String*): Unit =
    val message = intercept[RuntimeException](bash(body)).getMessage
    for text <- says do assert(message.contains(text), message)

  private def fn(body: Body) = B.shFn0[Str]("f")(body)

  private val outside = envVar[Str]("OUTSIDE")
  private val yes     = succeeds(trueCmd)

  test("ES007: every place of Bash is checked for variables that have no value there"):
    var kept: Option[(Var[Num], ArrayVar[Str])] = None
    def keep(using Builder[Bash32, Capability]): Unit = kept = Some((define("count", 1), defineArray("list", "a")))
    val _ = accepted(keep)
    for (place, use) <- uses do
      withClue(place):
        val used = if readsNoNumber(place) then Set("list") else Set("count", "list")
        def leaks(unit: CompilationUnit[?, ?]) =
          val errors = EmitSh.compile(unit).left.toOption.toList.flatMap(_.toList)
          assert(errors.forall(_.code == CrossScopeVarLeak), errors)
          for name <- used do assert(errors.exists(_.message.contains(s"\"$name\"")), errors)
        leaks(bash(use(kept.get._1, kept.get._2)))
        leaks(bash { keep; sh(fn(use(kept.get._1, kept.get._2))()) })
        leaks(bash { when(yes)(keep); use(kept.get._1, kept.get._2) })
        accepted { keep; use(kept.get._1, kept.get._2) }

  test("FR-15, CR-4: what only a place of Bash reads stays in the script"):
    for (place, use) <- uses do
      val shell = accepted { val n = define("count", 1); val list = defineArray("list", "a"); use(n, list) }
      assert(
        shell.linesIterator.contains("count=1") == !readsNoNumber(place) && shell.contains("list=(a)"),
        (place, shell)
      )

  test("FR-15: a function that only a place of Bash calls is in the script"):
    val f = B.shFn0[Str]("helper")(sh(echo("x")))
    for (place, use) <- words do assert(accepted(use(capture(f()).unsafeInline)).contains("helper() {"), place)

  test("FR-15: a function that was made twice is one function, whatever it holds"):
    for (place, use) <- uses do
      def made = fn { val n = define("count", 1); val list = defineArray("list", "a"); use(n, list) }
      withClue(place)(assert(accepted { sh(made()); sh(made()) }.split("\nf\\(\\) \\{\n", -1).length == 2))

  test("CR-4: a name in a text keeps its variable, also in ansiC"):
    assert(accepted { define("kept", 1); sh(echo(ansiC("a\\tkept"))) }.contains("kept=1"))
    assert(!accepted { define("kept", 1); sh(echo(ansiC("a\\tother"))) }.contains("kept=1"))

  test("CR-4: what nothing uses goes, for each function on its own"):
    val a = B.shFn0[Str]("a") { val x = define("x", 1); sh(echo(x)) }
    val b = B.shFn0[Str]("b") { define("x", 2); sh(trueCmd) }
    for script <- List[Body]({ sh(a()); sh(b()) }, { sh(b()); sh(a()) }) do
      val shell = accepted(script)
      assert(shell.contains("x=1") && !shell.contains("x=2"), shell)

  test("ES014: an array and a variable cannot have one name, nor two arrays"):
    refused({ define("x", 1); defineArray("x", "a") }, DuplicateLocalVar)("\"x\" is defined twice")
    refused({ defineArray("x", "a"); define("x", 1) }, DuplicateLocalVar)("\"x\" is defined twice")
    refused({ defineArray("x", "a"); defineArray[Str]("x") }, DuplicateLocalVar)()
    refused({ defineArray("x", "a"); forEach("x", 1)(_ => ()) }, DuplicateLocalVar)()
    accepted { define("x", 1); defineArray("y", "a") }

  test("AR-4: a function of Bash can use the names of others, and each is local"):
    val one = B.shFn0[Str]("one") { val x = define("x", 1); sh(echo(x)) }
    val two = B.shFn0[Str]("two") { val x = defineArray("x", "a"); sh(show(x.all)); sh(one()) }
    accepted { val x = define("x", 5); sh(one()); sh(two()); sh(echo(x)) }

  test("ES006: a function does not find the local variable of the one that calls it"):
    val reads = B.shFn0[Str]("reads")(sh(echo(envVar[Str]("name"))))
    val calls = B.shFn0[Str]("calls") { val n = define("name", "local"); sh(echo(n)); sh(reads()) }
    check(bash(sh(calls())), "fn:reads", HygieneCollision)("name", "\"calls\"")
    val other = B.shFn0[Str]("other") { val n = define("other", "local"); sh(echo(n)); sh(reads()) }
    accepted(sh(other()))
    // The script itself is outside of every function.
    val alone = B.shFn0[Str]("alone") { val n = define("name", "local"); sh(echo(n)) }
    accepted { sh(alone()); sh(echo(envVar[Str]("name"))) }

  test("ES006: a trap does not find the local variable of the function that it interrupts"):
    val f = B.shFn0[Str]("f") { val state = define("state", "local"); sh(echo(state)) }
    for signal <- List(Signal.EXIT, Signal.TERM) do
      refused(
        { val state = define("state", 1); onTrap(signal)(sh(echo(state))); sh(f()) },
        HygieneCollision
      )("a trap uses \"state\"", "inside \"f\"", "another name")
      refused(
        { val state = define("state", 1); onTrap(signal)(state := 2); sh(f()); sh(echo(state)) },
        HygieneCollision
      )()
      refused({ val state = defineArray("state", 1); onTrap(signal)(sh(echo(state(0)))); sh(f()) }, HygieneCollision)()
      accepted { val other = define("other", 1); onTrap(signal)(sh(echo(other))); sh(f()) }
    // Also a function that the trap calls runs inside the one that it interrupts.
    val asks = B.shFn0[Str]("asks")(sh(echo(envVar[Str]("state"))))
    check(bash { onTrap(Signal.TERM)(sh(asks())); sh(f()) }, "fn:asks", HygieneCollision)("\"state\"")
    val takes = B.shFn0[Str]("takes") {
      val n = define("count", 1); val list = defineArray("list", "a"); sh(show(n, list.all))
    }
    val changes: List[(String, Use)] = List("update" -> ((_, a) => a(0) = "x"), "append" -> ((_, a) => a.append("x")))
    for (place, use) <- uses ::: changes do
      withClue(place):
        val unit = bash {
          val n = define("count", 1); val list = defineArray("list", "a")
          onTrap(Signal.TERM)(use(n, list)); sh(takes())
        }
        val errors = EmitSh.compile(unit).left.toOption.toList.flatMap(_.toList)
        assert(errors.nonEmpty && errors.forall(_.code == HygieneCollision), errors)
        assert(
          errors.exists(_.message.contains("\"list\"")) &&
            (readsNoNumber(place) || changes.exists(_._1 == place) ||
              errors.exists(_.message.contains("\"count\""))),
          errors
        )

  test("ES006: a variable that is passed on to programs is not hidden by a local one"):
    val f = B.shFn0[Str]("f") { val mode = define("mode", "local"); sh(echo(mode)) }
    refused({ val m = define("mode", "a"); exportVar(m); sh(f()) }, HygieneCollision)("exportVar", "\"f\"")
    refused({ exportVar(envVar[Str]("mode")); sh(f()) }, HygieneCollision)("exportVar", "\"f\"")
    accepted { exportVar(envVar[Str]("other")); sh(f()) }
    accepted { val m = define("other", "a"); exportVar(m); sh(f()) }

  test("ES006: a local variable has no name that the shell or other programs give a meaning"):
    val programs = capture(cmd("getconf", "PATH"))
    for (name, body) <- List[(String, Body)](
        "PATH"       -> { define("PATH", programs); () },
        "HOME"       -> { define("HOME", programs); () },
        "LC_ALL"     -> { define("LC_ALL", "C"); () },
        "http_proxy" -> { define("http_proxy", "x"); () },
        "LANG"       -> forEach("LANG", "C")(_ => ()),
        "FLAGS"      -> { defineArray("FLAGS", "x"); () },
        "IFS"        -> { defineReadNul("IFS"); () },
      )
    do
      check(bash(sh(fn(body)())), "fn:f", HygieneCollision)(s"\"$name\" would be local to this function", "withEnv(")
      accepted(body)
    accepted(sh(fn { val p = define("path", programs); sh(cmd("a").withEnv("PATH", p)) }()))

  test("PR-3: a plain command that Bash 3.2 does not have is refused"):
    for
      (says, call) <- List[(String, Command[Str])](
        "declare -A"  -> cmd("declare", "-A", "x"),
        "declare -A"  -> cmd("builtin", "declare", "-xA", "x"),
        "typeset -n"  -> cmd("typeset", "-n", "x=y"),
        "local -l"    -> cmd("local", "-l", "x"),
        "readonly -A" -> cmd("readonly", "-A", "x"),
        "mapfile"     -> cmd("mapfile", "x"),
        "readarray"   -> cmd("command", "readarray", "-t", "x"),
        "test -v"     -> cmd("test", "-v", "x"),
        "wait -n"     -> cmd("wait", "-n"),
        "wait -p"     -> cmd("wait", "-p", "x"),
      )
    do refused(sh(call), TargetBoundaryViolation)(s"$says is written for bash-3.2+", "defineArray")
    for call <- List(
        cmd("declare", "-x", "x"),
        cmd("local", "-a", "x"),
        cmd("set", "-o", "pipefail"),
        cmd("shopt", "-s", "nullglob"),
        cmd("let", "x=1"),
      )
    do accepted(sh(call))

  test("SR-10: a spread of an array can hold an option, and a number of the script is not declared again"):
    refused({ val a = defineArray("a", outside); sh(cmd("test", a.all)) }, UncheckedNumRead)("could turn out to be -v")
    refused(
      { val a = defineArray("a", outside); sh(cmd("printf", a.all)) },
      UncheckedNumRead
    )("could turn out to be -v")
    accepted { val a = defineArray("a", outside); sh(cmd("printf", "%s", a.all)); sh(cmd("test", "-n", a(0))) }
    refused(
      { val k = define("k", ""); sh(cmd("declare", "-i", "k")); k := outside; sh(echo(k)) },
      UncheckedNumRead
    )("declare -i calculates", "parseNum")
    refused(
      { val a = defineArray("a", ""); sh(cmd("declare", "-ai", "a")); a.append(outside) },
      UncheckedNumRead
    )()

  test("ES006: shell code in a trap does not find the local variable of the function that it interrupts"):
    val f = B.shFn0[Str]("f") { val state = define("state", "local"); sh(echo(state)) }
    def trap(action: Body): Body = { onTrap(Signal.EXIT)(action); sh(f()) }
    val codes = List(
      "echo $state", "echo \"a ${state:-b}\"", "echo ${#state}", "state=1", "state[1]=a", "read -r state",
      "unset state",
      "for state in a; do :; done", "echo $((state + 1))", "echo $(echo \"$state\")", "echo `echo $state`",
      "cat <<E\n$state\nE",
    )
    for code <- codes; action <- List[Body](unsafeRawSh(code), sh(cmd("eval", code))) do
      withClue(code)(refused(trap(action), HygieneCollision)("a trap uses \"state\"", "inside \"f\""))
    refused(trap(sh(echo(unsafeRawExpr[Str]("\"$state\"")))), HygieneCollision)("a trap uses \"state\"")
    // A word is not the variable, and neither is what the shell does not expand.
    for code <- List(
        "echo state", "echo 'a $state'", "awk '{ print $state }' f", "echo \"\\$state\"", "echo $states ${a_state}",
        "state",
        "cat <<'E'\n$state\nE", "state=1 env",
      )
    do
      withClue(code):
        accepted(trap(unsafeRawSh(code)))
        accepted(trap(sh(cmd("eval", code))))
    accepted { unsafeRawSh("echo $state"); sh(f()) }
    accepted(trap(sh(cmd("echo", "$state"))))

  test("ES007: a trap that a function of Bash sets does not use its local variables"):
    def setting(action: (Var[Num], ArrayVar[Num]) => Body) = fn:
      val n    = define("n", 1)
      val list = defineArray("list", 1)
      sh(echo(n, list(0)))
      onTrap(Signal.EXIT)(action(n, list))
    val actions = List[(Var[Num], ArrayVar[Num]) => Body](
      (n, _) => sh(echo(n)),
      (n, _) => sh(echo(n + 1)),
      (n, _) => n := 2,
      (_, a) => sh(echo(a(0))),
      (_, a) => sh(echo(a.length)),
      (_, a) => sh(show(a.all)),
      (_, a) => a.append(1),
      (_, a) => a(0) = 1,
      (n, _) => exportVar(n),
      (_, _) => { define("m", 1); () },
      (_, _) => unsafeRawSh("echo \"$n\""),
      (_, _) => unsafeRawSh("list=(2)"),
      (_, _) => sh(echo(unsafeRawExpr[Str]("\"$n\""))),
      (_, _) => sh(cmd("eval", "echo $n")),
      (_, _) => sh(cmd("command", "eval", "echo", "$n")),
    )
    for (action, i) <- actions.zipWithIndex do
      withClue(i)(check(
        bash(sh(setting(action)())),
        "fn:f",
        CrossScopeVarLeak
      )("a trap in a function", "in the script itself"))
    accepted(sh(setting((_, _) => sh(echo("end")))()))
    accepted(sh(setting((_, _) => { exportVar(envVar[Str]("OTHER")); unsafeRawSh("echo \"$other\"") })()))
    accepted { val n = define("n", 1); onTrap(Signal.EXIT) { exportVar(n); unsafeRawSh("echo \"$n\"") } }
    accepted { val n = define("n", 1); onTrap(Signal.EXIT)(sh(echo(n))) }

  test("ES005: only a function whose variables are those of the script cannot call itself"):
    lazy val again: ShFn[Bash32, Capability, Unit, Str] = B.shFn0[Str]("again") {
      val x = define("x", 1); when(x > 1)(sh(again()))
    }
    accepted(sh(again()))
    lazy val posix: ShFn[Posix2017, Capability, Unit, Str] = Target.Posix2017.shFn0[Str]("posix") {
      val x = define("x", 1); when(x > 1)(sh(posix()))
    }
    check(bash(sh(posix())), "fn:posix", RecursivePosixLocals)("Target.Bash32")

  test("ES011: a function of Bash does not lose the status of the command before its call"):
    def loop: Body = forEach("i", 1, 2) { i =>
      val s = defineLastStatus("s"); sh(echo(i, s))
    }
    def called(body: Body): Body =
      val f = fn(body)
      sh(cmd("a") || f())
    val inner = Target.Bash32.shFn0[Str]("inner") { val s = defineLastStatus("s"); sh(echo(s)) }
    for body <- List[Body](
        loop,
        { val first = defineLastStatus("first"); sh(echo(first)); loop },
        { sh(inner()); loop },
      )
    do
      check(
        bash(called(body)),
        "fn:f",
        SplitLocalViolation
      )("its loop over \"i\" starts with a status", "before the loop")
    accepted(called { sh(cmd("b")); loop })
    accepted(called { val s = defineLastStatus("s"); forEach("i", 1, 2)(i => sh(echo(i, s))) })
    // A loop over files starts each round with a look at the file, so its body cannot see a status from before.
    accepted(called {
      val first = defineLastStatus("first")
      forEachFile("f", path("/"), glob("*")) { f =>
        val s = defineLastStatus("s"); sh(echo(f, first, s))
      }
    })
    accepted(loop)

  test("ES011: a declaration that gives a value does not hide a failure"):
    val value = str"x=${capture(pwd()).unsafeInline}"
    for name <- List("local", "declare", "typeset", "export", "readonly") do
      refused(sh(cmd(name, value)), SplitLocalViolation)(s"$name gets a value with a capture", "define first")
      refused(sh(cmd("command", name, value)), SplitLocalViolation)()
      accepted(sh(cmd(name, str"x=$outside")))
    check(bash(sh(fn(sh(cmd("local", "-r", value)))())), "fn:f", SplitLocalViolation)()
    accepted(sh(cmd("printf", "%s", value)))
    // What emitsh writes itself is split.
    val shell = accepted(sh(fn { val x = define("x", capture(pwd())); sh(echo(x)) }()))
    assert(shell.contains("  local x\n  x=$(pwd -P) || return\n"), shell)

  test("ES010: a script that spreads an array does not change IFS"):
    val spread: Body = { val a = defineArray("a", "x"); sh(show(a.all)) }
    refused(
      { define("IFS", ""); spread },
      TargetBoundaryViolation
    )("changes IFS", "Bash 3.2 to 4.3", "withEnv(\"IFS\", ...)")
    refused({ envVar[Str]("IFS") := ","; spread }, TargetBoundaryViolation)()
    refused({ sh(cmd("read", "-r", "IFS")); spread }, TargetBoundaryViolation)()
    check(
      bash { sh(fn { val i = define("IFS", ""); sh(echo(i)) }()); spread },
      "fn:f",
      TargetBoundaryViolation,
      HygieneCollision
    )()
    accepted { define("IFS", ""); val a = defineArray("a", "x"); sh(show(a(0), a.length)) }
    accepted { sh(cmd("a").withEnv("IFS", "")); spread }
    // The spread can be the one in a function.
    val inFn = fn(spread)
    refused({ envVar[Str]("IFS") := ","; sh(inFn()) }, TargetBoundaryViolation)("elements of \"a\"")
    accepted { envVar[Str]("OTHER") := ","; sh(inFn()) }

  test("a loop that opens a here-string or a process substitution again at every turn is refused"):
    def loop(read: Var[Str] => Builder[Bash32, Capability] ?=> Pipeline[?]): Body =
      val l = define("l", ""); loopWhile(succeeds(read(l)))(())
    thrown(loop(l => readLine(l).hereString("a")))("again at every turn")
    thrown(loop(l => readLine(l).stdinFromProcess(echo("a"))))("again at every turn")
    accepted { val l = define("l", ""); loopWhile(succeeds(readLine(l)), hereString("a"))(()) }
    accepted { val l = define("l", ""); loopWhile(succeeds(readLine(l)), procSubIn(echo("a")))(()) }

  test("FR-6: a command with a variable of its own gets no process substitution, whose commands would have it too"):
    for add <- List[Command[Str] => Builder[Bash32, Capability] ?=> Pipeline[?]](
        _.stdinFromProcess(echo("a")),
        _.stdoutToProcess(cmd("b") || trueCmd),
      )
    do
      thrown(sh(add(cmd("a").withEnv("V", "x"))))("sets V for itself", "a process substitution", "group(")
      accepted(sh(add(cmd("a"))))

  test("ES023: unsafeLastStatus turns pipefail off, and a function that counts on it is refused there"):
    val pipe  = cmd("a") | cmd("b")
    val asks  = fn { val x = define("x", capture(pipe) orElse returnCode(3)); sh(echo(x)) }
    val takes = fn { val x = define("x", capture(pipe).unsafeLastStatus); sh(echo(x)) }
    val reads = fn(whileRead("l", procSubIn(pipe || cmd("touch", "failed")))(l => sh(echo(l))))
    val gives = fn(sh(cmd("a").stdoutToProcess(pipe || cmd("touch", "failed"))))
    for f <- List(asks, reads, gives) do
      check(bash { define("y", capture(f()).unsafeLastStatus); () }, "script:main", HiddenPipeFailure)(
        "the function \"f\", which unsafeLastStatus calls"
      )
      accepted { define("y", capture(f())); () }
    accepted { define("y", capture(takes()).unsafeLastStatus); () }
    // Who reads a library can have set pipefail, and a script without it needs no more.
    assert(HostAssert.assertCompiles(B.library(takes)).contains("x=$(set +o pipefail; a | b)"))
    val noPipefail = CompileConfig(protectiveOptions = ProtectiveOptions(pipefail = Some(false)))
    val plain      = HostAssert.assertCompiles(bash { define("y", capture(pipe).unsafeLastStatus); () }, noPipefail)
    assert(plain.contains("y=$(a | b)"), plain)
    assert(HostAssert.assertCompiles(B.library(takes), noPipefail).contains("x=$(set +o pipefail; a | b)"))
    assert(accepted { define("y", capture(cmd("a")).unsafeLastStatus); () }.contains("y=$(a)"))

  test("ES016, ES017: a process substitution is a copy of the script"):
    def reads(use: Var[Str] => Body): Body = { val l = define("l", ""); use(l) }
    refused(
      reads(l => sh(cmd("cat").stdinFromProcess(readLine(l) || trueCmd))),
      ReadInPipeline
    )("a process substitution")
    refused(reads(l => sh(cmd("cat").stdoutToProcess(readLine(l) || trueCmd))), ReadInPipeline)()
    accepted(reads(l => sh(readLine(l).stdinFromProcess(echo("a") || trueCmd))))
    val makes = B.withCaps(Caps.mktemp).shFn0[Str]("makes") { val d = mktempDir("a"); sh(echo(d)) }
    def script(body: Builder[Bash32, Mktemp] ?=> Unit) = B.withCaps(Caps.mktemp).script(body)
    check(
      script(sh(cmd("cat").stdinFromProcess(makes() || trueCmd))),
      "fn:makes",
      SubshellTempDir
    )("process substitution")
    check(script(sh(cmd("cat").stdoutToProcess(makes() || trueCmd))), "fn:makes", SubshellTempDir)()
    HostAssert.assertCompiles(script(sh(makes())))

  test("ES012: a trap that a process substitution sets removes nothing for the script"):
    val sets = B.shFn0[Str]("sets") { onTrap(Signal.EXIT)(sh(echo("end"))); sh(echo("x")) }
    val ways = List[Body](
      sh(cmd("cat").stdinFromProcess(sets() || trueCmd)),
      sh(cmd("cat").stdoutToProcess(sets() || trueCmd)),
    )
    for way <- ways do refused({ way; sh(cmd("mktemp")) }, TempDirWithoutCleanup)()
    accepted { sh(sets()); sh(cmd("mktemp")) }

  test("ES015: folders can be made again and again in Bash, but not by a trap"):
    val mk = B.withCaps(Caps.mktemp)
    val f  = mk.shFn0[Silent]("f") { val d = mktempDir("a"); sh(cmd("touch", d / "x")) }
    HostAssert.assertCompiles(mk.script {
      sh(f()); forEach("i", 1, 2) { _ => sh(f()); val d = mktempDir("b"); sh(cd(d)) }
    })
    check(mk.script(onTrap(Signal.QUIT)(sh(f()))), "fn:f", RepeatedPosixTempDir)("in a trap", "before the trap")
    check(mk.script(onTrap(Signal.QUIT) { mktempDir("a"); () }), "script:main", RepeatedPosixTempDir)("in a trap")

  test("ES023: commands of a process substitution that can fail say what happens then"):
    val find = cmd("find", ".")
    def in(commands: AndOr[?]): List[Body] = List(
      whileRead("l", procSubIn(commands))(l => sh(echo(l))),
      group(procSubIn(3, commands))(sh(cmd("a"))),
      sh(cmd("cat").stdinFromProcess(commands)),
      sh(cmd("tee").stdoutToProcess(commands)),
      group(procSubOut(commands))(sh(cmd("a"))),
    )
    for (body, i) <- in(find).zipWithIndex do
      withClue(i)(refused(body, HiddenPipeFailure)("nothing sees the status of `find .`", "|| trueCmd", "touch"))
    for commands <- List(find && trueCmd, trueCmd && find, find | cmd("sort"), (find || trueCmd) && find) do
      refused(in(commands).head, HiddenPipeFailure)()
    for commands <- List(
        find || trueCmd,
        find || cmd("touch", "failed"),
        find || cmd("handler"),
        find | cmd("sort") || trueCmd,
        echo("a")
      )
    do
      in(commands).foreach(accepted(_))

  test("ES023: commands of a process substitution do not end before their handler runs"):
    val sign    = cmd("touch", "failed")
    val leaves  = B.shFn0[Str]("leaves")(exit(3))
    val calls   = B.shFn0[Str]("calls")(sh(leaves()))
    val returns = B.shFn0[Str]("returns")(returnCode(3))
    def reading(commands: AndOr[?]): Body = whileRead("l", procSubIn(commands))(l => sh(echo(l)))
    val ending: List[Builder[Bash32, Capability] ?=> AndOr[?]] = List(
      cmd("find", arg[Path](1)) || sign,
      cmd("find", outside) || sign,
      echo(outside),
      cmd("find") || cmd("touch", outside),
      cmd("find", outside.orFail("no")) || sign,
      cmd("find", bashSource0) || sign,
      { val a = defineArray("a", "x"); cmd("find", a(0)) || sign },
      leaves() || sign,
      calls() || sign,
      cmd("exec", "find") || sign,
      cmd("command", "exit", "3") || sign,
    )
    for (commands, i) <- ending.zipWithIndex do
      withClue(i)(refused(reading(commands), HiddenPipeFailure)("can end before what || says is run", "returnCode"))
    accepted { val from = define("from", arg[Path](1)); reading(cmd("find", from) || sign) }
    accepted(reading(cmd("find", outside.orDefault(".")) || sign))
    accepted(reading(returns() || sign))
    accepted(reading(cmd("find", outside) || trueCmd))

  test("ES023: without pipefail, a pipe in a process substitution hides its first failure from the handler"):
    val noPipefail = CompileConfig(protectiveOptions = ProtectiveOptions(pipefail = Some(false)))
    def script(handler: Command[?]) =
      bash(whileRead("l", procSubIn(cmd("a") | cmd("b") || handler))(l => sh(echo(l))))
    val errors = HostAssert.assertFailsWith(script(cmd("touch", "failed")), noPipefail, HiddenPipeFailure)
    assert(errors.head.message.contains("`a | b`"), errors)
    HostAssert.assertFailsWith(script(cmd("handler")), noPipefail, HiddenPipeFailure)
    HostAssert.assertCompiles(script(cmd("touch", "failed")))
    HostAssert.assertCompiles(script(trueCmd), noPipefail)
    // An element that is not there ends the first command of the pipe, and no one would know.
    def printed(read: ArrayVar[Str] => Builder[Bash32, Capability] ?=> Arg) = bash {
      val a = defineArray("a", "x"); val got = define("got", capture(echo(read(a)) | cmd("sort"))); sh(echo(got))
    }
    HostAssert.assertFailsWith(printed(_(5)), noPipefail, HiddenPipeFailure)
    HostAssert.assertCompiles(printed(_.length), noPipefail)
    // What a condition prints through a process substitution comes out where the function prints.
    def asks(last: Builder[Bash32, Capability] ?=> Pipeline[?]) = bash {
      val f = fn(when(succeeds(cmd("a") | last))(sh(echo("yes"))))
      sh(echo(define("got", capture(f()))))
    }
    val quiet = cmd("b").redirectStdout(path("/dev/null"))
    HostAssert.assertCompiles(asks(quiet), noPipefail)
    HostAssert.assertFailsWith(asks(quiet.stdoutToProcess(cmd("c") || trueCmd)), noPipefail, HiddenPipeFailure)

  test("ES018: a here-string and a process substitution have a file descriptor that every shell can redirect"):
    for fd <- List(3, 9, 10, -1) do
      val ways = List[Body](
        group(hereString(fd, "x"))(sh(trueCmd)),
        group(procSubIn(fd, echo("x")))(sh(trueCmd)),
        group(procSubOut(fd, cmd("x") || trueCmd))(sh(trueCmd)),
      )
      for way <- ways do if fd == 3 || fd == 9 then accepted(way) else refused(way, InvalidRedirectFd)(s"$fd is no")

  test("AR-8: an unset value in a process substitution does not end the script, which needs no note of its end"):
    def notes(way: Body) = HostAssert.assertCompiles(B.withCaps(Caps.mktemp).script {
      val d = mktempDir("a"); sh(cmd("touch", d / "x")); way
    }).contains("_emitsh_ended")
    assert(!notes(sh(cmd("cat").stdinFromProcess(echo(outside) || trueCmd))))
    assert(!notes(sh(cmd("cat").stdoutToProcess(cmd("tee", outside) || trueCmd))))
    assert(notes(sh(echo(outside))))
    assert(notes { val a = defineArray("a", "x"); sh(echo(a(5))) })

  test("SR-10: an index and a text element are refused where Bash would do something else"):
    thrown { val a = defineArray("a", "x"); sh(echo(a(-1))) }("has no element -1", "a.length - 1")
    thrown { val a = defineArray("a", "x"); a(-2) = "y" }("has no element -2")
    thrown { defineArray("a", "x\u0001"); () }("U+0001", "Give the text to a variable")
    thrown { defineArray("a", ansiC("\\177")); () }("U+007F")
    thrown { val a = defineArray[Str]("a"); a.append(str"$outside\u007f") }("U+007F")
    accepted { val x = define("x", "x\u0001"); val a = defineArray("a", x); a(0) = "\u0001"; sh(echo(a(0))) }

  test("SR-10: a builtin does not change an array, nor a number of a function, behind the back of emitsh"):
    refused(
      { val a = defineArray("a", 1); sh(cmd("read", "-ra", "a")); sh(echo(a(0) + 1)) },
      DuplicateLocalVar
    )("read would change")
    refused(
      { val a = defineArray("a", 1); sh(cmd("mapfile", "-t", "a")); sh(echo(a(0) + 1)) },
      TargetBoundaryViolation,
      DuplicateLocalVar
    )()
    refused({ val a = defineArray("a", 1); sh(cmd("unset", "a[0]")); sh(echo(a(0))) }, DuplicateLocalVar)()
    check(
      bash(sh(fn { val n = define("n", 1); sh(cmd("getopts", "a", "n")); sh(echo(n + 1)) }())),
      "fn:f",
      DuplicateLocalVar
    )("getopts would change")
    accepted { val a = defineArray("a", 1); sh(cmd("read", "-ra", "b")); sh(echo(a(0) + 1)) }

  test("every place where Bash holds commands or words is looked into by the other checks"):
    val zero = List(0).head
    for (place, use) <- words do
      withClue(place):
        refused(use(str"${argCount / zero}"), DivisionByZero)()
        refused({ val l = define("l", ""); use(capture(readLine(l)).unsafeInline) }, ReadInPipeline)()
        accepted { val l = define("l", ""); sh(readLine(l)); use(l) }
end BashChecksSuite

object BashChecksSuite:
  import BashSuite.{Body, show}

  private val B = Target.Bash32

  /** Every place of Bash that can hold a word. */
  val words: List[(String, Expr[Str] => Body)] = List(
    "an element"          -> (w => { defineArray("a", w); () }),
    "append"              -> (w => { val a = defineArray[Str]("a"); a.append(w) }),
    "update"              -> (w => { val a = defineArray[Str]("a"); a(0) = w }),
    "matchesGlob"         -> (w => when(w.matchesGlob(glob("a")))(())),
    "matchesRegex"        -> (w => when(w.matchesRegex(envVar[Str]("RE")))(())),
    "a here-string"       -> (w => sh(cmd("cat").hereString(w))),
    "hereString of group" -> (w => group(hereString(w))(sh(cmd("cat")))),
    "procSubIn"           -> (w => sh(cmd("cat").stdinFromProcess(echo(w) || trueCmd))),
    "procSubOut"          -> (w => sh(cmd("cat").stdoutToProcess(cmd("b", w) || trueCmd))),
  )

  type Use = (Var[Num], ArrayVar[Str]) => Body
  private def place(name: String)(use: Use): (String, Use) = name -> use

  /** Every place of Bash that can hold a variable. */
  val uses: List[(String, Use)] =
    words.map((name, use) => place(name)((n, a) => { sh(show(a.length)); use(n) })) ::: List(
      place("an index")((n, a) => sh(echo(a(n)))),
      place("an index of update")((n, a) => a(n) = "x"),
      place("a spread")((_, a) => sh(show(a.all))),
      place("a spread in a loop")((_, a) => forEach("i", a.all)(_ => ())),
      place("a length")((_, a) => sh(echo(a.length + 1))),
      place("the regex")((n, a) => { sh(echo(a(0))); when(BashSuite.word("x").matchesRegex(n))(()) }),
    )

  private val noNumber = Set("a spread", "a spread in a loop", "a length")
  def readsNoNumber(place: String) = noNumber(place)
end BashChecksSuite
