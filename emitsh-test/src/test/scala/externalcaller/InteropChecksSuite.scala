package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.HostAssert

/** What is refused about code that emitsh has not written, each with an accepted twin. */
class InteropChecksSuite extends AnyFunSuite:
  import ControlFlowSuite.{Body, posix}
  import ErrorCode.*

  private val P       = Target.Posix2017
  private val B       = Target.Bash32
  private val mk      = P.withCaps(Caps.mktemp)
  private val outside = arg[Str](1)
  private val lib     = path("./lib.sh")
  private val legacy  = P.externShFn0[Str]("legacy")
  private val yes     = succeeds(trueCmd)

  private def check(unit: CompilationUnit[?, ?], context: String, codes: ErrorCode*)(says: String*): Unit =
    val errors = HostAssert.assertFailsWith(unit, codes*)
    assert(errors.forall(e => e.hint.nonEmpty && e.context == context), errors)
    for text <- says do assert(errors.exists(e => s"${e.message} ${e.hint}".contains(text)), s"no \"$text\" in $errors")

  private def refused(body: Body, codes: ErrorCode*)(says: String*): Unit =
    check(posix(body), "script:main", codes*)(says*)

  private def accepted(body: Body): String = HostAssert.assertCompiles(posix(body))

  private def refusal(code: => Any): String = intercept[IllegalArgumentException](code).getMessage

  // Numbers -------------------------------------------------------------------------------------------------

  /** Everything that runs unknown code in the shell of the script. */
  private val unknown = List[(String, Body)](
    "source"        -> source(lib),
    "unsafeRawSh"   -> unsafeRawSh("legacy_setup"),
    "\"legacy\""    -> sh(legacy()),
    "\"legacy\""    -> sh(trueCmd && legacy()),
    "\"legacy\""    -> sh(legacy().redirectStdout(path("out"))),
    "\"legacy\""    -> when(succeeds(legacy()))(sh(trueCmd)),
    "\"legacy\""    -> group()(sh(legacy())),
    "\"legacy\""    -> loopUntil(succeeds(legacy()))(sh(trueCmd)),
    "\"legacy\""    -> forEach("item", "a")(_ => sh(legacy())),
    "\"legacy\""    -> forEachFile("file", path("/"), glob("*"))(_ => sh(legacy())),
    "unsafeRawExpr" -> forEachFile("file", path("/") / unsafeRawExpr[Str]("${n:=x}"), glob("*"))(_ => ()),
    "\"legacy\""    -> matchOn(outside)(caseOf(glob("*"))(sh(legacy()))),
    "\"legacy\""    -> define("text", capture(pwd()) orElse sh(legacy())),
    "unsafeRawExpr" -> sh(echo(unsafeRawExpr[Str]("${n:=x}"))),
    "\"wraps\""     -> sh(outerWrap()),
    "eval"          -> sh(cmd("eval", outside)),
  )
  private lazy val wraps     = P.shFn0[Str]("wraps")(sh(legacy()))
  private lazy val outerWrap = P.shFn0[Str]("outer_wrap")(sh(wraps()))

  /** The same where it can change nothing of the script. */
  private val apart = List[Body](
    subshell()(source(lib)),
    subshell()(unsafeRawSh("legacy_setup")),
    define("text", capture(legacy())),
    sh(legacy() | cmd("cat")),
    sh(cmd("ls") | legacy()),
    { background("job", legacy()); () },
    sh(echo(unsafeRawExpr[Str]("${n#x}"))),
    sh(echo(unsafeRawExpr[Str]("$(legacy)"))),
    when(succeeds(trueCmd)) { sh(legacy()); exit(1) },
    onTrap(Signal.EXIT)(sh(legacy())),
    { onTrap(Signal.INT) { sh(legacy()); exit(130) } },
  )

  test("SR-10: a number is none any more after code that emitsh has not written"):
    for (what, change) <- unknown do
      withClue(what):
        val uses = List[Var[Num] => Body](
          n => sh(echo(n + 1)),
          n => sh(echo(n)),
          n => when(n > 1)(sh(trueCmd)),
          n => { define("m", n); () },
          n => sh(echo(n.orDefault(1))),
          n => exit(n),
        )
        for use <- uses do
          refused({ val n = define("n", 1); change; use(n) }, UncheckedNumRead)(
            "\"n\" is a number",
            "n := parseNum(n) orElse exit(1)"
          )
        accepted { val n = define("n", 1); change; n := parseNum(n) orElse exit(1); sh(echo(n + 1)) }
        accepted { val n = define("n", 1); change; n := 4; sh(echo(n + 1)) }
        accepted { change; val n = define("n", 1); sh(echo(n + 1)) }
        accepted { val n = define("n", "1"); change; sh(echo(n)) }

  test("SR-10: a number stays one where such code runs in a copy of the shell, or the script ends after it"):
    for (change, i) <- apart.zipWithIndex do
      withClue(i)(accepted { val n = define("n", 1); change; sh(echo(n + 1)) })

  test("SR-10: a loop comes back to a number after what its body did to it"):
    refused(
      { val n = define("n", 1); loopWhile(n < 5) { n := n + 1; sh(legacy()) } },
      UncheckedNumRead,
    )("\"legacy\"")
    refused(
      { val n = define("n", 1); loopWhile(yes) { when(yes) { sh(legacy()); breakLoop() } }; sh(echo(n)) },
      UncheckedNumRead
    )()
    refused(
      { val n = define("n", 1); loopWhile(yes) { sh(echo(n)); when(yes) { sh(legacy()); continueLoop() } } },
      UncheckedNumRead
    )()
    refused(
      {
        val n = define("n", 1)
        loopWhile(yes) { loopWhile(yes) { sh(legacy()); when(yes)(breakLoop(2)) }; n := 0 }
        sh(echo(n))
      },
      UncheckedNumRead
    )()
    // In Bash 3.2 a function can start the next round of the loop that calls it, so the check may not run.
    refused(
      { val n = define("n", 1); loopWhile(n < 5) { sh(legacy()); n := parseNum(n) orElse exit(1); n := n + 1 } },
      UncheckedNumRead
    )("at the start of the body")
    accepted { val n = define("n", 1); loopWhile(n < 5) { subshell()(sh(legacy())); n := n + 1 } }

  test("SR-10: a check that may not have run is none"):
    for change <- List[Var[Num] => Body](
        n => loopWhile(yes)(n := 0),
        n => forEach("i", "a")(_ => n := 0),
        n => forEachFile("f", path("/"), glob("*"))(_ => n := 0),
        n => when(yes)(n := 0),
        n => when(yes)(sh(trueCmd)).otherwise(n := 0),
        n => matchOn(outside)(caseOf(glob("a"))(n := 0)),
        n => subshell()(n := 0),
        _ => { define("text", capture(pwd()) orElse exit(1)); () },
        n => { define("text", capture(pwd()) orElse (n := 0)); () },
        _ => { define("m", parseNum(outside) orElse exit(1)); () },
      )
    do refused({ val n = define("n", 1); sh(legacy()); change(n); sh(echo(n)) }, UncheckedNumRead)()
    accepted { val n = define("n", 1); sh(legacy()); when(yes)(n := 0).otherwise(exit(1)); sh(echo(n)) }

  test("SR-10: the numbers of a function are in doubt as well, and its parameters after a file or raw code"):
    val local = P.shFn0[Str]("f") { val n = define("n", 1); sh(legacy()); sh(echo(n)) }
    check(posix(sh(local())), "fn:f", UncheckedNumRead)("parseNum(n) orElse returnCode(1)")
    val inBash = B.shFn0[Str]("f") { val n = define("n", 1); sh(legacy()); sh(echo(n)) }
    check(B.script(sh(inBash())), "fn:f", UncheckedNumRead)()
    val param = P.shFn1[Num, Str]("f") { n => source(lib); sh(echo(n + 1)) }
    check(posix(sh(param(1))), "fn:f", UncheckedNumRead)("\"$1\" is a number")
    val more = P.shFnVarargs1[Num, Str]("f") { n => sh(legacy()); sh(echo(n + 1)) }
    check(posix(sh(more(1))), "fn:f", UncheckedNumRead)()
    // A function has arguments of its own, so a call moves none of those of its caller.
    val calls = P.shFn1[Num, Str]("f") { n => sh(legacy()); sh(echo(n + 1)) }
    accepted(sh(calls(1)))
    val text = P.shFn1[Str, Str]("f") { file => source(lib); sh(echo(file)) }
    accepted(sh(text("a")))

  test("SR-10: a trap that goes on after such code, or that reads a number beside it, is refused"):
    refused(
      { define("n", 1); onTrap(Signal.INT)(sh(legacy())) },
      UncheckedNumRead
    )("End the trap with exit", "subshell")
    accepted { define("n", 1); onTrap(Signal.INT)(subshell()(sh(legacy()))) }
    // Every way through the trap counts, and Bash goes on after an `exit` that divides by zero.
    def trap(end: Body): Body = { define("n", 1); onTrap(Signal.INT) { sh(legacy()); end } }
    accepted(trap(when(yes)(exit(1)).otherwise(exit(2))))
    accepted(trap(group()(exit(1))))
    refused(trap(when(yes)(exit(1))), UncheckedNumRead)("End the trap with exit")
    refused(trap(group(Redirect.stdoutTo(path("f")))(exit(1))), UncheckedNumRead)()
    refused(trap(exit(5 / unsafeNonZero(argCount * 0 + 1))), CrossScopeVarLeak, UncheckedNumRead)()
    accepted { define("n", "1"); onTrap(Signal.INT)(sh(legacy())) }
    refused({ val n = define("n", 1); onTrap(Signal.INT) { exit(n) }; sh(legacy()) }, UncheckedNumRead)()
    accepted { val n = define("n", 1); onTrap(Signal.INT) { exit(n) }; subshell()(sh(legacy())) }
    // Neither the call nor the number has to stand where the trap does.
    refused({ define("n", 1); onTrap(Signal.INT)(sh(outerWrap())) }, UncheckedNumRead)("\"wraps\", which runs")
    refused({ val n = define("n", 1); onTrap(Signal.INT) { exit(n) }; sh(outerWrap()) }, UncheckedNumRead)()
    val counts = P.shFn0[Str]("counts") { val n = define("n", 1); sh(echo(n)) }
    refused({ onTrap(Signal.INT)(sh(legacy())); sh(counts()) }, UncheckedNumRead)("End the trap with exit")
    val traps = P.shFn0[Str]("traps") { val n = define("n", 1); onTrap(Signal.INT) { exit(n) } }
    check(posix { sh(traps()); sh(legacy()) }, "fn:traps", UncheckedNumRead)()
    accepted { sh(traps()); subshell()(sh(legacy())) }
    // A copy of the shell has traps and such code of its own.
    check(posix(subshell() { sh(traps()); sh(legacy()) }), "fn:traps", UncheckedNumRead)()
    check(posix { sh(legacy()); subshell()(sh(traps())) }, "fn:traps", UncheckedNumRead)()
    refused(
      { val n = define("n", 1); subshell() { onTrap(Signal.INT) { exit(n) }; sh(legacy()) } },
      UncheckedNumRead
    )()
    val both = P.shFn0[Str]("both") { val n = define("n", 1); onTrap(Signal.INT) { exit(n) }; sh(legacy()) }
    check(posix(subshell()(sh(both()))), "fn:both", UncheckedNumRead)()

  test("SR-10: elements of an array of numbers are in doubt too, and one can be checked"):
    import emitsh.bash32.*
    check(
      B.script { val a = defineArray("a", 1, 2); sh(legacy()); sh(echo(a(0) + 1)) },
      "script:main",
      UncheckedNumRead,
    )()
    check(
      B.script { val a = defineArray("a", 1); sh(legacy()); sh(cmd("x", a.all)) },
      "script:main",
      UncheckedNumRead
    )()
    HostAssert.assertCompiles(B.script {
      val a = defineArray("a", 1)
      sh(legacy())
      val n = define("n", parseNum(a(0)) orElse exit(1))
      sh(echo(n + 1))
    })

  test("SR-10: such code in the fallback of parseNum stands in a subshell"):
    val wrap = wraps
    for bad <- List[Body](
        sh(legacy()),
        source(lib),
        unsafeRawSh("legacy"),
        sh(wrap()),
        sh(echo(unsafeRawExpr[Str]("$((1/0))")))
      )
    do
      refused({ define("n", parseNum(outside) orElse { bad; exit(1) }); () }, NonTerminatingFallback)("subshell")
      accepted { define("n", parseNum(outside) orElse { subshell()(bad); exit(1) }); () }
      accepted { define("n", "a"); bad }

  // Names ---------------------------------------------------------------------------------------------------

  test("ES006: a function from outside cannot have the name of one of the script, or of a program that it calls"):
    val own = P.shFn0[Str]("legacy")(sh(trueCmd))
    refused({ sh(own()); sh(legacy()) }, HygieneCollision)("\"legacy\" as a function from outside", "Namespace")
    refused({ sh(cmd("legacy")); sh(legacy()) }, HygieneCollision)("would be the function of that name")
    val other = P.shFn0[Str]("own")(sh(legacy()))
    accepted { sh(other()); sh(legacy()) }

  test("ES006: raw code keeps away from the names of emitsh, of functions and of the variables of a function"):
    val f = P.shFn0[Str]("f")(sh(trueCmd))
    refused(unsafeRawSh("_emitsh_tmp_1=/"), HygieneCollision)("keeps those")
    refused(sh(echo(unsafeRawExpr[Str]("$_emitsh_x"))), HygieneCollision)("keeps those")
    refused({ sh(f()); unsafeRawSh("f() { :; }") }, HygieneCollision)("the script has one of that name")
    refused(unsafeRawSh("printf() { :; }"), HygieneCollision)("a command that emitsh writes")
    accepted { sh(f()); unsafeRawSh("g() { f; }") }
    for text <- List("echo $dir", "echo \"${dir%/}\"", "dir=/", "x=1; dir=/") do
      val uses = P.shFn0[Str]("f") { define("dir", "a"); unsafeRawSh(text) }
      check(posix(sh(uses())), "fn:f", HygieneCollision)("Write _f_dir")
      // In Bash the variable has that name.
      val inBash = B.shFn0[Str]("f") { define("dir", "a"); unsafeRawSh(text) }
      HostAssert.assertCompiles(B.script(sh(inBash())))
    val inWord = P.shFn0[Str]("f") { define("dir", "a"); sh(echo(unsafeRawExpr[Str]("${dir#a}"))) }
    check(posix(sh(inWord())), "fn:f", HygieneCollision)()
    for text <- List("echo $_f_dir", "echo $dirs", "mydir=1", "ls --dirs=a") do
      val other = P.shFn0[Str]("f") { define("dir", "a"); unsafeRawSh(text) }
      accepted(sh(other()))

  test("ES021: raw code cannot call a function that takes a number, as nothing checks what it passes"):
    val takes = P.shFn1[Num, Str]("takes")(n => sh(echo(n + 1)))
    val text  = P.shFn1[Str, Str]("takes_text")(t => sh(echo(t)))
    refused(unsafeRawSh("true", takes), ExportedNumParam)("Take a Str")
    refused({ sh(takes(1)); unsafeRawSh("takes \"$1\"") }, ExportedNumParam)("Take a Str")
    accepted(unsafeRawSh("takes_text \"$1\"", text))

  test("a script holds the functions that raw code names, and what those call"):
    val inner = P.shFn0[Str]("inner")(sh(trueCmd))
    val outer = P.shFn0[Str]("outer")(sh(inner()))
    val shell = accepted(unsafeRawSh("outer", outer))
    assert(shell.contains("inner() {") && shell.contains("outer() {"))
    val twin = P.shFn0[Str]("inner")(sh(falseCmd))
    check(posix { sh(twin()); unsafeRawSh("outer", outer) }, "fn:inner", DuplicateFnName)()
    // Made anew at every use, a function is the same if its raw code is.
    def made(text: String)  = P.shFn0[Str]("made") { source(lib); unsafeRawSh(text); sh(legacy()) }
    def other(file: String) = P.shFn0[Str]("made") { source(path(file)); unsafeRawSh("a"); sh(legacy()) }
    accepted { sh(made("a")()); sh(made("a")()) }
    check(posix { sh(made("a")()); sh(made("b")()) }, "fn:made", DuplicateFnName)()
    check(posix { sh(made("a")()); sh(other("./b")()) }, "fn:made", DuplicateFnName)()

  test("CR-4: every variable stays beside code that could read it"):
    for (what, change) <- unknown do
      val shell = accepted { define("unused", "kept"); change; sh(trueCmd) }
      assert(shell.contains("\nunused=kept\n"), what)
    assert(!accepted { define("unused", "gone"); sh(trueCmd) }.contains("unused"))

  // Traps, arguments and the environment --------------------------------------------------------------------

  test("ES009: a trap in raw code meets the others as any trap does"):
    val trap = "if true; then trap 'echo x' EXIT; fi"
    check(mk.script { mktempDir("a"); unsafeRawSh(trap) }, "script:main", TrapConflict)("mktempDir")
    HostAssert.assertCompiles(mk.script { mktempDir("a"); unsafeRawSh("trap 'echo x' QUIT; (trap - EXIT); echo trap") })
    check(P.library(P.shFn0[Str]("f")(unsafeRawSh(trap))), "fn:f", TrapConflict)("library")
    refused({ onTrap(Signal.EXIT)(sh(trueCmd)); unsafeRawSh(trap) }, TrapConflict)("keeps only the last")
    accepted { onTrap(Signal.INT)(exit(1)); unsafeRawSh(trap) }
    check(mk.script { mktempDir("a"); unsafeRawSh("readonly PATH") }, "script:main", TrapConflict)("PATH")

  test("ES012: raw code that makes a temporary file, or leaves the shell, is audited"):
    refused(unsafeRawSh("f=$(mktemp)"), TempDirWithoutCleanup)("mktempDir")
    accepted(unsafeRawSh("trap 'rm -f \"$f\"' EXIT; f=$(mktemp)"))
    check(mk.script { mktempDir("a"); unsafeRawSh("exec tool") }, "script:main", TempDirWithoutCleanup)("without exec")
    HostAssert.assertCompiles(mk.script { mktempDir("a"); unsafeRawSh("exec 3>&1") })

  test("ES004: raw code cannot move the parameters of a function"):
    for text <- List("shift", "set -- a", "if true; then shift 1; fi", "set a b") do
      val f = P.shFn1[Str, Str]("f") { t => unsafeRawSh(text); sh(echo(t)) }
      check(posix(sh(f("a"))), "fn:f", InvalidControlFlow)("changes what $1 is")
      refused(onTrap(Signal.INT) { unsafeRawSh(text); exit(1) }, InvalidControlFlow)("in a trap")
    for text <- List("set -f", "(shift)", "echo shift", "set +o noglob") do
      val f = P.shFn1[Str, Str]("f") { t => unsafeRawSh(text); sh(echo(t)) }
      accepted(sh(f("a")))

  test("ES010: raw code is not held to the target, except where it breaks what emitsh counts on"):
    import emitsh.bash32.*
    accepted { unsafeRawSh("[[ $1 == a* ]] && declare -A m"); sh(echo(unsafeRawExpr[Str]("${1^^}"))) }
    refused(sh(cmd("declare", "-A", "m")), TargetBoundaryViolation)()
    def spreads(text: String) = B.script { val a = defineArray("a", "x"); sh(cmd("a", a.all)); unsafeRawSh(text) }
    check(spreads("IFS=,"), "script:main", TargetBoundaryViolation)("IFS")
    HostAssert.assertCompiles(spreads("IFS=, read -r a_b <file"))
    val guard  = CompileConfig(emitCommandGuard = true)
    val errors = HostAssert.assertFailsWith(posix(unsafeRawSh("export PATH=/bin")), guard, TargetBoundaryViolation)
    HostAssert.assertHint(errors, TargetBoundaryViolation, "commandCheck")

  test("ES023: raw code and functions from outside can fail in a pipe, and end a process substitution early"):
    refused({ define("a", capture(legacy() | cmd("cat"))); () }, HiddenPipeFailure)("`legacy`")
    refused({ define("a", capture(echo(unsafeRawExpr[Str]("${1?}")) | cmd("cat"))); () }, HiddenPipeFailure)()
    def orElse(next: SingleCmd[?]) = B.script(sh(cmd("cat").stdinFromProcess(legacy() || next)))
    check(orElse(cmd("touch", "failed")), "script:main", HiddenPipeFailure)("before what || says")
    HostAssert.assertCompiles(orElse(trueCmd))

  test("SR-3: a variable is seen in a path of source, and in what a function from outside gets"):
    val show = P.externShFn1[Str, Str]("show")
    for use <- List[Expr[Path] => Body](
        dir => source(dir / "lib.sh"),
        dir => sh(show(dir)),
        dir => sh(legacy().redirectStdout(dir / "log")),
      )
    do
      accepted { val dir = define("dir", path("/tmp")); use(dir) }
      refused(
        {
          var hidden = Option.empty[Expr[Path]]
          when(yes) { hidden = Some(define("dir", path("/tmp"))) }
          use(hidden.get)
        },
        CrossScopeVarLeak
      )()

  test("a script holds the functions that stand in a path of source, or in what a function from outside gets"):
    val gives = P.shFn0[Str]("gives")(sh(echo("a")))
    for use <- List[Body](
        source(path("/") / capture(gives()).unsafeInline),
        sh(P.externShFn1[Str, Str]("show")(capture(gives()).unsafeInline)),
        sh(legacy().redirectStdout(path("/") / capture(gives()).unsafeInline)),
      )
    do assert(accepted(use).contains("\ngives() {"))

  test("a file and raw code can end a process substitution early as well"):
    def reads(fn: ShFn[Posix2017, Capability, Unit, Str]) =
      B.script(sh(cmd("cat").stdinFromProcess(fn() || cmd("touch", "failed"))))
    val plain   = P.shFn0[Str]("f")(sh(trueCmd))
    val raw     = P.shFn0[Str]("f")(unsafeRawSh("a"))
    val sourced = P.shFn0[Str]("f")(source(lib))
    HostAssert.assertCompiles(reads(plain))
    check(reads(raw), "script:main", HiddenPipeFailure)()
    check(reads(sourced), "script:main", HiddenPipeFailure)()

  test("ES020: a raw calculation as the status of exit is no sure end of a fallback"):
    def fallback(status: String): Body = { define("n", parseNum(outside) orElse exit(unsafeRawExpr[Num](status))); () }
    refused(fallback("$((1 / $z))"), NonTerminatingFallback)()
    accepted(fallback("$#"))

  test("the cleanup of a temporary folder counts on nothing that such code could have changed"):
    val stops = envVar[Str]("X").orFail("no")
    def shell(body: Builder[Posix2017, Mktemp] ?=> Unit) =
      HostAssert.assertCompiles(mk.script { mktempDir("a"); body })
    // The note says that the script came to an end of its own, which nobody knows here.
    assert(shell(sh(echo(stops))).contains("_emitsh_ended"))
    assert(shell(sh(echo(unsafeRawExpr[Str]("${X?}")))).contains("_emitsh_ended"))
    for (what, change) <- List[(String, Builder[Posix2017, Mktemp] ?=> Unit)](
        "raw"    -> unsafeRawSh("a"),
        "source" -> source(lib),
        "extern" -> sh(legacy()),
      )
    do
      val text = shell { sh(echo(stops)); change }
      assert(!text.contains("_emitsh_ended") && text.contains("PATH=$_emitsh_path"), what)
    assert(!shell(sh(echo("a"))).contains("_emitsh_path"))

  test("ES010: raw code that changes PATH meets the look for commands in every form"):
    val guard = CompileConfig(emitCommandGuard = true)
    for body <- List[Body](
        unsafeRawSh("PATH=/bin"),
        unsafeRawSh("read -r PATH"),
        sh(cmd("ls", unsafeRawExpr[Str]("${PATH:=/bin}"))),
      )
    do HostAssert.assertFailsWith(posix(body), guard, TargetBoundaryViolation)
    HostAssert.assertCompiles(posix { unsafeRawSh("PATH=/bin ls"); sh(echo(unsafeRawExpr[Str]("$PATH"))) }, guard)

  test("SR-7: a function from outside can hold a pipe, so a capture that takes its last status turns pipefail off"):
    val shell =
      HostAssert.assertCompiles(B.script { define("a", capture(legacy()).unsafeLastStatus orElse exit(1)); () })
    assert(shell.contains("set +o pipefail"), shell)

  test("raw code can read the status of the command before it"):
    val loops = B.shFn0[Str]("loops"):
      sh(cmd("ls") || trueCmd)
      forEach("item", "a")(_ => unsafeRawSh("echo $?"))
    val shell = HostAssert.assertCompiles(B.script(sh(loops())))
    // `local` succeeds, so it stands before the command whose status the raw code reads.
    assert(shell.indexOf("local item") < shell.indexOf("ls ||"), shell)

  test("the marker stands before the check of a capability too"):
    trait Tool extends Capability
    val caps   = ext.declareCapability[Tool]("tool", Some(cmd("tool", unsafeRawExpr[Str]("$V"))))
    val config = CompileConfig(emitCapabilityGuard = true)
    val script = P.withCaps(caps).script(sh(trueCmd))
    assert(HostAssert.assertCompiles(script, config).contains("\n# emitsh:raw\n(tool $V)"))
    assert(!HostAssert.assertCompiles(script, config.copy(emitRawOptOutMarkers = false)).contains("emitsh:raw"))

  // Texts that are refused where they are written -----------------------------------------------------------

  test("IR-3: a raw statement that does not end is refused, with what is open in it"):
    val open = List(
      "echo 'a"               -> "single quote",
      "echo \"a"              -> "double quote",
      "echo \"$(echo \"a\""   -> "\"(\"",
      "echo $(ls"             -> "\"(\"",
      "echo ${x"              -> "\"${\"",
      "echo `ls"              -> "\"`\"",
      "(ls"                   -> "\"(\"",
      "cat <<EOF"             -> "here-document \"EOF\"",
      "cat <<EOF\ntext\n EOF" -> "here-document \"EOF\"",
      "cat <<'EOF'\ntext"     -> "here-document \"EOF\"",
      "echo $((1 + 2"         -> "has no end",
      "[[ a"                  -> "\"[[\"",
      "ls \\"                 -> "backslash",
      "if true; then"         -> "\"if\" in it has no \"fi\"",
      "while true; do"        -> "\"do\" in it has no \"done\"",
      "while true"            -> "\"while\", \"until\" or \"for\" in it has no \"do\"",
      "for i in 1 2"          -> "\"while\", \"until\" or \"for\" in it has no \"do\"",
      "do"                    -> "without its \"while\", \"until\" or \"for\"",
      "true &&"               -> "nothing follows the \"&&\"",
      "true || # a comment\n" -> "nothing follows the \"||\"",
      "ls |"                  -> "nothing follows the \"|\"",
      "true; !"               -> "nothing follows the \"!\"",
      "f()"                   -> "nothing follows the \"f()\"",
      "function f"            -> "nothing follows the \"f()\"",
      "$a=()"                 -> "nothing follows the \"$a=()\"",
      "a[ 1"                  -> "\"[\" of an array",
      "echo $[1 + 2"          -> "\"$[\"",
      "case x in"             -> "\"case\" in it has no \"esac\"",
      "f() {"                 -> "\"{\" in it has no \"}\"",
      "fi"                    -> "without its \"if\"",
      "}"                     -> "without its \"{\"",
      "ls)"                   -> "without its \"(\"",
      "else"                  -> "without its \"if\"",
      "ls >"                  -> "nothing follows",
      ""                      -> "no command",
      " \n\t"                 -> "no command",
      "# only a comment"      -> "no command",
      "a\u0000"               -> "NUL",
    )
    for (text, why) <- open do
      val said = refusal(posix(unsafeRawSh(text)))
      assert(said.contains(why), (text, said))

  test("IR-3: a raw expression that is more or less than a part of a word is refused"):
    val bad = List(
      "a b"     -> "ends the word",
      "a;b"     -> "ends the word",
      "a\nb"    -> "ends the word",
      "a)"      -> "ends the word",
      "a|b"     -> "ends the word",
      "a>b"     -> "ends the word",
      "#a"      -> "comment",
      ""        -> "empty",
      "'a"      -> "single quote",
      "\"a"     -> "double quote",
      "$(ls"    -> "\"(\"",
      "<(ls"    -> "\"(\"",
      "a\\"     -> "backslash",
      "a$"      -> "$ at its end",
      "$?"      -> "defineLastStatus",
      "\"x$?\"" -> "defineLastStatus",
      "a\u0000" -> "NUL",
    )
    for (text, why) <- bad do
      val said = refusal(unsafeRawExpr[Str](text))
      assert(said.contains(why), (text, said))
    for good <- List(
        "a\\ b", "'a b'", "\"$(f; echo $?)\"", "<(ls -a)", "$$", "a#b", "{a,b}", "$((1 + 2))", "${x:-a b}", "\"$\""
      )
    do
      accepted(sh(echo(unsafeRawExpr[Str](good))))

  test("raw code in a here-document or in a default is refused, where its quotes would mean something else"):
    val raw = unsafeRawExpr[Str]("\"$x\"")
    assert(refusal(hereDocExpanded("EOF", str"a $raw")).contains("raw shell code"))
    assert(refusal(outside.orDefault(raw)).contains("raw shell code"))
    accepted { val x = define("x", raw); sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"a $x"))) }

  test("IR-2: a path of source that leads nowhere for sure, or not clearly, is refused"):
    assert(refusal(posix(source(path("")))).contains("empty"))
    for folder <- List[Expr[Path]](path("/etc/"), path("/"), arg[Path](1) / "") do
      assert(refusal(posix(source(folder))).contains("folder"))
    val vague = arg[Path](1).orDefault(path("a"))
    assert(refusal(posix(source(vague))).contains("define first"))
    accepted { val file = define("file", vague); source(file) }
    accepted(source(path("./lib") / vague))

  // Output --------------------------------------------------------------------------------------------------

  test("IR-3: the marker can be left out, and stands nowhere without raw code"):
    val script = posix { unsafeRawSh("ls"); sh(echo(unsafeRawExpr[Str]("*"))) }
    assert(HostAssert.assertCompiles(script).linesIterator.count(_ == "# emitsh:raw") == 2)
    val quiet = CompileConfig(emitRawOptOutMarkers = false)
    assert(!HostAssert.assertCompiles(script, quiet).contains("emitsh:raw"))
    assert(!accepted { source(lib); sh(legacy()) }.contains("emitsh:raw"))

  test("IR-3: the marker stands on a line of its own before the statement, wherever the raw code is in it"):
    val raw        = unsafeRawExpr[Str]("*")
    val statements = List[Body](
      sh(cmd("ls") | cmd("a", raw)),
      { define("x", capture(cmd("ls", raw)) orElse exit(1)); () },
      { define("x", capture(pwd()) orElse sh(cmd("ls", raw))); () },
      when(yes)(sh(cmd("ls", raw))),
      when(nonEmpty(raw))(sh(trueCmd)),
      matchOn(outside)(caseOf(glob("*"))(sh(cmd("ls", raw)))),
      onTrap(Signal.INT)(sh(cmd("ls", raw))),
      sh(cmd("cat").hereDoc(hereDocExpanded("EOF", capture(cmd("ls", raw)).unsafeInline))),
      group(Redirect.stdoutTo(path("a") / raw))(sh(trueCmd)),
      { define("n", parseNum(raw) orDefault 1); () },
    )
    for body <- statements do
      val shell = accepted(body)
      assert(shell.linesIterator.count(_.trim == "# emitsh:raw") == 1, shell)
      assert(shell.linesIterator.forall(l => !l.contains("# emitsh:raw") || l.trim == "# emitsh:raw"), shell)
