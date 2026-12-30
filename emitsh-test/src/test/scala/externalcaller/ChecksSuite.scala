package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.{HostAssert, ShellMatrix, ShRunner}

/** What the compiler refuses in branches, loops, redirections and reading, each with an accepted twin that differs in the
  * offending part only.
  */
class ChecksSuite extends AnyFunSuite:
  import ControlFlowSuite.{Body, posix, show}
  import ErrorCode.*

  private def refused(body: Body, codes: ErrorCode*)(says: String*): Unit =
    val errors = HostAssert.assertFailsWith(posix(body), codes*)
    assert(errors.forall(e => e.hint.nonEmpty && e.context == "script:main"))
    for text <- says do assert(errors.exists(e => s"${e.message} ${e.hint}".contains(text)), s"no \"$text\" in $errors")

  private def accepted(body: Body): Unit = HostAssert.assertCompiles(posix(body))

  private def thrown(body: => Any)(says: String*): Unit =
    val message = intercept[RuntimeException](body).getMessage
    for text <- says do assert(message.contains(text))

  private val outside = arg[Str](1)
  private val yes     = succeeds(trueCmd)

  test("ES002: a here-document with a line that ends it is refused"):
    def doc(body: Expr[Str]): Body = sh(cmd("cat").hereDoc(hereDocExpanded("EOF", body)))
    refused(doc(str"a $outside\nEOF\nb"), HeredocCollision)("a line \"EOF\", which is its own delimiter", "\"EOF_END\"")
    refused(doc(str"EOF"), HeredocCollision)()
    refused(doc(str"$outside\nEOF\n"), HeredocCollision)()
    refused(doc(str"a ${capture(cmd("cat").hereDoc(hereDocLiteral("EOF", "x"))).unsafeInline}"), HeredocCollision)()
    val computed = List("a", "EOF").mkString("\n")
    refused(sh(cmd("cat").hereDoc(hereDocLiteral("EOF", computed))), HeredocCollision)()
    refused(whileRead("l", Redirect.hereDoc(hereDocLiteral("EOF", computed)))(l => sh(echo(l))), HeredocCollision)()
    refused(define("a", capture(pwd()) orElse doc(str"EOF")), HeredocCollision)()
    accepted(doc(str"a $outside\n EOF\nEOF b"))
    accepted(doc(str"${outside}EOF"))
    accepted(sh(cmd("cat").hereDoc(hereDocLiteral("END", computed))))

  test("ES003: statements that can never run are refused, once for each block"):
    refused({ exit(1); sh(echo("a")); sh(echo("b")) }, UnreachableStmt)("after exit", "put exit after them")
    refused({ exit(argCount); sh(echo("a")) }, UnreachableStmt)()
    refused(loopWhile(yes) { breakLoop(); sh(echo("a")) }, UnreachableStmt)("after breakLoop")
    refused(forEach("i", 1) { i => continueLoop(); sh(echo(i)) }, UnreachableStmt)("after continueLoop")
    refused(when(yes) { exit(1); exit(2) }.otherwise { exit(1); exit(2) }, UnreachableStmt, UnreachableStmt)()
    refused(matchOn(outside)(caseOf(lit("a")) { exit(1); exit(2) }), UnreachableStmt)()
    refused(subshell() { exit(1); exit(2) }, UnreachableStmt)()
    refused({ group()(exit(1)); sh(echo("a")) }, UnreachableStmt)("always ends with exit", "let the branch")
    refused({ when(yes)(exit(1)).otherwise(group()(exit(2))); sh(echo("a")) }, UnreachableStmt)("ends with exit never")
    refused(
      { matchOn(outside)(caseOf(lit("a"))(exit(1)), caseOf(glob("*"))(exit(2))); sh(echo("a")) },
      UnreachableStmt
    )()
    refused(
      forEach("i", 1) { i => when(i === 1)(breakLoop()).otherwise(continueLoop()); sh(echo(i)) },
      UnreachableStmt
    )("breakLoop or continueLoop")
    // The shell comes to the next statement if one way goes on, or if a redirection fails.
    accepted { when(yes)(exit(1)).otherwise(sh(trueCmd)); sh(echo("a")) }
    accepted { matchOn(outside)(caseOf(lit("a"))(exit(1))); sh(echo("a")) }
    accepted { group(Redirect.stdoutTo(path("f")))(exit(1)); sh(echo("a")) }
    accepted { loopWhile(yes)(breakLoop()); sh(echo("a")) }
    accepted { when(yes)(exit(1)); sh(echo("a")) }
    accepted { subshell()(exit(0)); sh(echo("a")) }
    accepted { sh(echo("a")); exit(1) }

  test("ES004: break and continue need as many loops as they leave"):
    refused(
      breakLoop(),
      InvalidControlFlow
    )("breakLoop cannot leave a loop here: there is no loop around it", "or use exit")
    refused(when(yes)(continueLoop()), InvalidControlFlow)("continueLoop cannot")
    refused(
      loopWhile(yes)(breakLoop(2)),
      InvalidControlFlow
    )("breakLoop(2)", "there is one loop around it", "from 1 to 1")
    refused(forEach("i", 1)(_ => loopUntil(yes)(continueLoop(3))), InvalidControlFlow)("there are 2 loops around it")
    refused(
      forEachFile("f", path("/"), glob("*"))(_ => breakLoop(2)),
      InvalidControlFlow
    )("there is one loop around it")
    accepted(forEachFile("f", path("/"), glob("*"))(_ => loopWhile(yes)(continueLoop(2))))
    refused(loopWhile(yes)(breakLoop(0)), InvalidControlFlow)("breakLoop(0)")
    refused(loopWhile(yes)(continueLoop(-1)), InvalidControlFlow)()
    refused(loopWhile(yes)(subshell()(breakLoop())), InvalidControlFlow)("a subshell cannot leave a loop outside of it")
    refused(loopWhile(yes)(subshell()(loopWhile(yes)(breakLoop(2)))), InvalidControlFlow)("there is one loop")
    accepted(loopWhile(yes)(breakLoop()))
    accepted(forEach("i", 1)(_ => loopUntil(yes)(group()(when(yes)(continueLoop(2)).otherwise(breakLoop(1))))))
    accepted(subshell()(loopWhile(yes)(breakLoop())))
    accepted(whileRead("l")(l => matchOn(l)(caseOf(lit("q"))(breakLoop()))))

  test("ES004: returnCode needs a function"):
    refused(returnCode(1), InvalidControlFlow)("returnCode stands outside of a shell function", "Write exit")
    refused(when(yes)(returnCode(argCount)), InvalidControlFlow)()

  test("SR-9: a computed status of returnCode is checked as one of exit"):
    refused(returnCode(List(256).head), InvalidExitCode, InvalidControlFlow)("exit status 256")

  /** A variable that a block defines, used after the block. */
  private def leaking(block: ((=> Var[Num]) => Unit) => Body): Body =
    var kept: Option[Var[Num]] = None
    block(n => kept = Some(n))
    sh(echo(kept.get))

  test("ES007: a variable of a branch, a loop or a group is not there after it"):
    val hint = "Define it before the block"
    refused(
      leaking(keep => when(yes)(keep(define("n", 1)))),
      CrossScopeVarLeak
    )("\"n\" is defined in a block that has ended", hint)
    refused(leaking(keep => when(yes)(()).elif(yes)(keep(define("n", 1)))), CrossScopeVarLeak)()
    refused(leaking(keep => when(yes)(()).otherwise(keep(define("n", 1)))), CrossScopeVarLeak)()
    refused(leaking(keep => loopWhile(yes)(keep(define("n", 1)))), CrossScopeVarLeak)()
    refused(leaking(keep => loopUntil(yes)(keep(define("n", 1)))), CrossScopeVarLeak)()
    refused(leaking(keep => forEach("i", 1, 2)(i => keep(i))), CrossScopeVarLeak)("\"i\" is defined")
    refused(
      {
        var kept: Option[Var[Path]] = None
        forEachFile("f", path("/"), glob("*"))(f => kept = Some(f))
        sh(echo(kept.get))
      },
      CrossScopeVarLeak
    )("\"f\" is defined in a block that has ended")
    refused(leaking(keep => matchOn(outside)(caseOf(glob("*"))(keep(define("n", 1))))), CrossScopeVarLeak)()
    refused(leaking(keep => subshell()(keep(define("n", 1)))), CrossScopeVarLeak)()
    refused(leaking(keep => group()(keep(define("n", 1)))), CrossScopeVarLeak)()
    refused(leaking(keep => when(yes)(keep(background("job", trueCmd)))), CrossScopeVarLeak)()
    accepted { val n = define("n", 1); when(yes)(n := 2).otherwise(n := 3); sh(echo(n)) }
    // The variable of whileRead has a value before the loop, and keeps the last line after it.
    var last: Option[Var[Str]] = None
    accepted { whileRead("l")(l => last = Some(l)); sh(echo(last.get)) }

  test("ES007: a variable of one branch is not there in the next, nor in its condition"):
    var n: Option[Var[Num]] = None
    refused(when(yes) { n = Some(define("n", 1)) }.elif(n.get > 1)(()), CrossScopeVarLeak)()
    refused(when(yes) { n = Some(define("n", 1)) }.otherwise(sh(echo(n.get))), CrossScopeVarLeak)()
    refused(
      matchOn(outside)(caseOf(lit("a")) { n = Some(define("n", 1)) }, caseOf(lit("b"))(sh(echo(n.get)))),
      CrossScopeVarLeak
    )()

  /** The number in every place of a script that can hold it, so that nothing that walks a script can pass one over. */
  private val everyUse: List[(String, Var[Num] => Body)] =
    def file(n: Expr[Num]) = path("/") / n
    def x                  = envVar[Str]("X")
    List(
      "an argument"                -> (n => sh(echo(n))),
      "a program"                  -> (n => sh(cmd(file(n)))),
      "withEnv"                    -> (n => sh(cmd("a").withEnv("V", n))),
      "the left of &&"             -> (n => sh(echo(n) && trueCmd)),
      "the right of &&"            -> (n => sh(trueCmd && echo(n))),
      "the left of ||"             -> (n => sh(echo(n) || trueCmd)),
      "the right of ||"            -> (n => sh(trueCmd || echo(n))),
      "the left of a pipe"         -> (n => sh(echo(n) | cmd("a"))),
      "the right of a pipe"        -> (n => sh(cmd("a") | echo(n))),
      "an argument of a capture"   -> (n => sh(echo(capture(echo(n)).unsafeInline))),
      "the left of a sum"          -> (n => sh(echo(n + 1))),
      "the right of a sum"         -> (n => sh(echo(1 + n))),
      "an expansion in a sum"      -> (n => sh(echo(n.length + 1))),
      "a file to write"            -> (n => sh(cmd("a").redirectStdout(file(n)))),
      "a file to read"             -> (n => sh(cmd("a").stdinFrom(file(n)))),
      "a here-document"            -> (n => sh(cmd("a").hereDoc(hereDocExpanded("EOF", n)))),
      "a file of readLine"         -> (n => { val l = define("l", ""); sh(readLine(l).stdinFrom(file(n))) }),
      "orDefault of it"            -> (n => sh(echo(n.orDefault(1)))),
      "orDefault with it"          -> (n => sh(echo(outside.orDefault(n)))),
      "alt with it"                -> (n => sh(echo(outside.alt(n)))),
      "orFail with it"             -> (n => sh(echo(outside.orFail(n)))),
      "assignDefault with it"      -> (n => sh(echo(x.assignDefault(n)))),
      "stripPrefix of it"          -> (n => sh(echo(n.stripPrefix(lit("a"))))),
      "define"                     -> (n => { val y = define("y", str"$n"); sh(echo(y)) }),
      "define with a capture"      -> (n => { define("y", capture(echo(n))); () }),
      ":="                         -> (n => { val y = define("y", 1); y := n; sh(trueCmd) }),
      ":= of the environment"      -> (n => x := n),
      "a fallback of a capture"    -> (n => { define("y", capture(pwd()) orElse sh(echo(n))); () }),
      "a fallback of :="           -> (n => { val y = define("y", ""); y := capture(pwd()) orElse sh(echo(n)) }),
      "parseNum"                   -> (n => { define("y", parseNum(n) orDefault 1); () }),
      "orElse of parseNum"         -> (n => { define("y", parseNum(outside) orElse { sh(echo(n)); exit(1) }); () }),
      "orDefault of parseNum"      -> (n => { define("y", parseNum(outside) orDefault n); () }),
      "statements of orDefault"    -> (n => { define("y", parseNum(outside) orDefault { sh(echo(n)); 1 }); () }),
      "exportVar"                  -> (n => exportVar(n)),
      "when"                       -> (n => when(n > 1)(())),
      "elif"                       -> (n => when(yes)(()).elif(n > 1)(())),
      "a redirection of when"      -> (n => when(yes, Redirect.stdoutTo(file(n)))(())),
      "loopWhile"                  -> (n => loopWhile(n > 1)(breakLoop())),
      "a redirection of loopWhile" -> (n => loopWhile(yes, Redirect.stdoutTo(file(n)))(breakLoop())),
      "loopUntil"                  -> (n => loopUntil(n > 1)(breakLoop())),
      "a redirection of loopUntil" -> (n => loopUntil(yes, Redirect.stdoutTo(file(n)))(breakLoop())),
      "forEach"                    -> (n => forEach("i", 1, n)(_ => ())),
      "a redirection of forEach"   -> (n => forEach("i", 1, Redirect.stdoutTo(file(n)))(_ => ())),
      "forEachFile"                -> (n => forEachFile("i", file(n), glob("*"))(_ => ())),
      "a redirection of files"    -> (n => forEachFile("i", path("/"), glob("*"), Redirect.stdoutTo(file(n)))(_ => ())),
      "matchOn"                   -> (n => matchOn(n)(caseOf(lit("a"))(()))),
      "a redirection of matchOn"  -> (n => matchOn(outside, Redirect.stdoutTo(file(n)))(caseOf(lit("a"))(()))),
      "a redirection of subshell" -> (n => subshell(Redirect.stdoutTo(file(n)))(())),
      "a redirection of group"    -> (n => group(Redirect.stdoutTo(file(n)))(())),
      "execRedirects"             -> (n => execRedirects(Redirect.stdoutTo(file(n)))),
      "background"                -> (n => { background("job", echo(n)); () }),
      "waitFor"                   -> (n => waitFor(n)),
      "the second of waitFor"     -> (n => { val job = background("job", trueCmd); waitFor(job, n) }),
      "shift"                     -> (n => shift(n)),
      "setArgs"                   -> (n => setArgs("a", n)),
      "exit"                      -> (n => when(yes)(exit(n))),
      "a file test"               -> (n => when(isDir(file(n)))(())),
      "a test of a text"          -> (n => when(isEmpty(n))(())),
      "the left of ==="           -> (n => when(str"$n" === outside)(())),
      "the right of ==="          -> (n => when(outside === n)(())),
      "the right of <"            -> (n => when(1 < n)(())),
      "succeeds"                  -> (n => when(succeeds(echo(n)))(())),
      "! of a condition"          -> (n => when(!(n > 1))(())),
      "the left of a condition"   -> (n => when(n > 1 && yes)(())),
      "the right of a condition"  -> (n => when(yes || n > 1)(())),
    ) ::: everyBody.map((name, body) => s"the body of $name" -> places(body))

  private def places(body: Body => Body): Var[Num] => Body = n => body(sh(echo(n)))

  /** Every block that a script can hold other statements in. */
  private def everyBody: List[(String, Body => Body)] = List(
    "when"                  -> (b => when(yes)(b)),
    "elif"                  -> (b => when(yes)(()).elif(yes)(b)),
    "otherwise"             -> (b => when(yes)(()).otherwise(b)),
    "loopWhile"             -> (b => loopWhile(yes)(b)),
    "loopUntil"             -> (b => loopUntil(yes)(b)),
    "forEach"               -> (b => forEach("each", 1)(_ => b)),
    "forEachFile"           -> (b => forEachFile("each_file", path("/"), glob("*"))(_ => b)),
    "matchOn"               -> (b => matchOn(outside)(caseOf(lit("a"))(()), caseOf(lit("b"))(b))),
    "subshell"              -> (b => subshell()(b)),
    "group"                 -> (b => group()(b)),
    "orElse of a capture"   -> (b => { define("other", capture(pwd()) orElse b); () }),
    "orElse in :="          -> (b => { val v = envVar[Str]("OTHER"); v := capture(pwd()) orElse b }),
    "orElse of parseNum"    -> (b => { define("other", parseNum(outside) orElse { b; exit(1) }); () }),
    "orDefault of parseNum" -> (b => { define("other", parseNum(outside) orDefault { b; 1 }); () }),
  )

  test("ES007: a variable is looked for in every place that can hold it"):
    var kept: Option[Var[Num]] = None
    val _ = posix { kept = Some(define("n", 1)) }
    for (place, use) <- everyUse do
      val errors = HostAssert.assertFailsWith(posix(use(kept.get)), CrossScopeVarLeak)
      assert(errors.head.message.contains("\"n\" is not defined in this script"), place)

  test("AR-4: a variable of a function has its long name in every place that can hold it"):
    // exportVar refuses such a variable.
    for (place, use) <- everyUse if place != "exportVar" do
      withClue(place):
        val f     = Target.Posix2017.shFnVarargs[Str]("f") { val n = define("zq", 1); use(n) }
        val shell = HostAssert.assertCompiles(posix(sh(f())))
        assert(shell.contains("_f_zq=1") && shell.split("zq", -1).length > 2, shell)
        assert(!shell.replace("_f_zq", "").contains("zq"), shell)

  test("ES007: a variable of the script is not used in any place in a function"):
    var kept: Option[Var[Num]] = None
    for (place, use) <- everyUse do
      withClue(place):
        val f      = Target.Posix2017.shFnVarargs[Str]("f")(use(kept.get))
        val errors = HostAssert.assertFailsWith(posix { kept = Some(define("n", 1)); sh(f()) }, CrossScopeVarLeak)
        assert(errors.head.context == "fn:f")

  test("every check looks into every block"):
    for (block, in) <- everyBody do
      withClue(block):
        refused(in { sh(trueCmd); subshell() { exit(1); sh(trueCmd) } }, UnreachableStmt)()
        refused(in(when(yes)(returnCode(1))), InvalidControlFlow)()
        refused(in(subshell()(breakLoop())), InvalidControlFlow)()
        refused(in(when(yes)(exit(List(256).head))), InvalidExitCode)()
        refused({ define("n", 1); in { define("n", 2); () } }, DuplicateLocalVar)()
        refused({ in { define("n", 2); () }; define("n", 1) }, DuplicateLocalVar)()
        refused(in(sh(echo(argCount / List(0).head))), DivisionByZero)()
        refused({ val l = define("l", ""); in(sh(cmd("ls") | readLine(l))) }, ReadInPipeline)()
        refused(in(sh(cmd("cat").redirectFd(Redirect.close(10)))), InvalidRedirectFd)()
        refused(in(sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"$outside\nEOF")))), HeredocCollision)()
        refused(in { define("m", parseNum(outside) orElse sh(trueCmd)); () }, NonTerminatingFallback)()
        refused(in { define("m", capture(cmd("a") | cmd("b"))); () }, HiddenPipeFailure)()

  test("ES014: a name is defined once, in loops and branches too, and by every way to define one"):
    val twice = "defined twice"
    refused(when(yes)(define("n", 1)).otherwise(define("n", 2)), DuplicateLocalVar)(twice)
    refused({ define("i", 1); forEach("i", 1)(_ => ()) }, DuplicateLocalVar)(twice)
    refused(forEach("i", 1)(_ => { define("i", 1); () }), DuplicateLocalVar)(twice)
    refused({ define("f", 1); forEachFile("f", path("/"), glob("*"))(_ => ()) }, DuplicateLocalVar)(twice)
    refused(forEachFile("f", path("/"), glob("*"))(_ => { define("f", 1); () }), DuplicateLocalVar)(twice)
    refused({ define("l", ""); whileRead("l")(_ => ()) }, DuplicateLocalVar)(twice)
    refused({ define("l", ""); val _ = defineRead("l") }, DuplicateLocalVar)(twice)
    refused({ define("job", 1); val _ = background("job", trueCmd) }, DuplicateLocalVar)(twice)
    refused(
      matchOn(outside)(caseOf(lit("a"))(define("n", 1)), caseOf(lit("b"))(define("n", 1))),
      DuplicateLocalVar
    )(twice)
    refused({ subshell()(define("n", 1)); define("n", 1) }, DuplicateLocalVar)(twice)
    accepted { when(yes)(define("n", 1)).otherwise(define("m", 2)) }
    // The same definition runs at every turn.
    accepted(forEach("i", 1, 2) { i =>
      val n = define("n", i); sh(echo(n))
    })

  test("ES014: a loop reads the environment again after it defined a variable of that name"):
    val home = envVar[Str]("HOME")
    refused(
      loopWhile(yes) { sh(echo(home)); define("HOME", "/x") },
      DuplicateLocalVar
    )("reads \"HOME\" of the environment")
    refused(loopWhile(nonEmpty(home))(define("HOME", "/x")), DuplicateLocalVar)()
    refused(loopWhile(yes) { loopWhile(yes)(sh(echo(home))); define("HOME", "/x") }, DuplicateLocalVar)()
    accepted { sh(echo(home)); loopWhile(yes)(define("HOME", "/x")) }
    accepted { forEach("i", home)(_ => { define("HOME", "/x"); () }) }

  test("ES014: a variable of the environment that the script changes is not defined as well, in either order"):
    val home = envVar[Str]("HOME")
    for change <- List[Body](home := "/x", exportVar(home), unsetEnv(home), sh(echo(home.assignDefault("/x")))) do
      refused({ define("HOME", "/y"); change }, DuplicateLocalVar)("Use one of the two")
      refused({ change; define("HOME", "/y") }, DuplicateLocalVar)("Use one of the two")
      accepted { change; define("home", "/y") }

  test("ES013: a variable that nothing uses is refused where the author asks for it"):
    val strict = CompileConfig(failOnUnusedPureVars = true, deadCodeElimination = Some(false))
    val errors = HostAssert.assertFailsWith(
      posix { define("used", 1); define("unused", 2); sh(echo("used")) },
      strict,
      UnusedPureVar
    )
    HostAssert.assertHint(errors, UnusedPureVar, "Remove its definition")
    HostAssert.assertCompiles(posix { val used = define("used", 1); sh(echo(used)) }, strict)

  private def compiled(body: Body, config: CompileConfig = CompileConfig(emitPortabilityHeader = false)): String =
    HostAssert.assertCompiles(posix(body), config).stripPrefix("#!/bin/sh\nset -eu\n").stripPrefix("\n")

  test("CR-4: a variable that nothing uses is left out, and one that only such a variable uses"):
    assert(compiled { val a = define("a", 1); val b = define("b", a + 1); define("c", str"$b"); sh(trueCmd) } ==
      "true\n")
    // The last statement of a block stays, as it gives the block its status.
    assert(compiled { when(yes)(define("a", 1)).otherwise { define("b", 1); sh(falseCmd) } } ==
      "if true; then\n  a=1\nelse\n  false\nfi\n")
    val kept = compiled(
      { define("a", 1); sh(trueCmd) },
      CompileConfig(emitPortabilityHeader = false, deadCodeElimination = Some(false))
    )
    assert(kept == "a=1\ntrue\n")

  test("CR-4: a variable stays if giving it its value does something, or if something could use it"):
    def stays(line: String)(body: Body): Unit =
      val shell = compiled { body; sh(trueCmd) }
      assert(shell.linesIterator.contains(line), shell)
    stays("a=$(date)")(define("a", capture(cmd("date"))))
    // Under set -u a missing argument ends the script.
    stays("a=$1")(define("a", outside))
    stays("a=$HOME")(define("a", envVar[Str]("HOME")))
    stays("a=$((5 / $#))")(define("a", 5 / unsafeNonZero(argCount)))
    stays("a=${X:=1}")(define("a", envVar[Str]("X").assignDefault("1")))
    stays("a=${X:?no}")(define("a", envVar[Str]("X").orFail("no")))
    stays("PATH=/bin")(define("PATH", "/bin"))
    stays("http_proxy=none")(define("http_proxy", "none"))
    stays("a=1") { val a = define("a", 1); exportVar(a) }
    stays("a=1") { define("a", "1"); sh(cmd("readonly", "a")) }
    stays("a=1") { define("a", 1); sh(cmd("eval", outside)) }
    stays("a=1") { define("a", 1); sh(cmd(".", path("./lib.sh"))) }
    stays("a=1") { val a = define("a", 1); a := 2 }
    stays("a=1") { val a = define("a", 1); sh(trueCmd); saveLastStatus(a) }
    // `eval` can use any variable, wherever it stands.
    val eval = capture(cmd("eval", outside)).unsafeInline
    val dir  = path("/") / eval
    val to   = Redirect.stdoutTo(dir)
    for (body, i) <- List[Body](
        sh(echo(eval)),
        sh(cmd(dir)),
        sh(cmd("x").withEnv("V", eval)),
        sh(trueCmd && echo(eval)),
        sh(echo(eval) || trueCmd),
        sh(echo(eval) | cmd("x")),
        sh(cmd("x") | echo(eval)),
        sh(cmd("x").redirectStdout(dir)),
        sh(cmd("x").stdinFrom(dir)),
        sh(cmd("x").hereDoc(hereDocExpanded("EOF", eval))),
        when(isDir(dir))(()),
        when(isEmpty(eval))(()),
        when(eval === "x")(()),
        when(outside === eval)(()),
        when(!succeeds(echo(eval)))(()),
        when(yes && isEmpty(eval))(()),
        when(isEmpty(eval) || yes)(()),
        when(yes || isEmpty(eval))(()),
        when(isEmpty(eval) && yes)(()),
        when(yes)(()).elif(isEmpty(eval))(()),
        when(yes, to)(()),
        loopWhile(isEmpty(eval))(()),
        loopWhile(yes, to)(()),
        loopUntil(isEmpty(eval))(()),
        loopUntil(yes, to)(()),
        forEach("i", eval)(_ => ()),
        forEach("i", 1, to)(_ => ()),
        forEachFile("i", dir, glob("*"))(_ => ()),
        forEachFile("i", path("/"), glob("*"), to)(_ => ()),
        matchOn(eval)(caseOf(lit("x"))(())),
        matchOn(outside, to)(caseOf(lit("x"))(())),
        subshell(to)(()),
        group(to)(()),
        { background("job", echo(eval)); () },
        setArgs("x", eval),
        execRedirects(to),
        define("b", eval),
        { val b = define("b", ""); b := eval },
        define("b", parseNum(eval) orDefault 1),
        sh(echo(outside.orDefault(eval))),
        sh(echo(outside.alt(eval))),
        sh(echo(outside.orFail(eval))),
        sh(echo(envVar[Str]("X").assignDefault(eval))),
        sh(readLine(define("l", "")).stdinFrom(dir)),
      ).zipWithIndex
    do withClue(i)(stays("a=1") { define("a", 1); body })
    for (block, in) <- everyBody do withClue(block)(stays("a=1") { define("a", 1); in(sh(cmd("eval", "x"))) })
    stays("a=''") { defineRead("a"); () }
    // The assignment gives status 0, which the next line saves.
    stays("a=1") { define("a", 1); val s = defineLastStatus("s"); sh(echo(s)) }
    // Or the first statement in a block that keeps the status.
    val status: Body = { val s = defineLastStatus("s"); sh(echo(s)) }
    for (block, in) <- List[(String, Body => Body)](
        "group"    -> (b => group()(b)),
        "subshell" -> (b => subshell()(b)),
        "matchOn"  -> (b => matchOn(argCount)(caseOf(lit("y"))(()), caseOf(glob("*"))(b))),
        "forEach"  -> (b => forEach("i", 1)(_ => b)),
        "two"      -> (b => group()(subshell()(b))),
      )
    do withClue(block)(stays("a=1") { define("a", 1); in(status) })
    stays("a=1") { define("a", 1); sh(cmd("exit")) }
    stays("a=1") { define("a", 1); sh(trueCmd && cmd("return")) }
    for (place, use) <- everyUse do withClue(place)(stays("a=1") { val a = define("a", 1); use(a) })

  test("CR-4: what nothing uses is left out of every block"):
    for (block, in) <- everyBody do
      val shell = compiled { in { define("a", 1); sh(cmd("used")) }; sh(trueCmd) }
      assert(!shell.contains("a=1") && shell.contains("used"), block)

  test("ES017: a pipe that reads into a variable of the script is refused"):
    def reading(use: Var[Str] => Body): Body = { val line = define("line", ""); use(line) }
    refused(
      reading(l => sh(cmd("ls") | readLine(l))),
      ReadInPipeline
    )("a line is read into \"line\" inside a pipe", "Redirect.hereDoc", "capture(")
    refused(reading(l => sh(readLineRaw(l) | cmd("cat"))), ReadInPipeline)()
    refused(reading(l => when(succeeds(cmd("ls") | cmd("cat") | readLine(l)))(())), ReadInPipeline)()
    refused(reading(l => define("a", capture(readLine(l) && echo(l)))), ReadInPipeline)("a capture")
    refused(reading(l => { background("job", readLine(l)); () }), ReadInPipeline)("a background job")
    accepted(reading(l => sh(readLine(l).stdinFrom(path("f")))))
    accepted(reading(l => sh(cmd("ls") | cmd("cat", l))))

  private val file = path("f")

  test("ES023: a pipe in a capture is refused if a command before its last one can fail unnoticed"):
    refused(define("a", capture(cmd("cat", "/missing") | cmd("tr", "a", "b")) orElse exit(9)), HiddenPipeFailure)(
      "`cat /missing | tr a b`", "Were `cat /missing` to end because it fails", "a fallback would not run",
      "Take the output of `cat /missing` into a variable", "capture(echo(out) | ...)", "capture(...).unsafeLastStatus",
    )
    refused(
      define("a", capture(echo("x") | cmd("grep", "x") | cmd("b"))),
      HiddenPipeFailure
    )("Take the output of `printf '%s\\n' x | grep x`")
    val pipe = cmd("a") | cmd("b")
    val env  = envVar[Str]("X")
    for hidden <- List[Body](
        define("v", capture(pipe)),
        { val v = define("v", ""); v := capture(pipe) },
        env := capture(pipe),
        define("v", parseNum(capture(pipe)) orDefault 1),
        { val v = define("v", 1); v := parseNum(capture(pipe)) orDefault 1 },
        define("v", capture(trueCmd && pipe)),
        define("v", capture(pipe && trueCmd)),
        define("v", capture(trueCmd || pipe)),
        define("v", capture(pipe || trueCmd)),
        define("v", capture(trueCmd && (trueCmd && pipe))),
        define("v", capture(pwd()) orElse define("w", capture(pipe))),
        define("v", capture(pwd() | cmd("b"))),
        define("v", capture(commandCheck("a") | cmd("b"))),
        define("v", capture(cmd("a") | (cmd("b") | cmd("c")))),
        define("v", capture(trueCmd | (cmd("b") | cmd("c")))),
        // A file that cannot be written, and a text that is no number.
        define("v", capture(echo("x").redirectStderr(file) | cmd("b"))),
        define("v", capture(printf("%d", "x") | cmd("b"))),
        define("v", capture(cmd("printf", "--", outside.orDefault("%d"), "%s") | cmd("b"))),
      )
    do refused(hidden, HiddenPipeFailure)()
    for shown <- List[Body](
        define("v", capture(cmd("a") && cmd("b"))),
        define("v", capture(echo("x", argCount) | cmd("b"))),
        define("v", capture(printf("-%s %5s%%\n", "x", allArgs) | cmd("b"))),
        define("v", capture(trueCmd | cmd("b"))),
        define("v", capture(echo("x") | printf("y") | cmd("b") || cmd("c"))),
        sh(pipe),
        when(succeeds(pipe))(()),
        { val v = define("v", capture(cmd("a"))); define("w", capture(echo(v, v.length) | cmd("b"))) },
        define("v", capture(pipe).unsafeLastStatus),
        define("v", capture(pipe).unsafeLastStatus orElse exit(9)),
        define("v", parseNum(capture(pipe).unsafeLastStatus) orDefault 1),
        define("v", capture(pipe).unsafeInline),
        sh(echo(capture(pipe).unsafeInline)),
        define("v", capture(echo(capture(pipe).unsafeInline) | cmd("c"))),
        define("v", capture(echo(capture(pipe).unsafeLastStatus.unsafeInline))),
      )
    do accepted(shown)

  test("ES023: a value that ends the printf before a pipe is refused, as the script would go on without it"):
    val env = envVar[Str]("X")
    for hidden <- List[Expr[Str]](
        outside,
        env,
        outside.orFail("no"),
        env.orFail("no"),
        env.length,
        outside.length,
        env.stripPrefix(lit("a")),
        outside.orDefault(env),
        outside.alt(env),
        envVar[Str]("Y").assignDefault(env),
        5 / unsafeNonZero(argCount),
        str"a $env",
        env.length + 1,
      )
    do
      refused(
        define("v", capture(echo(hidden) | cmd("b"))),
        HiddenPipeFailure
      )("Give that value to a variable with define first", "not set")
    for shown <- List[Expr[Str]](
        outside.orDefault("x"),
        env.orDefault(""),
        env.alt("x"),
        env.assignDefault("x"),
        argCount + 1,
        scriptPath
      )
    do
      accepted(define("v", capture(echo(shown) | cmd("b"))))

  test("ES023: only where the shell has no pipefail"):
    def script = Target.Bash32.script { define("v", capture(cmd("a") | cmd("b"))) }
    HostAssert.assertCompiles(script)
    HostAssert.assertCompiles(script, CompileConfig(protectiveOptions = ProtectiveOptions(pipefail = Some(true))))
    HostAssert.assertFailsWith(
      script,
      CompileConfig(protectiveOptions = ProtectiveOptions(pipefail = Some(false))),
      HiddenPipeFailure
    )

  test("a loop that goes on as long as a readLine opens its own input and gets a line is refused"):
    val here = hereDocLiteral("EOF", "a")
    def loop(body: Var[Str] => Body): Body = { val l = define("l", ""); body(l) }
    for refusedLoop <- List[Var[Str] => Body](
        l => loopWhile(succeeds(readLine(l).stdinFrom(file)))(()),
        l => loopWhile(yes && succeeds(readLine(l).stdinFrom(file) && trueCmd))(()),
        l => loopWhile(yes || succeeds(readLine(l).stdinFrom(file)))(()),
        l => loopWhile(!(!succeeds(readLineRaw(l).hereDoc(here)) || yes))(()),
        l => loopUntil(!succeeds(readLine(l).hereDoc(here)))(()),
      )
    do
      thrown(posix(loop(refusedLoop)))(
        "opens the input of this readLine again at every turn",
        "a file gives its first line each time",
        "whileRead"
      )
    accepted(loop(l => loopWhile(succeeds(readLine(l)), Redirect.stdinFrom(file))(())))
    accepted(loop(l => loopWhile(succeeds(readLine(l).redirectFd(Redirect.duplicateInput(0, 3))))(())))
    // These wait until the file has a line.
    accepted(loop(l => loopUntil(succeeds(readLine(l).stdinFrom(file)))(sh(cmd("sleep", 1)))))
    accepted(loop(l => loopWhile(!succeeds(readLine(l).stdinFrom(file)))(sh(cmd("sleep", 1)))))

  test("a condition that writes a statement is refused, as the statement would run once, before the question"):
    def state(using Builder[Posix2017, Capability]) = define("state", capture(cmd("cat", "state")))
    val says =
      List("the condition of", "writes a statement into the script", "Write the statement before", "inside the body")
    thrown(posix(loopWhile(state !== "ready")(())))((says :+ "loopWhile")*)
    thrown(posix(loopUntil(state === "ready")(())))((says :+ "loopUntil")*)
    thrown(posix(when(state === "ready")(())))((says :+ "when")*)
    thrown(posix(when(yes)(()).elif(state === "ready")(())))((says :+ "elif")*)
    accepted { val s = state; loopWhile(s !== "ready")(s := capture(cmd("cat", "state"))) }
    // The block goes on as if the loop had not been written.
    val left = compiled {
      try loopWhile(state !== "ready")(())
      catch case _: RuntimeException => (); sh(trueCmd)
    }
    assert(left == "true\n")

  test("ES004: a subshell cannot wait for a job from outside of it"):
    refused(
      { val job = background("job", trueCmd); subshell()(waitFor(job)) },
      InvalidControlFlow
    )("waitFor", "\"job\"", "copy of the shell")
    refused(
      { val job = background("job", trueCmd); subshell()(when(yes)(group()(waitFor(job)))) },
      InvalidControlFlow
    )()
    refused({ val job = background("job", trueCmd); subshell()(subshell()(waitFor(job))) }, InvalidControlFlow)()
    refused(subshell() { val job = background("job", trueCmd); subshell()(waitFor(job)) }, InvalidControlFlow)()
    accepted { val job = background("job", trueCmd); group()(when(yes)(waitFor(job))) }
    accepted(subshell() { val job = background("job", trueCmd); waitFor(job) })

  test("ES018: a file descriptor is a number from 0 to 9"):
    refused(
      sh(cmd("a").redirectFd(Redirect.write(10, path("f")))),
      InvalidRedirectFd
    )("10 is no file descriptor", "from 3 to 9")
    refused(sh(cmd("a").redirectFd(Redirect.duplicate(1, -1))), InvalidRedirectFd)("-1 is no")
    refused(execRedirects(Redirect.close(12)), InvalidRedirectFd)()
    refused(group(Redirect.hereDoc(11, hereDocLiteral("EOF", "")))(()), InvalidRedirectFd)()
    refused(whileRead("l", Redirect.duplicateInput(0, 99))(_ => ()), InvalidRedirectFd)()
    accepted(sh(cmd("a").redirectFd(Redirect.write(9, path("f"))).redirectFd(Redirect.duplicate(
      1,
      9
    )).redirectFd(Redirect.close(0))))

  test("ES020: a fallback that leaves a loop keeps no text in a variable of outside"):
    refused(
      { val n = define("n", 0); forEach("t", allArgs)(t => n := parseNum(t) orElse continueLoop()) },
      NonTerminatingFallback
    )(
      "continueLoop leaves the fallback of parseNum",
      "n := checked"
    )
    refused(
      { val n = define("n", 0); loopWhile(yes)(n := parseNum(outside) orElse breakLoop()) },
      NonTerminatingFallback
    )("breakLoop leaves")
    refused(
      loopWhile(yes) {
        val n = define("n", 0)
        loopWhile(yes)(n := parseNum(outside) orElse breakLoop())
      },
      NonTerminatingFallback
    )()
    refused(
      loopWhile(yes)(define("n", parseNum(outside) orElse loopWhile(yes)(breakLoop()))),
      NonTerminatingFallback
    )("can go on after the orElse")
    accepted(loopWhile(yes)(define("n", parseNum(outside) orElse breakLoop())))
    accepted(loopWhile(yes) {
      val n = define("n", 0)
      loopWhile(yes)(n := parseNum(outside) orElse breakLoop(2))
    })
    accepted { val n = define("n", 0); loopWhile(yes)(n := parseNum(outside) orElse { n := 0; breakLoop() }) }
    accepted {
      val n = define("n", 0); loopWhile(yes)(n := parseNum(outside) orElse { loopWhile(yes)(breakLoop()); exit(1) })
    }

  test("ES020: branches end a fallback only if every one of them does"):
    def fallback(body: Body): Body = define("n", parseNum(outside) orElse body)
    refused(fallback(when(yes)(exit(1))), NonTerminatingFallback)()
    refused(fallback(when(yes)(exit(1)).elif(yes)(exit(1))), NonTerminatingFallback)()
    refused(fallback(when(yes)(exit(1)).otherwise(sh(trueCmd))), NonTerminatingFallback)()
    refused(fallback(when(yes)(sh(trueCmd)).otherwise(exit(1))), NonTerminatingFallback)()
    refused(fallback(matchOn(outside)(caseOf(lit("a"))(exit(1)))), NonTerminatingFallback)()
    refused(fallback(matchOn(outside)(caseOf(lit("a"))(()), caseOf(glob("*"))(exit(1)))), NonTerminatingFallback)()
    refused(fallback(subshell()(exit(1))), NonTerminatingFallback)()
    // If the file cannot be opened, some shells go on.
    refused(fallback(when(yes, Redirect.stdoutTo(path("f")))(exit(1)).otherwise(exit(1))), NonTerminatingFallback)()
    refused(
      fallback(matchOn(outside, Redirect.stdoutTo(path("f")))(caseOf(glob("*"))(exit(1)))),
      NonTerminatingFallback
    )()
    refused(fallback(group(Redirect.stdoutTo(path("f")))(exit(1))), NonTerminatingFallback)()
    refused(fallback(group()(sh(trueCmd))), NonTerminatingFallback)()
    refused(fallback(group()(subshell()(exit(1)))), NonTerminatingFallback)()
    refused(fallback(group()(exit(5 / unsafeNonZero(argCount)))), NonTerminatingFallback)()
    accepted(fallback(group()(exit(1))))
    accepted(fallback(group()(when(yes)(group()(exit(1))).otherwise(exit(2)))))
    accepted(fallback(when(yes)(exit(1)).elif(yes)(exit(2)).otherwise(exit(3))))
    accepted(fallback(matchOn(outside)(caseOf(lit("a"))(exit(1)), caseOf(lit("b"), glob("*"))(exit(1)))))

  test("ES020: a division that Bash could skip is refused anywhere in a fallback"):
    val half = 5 / unsafeNonZero(argCount)
    refused(define("n", parseNum(outside) orElse { sh(echo(half)); exit(1) }), NonTerminatingFallback)("define first")
    refused(define("n", parseNum(outside) orDefault { sh(echo(half)); 1 }), NonTerminatingFallback)()
    refused(define("n", parseNum(outside) orElse when(half > 1)(exit(1)).otherwise(exit(1))), NonTerminatingFallback)()
    accepted { val h = define("h", half); define("n", parseNum(outside) orElse { sh(echo(h)); exit(1) }) }

  for shell <- ShellMatrix.shells do
    test(s"a definition that is left out changes nothing (${shell.id})"):
      def script = posix:
        val a = define("a", 1)
        define("b", a + 1)
        forEach("i", 1, 2) { i => define("c", str"$i"); when(i === 2)(define("d", 1)); sh(show(i)) }
        define("last", 1)
      val without = ShRunner.runScript(script, shell, config = CompileConfig(deadCodeElimination = Some(false)))
      assert(ShRunner.runScript(script, shell) == without && without.stdout == "<1>\n<2>\n")

  test("CR-2: every check reports, whatever the others found"):
    var kept: Option[Var[Num]] = None
    def script = posix:
      val line = define("line", "")
      when(yes) { kept = Some(define("n", 1)) }
      sh(echo(kept.get))
      define("line", "")
      sh(cmd("ls") | readLine(line))
      sh(cmd("cat").hereDoc(hereDocExpanded("EOF", str"$outside\nEOF")).redirectFd(Redirect.close(10)))
      define("m", parseNum(outside) orElse sh(trueCmd))
      define("alone", 1)
      breakLoop()
      exit(List(256).head)
      sh(trueCmd)
    val config =
      CompileConfig(protectiveOptions = ProtectiveOptions(pipefail = Some(true)), failOnUnusedPureVars = true)
    val codes = List(
      HeredocCollision, UnreachableStmt, InvalidControlFlow, CrossScopeVarLeak, UnusedPureVar, TargetBoundaryViolation,
      ReadInPipeline,
      DuplicateLocalVar, InvalidExitCode, InvalidRedirectFd, NonTerminatingFallback,
    )
    val errors = HostAssert.assertFailsWith(script, config, codes*)
    assert(errors.map(_.toString) == HostAssert.assertFailsWith(script, config, codes*).map(_.toString))

  test("an elif or an otherwise follows its when directly"):
    var branch: Option[WhenBranch[Posix2017, Capability]] = None
    thrown(
      posix { branch = Some(when(yes)(())); sh(trueCmd); branch.get.otherwise(()) }
    )("must follow its when directly")
    thrown(posix { val w = when(yes)(()); w.otherwise(()); w.otherwise(()) })("must follow its when directly")

  test("patterns on which the shells do not agree are refused"):
    thrown(glob("[abc"))("a [ without its ]", "lit(...)")
    thrown(glob("[]"))("a [ without its ]")
    thrown(glob("[!]"))("a [ without its ]")
    thrown(glob("[^a]"))("Write [!...]")
    thrown(glob("[[:word:]]"))("a class that POSIX does not define")
    thrown(glob("[[.a.]]"))("a class")
    thrown(glob("[[=a=]]"))("a class")
    thrown(glob("a\u0000"))("NUL")
    for fine <- List("[]a]", "[!]a]", "[a^]", "[[]", "[[:alnum:]_]", "", "\\", "a]") do glob(fine)

  test("texts that a here-document cannot hold in every shell are refused, and a variable takes them"):
    thrown(hereDocExpanded("EOF", str"\u0001$outside"))("U+0001", "Give the text to a variable first")
    thrown(hereDocExpanded("EOF", envVar[Str]("X").orDefault("\"")))("double quote")
    thrown(hereDocExpanded("EOF", str"${capture(cmd("a", "b\\\nc")).unsafeInline}"))("a backslash at the end of a line")
    for bad <- List("it's", "\"", "(", ")", "`", "\\") do
      thrown(capture(cmd("cat").hereDoc(hereDocLiteral("EOF", bad))))("cannot find the end of such a capture")
      thrown(capture(cmd("cat").hereDoc(hereDocExpanded("EOF", str"$outside$bad"))))("cannot find")
      if bad != "\"" then
        thrown(capture(cmd("cat").hereDoc(hereDocExpanded("EOF", outside.orDefault(bad)))))("cannot find")
    capture(cmd("cat").hereDoc(hereDocExpanded("EOF", str"a $outside")))
    accepted { val t = define("t", "\u0001 \""); sh(cmd("cat").hereDoc(hereDocExpanded("EOF", t))) }
    hereDocLiteral("EOF", "\u0001")

  test("a variable that the shell keeps for itself is not changed or removed"):
    for name <- List(envVar[Str]("UID"), envVar[Str]("PPID")) do
      thrown(posix(name := "1"))("read-only in Bash")
      thrown(posix(unsetEnv(name)))("cannot be removed")
      thrown(name.assignDefault("1"))("read-only in Bash")
    thrown(posix(envVar[Str]("PWD") := "/x"))("the shell sets it for its own use")
    accepted(exportVar(envVar[Str]("PWD")))

  test("shift drops no negative number of arguments"):
    thrown(posix(shift(-1)))("must not be negative")
    accepted(shift(0))
