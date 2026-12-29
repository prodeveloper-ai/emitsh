package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.bash32.*
import emitsh.test.HostAssert

/** What is refused about a loop over files, each beside what is accepted. */
class FilesChecksSuite extends AnyFunSuite:
  import ControlFlowSuite.{Body, posix}
  import ErrorCode.*

  private val dir = path("/tmp")

  private def refusal(body: Body): String = intercept[IllegalArgumentException](posix(body)).getMessage

  private def accepted(body: Body): String = HostAssert.assertCompiles(posix(body))

  private def files(folder: Expr[Path], pattern: Pattern = glob("*")): Body =
    forEachFile("file", folder, pattern)(_ => ())

  test("FR-31: the pattern is one for names, and no name"):
    for text <- List("a/*", "/*", "*/", "*/*.log", "[/]", "[!/]*") do
      assert(refusal(files(dir, glob(text))).contains("has a slash"), text)
    for pattern <- List(glob("a.log"), glob(""), glob("."), glob(".."), lit("*.log"), lit("a")) do
      assert(refusal(files(dir, pattern)).contains("when(exists(dir / \"name\"))"))
    assert(refusal(files(dir, glob("[^a]*"))).contains("starts a set with ^"))
    for text <- List("*", "a?", "[a]", "*.log", ".*") do accepted(files(dir, glob(text)))

  test("FR-31: the folder is a value that the script can find to be empty"):
    val value = envVar[Path]("DIR")
    for folder <- List[Expr[Path]](path(""), value.orDefault(path("")), value.assignDefault(path(""))) do
      assert(refusal(files(folder)).contains("can be an empty text"))
    // This is /etc without DIR, and no empty text.
    for folder <- List[Expr[Path]](value.orDefault(path("")) / "etc", value.assignDefault(path("")) / "etc") do
      val says = refusal(files(folder))
      assert(says.contains("could be empty") && !says.contains("empty text") && says.contains("the whole path"), says)
    assert(accepted { val etc = define("etc", value.orDefault(path("")) / "etc"); files(etc) }
      .contains("etc=\"${DIR:-}/etc\"\nfor file in \"${etc:?}\"/*; do"))
    assert(accepted(files(value.orDefault(dir) / "in")).contains("\"${DIR:-/tmp}/in\"/*"))
    assert(accepted(files(value.assignDefault(dir) / "in")).contains("\"${DIR:=/tmp}/in\"/*"))
    for folder <- List[Expr[Path]](
        capture(pwd()).unsafeInline,
        value.orDefaultUnset(dir),
        unsafeRawExpr[Path]("$DIR"),
        unsafeRawExpr[Path]("$DIR") / "a",
        value.orDefault(capture(pwd()).unsafeInline),
      )
    do assert(refusal(files(folder)).contains("could be empty"))
    assert(intercept[IllegalArgumentException](Target.Bash32.script {
      val dirs = defineArray("dirs", dir)
      forEachFile("file", dirs(0), glob("*"))(_ => ())
    }).getMessage.contains("define first"))
    assert(accepted { val given_ = define("given", capture(pwd()) orElse exit(1)); files(given_) }.contains(
      "\"${given:?}\"/*"
    ))
    assert(accepted(files(value.orDefault(dir))).contains("\"${DIR:-/tmp}\"/*"))
    assert(accepted(files(value.orDefault(arg[Path](1)))).contains("\"${DIR:-${1:?}}\"/*"))
    assert(accepted(files(scriptPath / "..")).contains("\"$0/..\"/*"))
    assert(accepted(files(dir / capture(pwd()).unsafeInline)).contains("/tmp/\"$(pwd -P)\"/*"))

  test("ES010: a script that looks for files does not change IFS, and leaves the patterns on"):
    def refused(body: Body)(says: String): Unit =
      for errors <- List(
          HostAssert.assertFailsWith(posix { body; files(dir) }, TargetBoundaryViolation),
          HostAssert.assertFailsWith(posix { body; sh(inFunction(dir)) }, TargetBoundaryViolation),
        )
      do assert(errors.forall(e => e.message.contains(says) && e.context == "script:main" && e.hint.nonEmpty), errors)
      accepted(body)
    refused { define("IFS", "*"); () }("changes IFS")
    refused(envVar[Str]("IFS") := "*")("changes IFS")
    refused(unsafeRawSh("IFS=*"))("changes IFS")
    for args <- List(
        List("-f"),
        List("-ef"),
        List("-e", "-f"),
        List("-o", "noglob"),
        List("-eo", "noglob"),
        List("-oe", "noglob"),
        List("-oo", "nounset", "noglob"),
        List("+e", "-f")
      )
    do refused(sh(cmd("set", args*)))("set -f")
    val option = envVar[Str]("OPTION")
    for args <- List[List[WordArg]](
        List(str"-$option"),
        List("-o", option),
        List("-e", option),
        List(option),
        List(allArgs),
        List("-oo", allArgs),
      )
    do refused(sh(cmd("set", args*)))("only the running script knows")
    for args <- List[List[WordArg]](
        List("-so", "noglob"),
        List("-s", "-o", "noglob"),
        List("-os", "nounset", "noglob"),
      )
    do refusedInBash(cmd("shopt", args*))("set -f")
    refusedInBash(cmd("shopt", "-so", option))("only the running script knows")
    refusedInBash(cmd("shopt", str"-$option", "noglob"))("only the running script knows")
    for args <- List[List[WordArg]](
        List("-uo", "noglob"),
        List("-o", "noglob"),
        List("-s", option),
        List("-so", "nounset"),
        List("-s", "extglob")
      )
    do
      HostAssert.assertCompiles(Target.Bash32.script { sh(cmd("shopt", args*)); files(dir) })
    refused(sh(cmd("command", "set", "-f")))("set -f")
    refused(unsafeRawSh("set -f"))("set -f")
    for body <- List[Body](
        sh(cmd("a").withEnv("IFS", "*")),
        sh(cmd("set", "-e")),
        sh(cmd("set", "+f")),
        sh(cmd("set", "-o", "nounset")),
        sh(cmd("set", "--", "-f")),
        sh(cmd("set", "a", "-f")),
        sh(cmd("set", "-", "-f")),
        sh(cmd("set", "--", envVar[Str]("OPTION"))),
        sh(cmd("set", str"a$argCount")),
        sh(cmd("set", "-o")),
        sh(cmd("set", "+o", "noglob")),
        sh(cmd("rm", "-f", "x")),
        setArgs("-f"),
      )
    do accepted { body; files(dir) }
    val changes = Target.Posix2017.shFn0[Str]("changes")(sh(cmd("set", "-f")))
    val errors  = HostAssert.assertFailsWith(posix { sh(changes()); files(dir) }, TargetBoundaryViolation)
    assert(errors.map(_.context) == List("fn:changes"))

  private val inFunction = Target.Posix2017.shFn1[Path, Str]("in_function")(files(_))

  private def refusedInBash(command: Command[Str])(says: String): Unit =
    val errors = HostAssert.assertFailsWith(
      Target.Bash32.script { sh(command); files(dir) },
      TargetBoundaryViolation
    )
    assert(errors.forall(_.message.contains(says)), errors)

  private val goes    = Target.Posix2017.shFn1[Path, Str]("goes")(to => sh(cd(to)))
  private val through = Target.Posix2017.shFn1[Path, Str]("through")(to => sh(goes(to)))
  private val stays   = Target.Posix2017.shFn1[Path, Str]("stays")(to => subshell()(sh(cd(to))))

  test("ES004: the body of a loop over a relative folder stays where it is"):
    type Go = Var[Path] => Builder[Posix2017, Capability] ?=> Unit
    val moving = List[(String, Go)](
      "cd"                     -> (d => sh(cd(d))),
      "cd before a command"    -> (d => sh(cd(d) && echo("a"))),
      "cd in a condition"      -> (d => when(succeeds(cd(d)))(())),
      "cd in a branch"         -> (d => when(isDir(d))(sh(cd(d)))),
      "cd in a group"          -> (d => group()(sh(cd(d)))),
      "cd in a loop"           -> (d => forEach("i", 1)(_ => sh(cd(d)))),
      "cd in another loop"     -> (d => forEachFile("f", path("/"), glob("*"))(_ => sh(cd(d)))),
      "cmd(\"cd\")"            -> (d => sh(cmd("cd", d))),
      "command cd"             -> (d => sh(cmd("command", "cd", d))),
      "a function"             -> (d => sh(goes(d))),
      "a function through"     -> (d => sh(through(d))),
      "raw code"               -> (_ => unsafeRawSh("cd /tmp || exit")),
      "a function in raw code" -> (_ => unsafeRawSh("goes /tmp", goes)),
    )
    val staying = List[(String, Go)](
      "a subshell" -> (d => subshell()(sh(cd(d)))),
      "a capture"  -> (d => { val at = define("at", capture(cd(d) && pwd()) orElse exit(1)); sh(echo(at)) }),
      "a function in a subshell" -> (d => subshell()(sh(through(d)))),
      "a subshell in a function" -> (d => sh(stays(d))),
      "a background job"         -> (d => { val job = background("job", goes(d)); waitFor(job) }),
      "a raw subshell"           -> (_ => unsafeRawSh("(cd /tmp && ls) || exit")),
    )
    val relative = List[(String, Builder[Posix2017, Capability] ?=> Expr[Path])](
      "a text"              -> path("proj"),
      "the current folder"  -> path("."),
      "an argument"         -> arg[Path](1),
      "the environment"     -> envVar[Path]("DIR"),
      "a variable"          -> define("from", arg[Path](1)),
      "a relative one"      -> define("from", path("proj")),
      "one that is changed" -> { val from = define("from", path("/srv")); from := arg[Path](1); from },
      "one that read fills" -> { val from = define("from", path("/srv")); sh(cmd("getopts", "a", "from")); from },
      "a default"           -> arg[Path](1).orDefault(path("/srv")),
      "a relative default"  -> { val from = define("from", path("/srv")); from.orDefault(path("proj")) },
      "a name after cd"     -> define("from", capture(cd(path("/srv")) && dirname(path("a"))) orElse exit(1)),
    )
    val absolute = List[(String, Builder[Posix2017, Capability] ?=> Expr[Path])](
      "a text"                -> path("/srv"),
      "a text and a name"     -> path("/srv") / arg[Str](1),
      "a variable"            -> define("from", path("/srv")),
      "a variable and a name" -> { val from = define("from", path("/srv")); from / "a" },
      "a variable of another" -> { val a = define("a", path("/srv")); define("from", a / "b") },
      "one that goes up"      -> { val from = define("from", path("/srv")); from := from / ".."; from },
      "pwd"                   -> define("from", capture(pwd()) orElse exit(1)),
      "pwd after cd"          -> define("from", capture(cd(arg[Path](1)) && pwd()) orElse exit(1)),
      "two that are absolute" -> { val from = define("from", path("/srv")); from.orDefault(path("/a")) },
      "orFail of a variable"  -> { val from = define("from", path("/srv")); from.orFail("none") },
    )
    for (what, folder) <- relative do
      withClue(what):
        val errors = HostAssert.assertFailsWith(
          posix { val from = folder; forEachFile("d", from, glob("*"))(d => sh(cd(d))) },
          InvalidControlFlow
        )
        assert(errors.forall(e => e.hint.contains("subshell()") && e.hint.contains("capture(cd(dir) && pwd())")))
        accepted { val from = folder; forEachFile("d", from, glob("*"))(d => subshell()(sh(cd(d)))) }
    for (what, folder) <- absolute do
      withClue(what)(accepted { val from = folder; forEachFile("d", from, glob("*"))(d => sh(cd(d))) })
    for (what, go) <- moving do
      withClue(what):
        HostAssert.assertFailsWith(posix(forEachFile("d", path("proj"), glob("*"))(d => go(d))), InvalidControlFlow)
        accepted(forEachFile("d", path("/srv"), glob("*"))(d => go(d)))
    for (what, go) <- staying do withClue(what)(accepted(forEachFile("d", path("proj"), glob("*"))(d => go(d))))
    // The path is absolute in the loop inside, because it is so in the one around it.
    accepted(forEachFile("d", path("/srv"), glob("*"))(d => forEachFile("f", d, glob("*"))(_ => sh(cd(d)))))
    accepted(forEach("d", path("/a"), path("/b"))(d => forEachFile("f", d, glob("*"))(_ => sh(cd(d)))))
    HostAssert.assertFailsWith(
      posix(forEach("d", path("/a"), path("b"))(d => forEachFile("f", d, glob("*"))(_ => sh(cd(d))))),
      InvalidControlFlow
    )
    // Before the loop and after it.
    accepted { sh(cd(path("a"))); forEachFile("d", path("proj"), glob("*"))(d => sh(echo(d))); sh(cd(path(".."))) }
    val inside = Target.Posix2017.shFn1[Path, Str]("inside")(from =>
      forEachFile("d", from, glob("*"))(d => sh(goes(d)))
    )
    val errors = HostAssert.assertFailsWith(posix(sh(inside(path("/srv")))), InvalidControlFlow)
    assert(errors.map(_.context) == List("fn:inside") && errors.head.message.contains("\"goes\""))

  test("ES004: the folder of mktempDir is absolute"):
    HostAssert.assertCompiles(Target.Posix2017.withCaps(Caps.mktemp).script {
      val tmp = mktempDir("work")
      forEachFile("d", tmp, glob("*"))(d => sh(cd(d)))
    })

  test("FR-31: a run of * is one *, also where Bash would go into subfolders for two"):
    for (text, shell) <- List("**" -> "/*", "***.log" -> "/*.log", "a**b*" -> "/a*b*", "[*]**" -> "/[*]*") do
      assert(accepted(files(dir, glob(text))).contains(s"for file in /tmp$shell; do"), text)

  test("CR-4: the body sees no status from before the loop, so a definition before it can be left out"):
    def script(loop: Body => Body) = accepted {
      define("unused", 1)
      loop { val status = defineLastStatus("status"); sh(echo(status)) }
    }
    assert(!script(body => forEachFile("file", dir, glob("*"))(_ => body)).contains("unused"))
    assert(script(body => forEach("item", "a")(_ => body)).contains("unused"))

  test("CR-4: a variable that is the folder of a loop is used"):
    assert(accepted { val from = define("from", dir); files(from) }.contains("from=/tmp"))
    HostAssert.assertCompiles(
      posix { val from = define("from", dir); files(from) },
      CompileConfig(failOnUnusedPureVars = true)
    )

  test("ES001: functions that differ in the folder or the pattern of a loop are two functions"):
    def made(folder: Expr[Path], pattern: String) =
      Target.Posix2017.shFn0[Str]("made")(forEachFile("file", folder, glob(pattern))(file => sh(echo(file))))
    HostAssert.assertCompiles(posix { sh(made(dir, "*")()); sh(made(dir, "*")()) })
    HostAssert.assertFailsWith(posix { sh(made(dir, "*")()); sh(made(dir, "?")()) }, DuplicateFnName)
    HostAssert.assertFailsWith(posix { sh(made(dir, "*")()); sh(made(dir / "a", "*")()) }, DuplicateFnName)

  test("IR-3: raw code in the folder of a loop is marked"):
    assert(accepted(files(dir / unsafeRawExpr[Str]("$x"))).contains("# emitsh:raw\nfor file in /tmp/$x/*; do"))
    assert(!accepted(files(dir)).contains("emitsh:raw"))
