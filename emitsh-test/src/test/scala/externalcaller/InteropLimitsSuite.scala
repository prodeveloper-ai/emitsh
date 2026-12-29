package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.{run as sh, *}
import emitsh.test.HostAssert

/** Ways past the checks of raw code: each is refused, and its plain form is not. */
class InteropLimitsSuite extends AnyFunSuite:
  import ControlFlowSuite.{Body, posix}
  import ErrorCode.*

  private val P       = Target.Posix2017
  private val outside = arg[Str](1)
  private val legacy  = P.externShFn0[Str]("legacy")
  private val yes     = succeeds(trueCmd)
  private val takes   = P.shFn1[Num, Str]("takes")(n => sh(echo(n + 1)))
  private val wraps   = P.shFn0[Str]("wraps")(sh(legacy()))

  private def refused(body: Body, code: ErrorCode)(says: String*): Unit =
    val errors = HostAssert.assertFailsWith(posix(body), code)
    for text <- says do assert(errors.exists(e => s"${e.message} ${e.hint}".contains(text)), s"no \"$text\" in $errors")

  private def accepted(body: Body): String = HostAssert.assertCompiles(posix(body))

  private def refusal(code: => Any): String = intercept[IllegalArgumentException](code).getMessage

  test("SR-10: code from outside can leave a loop or start its next round, and a number is in doubt there"):
    val foreign = List[Body](
      unsafeRawSh("n=$1; break"),
      unsafeRawSh("n=$1; continue"),
      source(path("./breaks.sh")),
      sh(legacy()),
      sh(wraps()),
      sh(cmd("eval", outside)),
    )
    for (change, i) <- foreign.zipWithIndex do
      withClue(i):
        refused({ val n = define("n", 1); loopWhile(yes) { change; n := 0 }; sh(echo(n + 1)) }, UncheckedNumRead)()
        refused({ val n = define("n", 1); loopWhile(yes) { sh(echo(n + 1)); change; n := 0 } }, UncheckedNumRead)()
        refused(
          { val n = define("n", 1); forEach("i", "a") { _ => loopWhile(yes)(change); n := 0 }; sh(echo(n + 1)) },
          UncheckedNumRead
        )()
        accepted { val n = define("n", 1); loopWhile(yes) { change; n := 0; sh(echo(n + 1)) } }
        refused(
          { val n = define("n", 1); forEachFile("f", path("/"), glob("*")) { _ => change; n := 0 }; sh(echo(n + 1)) },
          UncheckedNumRead
        )()
        refused(
          { val n = define("n", 1); forEachFile("f", path("/"), glob("*")) { _ => sh(echo(n + 1)); change } },
          UncheckedNumRead
        )()
        refused(
          { val n = define("n", 1); change; forEachFile("f", path("/") / n, glob("*"))(_ => ()) },
          UncheckedNumRead
        )()
        accepted { val n = define("n", 1); loopWhile(yes)(change); n := 0; sh(echo(n + 1)) }
        accepted { val n = define("n", 1); loopWhile(yes) { subshell()(change); n := 0 }; sh(echo(n + 1)) }

  test("SR-10: a loop checks its number at the start of a round, and not after the code from outside"):
    accepted {
      val n = define("n", 1)
      loopWhile(yes) {
        n := parseNum(n) orElse exit(1)
        when(n >= 5)(breakLoop())
        n := n + 1
        sh(legacy())
      }
    }

  test("what runs in a copy of the shell cannot leave the loop around it"):
    val copies = List[Body](
      subshell()(sh(legacy())),
      { val _ = background("job", legacy()) },
      sh(legacy() | cmd("cat")),
      { val text = define("text", capture(legacy()) orElse exit(1)); sh(echo(text)) },
    )
    for copy <- copies do
      accepted { val n = define("n", 1); loopWhile(n < 5) { copy; n := n + 1 }; sh(echo(n + 1)) }

  test("ES021: raw code that has the name of a function which takes a number is refused, wherever the name stands"):
    for text <- List(
        "x=$(takes \"$1\")",
        "(takes \"$1\")",
        "trap 'takes \"$1\"' EXIT",
        "f() { command takes 1; }",
        "x=takes",
        "echo \"`takes $1`\"",
      )
    do refused({ sh(takes(1)); unsafeRawSh(text) }, ExportedNumParam)("Take a Str")
    refused({ sh(takes(1)); sh(echo(unsafeRawExpr[Str]("\"$(takes \"$1\")\""))) }, ExportedNumParam)("Take a Str")
    refused({ sh(takes(1)); sh(cmd("eval", "takes $1")) }, ExportedNumParam)("Take a Str")
    accepted { sh(takes(1)); unsafeRawSh("mistakes; takes_more"); sh(echo("takes")) }

  test("SR-10: a trap in shell code that goes on is refused in a script with a number"):
    val traps = List[Body](
      unsafeRawSh("trap 'n=\"$1\"' INT"),
      unsafeRawSh("if true; then trap 'n=\"$1\"' USR1; fi"),
      unsafeRawSh("trap 'n=\"$1\"' \"$2\""),
      sh(cmd("trap", wraps.name, "INT")),
      sh(cmd("trap", "n=$1", "INT")),
      sh(cmd("trap", outside, "INT")),
    )
    for (trap, i) <- traps.zipWithIndex do
      withClue(i):
        refused({ val n = define("n", 1); trap; n := 1; sh(echo(n + 1)) }, UncheckedNumRead)("onTrap")
        accepted { val n = define("n", "1"); trap; sh(echo(n)) }
    val plain = P.shFn0[Str]("plain")(sh(echo("a")))
    val ends  = P.shFn0[Str]("ends") { sh(legacy()); exit(1) }
    for trap <- List[Body](
        unsafeRawSh("trap 'echo end' EXIT"),
        unsafeRawSh("trap - INT; trap '' TERM"),
        sh(cmd("trap", plain.name, "INT")),
        sh(cmd("trap", ends.name, "INT")),
        sh(cmd("trap", "exit 1", "INT")),
      )
    do accepted { trap; val n = define("n", 1); sh(echo(n + 1)) }

  test("SR-10: a builtin with raw code among its arguments could change any variable"):
    for name <- List("export", "readonly", "unset", "read", "eval", "set") do
      val script = posix { val n = define("n", 1); sh(cmd(name, unsafeRawExpr[Str]("n=\"$1\""))); sh(echo(n + 1)) }
      val errors = EmitSh.compile(script).left.toOption.toList.flatMap(_.toList)
      assert(
        errors.exists(e => e.code == UncheckedNumRead && e.message.contains(s"is used after cmd(\"$name\"")),
        (name, errors)
      )
    refused(
      { val n = define("n", 1); sh(cmd("printf", unsafeRawExpr[Str]("{-v,n,x}"))); sh(echo(n + 1)) },
      UncheckedNumRead
    )()
    accepted { val n = define("n", 1); sh(cmd("grep", unsafeRawExpr[Str]("n=\"$1\""))); sh(echo(n + 1)) }
    accepted { val n = define("n", 1); sh(cmd("printf", "%s\\n", unsafeRawExpr[Str]("\"$1\""))); sh(echo(n + 1)) }

  test("the name of a program is no raw code, as it could be any word that the shell knows"):
    for text <- List("trap", "exec", "shift", "if", "{", "eval", "n=$1", "\"$tool\"") do
      val raw = unsafeRawExpr[Path](text)
      for call <- List[() => Command[Str]](
          () => cmd(raw, "-", "EXIT"),
          () => cmd("command", raw, "a"),
          () => cmd("builtin", "--", raw),
        )
      do refused(sh(call()), HygieneCollision)("unsafeRawSh")
    accepted(sh(cmd(arg[Path](1), unsafeRawExpr[Str]("*"))))

  test("SR-10: a plain command with the name of a function in raw code is a call of that"):
    val log: Body = unsafeRawSh("log() { n=\"$1\"; }")
    refused({ log; val n = define("n", 1); sh(cmd("log", outside)); sh(echo(n + 1)) }, UncheckedNumRead)("\"log\"")
    val calls = P.shFn0[Str]("calls")(sh(cmd("log", "a")))
    refused({ log; val n = define("n", 1); sh(calls()); sh(echo(n + 1)) }, UncheckedNumRead)()
    accepted { log; val n = define("n", 1); sh(cmd("other", outside)); sh(echo(n + 1)) }

  test("ES022: raw code cannot give a variable a property that makes Bash calculate with its later values"):
    for text <-
        List("declare -i k", "typeset -gi k", "local -xi k", "declare -n k=n", "declare \"$opts\" k", "readonly -i k")
    do refused({ unsafeRawSh(text); define("k", outside); () }, UncheckedNumRead)("later")
    for text <- List("declare -a k", "declare -x k", "(declare -i k)", "declare k=\"$1\"", "export k") do
      accepted { unsafeRawSh(text); define("k", outside); () }

  test("raw code says which variable it changes, also with a value that nobody knows"):
    val guard = CompileConfig(emitCommandGuard = true)
    HostAssert.assertFailsWith(posix(unsafeRawSh("export PATH=\"$1\"")), guard, TargetBoundaryViolation)
    HostAssert.assertCompiles(posix(unsafeRawSh("export WAY=\"$1\"")), guard)

  test("ES006: an alias would change the lines that come after it"):
    refused(unsafeRawSh("alias printf=true"), HygieneCollision)("alias")
    refused(sh(cmd("alias", "ll=ls -l")), HygieneCollision)("alias")
    accepted(unsafeRawSh("unalias -a; (alias a=b)"))

  test("ES006: any mention of a variable that a function has under another name is taken for a use"):
    for text <- List(
        "read dir",
        "for dir in a; do :; done",
        "echo $((dir + 1))",
        "unset dir",
        "export dir",
        "dir[1]=a",
        "echo ${#dir}",
        "echo dir",
      )
    do
      val f      = P.shFn0[Str]("f") { define("dir", "a"); unsafeRawSh(text) }
      val errors = HostAssert.assertFailsWith(posix(sh(f())), HygieneCollision)
      assert(errors.exists(_.hint.contains("Write _f_dir")), errors)

  test("ES012: a temporary file of raw code is audited wherever it is made"):
    for body <- List[Body](
        { define("f", unsafeRawExpr[Str]("$(mktemp)")); () },
        sh(echo(unsafeRawExpr[Str]("\"`mktemp`\""))),
        unsafeRawSh("f=\"$(mktemp -d)\""),
        unsafeRawSh("f() { x=$(mktemp); }"),
      )
    do refused(body, TempDirWithoutCleanup)("mktempDir")
    accepted { define("f", unsafeRawExpr[Str]("$(my-mktemp-list)")); () }

  // The order in which the shell comes to things --------------------------------------------------------------

  test("SR-10: each branch starts with what the conditions before it have changed"):
    refused({ val n = define("n", 1); when(succeeds(legacy()))(n := 0).otherwise(sh(echo(n))) }, UncheckedNumRead)()
    accepted { val n = define("n", 1); when(yes)(sh(legacy())).otherwise(sh(echo(n))) }

  test("SR-10: a value that is matched, and the redirections of a group, are read with what came before"):
    refused({ val n = define("n", 1); sh(legacy()); matchOn(n)(caseOf(glob("*"))(sh(trueCmd))) }, UncheckedNumRead)()
    refused(
      { val n = define("n", 1); sh(legacy()); group(Redirect.stdoutTo(path("/tmp") / str"$n"))(sh(trueCmd)) },
      UncheckedNumRead
    )()

  test("SR-10: the variable of a loop and the number of a job are new values"):
    accepted { forEach("i", 1, 2) { i => sh(echo(i + 1)); sh(legacy()) } }
    accepted {
      sh(legacy())
      val job = background("job", cmd("sleep", "1"))
      sh(echo(job))
      waitFor(job)
    }

  test("raw code that waits or reads meets a trap that goes on, as the statements of emitsh do"):
    for text <- List("read -r x", "wait") do
      refused({ onTrap(Signal.INT)(sh(echo("a"))); unsafeRawSh(text) }, TrapConflict)("goes on after its trap")
      accepted { onTrap(Signal.INT)(exit(1)); unsafeRawSh(text) }

  test("a trap in raw code runs a function of Bash that it names, wherever the script is"):
    val shows = Target.Bash32.shFn0[Str]("shows")(sh(echo(envVar[Str]("word"))))
    val holds = Target.Bash32.shFn0[Str]("holds") { define("word", "a"); sh(cmd("sleep", "1")) }
    def script = Target.Bash32.script { unsafeRawSh("trap shows EXIT", shows); sh(holds()) }
    HostAssert.assertFailsWith(script, HygieneCollision)
    HostAssert.assertCompiles(Target.Bash32.script { unsafeRawSh("shows", shows); sh(holds()) })

  test("raw code reads the status before it in either form, so nothing comes between"):
    for text <- List("echo $?", "echo ${?}") do
      val loops =
        Target.Bash32.shFn0[Str]("loops") { sh(cmd("ls") || trueCmd); forEach("item", "a")(_ => unsafeRawSh(text)) }
      val shell = HostAssert.assertCompiles(Target.Bash32.script(sh(loops())))
      assert(shell.indexOf("local item") < shell.indexOf("ls ||"), shell)

  test("a capture in raw code, in either form, can fail as an assignment"):
    val f = (text: String) =>
      P.shFn0[Str]("f") { define("x", unsafeRawExpr[Str](text)); sh(echo("a")) }
    for text <- List("$(false)", "`false`") do
      assert(accepted(sh(f(text)())).contains(s"_f_x=$text || return"), text)
    assert(!accepted(sh(f("${1#a}")())).contains("_f_x=${1#a} ||"))

  test("raw code with a quote cannot stand in a here-document of a capture, which Bash 3.2 cannot read"):
    def captures(raw: String) =
      capture(cmd("cat").hereDoc(hereDocExpanded(
        "EOF",
        str"${capture(cmd("ls", unsafeRawExpr[Str](raw))).unsafeInline}"
      )))
    assert(refusal(captures("'a b'")).contains("Bash 3.2"))
    accepted { define("x", captures("*").unsafeInline); () }

  test("IR-3: what the shells read in different ways is refused, with what to write instead"):
    val texts = List(
      "cat <<EOF\nfoo\\\nEOF"          -> "<<'EOF'",
      "cat <<EOF\n$(ls\nEOF"           -> "here-document",
      "cat <<EOF\n${x\nEOF"            -> "here-document",
      "cat <<EOF\n`ls\nEOF"            -> "here-document",
      "cat <<EOF\n${x:-\"a\"}\nEOF"    -> "quote",
      "cat <<$'E'\na\nE"               -> "delimiter",
      "cat <<E\"O\"F\na\nEOF"          -> "delimiter",
      "cat <<EOF \"a\nb\"\nEOF"        -> "here-document",
      "x=$(cat <<EOF\na\nEOF\n)"       -> "here-document",
      "echo $'a\\'b'"                  -> "$'",
      "echo $[1 + 2]"                  -> "$((",
      "x=`echo \\`echo a\\``"          -> "$(",
      "echo `echo \"`\"`"              -> "double quote",
      "echo \"`echo \"a\"`\""          -> "$(",
      "echo \"${x#'}\""                -> "quote",
      "echo \"${x:-'}\""               -> "quote",
      "echo \"${x:-\"}\"}\""           -> "quote",
      "echo a\\\nb"                    -> "blank before",
      "true &\\\n& true"               -> "blank before",
      "echo \"$\\\n(ls)\""             -> "backslash",
      "echo $(ls # it's\n)"            -> "comment",
      "echo $(case a in a) ls;; esac)" -> "(pattern)",
      "echo $((ls); ls)"               -> "$( (",
      "((ls); ls)"                     -> "( (",
      "[[ a <<E ]]"                    -> "here-document",
      "((a <<E))"                      -> "here-document",
      "echo $((1 +\n2))"               -> "new line",
      "echo ${x:-<(ls)}"               -> "process substitution",
      "[[ a #b ]]\n]]"                 -> "\"#\"",
      "[[ a\n]]"                       -> "one line",
      "[[ <(ls) ]]"                    -> "one line",
      "[[ a && { ]]"                   -> "start of a statement",
      "@()"                            -> "nothing follows the \"@()\"",
      "echo $(( #a))"                  -> "comment",
      "a=(b;c)"                        -> "without quotes",
      "a=([b)"                         -> "\"[\" of an array",
      "(ls) a["                        -> "right after the end",
      "[[ a && ! { ]]"                 -> "start of a statement",
      "{ >f }"                         -> "has no \"}\"",
      "echo $(f())"                    -> "nothing follows the \"f()\"",
      "x=1 (ls)"                       -> "where the shell expects none",
      "{ a; } <(ls)"                   -> "process substitution",
      "ls a<(ls)"                      -> "Put a blank before it",
      "[[ ( a ]]"                      -> "\"(\" in it has no end",
      "x=$(ls \\ #a)"                  -> "Quote it",
      "echo ${x\\'}"                   -> "name of a variable",
      "ls < #a"                        -> "nothing follows",
      "((case x in ))"                 -> "start of a statement",
      "echo $${x}"                     -> "bracket",
      "echo ${x:-(}"                   -> "parenthesis",
    )
    for (text, why) <- texts do
      val said = refusal(posix(unsafeRawSh(text)))
      assert(said.contains(why), (text, said))
    for good <- List(
        "cat <<EOF\n$x ${x} $(date) `date` $((1 + 1)) \\$ it's \"\nEOF",
        "cat <<'EOF'\nfoo\\\n$(ls ${x `a\nEOF",
        "cat <<\\EOF\n$(\nEOF",
        "echo a \\\n  b",
        "echo \"${x%\"$y\"}\" ${x#'}'} \"a \\\nb\"",
        "echo $'a\\tb'",
        "[[ ($1 == a* || $1 == @(b|c)) && $1 < d ]]",
        "a=(b $c 'd e' [4]=f) # g",
        "echo $((16#ff + $#)) $$",
        "x=$(case a in (a) ls;; esac)",
        "echo $( (ls); ls) `ls -a`",
      )
    do accepted(unsafeRawSh(good))
