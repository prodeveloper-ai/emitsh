package externalcaller

import org.scalactic.source.Position
import org.scalatest.ParallelTestExecution
import org.scalatest.funsuite.AnyFunSuite

/** What another package cannot reach, under every phase of the compiler (VR-1, SR-3). Each snippet is a run of the compiler, so the
  * tests run beside each other.
  */
class VisibilitySuite extends AnyFunSuite, ParallelTestExecution:
  private def errors(imports: String, code: String): List[String] =
    Scalac.errors(
      s"package someoneelse\nimport emitsh.*\n$imports\nobject Snippet:\n${code.linesIterator.map("  " + _).mkString("\n")}\n"
    )

  private def compiles(code: String, imports: String = "")(using Position): Unit =
    val found = errors(imports, code)
    assert(found == Nil, s"must compile: $code\n${found.mkString("\n")}")

  private def refused(code: String, reason: String, imports: String = "")(using Position): Unit =
    val found = errors(imports, code)
    assert(
      found.exists(_.replaceAll("\\s+", " ").contains(reason)),
      s"no \"$reason\" in the errors of: $code\n${found.mkString("\n")}"
    )

  test("import emitsh.* is enough for a script and a wrapper library"):
    compiles(
      """trait GitSha extends Str
        |trait Timeout extends Capability
        |object git:
        |  def head: Command[GitSha]           = ext.typedCmd[GitSha]("git", "rev-parse", "HEAD")
        |  def fetch(sha: Expr[GitSha])        = ext.silentCmd("git", "fetch", "--quiet", "origin", sha)
        |  def log(args: WordArg*)             = ext.typedCmd[Str]("git", ("log" +: args)*)
        |val empty: Expr[GitSha] = ext.typedLit[GitSha]("4b825dc")
        |val timeout: CapSpec[Timeout] = ext.declareCapability[Timeout]("timeout")
        |val fetched: AndOr[GitSha] = git.fetch(empty).discardAll && git.head
        |val piped: Pipeline[Str]   = git.log("-n", 1, allArgs).stderrToStdout | ext.typedCmd[Str]("head")
        |def helper()(using Builder[Posix2017, Mktemp & Timeout]): Unit = ()
        |val posix: Script[Posix2017, Capability & (Mktemp & Timeout)] =
        |  Target.Posix2017.withCaps(Caps.mktemp & timeout).script:
        |    helper()
        |val bash = Target.Bash32.script:
        |  ()
        |val ids: Vector[String] = posix.capIds
        |""".stripMargin
    )

  test("SR-3: the constructors of variables are out of reach"):
    val scope = "emitsh.Fixtures.textVar.ownerScopeId"
    refused(
      s"""val v = new Var[Str]("x", $scope)""",
      "private[emitsh] constructor Var can only be accessed from package emitsh"
    )
    refused(
      """val v = new EnvVar[Str]("X")""",
      "private[emitsh] constructor EnvVar can only be accessed from package emitsh"
    )
    refused(
      s"""val v = new ArrayVar[Str]("x", $scope)""",
      "private[emitsh] constructor ArrayVar can only be accessed from package emitsh"
    )
    refused(
      """val v = new PositionalParam[Path](1)""",
      "private[emitsh] constructor PositionalParam can only be accessed from package emitsh"
    )

  test("SR-3: a variable cannot be used before the line that defines it"):
    compiles("""val s = Target.Posix2017.script:
               |  val dir = define("dir", capture(cd(path("/tmp")) && pwd()) orElse exit(1))
               |  run(cmd("ls", "-l", dir / "sub", allArgs).withEnv("LC_ALL", "C"))
               |  dir := path("/")
               |  exit(0)""".stripMargin)
    refused(
      """val s = Target.Posix2017.script:
              |  run(cmd("ls", dir))
              |  val dir = define("dir", "/tmp")""".stripMargin,
      "forward reference to dir extends over the definition of dir"
    )
    refused(
      """val s = Target.Posix2017.script:
              |  val dir = define("dir", str"$dir/sub")""".stripMargin,
      "Recursive value dir needs type"
    )
    refused(
      """val s = Target.Posix2017.script:
              |  val dir: Var[Str] = define("dir", str"$dir/sub")
              |  run(pwd())""".stripMargin,
      "forward reference to dir extends over the definition of dir"
    )

  test("SR-3: a script cannot declare a variable without a value"):
    refused(
      """val s = Target.Posix2017.script { val dir = define("dir") }""",
      "missing argument for parameter value of method define"
    )

  test("the constructors behind a target are out of reach"):
    refused(
      """val t = new Target[Bash32, Mktemp](TargetId.Posix2017, Caps.mktemp)""",
      "private[emitsh] constructor Target can only be accessed from package emitsh"
    )
    refused(
      """val c = new CapSpec[Mktemp](Vector.empty)""",
      "private[emitsh] constructor CapSpec can only be accessed from package emitsh"
    )
    refused(
      """val e = new CapEntry("mktemp", None)""",
      "private[emitsh] constructor CapEntry can only be accessed from package emitsh",
      "import emitsh.target.CapEntry"
    )
    refused(
      """val b = new Builder[Bash32, Mktemp](TargetId.Bash32, Caps.none, null, null, None)""",
      "private[emitsh] constructor Builder can only be accessed from package emitsh"
    )
    refused(
      """val s = new Script[Bash32, Mktemp](TargetId.Bash32, Caps.none, null, Nil)""",
      "private[emitsh] constructor Script can only be accessed from package emitsh"
    )

  test("the constructors of commands and expressions are out of reach"):
    refused(
      """val c = new Command[Silent](null)""",
      "private[emitsh] constructor Command can only be accessed from package emitsh"
    )
    refused(
      """val c = new SilencedCmd(null)""",
      "private[emitsh] constructor SilencedCmd can only be accessed from package emitsh"
    )
    refused(
      """val c = new MergedCmd(null)""",
      "private[emitsh] constructor MergedCmd can only be accessed from package emitsh"
    )
    refused(
      """val c = new RedirectSpec(null)""",
      "private[emitsh] constructor RedirectSpec can only be accessed from package emitsh"
    )
    refused(
      """val c = new Capture[Path](null)""",
      "private[emitsh] constructor Capture can only be accessed from package emitsh"
    )
    refused(
      """val c = new WithFallback[Path](null, Nil)""",
      "private[emitsh] constructor WithFallback can only be accessed from package emitsh"
    )
    refused(
      """val c = new NumCheck(null, false)""",
      "private[emitsh] constructor NumCheck can only be accessed from package emitsh"
    )
    refused(
      """val c = new CheckedNum(null, false, null)""",
      "private[emitsh] constructor CheckedNum can only be accessed from package emitsh"
    )
    refused("""val e = new emitsh.types.WordExpr[Num](null)""", "can only be accessed from package emitsh")
    refused("""class Mine extends Expr[Num]""", "Cannot extend sealed trait Expr")
    refused("""class Mine extends Spread[Str]""", "Cannot extend sealed trait Spread")
    refused("""class Mine extends AndOr[Silent]""", "Cannot extend sealed trait AndOr")

  test("the constructors of conditions, patterns, branches and here-documents are out of reach"):
    def closed(name: String, call: String) =
      refused(s"val v = new $call", s"private[emitsh] constructor $name can only be accessed from package emitsh")
    closed("Cond", "Cond(null)")
    closed("Pattern", "Pattern(null)")
    closed("CaseBranch", "CaseBranch(Nil, Nil)")
    closed("HereDoc", "HereDoc(\"a b\", null)")
    closed("WhenBranch", "WhenBranch[Bash32, Mktemp](null, null)")
    refused("""val c = isDir(path("/")).node""", "private[emitsh] value node can only be accessed from package emitsh")
    refused(
      """def f(b: Builder[Posix2017, Capability]) = b.amend(null, null)""",
      "private[emitsh] method amend can only be accessed from package emitsh"
    )
    refused("""class Mine extends emitsh.types.WordOf[String, Num]""", "Cannot extend sealed trait WordOf")
    refused("""class Mine extends emitsh.types.Items[String, Num]""", "Cannot extend sealed trait Items")
    refused(
      """val m = Map("a" -> 1); val s = Target.Posix2017.script { when(true)(()) }""",
      "This is a Boolean of Scala"
    )

  test("the AST and the statements of a block are out of reach"):
    refused("""val w = new emitsh.ast.Word(Nil)""", "can only be accessed from package emitsh")
    refused(
      """def f(b: Builder[Posix2017, Capability]) = b.emit(null)""",
      "private[emitsh] method emit can only be accessed from package emitsh"
    )
    refused(
      """def f(b: Builder[Posix2017, Capability]) = b.complete(())""",
      "private[emitsh] method complete can only be accessed from package emitsh"
    )
    refused(
      """def f(s: Script[Posix2017, Capability]) = s.main""",
      "private[emitsh] value main can only be accessed from package emitsh"
    )

  test("a token of a macro cannot be made by hand"):
    val macros = "import emitsh.macros.{Checked, IdentMacro, LiteralMacro, TypeMacro}"
    compiles("""val n: Checked[IdentMacro.VarName, String] = IdentMacro.checkVarName[Posix2017]("ok")""", macros)
    refused(
      """val n: Checked[IdentMacro.VarName, String] = "1bad"""",
      "Required: emitsh.macros.Checked[emitsh.macros.IdentMacro.VarName",
      macros
    )
    refused(
      """val n: Checked[IdentMacro.FnName, String] = "if"""",
      "Required: emitsh.macros.Checked[emitsh.macros.IdentMacro.FnName",
      macros
    )
    refused(
      """val n: Checked[IdentMacro.NamespacePrefix, String] = "a b"""",
      "Required: emitsh.macros.Checked[emitsh.macros.IdentMacro.NamespacePrefix",
      macros
    )
    refused(
      """val n: Checked[IdentMacro.CapId[Mktemp], String] = "x"""",
      "Required: emitsh.macros.Checked[emitsh.macros.IdentMacro.CapId[",
      macros
    )
    refused(
      """val n: Checked[LiteralMacro.ExitCode, Int] = 300""",
      "Required: emitsh.macros.Checked[emitsh.macros.LiteralMacro.ExitCode",
      macros
    )
    refused(
      """val n: Checked[LiteralMacro.HereDocDelimiter, String] = "a b"""",
      "Required: emitsh.macros.Checked[emitsh.macros.LiteralMacro.HereDocDelimiter",
      macros
    )
    refused(
      """val n: Checked[LiteralMacro.AnsiCText, String] = "x"""",
      "Required: emitsh.macros.Checked[emitsh.macros.LiteralMacro.AnsiCText",
      macros
    )
    refused(
      """val d: Checked[LiteralMacro.Divisor, Int] = 0""",
      "Required: emitsh.macros.Checked[emitsh.macros.LiteralMacro.Divisor",
      macros
    )
    refused(
      """val r: Checked[TypeMacro.Readable[Num], String] = "arg"""",
      "Required: emitsh.macros.Checked[emitsh.macros.TypeMacro.Readable[",
      macros
    )
    refused(
      """val c: Checked[TypeMacro.Claimable[Num], String] = "x"""",
      "Required: emitsh.macros.Checked[emitsh.macros.TypeMacro.Claimable[",
      macros
    )
    refused(
      """val p: Checked[TypeMacro.CustomStr[Num], String] = "x"""",
      "Required: emitsh.macros.Checked[emitsh.macros.TypeMacro.CustomStr[",
      macros
    )

  test("a token of one kind or type does not pass for another"):
    val macros =
      "import emitsh.macros.{Checked, IdentMacro, TypeMacro}\ntrait GitSha extends Str\ntrait Timeout extends Capability"
    refused(
      """val n: Checked[IdentMacro.FnName, String] = IdentMacro.checkVarName[Posix2017]("if")""",
      "Required: emitsh.macros.Checked[emitsh.macros.IdentMacro.FnName",
      macros
    )
    compiles("""val e: Expr[GitSha] = ext.checkedLit(TypeMacro.checkCustomStr[GitSha]("x"))""", macros)
    refused(
      """val e: Expr[Num] = ext.checkedLit(TypeMacro.checkCustomStr[GitSha]("x"))""",
      "Required: emitsh.macros.Checked[emitsh.macros.TypeMacro.CustomStr[emitsh.types.Num]",
      macros
    )
    compiles("""val a = emitsh.dsl.checkedArg[Str](TypeMacro.checkReadable[Str]("arg"), 1)""", macros)
    refused(
      """val a = emitsh.dsl.checkedArg[Num](TypeMacro.checkReadable[Str]("arg"), 1)""",
      "Required: emitsh.macros.Checked[emitsh.macros.TypeMacro.Readable[emitsh.Num]",
      macros
    )
    refused(
      """val c = ext.checkedTypedCmd[Num](TypeMacro.checkClaimable[Silent]("typedCmd"), "x")""",
      "Required: emitsh.macros.Checked[emitsh.macros.TypeMacro.Claimable[emitsh.Num]",
      macros
    )
    refused(
      """val a = emitsh.dsl.checkedArg[Str](TypeMacro.checkClaimable[Str]("arg"), 1)""",
      "Required: emitsh.macros.Checked[emitsh.macros.TypeMacro.Readable[",
      macros
    )
    compiles("""val c = ext.checkedCapability[Timeout](IdentMacro.checkCapId[Timeout]("x"), None)""", macros)
    refused(
      """val c = ext.checkedCapability[Mktemp](IdentMacro.checkCapId[Timeout]("x"), None)""",
      "Required: emitsh.macros.Checked[emitsh.macros.IdentMacro.CapId[emitsh.Mktemp]",
      macros
    )

  test("a macro that refuses stops the real compiler too"):
    refused("""val e = ext.typedLit[Num]("x")""", "typedLit[Num] is refused")
    refused("""val c = ext.declareCapability[Mktemp]("x")""", "Mktemp belongs to emitsh")
    compiles("""val n = parseNum(arg[Str](1)); val c = ext.typedCmd[Path]("pwd"); val q = argCount / 2""")
    refused("""val n = arg[Num](1)""", "parseNum(arg[Str](1)) orElse exit(1)")
    refused("""val n = 50 / argCount""", "50 / unsafeNonZero(n) in place of 50 / n")
    refused("""val n = lastStatus""", "defineLastStatus(\"status\")")
    refused("""val c = cd(capture(pwd()))""", "define(\"x\", capture(...) orElse exit(1))")
    refused(
      """val c = summon[Conversion[Capture[Str], Expr[Nothing]]](capture(pwd()))""",
      "A capture cannot stand inside a word"
    )
    refused("val s = script:\n  ()", "A script must declare its target")
