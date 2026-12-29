package emitsh.test

import emitsh.ast.CompilationUnit
import emitsh.compiler.{CompileConfig, ErrorCode, ScriptError, EmitSh}

/** Assertions about what a script compiles to. They start no process (VR-7). They throw AssertionError, which every
  * test framework reports as a failure.
  */
object HostAssert:
  /** The shell text of a script that must compile. */
  def assertCompiles(unit: CompilationUnit[?, ?], config: CompileConfig = CompileConfig.default): String =
    EmitSh.compile(unit, config) match
      case Right(shell) => shell
      case Left(errors) => fail(s"must compile, and has these errors:\n${describe(errors.toList)}")

  /** The errors of a script that must be refused for exactly these reasons, in any order; a code that stands
    * twice is expected twice.
    */
  def assertFailsWith(unit: CompilationUnit[?, ?], expectedCodes: ErrorCode*): List[ScriptError] =
    assertFailsWith(unit, CompileConfig.default, expectedCodes*)

  def assertFailsWith(
      unit: CompilationUnit[?, ?],
      config: CompileConfig,
      expectedCodes: ErrorCode*
  ): List[ScriptError] =
    EmitSh.compile(unit, config) match
      case Right(shell) => fail(s"must be refused with ${names(expectedCodes)}, and compiles to:\n$shell")
      case Left(errors) =>
        val found = errors.toList
        if names(found.map(_.code)) != names(expectedCodes) then
          fail(
            s"must be refused with ${names(expectedCodes)}, and is with ${names(found.map(_.code))}:\n${describe(found)}"
          )
        found

  /** Some error has this code, and a hint that says this. */
  def assertHint(errors: List[ScriptError], code: ErrorCode, hint: String): Unit =
    if !errors.exists(e => e.code == code && e.hint.contains(hint)) then
      fail(s"no ${names(List(code))} with the hint \"$hint\" in:\n${describe(errors)}")

  /** The script compiles to exactly this text. */
  def assertSnapshot(
      unit: CompilationUnit[?, ?],
      expectedShell: String,
      config: CompileConfig = CompileConfig.default
  ): Unit =
    same("the expected text", expectedShell, "the compiled script", assertCompiles(unit, config))

  /** The script compiles to the same bytes every time. `unit` is evaluated twice, so a script that is given as a
    * `def` or written in place is also built twice, and what differs between two builds shows too.
    */
  def assertDeterministic(unit: => CompilationUnit[?, ?], config: CompileConfig = CompileConfig.default): Unit =
    same("the first run", assertCompiles(unit, config), "the second run", assertCompiles(unit, config))

  private def same(nameA: String, a: String, nameB: String, b: String): Unit =
    if a != b then
      val (linesA, linesB) = (a.split("\n", -1).toList, b.split("\n", -1).toList)
      val at               = linesA.map(Some(_)).zipAll(linesB.map(Some(_)), None, None).indexWhere(_ != _)
      def line(lines: List[String]) = lines.lift(at).fold("(no such line)")(l => s"\"$l\"")
      fail(
        s"$nameA and $nameB differ at line ${at + 1}:\n  ${line(linesA)}\n  ${line(linesB)}\n--- $nameA\n$a\n--- $nameB\n$b"
      )

  private def names(codes: Seq[ErrorCode]): String =
    if codes.isEmpty then "no code" else codes.map(c => s"${c.id} $c").sorted.mkString(", ")

  private def describe(errors: List[ScriptError]): String =
    errors.map(e => s"  ${e.code.id} ${e.code} at ${e.context}: ${e.message}. ${e.hint}").mkString("\n")

  private def fail(message: String): Nothing = throw AssertionError(message)
