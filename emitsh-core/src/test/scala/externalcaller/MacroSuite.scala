package externalcaller

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.macros.{IdentMacro, LiteralMacro}

/** The checks of names and literals: SR-5, SR-9, and the escapes of `$'...'`. */
class MacroSuite extends AnyFunSuite, CompileChecks:
  val dynamic: String = "na" + "me".trim
  val status: Int     = "abc".length

  test("SR-5: a checked name comes back unchanged"):
    assert(tokenValue(IdentMacro.checkVarName[Posix2017]("base_Dir2")) == "base_Dir2")
    assert(tokenValue(IdentMacro.checkFnName[Bash32]("_f")) == "_f")
    assert(tokenValue(IdentMacro.checkNamespace("git")) == "git")
    assert(tokenValue(IdentMacro.checkCapId[Timeout]("gnu-date.v9_4")) == "gnu-date.v9_4")

  test("SR-5: a name must be one that the shell can have"):
    refuses("""IdentMacro.checkVarName[Posix2017]("1st")""")(
      "\"1st\" is not a valid shell variable name",
      "must start with a letter"
    )
    refuses("""IdentMacro.checkVarName[Posix2017]("my-var")""")("\"my-var\" is not a valid shell variable name")
    refuses("""IdentMacro.checkVarName[Posix2017]("a\n")""")("is not a valid shell variable name")
    refuses("""IdentMacro.checkVarName[Posix2017]("zażółć")""")("is not a valid shell variable name")
    refuses("""IdentMacro.checkFnName[Posix2017]("")""")("\"\" is not a valid shell function name")
    refuses("""IdentMacro.checkNamespace("my lib")""")("\"my lib\" is not a valid namespace")

  test("SR-5: a name must be a literal"):
    refuses("IdentMacro.checkVarName[Posix2017](dynamic)")("a shell variable name must be a string literal")
    refuses("IdentMacro.checkFnName[Posix2017](dynamic)")("a shell function name must be a string literal")
    refuses("IdentMacro.checkNamespace(dynamic)")("a namespace must be a string literal")
    refuses("IdentMacro.checkCapId[Timeout](dynamic)")("a capability id must be a string literal")

  test("SR-5: the names of generated code are reserved"):
    refuses("""IdentMacro.checkVarName[Posix2017]("_emitsh_x")""")("reserved for code that emitsh generates")
    refuses("""IdentMacro.checkFnName[Posix2017]("_emitsh_cleanup")""")("reserved for code that emitsh generates")
    refuses("""IdentMacro.checkNamespace("_emitsh_")""")("reserved for code that emitsh generates")
    accepts("""IdentMacro.checkVarName[Posix2017]("emitsh_x")""")

  test("SR-5: a variable that Bash makes read-only is refused for every target"):
    refuses("""IdentMacro.checkVarName[Posix2017]("PPID")""")("\"PPID\" cannot be", "read-only in Bash")
    refuses("""IdentMacro.checkVarName[Bash32]("UID")""")("read-only in Bash")
    refuses("""IdentMacro.checkVarName[Posix2017]("EUID")""")("read-only in Bash")
    refuses("""IdentMacro.checkVarName[Bash32]("BASH_VERSINFO")""")("read-only in Bash")
    refuses("""IdentMacro.checkVarName[Posix2017]("BASHOPTS")""")("read-only in Bash")
    refuses("""IdentMacro.checkVarName[Bash32]("SHELLOPTS")""")("read-only in Bash")
    accepts("""IdentMacro.checkVarName[Posix2017]("IFS")""")

  test("SR-5: a variable that loses its value is refused"):
    refuses("""IdentMacro.checkVarName[Posix2017]("_")""")("\"_\" cannot be", "the shell sets it for its own use")
    refuses("""IdentMacro.checkVarName[Posix2017]("RANDOM")""")("the shell sets it for its own use")
    refuses("""IdentMacro.checkVarName[Posix2017]("OPTIND")""")("the shell sets it for its own use")
    refuses("""IdentMacro.checkVarName[Posix2017]("PWD")""")("the shell sets it for its own use")
    refuses("""IdentMacro.checkVarName[Bash32]("PIPESTATUS")""")("the shell sets it for its own use")
    refuses("""IdentMacro.checkVarName[Bash32]("LINES")""")("the shell sets it for its own use")
    refuses("""IdentMacro.checkVarName[Bash32]("BASH_REMATCH")""")("the shell sets it for its own use")
    accepts("""IdentMacro.checkVarName[Posix2017]("PATH")""")
    accepts("""IdentMacro.checkVarName[Posix2017]("random")""")

  test("SR-5: a name does not lead to one of generated code"):
    refuses("""IdentMacro.checkNamespace("_emitsh")""")("reserved for code that emitsh generates")
    refuses("""IdentMacro.checkNamespace("emitsh")""")("reserved for code that emitsh generates")
    refuses("""IdentMacro.checkNamespace("emitsh_git")""")("reserved for code that emitsh generates")
    refuses("""IdentMacro.checkFnName[Posix2017]("emitsh")""")("reserved for code that emitsh generates")
    refuses("""IdentMacro.checkFnName[Posix2017]("emitsh_f")""")("reserved for code that emitsh generates")
    accepts("""IdentMacro.checkNamespace("typed")""")
    accepts("""IdentMacro.checkFnName[Posix2017]("emitshell")""")

  test("SR-5: a function cannot take the name of a reserved word or a builtin that would win"):
    refuses("""IdentMacro.checkFnName[Posix2017]("done")""")("\"done\" cannot be", "a reserved word of the shell")
    refuses("""IdentMacro.checkFnName[Posix2017]("select")""")("a reserved word of the shell")
    refuses("""IdentMacro.checkFnName[Bash32]("coproc")""")("a reserved word of the shell")
    refuses("""IdentMacro.checkFnName[Posix2017]("export")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("local")""")("a builtin that Bash uses to declare variables")
    refuses("""IdentMacro.checkFnName[Posix2017]("source")""")("bash --posix")
    refuses("""IdentMacro.checkFnName[Posix2017]("[[")""")("is not a valid shell function name")
    accepts("""IdentMacro.checkFnName[Posix2017]("done_all")""")
    accepts("""IdentMacro.checkVarName[Posix2017]("done")""")

  test("SR-5: a function cannot take the name of any special builtin"):
    refuses("""IdentMacro.checkFnName[Posix2017]("break")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("continue")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("eval")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("exec")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("exit")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("export")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("readonly")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("return")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("set")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("shift")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("times")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("trap")""")("a special builtin of POSIX")
    refuses("""IdentMacro.checkFnName[Posix2017]("unset")""")("a special builtin of POSIX")

  test("a check reaches the literal through an inline method, as in the operations of the DSL"):
    accepts("""Target.Posix2017.script { define("ok", 1) }""")
    refuses("""Target.Posix2017.script { define("not ok", 1) }""")("\"not ok\" is not a valid shell variable name")
    refuses("""Target.Posix2017.script { define("UID", "0") }""")("read-only in Bash")
    refuses("Target.Posix2017.script { define(dynamic, 1) }")("must be a string literal")
    accepts("Target.Posix2017.script { emitsh.exit(255) }")
    refuses("Target.Posix2017.script { emitsh.exit(256) }")("exit status 256 is outside 0 to 255")

  test("SR-4: a variable of the environment can be read whatever its name, if it is a name"):
    accepts("""envVar[Path]("HOME")""")
    accepts("""envVar[Str]("UID")""")
    accepts("""envVar[Path]("PWD")""")
    refuses("""envVar[Str]("MY-VAR")""")("\"MY-VAR\" is not a valid name for an environment variable")
    refuses("envVar[Str](dynamic)")("must be a string literal")
    refuses("""envVar[Str]("_emitsh_x")""")("reserved for code that emitsh generates")

  test("FR-6: a command can be given a variable that a script cannot assign for itself"):
    accepts("""cmd("make").withEnv("PWD", "/x").withEnv("IFS", ",").withEnv("RANDOM", 4)""")
    refuses("""Target.Posix2017.script { define("PWD", "/x") }""")("the shell sets it for its own use")

  test("FR-6: a command cannot be given what the shell does not let through"):
    refuses("""cmd("id").withEnv("UID", 0)""")(
      "\"UID\" cannot be set for a command",
      "read-only in Bash",
      "through env"
    )
    refuses("""cmd("id").withEnv("SHELLOPTS", "x")""")("read-only in Bash")
    refuses("""cmd("id").withEnv("_", "x")""")("Bash uses the name itself and does not pass the value on")
    refuses("""cmd("id").withEnv("GROUPS", "x")""")("does not pass the value on")
    refuses("""cmd("id").withEnv("a b", "x")""")("\"a b\" is not a valid name for an environment variable")
    refuses("""cmd("id").withEnv(dynamic, "x")""")("must be a string literal")
    refuses("""cmd("id").withEnv("_emitsh_x", "x")""")("reserved for code that emitsh generates")

  test("SR-9: a literal exit status is 0 to 255"):
    accepts("LiteralMacro.checkExitCode(0)")
    accepts("LiteralMacro.checkExitCode(255)")
    refuses("LiteralMacro.checkExitCode(256)")("exit status 256 is outside 0 to 255")
    refuses("LiteralMacro.checkExitCode(-1)")("exit status -1 is outside 0 to 255")
    refuses("LiteralMacro.checkExitCode(200 + 100)")("exit status 300 is outside 0 to 255")

  test("SR-9: another exit status passes unchanged, for the compiler of the script to check"):
    assert(tokenValue(LiteralMacro.checkExitCode(status)) == 3)

  test("SR-9: a here-document's delimiter is a literal name"):
    accepts("""LiteralMacro.checkHereDoc("EOF")""")
    refuses("""LiteralMacro.checkHereDoc("E F")""")("\"E F\" is not a valid here-document delimiter")
    refuses("LiteralMacro.checkHereDoc(dynamic)")("a here-document delimiter must be a string literal")

  test("SR-9: a literal here-document has no line equal to its delimiter"):
    refuses("LiteralMacro.checkHereDoc(\"EOF\", \"one\\nEOF\\ntwo\")")(
      "has a line \"EOF\", which is its own delimiter",
      "EOF_END"
    )
    refuses("LiteralMacro.checkHereDoc(\"EOF\", \"one\\nEOF\")")("which is its own delimiter")
    refuses("""LiteralMacro.checkHereDoc("EOF", "EOF")""")("which is its own delimiter")
    accepts("LiteralMacro.checkHereDoc(\"EOF\", \"one\\n EOF\\nEOF2\\ntwo\")")
    accepts("""LiteralMacro.checkHereDoc("EOF", dynamic)""")

  test("FR-20: the escapes that every Bash from 3.2 on reads alike"):
    accepts("LiteralMacro.checkAnsiC(\"\\\\a\\\\b\\\\e\\\\E\\\\f\\\\n\\\\r\\\\t\\\\v\\\\\\\\\\\\'\\\\\\\"\\\\?\")")
    accepts("LiteralMacro.checkAnsiC(\"plain \\\\101 \\\\1018 \\\\x41 \\\\x4 \\\\ca \\\\c[\")")

  test("FR-20: a NUL does not fit in a shell word, however it is written"):
    refuses("LiteralMacro.checkAnsiC(\"a\\\\0b\")")("holds a NUL character")
    refuses("LiteralMacro.checkAnsiC(\"\\\\000\")")("holds a NUL character")
    refuses("LiteralMacro.checkAnsiC(\"\\\\400\")")("holds a NUL character")
    refuses("LiteralMacro.checkAnsiC(\"\\\\x00\")")("holds a NUL character")
    refuses("LiteralMacro.checkAnsiC(\"\\\\c@\")")("holds a NUL character")
    accepts("LiteralMacro.checkAnsiC(\"\\\\\\\\0\")")

  test("FR-20: an escape that Bash 3.2 does not read, or that ends the text, is refused"):
    refuses("LiteralMacro.checkAnsiC(\"\\\\\" + \"u0041\")")("only since 4.2", "Write the character itself")
    refuses("LiteralMacro.checkAnsiC(\"\\\\\" + \"U00000000\")")("only since 4.2")
    refuses("LiteralMacro.checkAnsiC(\"\\\\q\")")("has \\q, which starts no escape")
    refuses("LiteralMacro.checkAnsiC(\"\\\\xg\")")("has \\x, which starts no escape")
    refuses("LiteralMacro.checkAnsiC(\"end\\\\\")")("which starts no escape")
    refuses("""LiteralMacro.checkAnsiC("it's")""")("has a single quote that would end it")
    refuses("LiteralMacro.checkAnsiC(dynamic)")("must be a string literal")
