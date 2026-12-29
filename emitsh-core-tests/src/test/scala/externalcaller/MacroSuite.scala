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
    refuses("""IdentMacro.checkVarName[Posix2017]("1st")""")("\"1st\" is not a valid shell variable name", "must start with a letter")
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

  test("a check reaches the literal through an inline method, as in the operations of the DSL"):
    assert(defineLike[Posix2017]("ok").name == "ok")
    refuses("""defineLike[Posix2017]("not ok")""")("\"not ok\" is not a valid shell variable name")
    refuses("defineLike[Posix2017](dynamic)")("must be a string literal")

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
    refuses("LiteralMacro.checkHereDoc(\"EOF\", \"one\\nEOF\\ntwo\")")("has a line \"EOF\", which is its own delimiter", "EOF_END")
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
