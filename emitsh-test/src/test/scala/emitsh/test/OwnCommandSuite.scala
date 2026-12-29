package emitsh.test

import org.scalatest.funsuite.AnyFunSuite
import emitsh.*
import emitsh.ast.{Node, OwnCommand, Pipeline, RawShell, Stmt, Tree, Word, WordPart}
import externalcaller.Goldens

/** No function can have the name of a command that emitsh writes into scripts, if `OwnCommand` has them all. The goldens hold every
  * statement, so what the renderer writes is found in them. A command that an operation makes looks in the tree as if the author
  * had written it, so those operations have a test of their own.
  */
class OwnCommandSuite extends AnyFunSuite:
  test("SR-5: every command in the goldens is in the list of commands of emitsh, or in the source of the script"):
    val unknown =
      for
        golden <- Goldens.all
        written = authors(golden.script())
        command <- commands(golden.shell)
        if !OwnCommand.names(command) && !written(command)
      yield golden.name -> command
    assert(unknown == Nil)

  test("SR-5: every operation that makes a command takes its name from the list"):
    val made = List(
      cd(path("/")), pwd(), dirname(path("/")), basename(path("/")), printf("x"), echo("x"), trueCmd, falseCmd,
      commandCheck("x"),
    )
    val names = Tree.all(made.map(_.ast)).collect { case Pipeline.Cmd(_, Word(List(WordPart.Lit(name))), _, _) =>
      name
    }.toSet
    assert(names == Set("cd", "pwd", "dirname", "basename", "printf", "true", "false", "command"))
    assert(names.forall(OwnCommand.names))

  test("a command is found wherever one can stand"):
    val shell = """f() {
      |  one a || two
      |  if ! three; then
      |    four | five && six
      |  fi
      |  x=$(seven "$(eight)") || nine 'ten || ten' "eleven" # twelve
      |}
      |:
      |cat <<'EOF' || last
      |text
      |EOF
      |[ -f x ]
      |""".stripMargin
    assert(commands(shell) ==
      List("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", ":", "cat", "last", "["))

  /** The words that start a line, or follow what a command can follow. This is no parser of shell: it may find a word too many,
    * which then fails the test, and the layout of the goldens is always the same.
    */
  private def commands(shell: String): List[String] =
    val start =
      """(?m)(?:^ *|(?:\|\|?|&&|;|\$\(|\{|\)) *)(?:(?:if|elif|while|until|then|do|else|!) +)*([a-z][a-z0-9_-]*|:|\[)(?= |$|\)|;)""".r
    // Without the text of here-documents, of which a command can have two.
    def code(text: String) = text.replaceAll("(?s)<<['\"]?(\\w+)(.*?\n).*?\n?\\1\n", "<<$2")
    val plain = code(code(shell)).replaceAll("'[^']*'", "''").replaceAll("(?m)(^| )#.*$", "")
    start.findAllMatchIn(plain).map(_.group(1)).filterNot(Keywords).toList

  private val Keywords =
    Set("if", "then", "elif", "else", "fi", "while", "until", "do", "done", "!", "{", "}", "case", "esac", "for", "in")

  /** The programs that the author of a script names, also in raw code, and the functions. */
  private def authors(unit: CompilationUnit[?, ?]): Set[String] =
    val bodies: List[List[Stmt]] = unit match
      case script: Script[?, ?]   => List(script.main)
      case library: Library[?, ?] => library.exports.map(_.body)
    def programs(body: List[Stmt]): Set[String] =
      def named(nodes: Iterator[Node]) = nodes.collect {
        case Pipeline.Cmd(_, Word(List(WordPart.Lit(name))), _, _) => name
      }.toSet
      val foreign = Tree.all(body).flatMap {
        case Pipeline.CallExternFn(name, _, _) => List(name)
        case Stmt.RawSh(snippet, _)            => named(RawShell.statements(snippet).commands.iterator.map(_.cmd))
        case WordPart.RawExpr(snippet)         => snippet.split("\\W+").toList
        case _                                 => Nil
      }
      named(Tree.all(body)) ++ foreign ++
        Tree.calls(body).flatMap(fn => programs(fn.body) + fn.name)
    bodies.flatMap(programs).toSet
end OwnCommandSuite
