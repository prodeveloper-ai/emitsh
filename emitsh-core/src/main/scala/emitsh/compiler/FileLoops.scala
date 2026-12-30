package emitsh.compiler

import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import emitsh.Product
import emitsh.ast.*
import emitsh.target.TargetId

/** What would make a loop over files miss some of them. It says nothing then: a file that it does not find looks like one that is not
  * there.
  *
  * @param parts every list of statements that is compiled, with where it stands
  */
private[compiler] final class FileLoops(
    parts: List[(String, TargetId, List[Stmt])],
    functions: Functions,
    errors: ListBuffer[ScriptError],
):
  private val Moves = Set(OwnCommand.Cd.text, "pushd", "popd")

  def check(): Unit =
    if parts.exists((_, _, body) => Tree.all(body).exists { case Files(_, _) => true; case _ => false }) then
      for (context, _, body) <- parts do
        withoutPatterns(context, body)
        for case Stmt.ForIn(_, _, List(Files(folder, _)), inside, _, _) <- Tree.all(body) do
          for way <- moves(inside, mutable.Set.empty) if !isAbsolute(folder, body, Set.empty) do
            errors += ScriptError(
              ErrorCode.InvalidControlFlow,
              s"the body of forEachFile goes to another folder with $way, and the folder of the loop may be a relative path. From there " +
                "the paths of the other files lead nowhere, so the loop would leave them out",
              context,
              "Put the body into subshell() { ... }, which goes there alone. Or make the folder absolute before the loop, with " +
                "val all = define(\"all\", capture(cd(dir) && pwd()) orElse exit(1)), and go over the files of that.",
            )

  /** What keeps the shell from looking for files. */
  private def withoutPatterns(context: String, body: List[Stmt]): Unit =
    if Startup.changes("IFS", body) then
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        "this changes IFS, and forEachFile looks for files that match a pattern. With one of the characters *, ?, [ and ] of the " +
          "pattern in IFS, Bash 3.2, the sh of macOS, would find none",
        context,
        "Set IFS for one command only, with withEnv(\"IFS\", ...). readLine and whileRead need no change of it.",
      )
    val stops = Tree.all(body).flatMap(Invocation.in).map(_.stopsPatterns).toSet
    if stops(Some(true)) then
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        "this is set -f, after which the shell takes the pattern of forEachFile for a plain text and finds no file",
        context,
        s"Leave it out. ${Product.name} puts every value in quotes, so the shell looks for files in no other place.",
      )
    if stops(None) then
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        "this gives the shell an option that only the running script knows. It could be the one of set -f, after which forEachFile " +
          "finds no file",
        context,
        "Write the option as a text. For the arguments of the script, write setArgs, or -- before them.",
      )

  /** How the shell that runs these statements comes to another folder, itself or in a function. A copy of it can go where it likes. */
  private def moves(body: List[Node], seen: mutable.Set[String]): Option[String] =
    def through(called: FnDef): Option[String] =
      functions.get(called.name).filter(fn => seen.add(fn.name) && moves(fn.body, seen).isDefined)
        .map(fn => s"the function \"${fn.name}\"")
    Runs.shells(body)._1.iterator.flatMap {
      case Pipeline.CallFn(called, _, _) => through(called)
      case WordPart.FnName(called)       => through(called)
      case node: Stmt        => Invocation.in(node).flatMap(_.name).find(Moves).map(name => s"$name in unsafeRawSh")
      case cmd: Pipeline.Cmd => Invocation.of(cmd).name.filter(Moves)
      case _                 => None
    }.nextOption()

  /** Whether the path starts with a slash for certain, as far as this body tells. Every value of a variable counts, wherever it gets it.
    *
    * @param known the variables that are being looked at: one that gets a value from itself stays what it is
    */
  private def isAbsolute(path: Word, body: List[Stmt], known: Set[(String, ScopeId)]): Boolean = path.normal match
    case WordPart.Lit(text) :: _                                     => text.startsWith("/")
    case WordPart.VarRef(name, Some(scope)) :: _                     => isAbsolute(name, scope, body, known)
    case WordPart.ParamExpand(target, ParamOp.OrFail(_)) :: _        => isAbsolute(Word(target), body, known)
    case WordPart.ParamExpand(target, ParamOp.Default(_, word)) :: _ =>
      isAbsolute(Word(target), body, known) && isAbsolute(word, body, known)
    case WordPart.Capture(commands, _) :: _ => printsFolder(commands)
    case _                                  => false

  private def isAbsolute(name: String, scope: ScopeId, body: List[Stmt], known: Set[(String, ScopeId)]): Boolean =
    val self = (name, scope)
    known(self) || {
      val values = Tree.all(body).flatMap[Boolean] {
        case Stmt.Assign(`name`, `scope`, value, _)      => Some(isAbsolute(value, body, known + self))
        case Stmt.Reassign(`name`, Some(`scope`), value) => Some(isAbsolute(value, body, known + self))
        case Stmt.ForIn(`name`, `scope`, items, _, _, _) => Some(items.forall {
            case Files(folder, _)     => isAbsolute(folder, body, known + self)
            case ArgItem.Single(word) => isAbsolute(word, body, known + self)
            case _                    => false
          })
        case Stmt.TempDir(_, `name`, `scope`)      => Some(true)
        case Pipeline.ReadInto(`name`, _, _, _, _) => Some(false)
        case stmt: Stmt if gives(stmt, self)       => Some(false)
        case node if changes(node, name)           => Some(false)
        case _                                     => None
      }.toList
      values.nonEmpty && values.forall(identity)
    }

  private def isAbsolute(value: AssignRhs, body: List[Stmt], known: Set[(String, ScopeId)]): Boolean = value match
    case AssignRhs.WordRhs(word, _)     => isAbsolute(word, body, known)
    case AssignRhs.ParseNumRhs(_, _, _) => false

  /** Whether the statement gives the variable a value of which nothing is known here. */
  private def gives(stmt: Stmt, variable: (String, ScopeId)): Boolean = Effect.of(stmt) match
    case Effect.Defines(name, scope, _)    => (name, scope) == variable
    case Effect.Changes(name, Some(scope)) => (name, scope) == variable
    case _                                 => false

  /** Whether a plain command or raw code gives the variable a value. */
  private def changes(node: Node, name: String): Boolean = Invocation.in(node).exists(_.variables.contains(name)) ||
    (node match
      case Stmt.RawSh(snippet, _) => RawShell.statements(snippet).assigned(name)
      case _                      => false)

  /** `pwd`, also after a `cd`. Whatever else stands before it prints nothing, or Scala would not take the output for a path. */
  private def printsFolder(commands: AndOr): Boolean = commands match
    case AndOr.Single(Pipeline.Cmd(_, program, _, _)) => program == OwnCommand.Pwd.word
    case AndOr.And(_, right)                          => printsFolder(right)
    case _                                            => false
