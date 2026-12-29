package emitsh.compiler

import scala.annotation.tailrec
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import emitsh.ast.*
import emitsh.target.{CapEntry, CapSpec}

/** The functions of a unit, each name once, helpers before those that call them. A call leads to a function by its name, as in
  * the shell: a `def` in Scala makes the same function anew at every use.
  */
private[compiler] final class Functions(val inOrder: List[FnDef]):
  private val byName = inOrder.map(fn => fn.name -> fn).toMap

  def get(name: String): Option[FnDef] = byName.get(name)

  /** What a function calls itself, sorted. */
  def callees(fn: FnDef): List[FnDef] = direct(fn.name)

  private lazy val direct: Map[String, List[FnDef]] =
    inOrder.map(fn => fn.name -> fn.calls.map(_.name).distinct.sorted.flatMap(get)).toMap

  /** These functions, and all that they lead to by the calls that `next` finds in each. */
  def reachable(from: List[FnDef], next: FnDef => List[FnDef] = callees): List[FnDef] =
    val seen = mutable.LinkedHashMap.empty[String, FnDef]
    val left = mutable.Queue.from(from.flatMap(fn => get(fn.name)))
    while left.nonEmpty do
      val fn = left.dequeue()
      if !seen.contains(fn.name) then
        seen(fn.name) = fn
        left ++= next(fn).flatMap(called => get(called.name))
    seen.values.toList

  /** Whether a call of this function can lead to another call of it before it has ended. */
  def isRecursive(fn: FnDef): Boolean = reachable(callees(fn)).exists(_.name == fn.name)

/** Stage 1: collects what one file must hold. */
private[compiler] object Link:
  def apply(unit: CompilationUnit[?, ?], config: CompileConfig, errors: ListBuffer[ScriptError]): LinkedScript =
    unit match
      case script: Script[?, ?] =>
        val extra  = if config.deadCodeElimination.contains(false) then script.extraFns else Nil
        val roots  = Tree.calls(script.main) ::: extra
        val checks = if config.emitCapabilityGuard then startupChecks(script.caps, roots) else Nil
        LinkedScript(
          script.targetId,
          script.caps,
          script.main,
          link(roots ::: Tree.calls(checks.map(_.commands)), errors),
          exports = None,
          checks,
        )
      case library: Library[?, ?] =>
        LinkedScript(library.targetId, library.caps, Nil, link(library.exports, errors), Some(library.exports), Nil)

  /** The checks of all capabilities of the script and of its functions, each once. A check can call functions, and those can need
    * other capabilities. They are sorted by what the script will hold, because a set has no order.
    */
  private def startupChecks(caps: CapSpec[?], roots: List[FnDef]): List[StartupCheck] =
    def checks(entries: Iterable[CapEntry]): Map[(String, String), StartupCheck] = entries.flatMap(entry =>
      entry.startupCheck.map(commands => (entry.id, Render.commands(commands)) -> StartupCheck(entry.id, commands))
    ).toMap
    @tailrec
    def collect(known: Map[(String, String), StartupCheck]): Map[(String, String), StartupCheck] =
      val functions = link(roots ::: Tree.calls(known.values.map(_.commands).toList), ListBuffer.empty)
      val all       = checks(functions.inOrder.flatMap(_.caps.entries)) ++ known
      if all.size == known.size then known else collect(all)
    collect(checks(caps.entries)).toList.sortBy(_._1).map(_._2)

  /** How a function was found. A `def` that calls itself makes another function at every call, without end. */
  private final class Found(val fn: FnDef, val caller: Option[Found]):
    /** How many calls lead here. */
    val depth: Int = caller.fold(0)(_.depth + 1)

    /** How many functions of this name lead here. */
    val nested: Int = Iterator.iterate(caller)(_.flatMap(_.caller)).takeWhile(_.isDefined).flatten
      .find(_.fn.name == fn.name).fold(0)(_.nested + 1)

    /** Whether a function leads here that led to another one of its name. That is an error, whichever of the two it is: a function
      * that is really the same would have been seen, and one made anew goes on without end or differs somewhere.
      */
    val inCycle: Boolean = nested > 0 || caller.exists(_.inCycle)

  private val MostNested = 50

  private def link(roots: List[FnDef], errors: ListBuffer[ScriptError]): Functions =
    val seen    = mutable.Set.empty[FnId]
    val byName  = mutable.Map.empty[String, FnDef]
    val refused = mutable.Set.empty[String]
    val shapes  = mutable.Map.empty[String, Shape]
    val left    = mutable.Queue.from(roots.map(new Found(_, None)))
    // A `def` that calls itself twice makes twice as many functions at every step. One of each name is enough to find the error.
    val followed = mutable.Set.empty[(String, Int)]
    def refuse(name: String, message: String, hint: String): Unit =
      if refused.add(name) then errors += ScriptError(ErrorCode.DuplicateFnName, message, s"fn:$name", hint)
    while left.nonEmpty do
      val found = left.dequeue()
      val fn    = found.fn
      if seen.add(fn.id) then
        if found.nested > MostNested then
          refuse(
            fn.name,
            s"the function \"${fn.name}\" calls itself, and is made anew at every call, without end",
            "Define it once, as a lazy val, and it can call itself.",
          )
        else
          byName.get(fn.name) match
            case None                                                                            => byName(fn.name) = fn
            case Some(first) if shapes.getOrElseUpdate(fn.name, Shape.of(first)) == Shape.of(fn) => ()
            case Some(_)                                                                         =>
              refuse(
                fn.name,
                s"two different functions have the name \"${fn.name}\", and the shell would know only the last one",
                "Rename one of them, or give the functions of each library a prefix of its own: given Namespace = Namespace(\"git\"). " +
                  "If one function of Scala makes both, pass what differs between them as an argument of the shell function.",
              )
          if !found.inCycle || followed.add((fn.name, found.depth)) then
            left ++= fn.calls.map(new Found(_, Some(found)))
    new Functions(inOrder(byName.toMap))

  /** Helpers before callers. Only the names decide, and not the order in which the functions were made or found. */
  private def inOrder(byName: Map[String, FnDef]): List[FnDef] =
    val visited = mutable.Set.empty[String]
    val done    = ListBuffer.empty[FnDef]
    def visit(name: String): Unit =
      if visited.add(name) then
        val fn = byName(name)
        fn.calls.map(_.name).distinct.sorted.foreach(visit)
        done += fn
    byName.keys.toList.sorted.foreach(visit)
    done.toList

  /** What two functions have in common when they are the same one, made twice. */
  private final case class Shape(
      target: Any,
      caps: Vector[String],
      fixedArity: Int,
      takesMore: Boolean,
      numParams: Set[Int],
      body: List[Stmt],
  )

  private object Shape:
    def of(fn: FnDef): Shape =
      Shape(fn.targetId, fn.capIds, fn.fixedArity, fn.takesMore, fn.numParams, new Numbered(fn).statements(fn.body))

  /** The scopes of a function are numbers that no two functions share. Here they count from its start. One that belongs to
    * something else stays as it is, so that the use of a foreign variable is not lost. A call stands for the name of the
    * function, whose own body is compared by itself.
    */
  private final class Numbered(fn: FnDef) extends Rewrite:
    private val numbers = (fn.scopeId :: Tree.definitions(fn.body).map(_._2)).distinct.zipWithIndex.toMap

    override protected def owner(scope: ScopeId): ScopeId = numbers.get(scope).fold(scope)(n => ScopeId(-1L - n))
    override protected def variable(name: String, scope: ScopeId): (String, ScopeId) = (name, owner(scope))
    override protected def call(call: Pipeline.CallFn): Pipeline                     =
      Pipeline.CallExternFn(s"the function ${call.fn.name}", call.args, call.redirects)
    override protected def mention(name: WordPart.FnName): WordPart = WordPart.Lit(s"the function ${name.fn.name}")
