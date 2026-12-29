package emitsh.compiler

import scala.collection.mutable.ListBuffer
import emitsh.Product
import emitsh.ast.*
import emitsh.macros.IdentMacro
import emitsh.target.{Caps, TargetId}

/** Stage 3: what Scala's types cannot refuse. It records every error and changes nothing. */
private[compiler] object Verify:
  /** `unused` are the variables that will be left out. They are still there, so an error in one of them shows. */
  def apply(
      script: LinkedScript,
      hygienic: Hygienic,
      unused: List[String],
      config: CompileConfig,
      errors: ListBuffer[ScriptError],
  ): Unit =
    val functions = script.functions
    // The shell that reads a library decides about its options.
    val hidesPipes = script.isLibrary || !config.protectiveOptions.hasPipefail(script.targetId)
    boundary(script, config, errors)
    new Statements(None, hidesPipes, script.isLibrary, functions, errors).check(script.main)
    for fn <- functions.inOrder do
      new Statements(Some(fn), hidesPipes, script.isLibrary, functions, errors).check(fn.body)
    for check <- script.checks do
      new Statements(None, hidesPipes, script.isLibrary, functions, errors, s"capability:${check.capability}")
        .check(List(statement(check)))
    recursion(functions, errors)
    Traps(script, config, errors).check()
    Names(hygienic, script.checks.map(statement), errors).check()
    exports(script, errors)
    if config.failOnUnusedPureVars then unusedVars(hygienic, unused, errors)

  private def statement(check: StartupCheck): Stmt = Stmt.Run(check.commands)

  private def boundary(script: LinkedScript, config: CompileConfig, errors: ListBuffer[ScriptError]): Unit =
    if !script.isLibrary && script.targetId == TargetId.Posix2017 && config.protectiveOptions.pipefail.contains(true)
    then
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        "the option pipefail is on, and a POSIX.1-2017 shell need not have it: dash 0.5.12-6, the sh of Ubuntu " +
          "24.04, stops with an error",
        "config:protectiveOptions",
        "Write the script for Target.Bash32, or leave ProtectiveOptions.pipefail out.",
      )
    if !script.isLibrary && config.emitCommandGuard &&
      (script.main :: script.functions.inOrder.map(_.body)).exists(Startup.changesPath)
    then
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        "the option emitCommandGuard is on, and the script changes PATH. The guard looks for the programs before that, so it could miss " +
          "one that the script finds later, or find another one",
        "config:emitCommandGuard",
        "Leave the option out, and ask with commandCheck after the change. Or start the script with the right PATH. For one command, " +
          "write withEnv(\"PATH\", ...).",
      )
    val unit   = if script.isLibrary then "library" else "script"
    val needed = Caps.mktemp.ids.head
    for (context, body, has) <- ("script:main", script.main, script.caps.ids) ::
        script.functions.inOrder.map(fn => (s"fn:${fn.name}", fn.body, fn.capIds))
    do
      if !has.contains(needed) && Tree.all(body).exists { case Stmt.TempDir(_, _, _) => true; case _ => false } then
        errors += ScriptError(
          ErrorCode.TargetBoundaryViolation,
          s"mktempDir needs $needed on the host, which POSIX does not promise, and the target does not declare it",
          context,
          "Declare it with withCaps(Caps.mktemp) on the target.",
        )
    for fn <- script.functions.inOrder do
      if fn.targetId.ordinal > script.targetId.ordinal then
        errors += ScriptError(
          ErrorCode.TargetBoundaryViolation,
          s"the function \"${fn.name}\" is written for ${fn.targetId.headerId}, and this $unit for ${script.targetId.headerId}",
          s"fn:${fn.name}",
          s"Write the function for the target of the $unit, or the $unit for the target of the function.",
        )
      val missing = fn.capIds.filterNot(script.caps.ids.contains)
      if missing.nonEmpty then
        errors += ScriptError(
          ErrorCode.TargetBoundaryViolation,
          s"the function \"${fn.name}\" needs ${missing.mkString(" and ")} on the host, and this $unit does not declare it",
          s"fn:${fn.name}",
          s"Declare it with withCaps on the target of the $unit.",
        )

  /** Every call of a function has the same variables, so an inner call would change those of the outer one. */
  private def recursion(functions: Functions, errors: ListBuffer[ScriptError]): Unit =
    for fn <- functions.inOrder if functions.isRecursive(fn) do
      Tree.definitions(fn.body).map(_._1).distinct match
        case Nil   => ()
        case names =>
          val through = functions.reachable(functions.callees(fn)).filter(other =>
            other.name != fn.name && functions.reachable(List(other)).exists(_.name == fn.name)
          ).map(_.name).sorted
          val way  = if through.isEmpty then "" else s" through ${through.map(n => s"\"$n\"").mkString(" and ")}"
          val vars = names.filterNot(_.forall(_.isDigit)) match
            case Nil  => "its parameters in variables, because it takes any number of arguments"
            case some => s"variables of its own, ${some.map(n => s"\"$n\"").mkString(", ")}"
          errors += ScriptError(
            ErrorCode.RecursivePosixLocals,
            s"the function \"${fn.name}\" calls itself$way and has $vars. A shell without `local` has each variable once, so " +
              "the inner call would change those of the outer one",
            s"fn:${fn.name}",
            "Write a loop in place of the recursion, or use only the parameters of the function, which every call has for itself.",
          )

  private def exports(script: LinkedScript, errors: ListBuffer[ScriptError]): Unit =
    for fn <- script.exports.toList.flatten.distinctBy(_.name) if fn.hasNumParam do
      errors += ScriptError(
        ErrorCode.ExportedNumParam,
        s"the library exports \"${fn.name}\", which takes a number. Other shell scripts call it, nothing checks what they pass, and " +
          "Bash runs the commands in a text that it calculates with",
        s"fn:${fn.name}",
        "Take a Str, and check it inside the function: val n = define(\"n\", parseNum(text) orElse returnCode(2)).",
      )

  private def unusedVars(hygienic: Hygienic, unused: List[String], errors: ListBuffer[ScriptError]): Unit =
    val ofFunctions = hygienic.functions.flatMap(f =>
      Tree.definitions(f.fn.body).map((name, _) => Transform.nameOf(f.fn, name) -> (f.fn, name))
    ).toMap
    for name <- unused do
      val (context, shown) = ofFunctions.get(name).fold(("script:main", name))((fn, own) => (s"fn:${fn.name}", own))
      // A parameter that nothing reads is part of how the function is called.
      if !shown.forall(_.isDigit) then
        errors += ScriptError(
          ErrorCode.UnusedPureVar,
          s"nothing uses the variable \"$shown\"",
          context,
          "Remove its definition, or use it. If a command reads it from the environment, pass it on with exportVar.",
        )

/** Names that mean one thing in one part of a unit and another in the next, although the shell knows only the name. */
private final class Names(script: Hygienic, checks: List[Stmt], errors: ListBuffer[ScriptError]):
  /** A variable: its name in the shell, the function that it belongs to, and its name there. */
  private final case class Defined(name: String, fn: Option[FnDef], own: String):
    def shown: String = fn.fold(s"the variable \"$own\" of the script")(f =>
      s"the variable \"$own\" of the function \"${f.name}\", which is $name in the shell"
    )

  private val functions = script.functions.map(_.fn)

  private val defined: List[Defined] =
    Tree.definitions(script.main).map((name, _) => Defined(name, None, name)) :::
      functions.flatMap(fn =>
        Tree.definitions(fn.body).map((name, _) => Defined(Transform.nameOf(fn, name), Some(fn), name))
      )

  /** The variables of the script that can stand in arithmetic. */
  private val numbers = Tree.numbers(script.main)

  private val definers: Map[String, List[Defined]] = defined.distinctBy(d => (d.name, d.fn.map(_.name))).groupBy(_.name)

  def check(): Unit =
    for case (_, first :: second :: _) <- definers.toList.sortBy(_._1) do
      collision(
        second.fn,
        s"${second.shown}, has the same name as ${first.shown}",
        "Rename one of the variables or one of the functions.",
      )
    for name <- (functions.map(_.name) ++ defined.map(_.name)).distinct if name.startsWith(Product.reservedPrefix) do
      collision(
        None,
        s"\"$name\" is a name that ${Product.name} keeps for code that it generates",
        "Choose another name."
      )
    for (fn, body) <- (None, script.main ::: checks) :: script.functions.map(f => (Some(f.fn), f.body)) do
      exported(fn)
      environment(fn, body)
      programs(fn, body)
      changes(fn, body)
      mentions(fn, body)
    for fn <- functions do
      capitals(fn)
      if fn.name == IdentMacro.NotFoundHandler then
        collision(
          Some(fn),
          s"a function with the name ${fn.name} is one that Bash calls for every command that it does not find",
          "Rename the function, or its Namespace.",
        )

  /** Names without a small letter are for the shell and for other programs, which would see nothing of the variable `_f_PATH`. */
  private def capitals(fn: FnDef): Unit =
    for name <- Tree.definitions(fn.body).map(_._1).distinct if !name.forall(_.isDigit) && !UnusedVars.isOwn(name) do
      collision(
        Some(fn),
        s"\"$name\" would be ${Transform.nameOf(fn, name)} in the shell, because the variables of a function get names of their own, " +
          "and names like this one have a meaning for the shell and for other programs, which would not notice",
        s"To change the variable that they use, write envVar[Str](\"$name\") := ..., which stays changed after the function, or " +
          s"withEnv(\"$name\", ...) for one command. For a variable of the function choose a name with a small letter.",
      )

  /** A builtin such as `read` changes the variable that has this name in the shell, whatever Scala knows about it. */
  private def changes(user: Option[FnDef], body: List[Stmt]): Unit =
    val changed = Tree.all(body).collect { case cmd: Pipeline.Cmd => Invocation.of(cmd) }
      .flatMap(call => call.variables.map(call.name.mkString -> _)).toList.distinct
    val own = user.toSet.flatMap(fn => Tree.definitions(fn.body).map(_._1))
    for (command, name) <- changed do
      val advice = command match
        case "read"   => "Write readLine, or defineRead for a new variable. For an option that these do not have, give"
        case "unset"  => "Assign an empty text, or write unsetEnv for a variable of the environment. Otherwise give"
        case "export" => "Write withEnv(...) for one command, or exportVar for all that follow. Otherwise give"
        case _        => "Give"
      // Nothing takes a text for a number under a name that no `define` has.
      val hint =
        s"$advice $command a name that no variable of the script or a function has, and take the value from there: " +
          "envVar[Str](\"answer\"), and parseNum makes it a number."
      if name.startsWith(Product.reservedPrefix) then
        collision(
          user,
          s"$command would change \"$name\", a name that ${Product.name} keeps for code that it generates",
          hint
        )
      else if own(name) then
        for fn <- user do
          collision(
            user,
            s"$command would change \"$name\" of the shell, and the variable of this function is ${Transform.nameOf(fn, name)} there",
            hint,
          )
      else
        for owner <- definers.getOrElse(name, Nil).headOption do
          if owner.fn.isDefined then
            collision(
              user,
              s"$command would change ${owner.shown}, and ${Product.name} does not know what it holds then",
              hint
            )
          else if user.isDefined || Names.Replaced(command) || numbers(name) then
            errors += ScriptError(
              ErrorCode.DuplicateLocalVar,
              s"$command would change the variable \"$name\" of the script, and ${Product.name} does not know what it holds then. A number could " +
                "become any text, and Bash runs the commands in a text that it calculates with",
              context(user),
              hint,
            )

  /** A command that calls the function by its name can give it any text. */
  private def mentions(user: Option[FnDef], body: List[Stmt]): Unit =
    val named = Tree.all(body).collect { case WordPart.FnName(fn) if fn.hasNumParam => fn.name }.toList.distinct
    for name <- named do
      errors += ScriptError(
        ErrorCode.ExportedNumParam,
        s"a command gets the name of \"$name\", which takes a number. The command can call it with any text, and Bash runs the commands " +
          "in a text that it calculates with",
        context(user),
        "Take a Str, and check it inside the function: val n = define(\"n\", parseNum(text) orElse returnCode(2)).",
      )

  private def exported(fn: Option[FnDef]): Unit =
    for f <- fn do
      val own = Tree.definitions(f.body).toSet
      for case Stmt.ExportVar(name, Some(scope)) <- Tree.all(f.body) if own((name, scope)) do
        collision(
          fn,
          s"exportVar would pass \"$name\" on as ${Transform.nameOf(f, name)}, because the variables of a function get names of their own",
          s"Give it to the command that needs it, cmd(...).withEnv(\"$name\", $name). Or assign and export the variable of the " +
            s"environment: envVar[Str](\"$name\") := $name, and exportVar(envVar[Str](\"$name\")).",
        )

  /** A variable of the environment that is one of the script or of a function: it would hold the value of that. */
  private def environment(user: Option[FnDef], body: List[Stmt]): Unit =
    val names = Tree.all(body).collect:
      case WordPart.VarRef(name, None)  => name
      case Stmt.Reassign(name, None, _) => name
      case Stmt.ExportVar(name, None)   => name
      case Stmt.UnsetEnv(name)          => name
    for name <- names.toList.distinct; owner <- definers.getOrElse(name, Nil) if owner.fn.isDefined || user.isDefined do
      if owner.fn.isDefined then
        collision(
          user,
          s"\"$name\" is taken from the environment here, and it is also ${owner.shown}",
          "Choose another name for one of them.",
        )
      else
        errors += ScriptError(
          ErrorCode.DuplicateLocalVar,
          s"this function uses \"$name\" of the environment, and the script defines its own \"$name\", which has taken its place",
          context(user),
          s"Give the value to the function as an argument, or choose another name for the variable of the script.",
        )

  /** A shell looks for a function before it looks for a program. */
  private def programs(user: Option[FnDef], body: List[Stmt]): Unit =
    val known  = functions.map(_.name).toSet
    val called = Tree.all(body).collect { case cmd: Pipeline.Cmd =>
      // `command deploy` goes past the function, and `command -v deploy` finds it.
      val asked = Invocation.of(cmd)
      cmd.program.literal.toList ::: (if asked.isQuestion then asked.args.flatMap(_.literal) else Nil)
    }.flatten
    for name <- called.toList.distinct if known(name) do
      collision(
        user,
        s"the command \"$name\" would be the function of that name, and not the program",
        s"Rename the function, or put it in a Namespace. To call the function, write it as a call in Scala. To call the program " +
          s"past the function, write cmd(\"command\", \"$name\", ...).",
      )

  private def context(fn: Option[FnDef]): String = fn.fold("script:main")(f => s"fn:${f.name}")

  private def collision(fn: Option[FnDef], message: String, hint: String): Unit =
    errors += ScriptError(ErrorCode.HygieneCollision, message, context(fn), hint)

private object Names:
  /** The builtins in whose place emitsh has operations that it can follow. */
  val Replaced = Set("read", "unset", "export")
