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
      unused: List[UnusedVars.Variable],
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
    Foreign.check(script, errors)
    Traps(script, config, errors).check()
    Names(hygienic, functions, script.checks.map(statement), errors).check()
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
    bashOnly(script, errors)
    tooNew(script, errors)
    masked(script, errors)
    joined(script, errors)
    FileLoops(parts(script), script.functions, errors).check()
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

  /** Every list of statements that is compiled, with the target it is written for. */
  private def parts(script: LinkedScript): List[(String, TargetId, List[Stmt])] =
    ("script:main", script.targetId, script.main) ::
      script.functions.inOrder.map(fn => (s"fn:${fn.name}", fn.targetId, fn.body)) :::
      script.checks.map(check => (s"capability:${check.capability}", script.targetId, List(statement(check))))

  /** What only Bash has. The types refuse it in a script for a POSIX shell, but a value that one block has made can reach another. */
  private def bashOnly(script: LinkedScript, errors: ListBuffer[ScriptError]): Unit =
    for
      (context, target, body) <- parts(script) if target == TargetId.Posix2017
      what                    <- Tree.all(body).flatMap(ofBash).toList.distinct
    do
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        s"$what is a construct of Bash, and this is written for ${target.headerId}, whose shells need not have it",
        context,
        "Write it with what every shell has, or for Target.Bash32.",
      )

  /** A plain command that the oldest shell of the target does not have, or not with this option. */
  private def tooNew(script: LinkedScript, errors: ListBuffer[ScriptError]): Unit =
    for
      (context, target, body) <- parts(script)
      what <- Tree.all(body).collect { case cmd: Pipeline.Cmd => Invocation.of(cmd).tooNewFor(target) }
        .flatten.toList.distinct
    do
      val (missing, hint) =
        if target == TargetId.Posix2017 then
          (
            "POSIX does not have it, and neither has every sh",
            "Write it with what every shell has, or for Target.Bash32. A function has variables of its own by itself, with define.",
          )
        else
          (
            "Bash 3.2, the one of macOS, does not have it",
            "Use what emitsh has in its place: defineArray, whileRead and whileReadNul to fill an array, waitFor for a job, and " +
              "nonEmpty(envVar[Str](\"name\").orDefault(\"\")) for a variable that may not be set.",
          )
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        s"$what is written for ${target.headerId}, and $missing",
        context,
        hint
      )

  private def ofBash(node: Node): Option[String] = node match
    case WordPart.AnsiC(_)                                    => Some("ansiC, $'...',")
    case WordPart.BashSource0                                 => Some("bashSource0, ${BASH_SOURCE[0]},")
    case Redirect.HereString(_, _)                            => Some("a here-string, <<<,")
    case Redirect.ProcSubIn(_, _) | Redirect.ProcSubOut(_, _) => Some("a process substitution, <(...),")
    case Cond.BashGlobMatch(_, _) | Cond.BashRegexMatch(_, _) => Some("a match in [[ ... ]]")
    case Pipeline.ReadInto(_, _, _, true, _)                  => Some("read -d ''")
    case ArgItem.AllArray(name, _)                            => Some(s"the array \"$name\"")
    case WordPart.ArrayElem(name, _, _)                       => Some(s"the array \"$name\"")
    case WordPart.ArrayLen(name, _)                           => Some(s"the array \"$name\"")
    case Stmt.ArrayDecl(name, _, _, _)                        => Some(s"the array \"$name\"")
    case Stmt.ArrayAppend(name, _, _)                         => Some(s"the array \"$name\"")
    case Stmt.ArraySet(name, _, _, _)                         => Some(s"the array \"$name\"")
    // Every shell has these. A new kind of Bash belongs above.
    case Stmt.Run(_) | Stmt.Assign(_, _, _, _) | Stmt.Reassign(_, _, _) | Stmt.If(_, _, _) | Stmt.Match(_, _, _) |
        Stmt.While(_, _, _) | Stmt.Until(_, _, _) | Stmt.ForIn(
          _, _, _, _, _, _
        ) | Stmt.Group(_, _) | Stmt.Subshell(_, _) |
        Stmt.SaveLastStatus(_, _, _) | Stmt.ExportVar(
          _,
          _
        ) | Stmt.UnsetEnv(_) | Stmt.Background(_, _, _) | Stmt.Wait(_) |
        Stmt.Shift(_) | Stmt.SetPositional(_) | Stmt.ExecRedirects(_) | Stmt.TempDir(_, _, _) | Stmt.Source(_) |
        Stmt.RawSh(_, _) | Stmt.Trap(_, _) | Stmt.ResetTrap(_) | Stmt.Break(_) | Stmt.Continue(_) | Stmt.Exit(_) |
        Stmt.Return(_) => None
    case WordPart.Lit(_) | WordPart.VarRef(_, _) | WordPart.SpecialParam(_, _) | WordPart.ParamExpand(_, _) |
        WordPart.Arith(_) | WordPart.Capture(_, _) | WordPart.FnName(_) | WordPart.RawExpr(_) => None
    case Pipeline.Cmd(_, _, _, _) | Pipeline.ReadInto(_, _, _, false, _) | Pipeline.Pipe(_, _)          => None
    case Pipeline.CallFn(_, _, _) | Pipeline.CallExternFn(_, _, _)                                      => None
    case Redirect.ToFile(_, _, _) | Redirect.FromFile(_, _) | Redirect.Dup(_, _, _) | Redirect.Close(_) => None
    case Redirect.HereDoc(_, _, _) | ArgItem.Single(_) | ArgItem.AllPositional                          => None
    case Cond.FileTest(_, _) | Cond.StrTest(_, _) | Cond.StrCmp(_, _, _) | Cond.NumCmp(_, _, _)         => None
    case Cond.Succeeds(_) | Cond.Not(_) | Cond.And(_, _) | Cond.Or(_, _)                                => None
    case _: (AssignRhs | NumFallback | AndOr | Files | Word | ArithExpr)                                => None

  /** `local x=$(...)` has the status of `local`. emitsh writes the two apart, and a plain command must not join them again. */
  private def masked(script: LinkedScript, errors: ListBuffer[ScriptError]): Unit =
    for
      (context, _, body) <- parts(script)
      command            <- Tree.all(body).collect { case cmd: Pipeline.Cmd => Invocation.of(cmd) }
        .filter(_.assignsCapture).flatMap(_.name).toList.distinct
    do
      errors += ScriptError(
        ErrorCode.SplitLocalViolation,
        s"$command gets a value with a capture in it. The status is then that of $command, so a failure of the captured commands goes " +
          "unnoticed, also under set -e",
        context,
        "Give the capture to a variable with define first, val x = define(\"x\", capture(...) orElse exit(1)), which a function of Bash " +
          "declares local by itself. For other commands pass it on with exportVar(x) or withEnv.",
      )

  /** With an empty IFS, Bash up to 4.3 makes one word of all elements in `${a[@]+"${a[@]}"}`, and without the first part it stops at an
    * empty array under `set -u`.
    */
  private def joined(script: LinkedScript, errors: ListBuffer[ScriptError]): Unit =
    val all    = parts(script)
    val spread = all.iterator.flatMap((_, _, body) => Tree.all(body)).collectFirst { case ArgItem.AllArray(name, _) =>
      name
    }
    for name <- spread; (context, _, body) <- all if Startup.changes("IFS", body) do
      errors += ScriptError(
        ErrorCode.TargetBoundaryViolation,
        s"this changes IFS, and the elements of \"$name\" are spread into words. With an empty IFS, Bash 3.2 to 4.3 would join them all " +
          "into one word",
        context,
        "Set IFS for one command only, with withEnv(\"IFS\", ...). readLine and whileRead need no change of it.",
      )

  /** Every call of a POSIX function has the same variables, so an inner call would change those of the outer one. */
  private def recursion(functions: Functions, errors: ListBuffer[ScriptError]): Unit =
    for fn <- functions.inOrder if !Transform.hasLocal(fn) && functions.isRecursive(fn) do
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
            "Write a loop in place of the recursion, or use only the parameters of the function, which every call has for itself. A function " +
              "for Target.Bash32 has its variables for each call.",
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

  private def unusedVars(
      hygienic: Hygienic,
      unused: List[UnusedVars.Variable],
      errors: ListBuffer[ScriptError]
  ): Unit =
    val ofFunctions = hygienic.functions.flatMap(f =>
      Tree.definitions(f.fn.body).map((name, scope) => (Transform.nameOf(f.fn, name), scope) -> (f.fn, name))
    ).toMap
    for (name, scope) <- unused do
      val (context, shown) =
        ofFunctions.get((name, scope)).fold(("script:main", name))((fn, own) => (s"fn:${fn.name}", own))
      // A parameter that nothing reads is part of how the function is called.
      if !shown.forall(_.isDigit) then
        errors += ScriptError(
          ErrorCode.UnusedPureVar,
          s"nothing uses the variable \"$shown\"",
          context,
          "Remove its definition, or use it. If a command reads it from the environment, pass it on with exportVar.",
        )

/** Names that mean one thing in one part of a unit and another in the next, although the shell knows only the name. */
private final class Names(
    script: Hygienic,
    linked: Functions,
    checks: List[Stmt],
    errors: ListBuffer[ScriptError]
):
  /** A variable: its name in the shell, the function that it belongs to, and its name there. */
  private final case class Defined(name: String, fn: Option[FnDef], own: String):
    def shown: String = fn.fold(s"the variable \"$own\" of the script")(f =>
      s"the variable \"$own\" of the function \"${f.name}\"" +
        (if name == own then "" else s", which is $name in the shell")
    )

    /** Whether it is `local` to a function of Bash under the name that the author gave it. */
    def isLocal: Boolean = fn.isDefined && name == own

  private val functions = script.functions.map(_.fn)

  private val defined: List[Defined] =
    Tree.definitions(script.main).map((name, _) => Defined(name, None, name)) :::
      functions.flatMap(fn =>
        Tree.definitions(fn.body).map((name, _) => Defined(Transform.nameOf(fn, name), Some(fn), name))
      )

  /** The variables of the script that can stand in arithmetic. */
  private val numbers = Tree.numbers(script.main)

  private val (locals, globals) = defined.distinctBy(d => (d.name, d.fn.map(_.name))).partition(_.isLocal)

  /** The variables that the whole script has once. */
  private val definers: Map[String, List[Defined]] = globals.groupBy(_.name)

  /** The functions that a trap can call, which it does wherever the script is. */
  private val byTraps: Set[String] =
    val roots = script.bodies.flatMap(Tree.all(_)).flatMap:
      case Stmt.Trap(action, _)                                             => Tree.calls(action)
      case stmt: Stmt.RawSh if Invocation.in(stmt).exists(_.trap.isDefined) => Tree.calls(List(stmt))
      case cmd: Pipeline.Cmd if Invocation.of(cmd).trap.isDefined           => Tree.calls(List(cmd))
      case _                                                                => Nil
    linked.reachable(roots).map(_.name).toSet

  /** The variable that a function of Bash has under this name, and that `user` would find in place of another: Bash looks for a name in
    * the running function, then in the one that called it, and so on. A trap can run inside any function.
    */
  private def hiding(name: String, user: Option[FnDef], inTrap: Boolean): Option[Defined] =
    locals.find: local =>
      local.name == name && local.fn.exists: owner =>
        inTrap || user.exists(u => byTraps(u.name) || linked.reachable(List(owner)).exists(_.name == u.name))

  def check(): Unit =
    // A function of Bash can call one whose variables have names for the whole script.
    val clashes = definers.values.map(_.take(2)).filter(_.sizeIs == 2).toList :::
      locals.flatMap(local => definers.getOrElse(local.name, Nil).find(_.fn.isDefined).map(List(_, local)))
    for case first :: second :: _ <- clashes.sortBy(_.head.name) do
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
      raw(fn, body)
      changesLines(fn, body)
      hidden(fn, body)
    passedOn()
    for fn <- functions do
      capitals(fn)
      statusOfCaller(fn)
      if fn.name == IdentMacro.NotFoundHandler then
        collision(
          Some(fn),
          s"a function with the name ${fn.name} is one that Bash calls for every command that it does not find",
          "Rename the function, or its Namespace.",
        )

  /** A trap that uses a variable of the script finds the one of a function of Bash if it runs inside that. Bash 3.2 and 5.2 do not even
    * agree on whether the trap for EXIT does.
    */
  private def hidden(user: Option[FnDef], body: List[Stmt]): Unit =
    val used = Tree.all(body).collect { case Stmt.Trap(action, _) => action }.flatMap(action =>
      Tree.definitions(action).map(_._1) ::: Tree.all(action).flatMap(node =>
        Tree.variable(node).map(_._1) ++ RawShell.variables(node)
      ).toList
    )
    // One that the function itself has is refused as such.
    val own = user.toSet.flatMap(fn => Tree.definitions(fn.body).map(_._1))
    for name <- used.toList.distinct if !own(name); owner <- hiding(name, None, inTrap = true) do
      collision(
        user,
        s"a trap uses \"$name\", and it can run inside \"${owner.fn.fold("")(_.name)}\", where Bash finds ${owner.shown} in its place",
        "Choose another name for one of them.",
      )

  /** A variable that is exported stays so for a `local` of the same name, and the programs that the function starts get that one. */
  private def passedOn(): Unit =
    for
      (user, body) <- (None, script.main) :: script.functions.map(f => (Some(f.fn), f.body))
      (name, of)   <- Effect.all(body).collect { case Effect.Exports(name, of) => (name, of) }.toList.distinct
      owner        <- locals.find(_.name == name)
      if !(of.isDefined && user.isDefined)
    do
      collision(
        user,
        s"exportVar passes \"$name\" on to all programs, and those that \"${owner.fn.fold("")(_.name)}\" starts would get ${owner.shown} " +
          "in its place",
        "Choose another name for the variable of the function.",
      )

  /** Names without a small letter are for the shell and for other programs, which would see nothing of the variable `_f_PATH`. In a
    * function of Bash, `local PATH` stands before `PATH=$(...)`, and the captured programs would not be found.
    */
  private def capitals(fn: FnDef): Unit =
    for name <- Tree.definitions(fn.body).map(_._1).distinct if !name.forall(_.isDigit) && !UnusedVars.isOwn(name) do
      val why =
        if Transform.hasLocal(fn) then
          s"\"$name\" would be local to this function. Names like this one have a meaning for the shell and for other programs, and those " +
            "that the function starts before it gives a value would find none, not even in PATH"
        else
          s"\"$name\" would be ${Transform.nameOf(fn, name)} in the shell, because the variables of a function get names of their own, " +
            "and names like this one have a meaning for the shell and for other programs, which would not notice"
      collision(
        Some(fn),
        why,
        s"To change the variable that they use, write envVar[Str](\"$name\") := ..., which stays changed after the function, or " +
          s"withEnv(\"$name\", ...) for one command. For a variable of the function choose a name with a small letter.",
      )

  /** The variable of a loop that starts with `$?` is declared at the start of a function of Bash, and `local` sets `$?` to 0. */
  private def statusOfCaller(fn: FnDef): Unit =
    if Transform.hasLocal(fn) && UnusedVars.startsWithStatus(fn, linked) then
      for name <- UnusedVars.loopsWithStatus(fn.body).headOption do
        errors += ScriptError(
          ErrorCode.SplitLocalViolation,
          s"the function \"${fn.name}\" starts with the status of the command before its call, and its loop over \"$name\" starts with a " +
            "status as well. Bash would lose one of them when it declares the variable of the loop",
          context(Some(fn)),
          "Save the status before the loop, with defineLastStatus(\"status\"), and use the variable in the loop.",
        )

  /** A builtin such as `read` changes the variable that has this name in the shell, whatever Scala knows about it. */
  private def changes(user: Option[FnDef], body: List[Stmt]): Unit =
    val calls   = Tree.all(body).collect { case cmd: Pipeline.Cmd => Invocation.of(cmd) }.toList
    val changed = calls.flatMap(call => call.variables.map(call.name.mkString -> _)).distinct
    val own     = user.toSet.flatMap(fn => Tree.definitions(fn.body).map(_._1))
    val numeric = user.fold(numbers)(fn => Tree.numbers(fn.body))
    for (command, risk) <- calls.flatMap(call => call.risk.map(call.name.mkString -> _)).distinct do
      val (message, hint) = explained(command, risk)
      errors += ScriptError(ErrorCode.UncheckedNumRead, message, context(user), hint)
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
      else if own(name) && user.exists(Transform.hasLocal) then
        if Names.Replaced(command) || numeric(name) then
          errors += ScriptError(
            ErrorCode.DuplicateLocalVar,
            s"$command would change the variable \"$name\" of this function, and ${Product.name} does not know what it holds then. A number " +
              "could become any text, and Bash runs the commands in a text that it calculates with",
            context(user),
            hint,
          )
      else if own(name) then
        for fn <- user do
          collision(
            user,
            s"$command would change \"$name\" of the shell, and the variable of this function is ${Transform.nameOf(fn, name)} there",
            hint,
          )
      else
        for owner <- hiding(name, user, inTrap = false).orElse(definers.getOrElse(name, Nil).headOption) do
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

  private def explained(command: String, risk: Risk): (String, String) =
    val index =
      "Bash calculates with the index in a name such as x[...], and runs the commands in a text that it calculates with"
    risk match
      case Risk.OpenName => (
          s"$command gets the name of a variable that only the running script knows. $index",
          "Write the name in the script. For an element of an array use its operations, as in files(n) = value, where n is a number.",
        )
      case Risk.Calculation(by) => (
          s"$by calculates with what it gets, and with the text in every variable that is named there. Bash runs the commands in a text " +
            "that it calculates with",
          "Define a number, val n = define(\"n\", 1), and calculate with n + 1. A text from outside becomes a number with " +
            "parseNum(text) orElse exit(1).",
        )
      case Risk.Items(by) => (
          s"$by reads a value that only the running script knows as the items of an array, as it reads a script, and runs the commands in it",
          "Write defineArray(\"name\", item, ...) for Target.Bash32, where each item stays one text.",
        )
      case Risk.HiddenOption(letter) =>
        val hint = command match
          case "printf" =>
            "Write cmd(\"printf\", \"--\", ...), after which nothing is an option, or printf(\"%s\\n\", ...)."
          case "wait" => "Write waitFor(job, ...), or cmd(\"wait\", \"--\", ...), after which nothing is an option."
          case _      =>
            "Ask with a condition, as in x === y, nonEmpty(x) or isFile(x), or write the operator in the script: cmd(\"test\", \"-n\", x)."
        (s"$command gets a word that could turn out to be -$letter, with the name of a variable after it. $index", hint)

  /** A command that calls the function by its name can give it any text. */
  private def mentions(user: Option[FnDef], body: List[Stmt]): Unit =
    val named = Tree.all(body).flatMap:
      case WordPart.FnName(fn) if fn.hasNumParam => List("a command gets" -> fn.name)
      case Stmt.RawSh(text, _)                   => withNumbers(text).map("raw code has" -> _)
      case WordPart.RawExpr(text)                => withNumbers(text).map("raw code has" -> _)
      // These run the text that they get.
      case cmd: Pipeline.Cmd if Invocation.of(cmd).name.exists(Set("eval", "trap")) =>
        Invocation.of(cmd).args.flatMap(arg => Tree.all(List(arg))).collect { case WordPart.Lit(text) => text }
          .flatMap(withNumbers).map("a command gets" -> _)
      case _ => Nil
    .toList.distinctBy(_._2)
    for (what, name) <- named do
      errors += ScriptError(
        ErrorCode.ExportedNumParam,
        s"$what the name of \"$name\", which takes a number. That can call it with any text, and Bash runs the " +
          "commands in a text that it calculates with",
        context(user),
        "Take a Str, and check it inside the function: val n = define(\"n\", parseNum(text) orElse returnCode(2)).",
      )

  /** The functions that take a number and whose names stand anywhere in this shell code. */
  private def withNumbers(text: String): List[String] =
    functions.filter(fn => fn.hasNumParam && RawShell.mentions(text, fn.name)).map(_.name)

  /** What makes other lines mean something else than what is written there. */
  private def changesLines(user: Option[FnDef], body: List[Stmt]): Unit =
    val nodes  = Tree.all(body).toList
    val called = nodes.flatMap(Invocation.in)
    if called.exists(call => call.name.contains("alias") && call.args.nonEmpty) then
      collision(
        user,
        "an alias changes what the lines after it mean, those of the script as well, and not in every shell",
        "Write a function in its place, with shFn.",
      )
    if nodes.exists { case cmd: Pipeline.Cmd => Invocation.of(cmd).isRaw; case _ => false } then
      collision(
        user,
        "raw code stands in the place of a program. It could be any word that the shell knows, such as trap, exec or if, and the checks " +
          "would not see it",
        "Write the name of the program as a text, or all of the command with unsafeRawSh.",
      )
    for
      what <- nodes.collect { case raw: Stmt.RawSh => Invocation.in(raw).flatMap(_.lastingRisk) }.flatten.distinct
    do
      errors += ScriptError(
        ErrorCode.UncheckedNumRead,
        s"raw code has $what. It lasts for every later value of the variable, also for one that the script gives it: Bash would calculate " +
          "with a text and run the commands in it, or write to another variable",
        context(user),
        "Leave the option out. For a number, write define(\"n\", 1), and calculate with n + 1.",
      )

  /** Raw code and functions from outside meet the script by names alone. */
  private def raw(user: Option[FnDef], body: List[Stmt]): Unit =
    val known = functions.map(_.name).toSet
    val own   = user.filterNot(Transform.hasLocal).toList.flatMap(fn => Tree.definitions(fn.body).map(_._1)).distinct
    for name <- Tree.all(body).collect { case Pipeline.CallExternFn(name, _, _) if known(name) => name }.toList.distinct
    do
      collision(
        user,
        s"the script calls \"$name\" as a function from outside, and it has a function of its own of that name. The shell knows only the one " +
          "that it has read last",
        "Rename the function of the script, or put it in a Namespace.",
      )
    val texts = Tree.all(body).collect:
      case Stmt.RawSh(text, _)    => text -> RawShell.statements(text).defined
      case WordPart.RawExpr(text) => text -> Set.empty[String]
    for (text, defined) <- texts.toList.distinct do
      if text.contains(Product.reservedPrefix) then
        collision(
          user,
          s"raw code has a name that starts with ${Product.reservedPrefix}, and ${Product.name} keeps those for code that it generates",
          "Choose another name.",
        )
      for name <- defined.toList.sorted if known(name) || OwnCommand.names(name) do
        collision(
          user,
          s"raw code defines a function \"$name\", " +
            (if known(name) then "and the script has one of that name"
             else s"which is a command that ${Product.name} writes into scripts") +
            ". The shell would run the one of the raw code in its place",
          "Rename the function in the raw code.",
        )
      for fn <- user; name <- own if !name.forall(_.isDigit) && RawShell.mentions(text, name) do
        val inShell = Transform.nameOf(fn, name)
        collision(
          user,
          s"raw code has the word \"$name\", which would be a variable of the shell, and the one of this function is $inShell there",
          s"Write $inShell in the raw code. If it means something else, choose another name for the variable of the function.",
        )

  private def exported(fn: Option[FnDef]): Unit =
    for f <- fn if !Transform.hasLocal(f) do
      val own = Tree.definitions(f.body).toSet
      for case Effect.Exports(name, Some(scope)) <- Effect.all(f.body) if own((name, scope)) do
        collision(
          fn,
          s"exportVar would pass \"$name\" on as ${Transform.nameOf(f, name)}, because the variables of a function get names of their own",
          s"Give it to the command that needs it, cmd(...).withEnv(\"$name\", $name). Or assign and export the variable of the " +
            s"environment: envVar[Str](\"$name\") := $name, and exportVar(envVar[Str](\"$name\")).",
        )

  /** A variable of the environment that is one of the script or of a function: it would hold the value of that. */
  private def environment(user: Option[FnDef], body: List[Stmt]): Unit =
    val names = Tree.all(body).flatMap(Tree.variable(_)).collect { case (name, None) => name }
    for
      name  <- names.toList.distinct
      owner <- definers.getOrElse(name, Nil) ::: hiding(name, user, inTrap = false).toList
      if owner.fn.isDefined || user.isDefined
    do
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
    val extern = Tree.all(script.bodies.flatten).collect { case Pipeline.CallExternFn(name, _, _) => name }.toSet
    val known  = functions.map(_.name).toSet ++ extern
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
