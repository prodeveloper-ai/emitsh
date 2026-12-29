package emitsh.ast

/** What a simple command runs in the end. `command -p shift` and `builtin shift` run `shift`, so whoever looks for a command by
  * its name must look here and never at the first word.
  *
  * @param name None if only the running script knows it
  * @param args what comes after the name
  * @param viaBuiltin whether one of the words before the name is `builtin`
  * @param isQuestion whether it is `command -v` or `command -V`, which runs nothing and says what `args` are
  * @param ignoresPath whether it is `command -p`, which looks where the system has its programs and not in PATH
  */
private[emitsh] final case class Invocation(
    name: Option[String],
    args: List[ArgItem],
    viaBuiltin: Boolean,
    isQuestion: Boolean,
    ignoresPath: Boolean,
):
  /** The variables that a builtin of the shell sets, removes or exports because its arguments name them. */
  def variables: List[String] = name match
    case Some("read")                  => if named("dinNptu", "a").isEmpty then List("REPLY") else named("dinNptu", "a")
    case Some("mapfile" | "readarray") => named("dnOsuCc")
    case Some("getopts")               => args.slice(1, 2).flatMap(Invocation.variable)
    case Some("printf")                => options("v").variables
    case Some("wait")                  => options("p").variables
    case Some("let")                   => args.flatMap(_.literal).flatMap(Invocation.Identifier.findAllIn(_))
    case Some(declares) if Invocation.Declares(declares) => if options("").letters.contains('f') then Nil else named("")
    case _                                               => Nil

  /** The program that `exec` puts in the place of the shell. */
  def replacement: Option[String] =
    if name.contains("exec") then options("", withValue = "a").rest.headOption.flatMap(_.literal) else None

  /** What a `trap` command changes, and None for any other command and for one that only prints the traps. */
  def trap: Option[TrapChange] =
    val operands = if args.headOption.flatMap(_.literal).contains("--") then args.tail else args
    operands match
      case _ if !name.contains("trap") => None
      case Nil                         => None
      case first :: rest               =>
        first.literal match
          case Some(option) if option.matches("-[lpP]+")            => None
          case Some("-")                                            => Some(TrapChange(signals(rest), sets = false))
          case Some(text) if rest.isEmpty || text.matches("[0-9]+") => Some(TrapChange(signals(operands), sets = false))
          case Some("") => Some(TrapChange(signals(rest), sets = true, acts = false))
          case None if first == ArgItem.AllPositional || rest.isEmpty => Some(TrapChange(List(None), sets = true))
          case _                                                      => Some(TrapChange(signals(rest), sets = true))

  /** The names as [[Signal]] has them: a shell takes `INT`, `2`, and some take `SIGINT` and `int`. */
  private def signals(words: List[ArgItem]): List[Option[String]] = words.map(_.literal.map: text =>
    val name = text.toUpperCase.stripPrefix("SIG")
    // A shell reads `02` as 2.
    val number = if name.matches("[0-9]+") then name.dropWhile(_ == '0') else name
    Signal.values.find(s => s.toString == name || s.number.toString == number || s.number == 0 && number.isEmpty)
      .fold(name)(_.toString))

  private def named(withValue: String, withVariable: String = ""): List[String] =
    val found = options(withVariable, withValue)
    found.variables ::: found.rest.flatMap(Invocation.variable)

  private final case class Options(letters: String, variables: List[String], rest: List[ArgItem])

  /** Reads the options as the shell does: `-rp text` holds `r`, and `p` with a value.
    *
    * @param withVariable the options whose value is the name of a variable
    * @param withValue the options that have another value
    */
  private def options(withVariable: String, withValue: String = ""): Options =
    def next(left: List[ArgItem], letters: String, variables: List[String]): Options =
      left.headOption.flatMap(_.literal) match
        case Some("--") => Options(letters, variables, left.tail)
        case Some(text) if text.length > 1 && (text(0) == '-' || text(0) == '+') =>
          val flags = text.drop(1).takeWhile(c => !withVariable.contains(c) && !withValue.contains(c))
          text.drop(1 + flags.length) match
            case ""    => next(left.tail, letters + flags, variables)
            case found =>
              val (value, rest) =
                if found.length > 1 then (Some(ArgItem.Single(Word.lit(found.drop(1)))), left.tail)
                else (left.tail.headOption, left.tail.drop(1))
              val more = if withVariable.contains(found(0)) then value.toList.flatMap(Invocation.variable) else Nil
              next(rest, letters + flags + found(0), variables ::: more)
        case _ => Options(letters, variables, left)
    next(args, "", Nil)

/** A `trap` that an author writes as a plain command.
  *
  * @param signals None for one that only the running script knows
  * @param sets whether it gives them an action, and does not take one away
  * @param acts whether that action does something. With an empty one the shell ignores the signals
  */
private[emitsh] final case class TrapChange(signals: List[Option[String]], sets: Boolean, acts: Boolean = true)

private[emitsh] object Invocation:
  private val Identifier = "[A-Za-z_][A-Za-z0-9_]*".r
  private val Declares   = Set("unset", "export", "readonly", "declare", "typeset", "local")

  /** The variable in `name`, `name=value`, `name+=value` or `name[index]`, where a value can be known only to the running script. */
  private val Named = "(?s)([A-Za-z_][A-Za-z0-9_]*)(?:\\[.*|\\+?=.*)?".r

  private def variable(arg: ArgItem): Option[String] = arg match
    case ArgItem.Single(word) => word.normal match
        case List(WordPart.Lit(Named(name))) => Some(name)
        // After a name alone, as in n$x, the rest is part of the name.
        case WordPart.Lit(text @ Named(name)) :: _ if text != name => Some(name)
        case _                                                     => None
    case ArgItem.AllPositional => None

  def of(command: Pipeline.Cmd): Invocation =
    through(ArgItem.Single(command.program) :: command.args, viaBuiltin = false, ignoresPath = false)

  private def through(words: List[ArgItem], viaBuiltin: Boolean, ignoresPath: Boolean): Invocation =
    words.headOption.flatMap(_.literal) match
      case Some("builtin") => through(afterDashes(words.tail), viaBuiltin = true, ignoresPath)
      case Some("command") =>
        val (options, rest) = words.tail.span(_.literal.exists(_.matches("-[pvV]+")))
        val letters         = options.flatMap(_.literal).mkString
        val isPathIgnored   = ignoresPath || letters.contains('p')
        if letters.contains('v') || letters.contains('V') then
          Invocation(Some("command"), afterDashes(rest), viaBuiltin, isQuestion = true, isPathIgnored)
        else through(afterDashes(rest), viaBuiltin, isPathIgnored)
      case name => Invocation(name, words.drop(1), viaBuiltin, isQuestion = false, ignoresPath)

  private def afterDashes(words: List[ArgItem]): List[ArgItem] =
    if words.headOption.flatMap(_.literal).contains("--") then words.tail else words
