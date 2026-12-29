package emitsh.ast

/** What a simple command runs in the end. `command -p shift` and `builtin shift` run `shift`, so whoever looks for a command by
  * its name must look here and never at the first word.
  *
  * @param name None if only the running script knows it
  * @param args what comes after the name
  * @param viaBuiltin whether one of the words before the name is `builtin`
  * @param isQuestion whether it is `command -v` or `command -V`, which runs nothing and says what `args` are
  */
private[emitsh] final case class Invocation(
    name: Option[String],
    args: List[ArgItem],
    viaBuiltin: Boolean,
    isQuestion: Boolean,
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
    through(ArgItem.Single(command.program) :: command.args, viaBuiltin = false)

  private def through(words: List[ArgItem], viaBuiltin: Boolean): Invocation =
    words.headOption.flatMap(_.literal) match
      case Some("builtin") => through(afterDashes(words.tail), viaBuiltin = true)
      case Some("command") =>
        val (options, rest) = words.tail.span(_.literal.exists(_.matches("-[pvV]+")))
        if options.flatMap(_.literal).exists(o => o.contains('v') || o.contains('V')) then
          Invocation(Some("command"), afterDashes(rest), viaBuiltin, isQuestion = true)
        else through(afterDashes(rest), viaBuiltin)
      case name => Invocation(name, words.drop(1), viaBuiltin, isQuestion = false)

  private def afterDashes(words: List[ArgItem]): List[ArgItem] =
    if words.headOption.flatMap(_.literal).contains("--") then words.tail else words
