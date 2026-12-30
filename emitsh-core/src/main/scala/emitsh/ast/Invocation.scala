package emitsh.ast

import java.util.regex.Pattern
import scala.annotation.tailrec
import emitsh.target.TargetId

/** What a simple command runs in the end. `command -p shift` and `builtin shift` run `shift`, so whoever looks for a command by
  * its name must look here and never at the first word.
  *
  * @param name None if only the running script knows it
  * @param args what comes after the name
  * @param viaBuiltin whether one of the words before the name is `builtin`
  * @param isQuestion whether it is `command -v` or `command -V`, which runs nothing and says what `args` are
  * @param ignoresPath whether it is `command -p`, which looks where the system has its programs and not in PATH
  * @param isRaw whether raw code stands where the name should
  */
private[emitsh] final case class Invocation(
    name: Option[String],
    args: List[ArgItem],
    viaBuiltin: Boolean,
    isQuestion: Boolean,
    ignoresPath: Boolean,
    isRaw: Boolean = false,
):
  /** Whether a builtin that can change the shell gets raw code, which can be any words, among the arguments that say what it does. */
  def changesByRawCode: Boolean =
    def isRaw(arg: ArgItem) = Tree.all(List(arg)).exists { case WordPart.RawExpr(_) => true; case _ => false }
    name match
      // After the format they are texts to print.
      case Some("printf") => args.find(!_.literal.contains("--")).exists(isRaw)
      case Some(command)  => Invocation.Changes(command) && args.exists(isRaw)
      case None           => false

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

  /** How a builtin of Bash could run the commands in a text that only the running script knows. */
  def risk: Option[Risk] =
    val found = options("")
    name match
      case Some("let") => Option.when(!args.forall(isConstant))(Risk.Calculation("let"))
      case Some(declares @ ("declare" | "typeset" | "local" | "readonly")) =>
        val letters = found.letters
        // With -i, every later value of the variable is calculated as well.
        if letters.contains('i') then Some(Risk.Calculation(s"$declares -i"))
        else if letters.exists("aA".contains(_)) && found.rest.exists(_.literal.isEmpty) then
          Some(Risk.Items(s"$declares -${letters.filter("aA".contains(_)).head}"))
        else if letters.contains('f') then None
        else openName(found.rest)
      case Some("unset") if found.letters.contains('f') => None
      case Some("unset")                                => openName(found.rest)
      case Some("read")                                 => openName(named(options("a", "dinNptu")))
      case Some("mapfile" | "readarray")                => openName(named(options("", "dnOsuCc")))
      case Some("printf")                               => openName(options("v").values).orElse(hiddenOption("v"))
      case Some("wait")                                 => openName(options("p").values).orElse(hiddenOption("p"))
      case Some("test" | "[")                           => tested
      case _                                            => None

  private def openName(names: List[ArgItem]): Option[Risk] =
    Option.when(names.exists(Invocation.isOpenName))(Risk.OpenName)

  /** `name=1`, and nothing that has a value of its own: `let` calculates with the text in every variable that it reads. */
  private def isConstant(arg: ArgItem): Boolean =
    arg.literal.exists(_.matches("(?s)\\s*[A-Za-z_][A-Za-z0-9_]*\\s*=[^=A-Za-z_$`\\[]*"))

  /** `test "$a" "$b"` is `test -v 'x[$(id)]'` for the right texts. An operator between them, as in `"$a" = "$b"`, rules that out. */
  private def tested: Option[Risk] =
    val pairs = args.zip(args.drop(1))
    openName(pairs.collect { case (Invocation.IsSet(), name) => name }).orElse:
      Option.when(args.exists(Invocation.isSpread) || pairs.exists((option, name) =>
        option.literal.isEmpty && Invocation.canBe(option, "-v") && Invocation.isOpenName(name)
      ))(Risk.HiddenOption("v"))

  /** Whether the first word after the options that are written can be one more, with the name of a variable. */
  private def hiddenOption(letter: String): Option[Risk] =
    val found   = options(letter)
    val counted = found.rest.sizeIs > 1 || found.letters.contains('n')
    val isOpen  = !found.isOver && found.rest.headOption.exists: first =>
      Invocation.isSpread(first) || counted && first.literal.isEmpty && Invocation.canStartWithDash(first)
    Option.when(isOpen)(Risk.HiddenOption(letter))

  /** Whether it is `set -f`, after which the shell takes `*` for a character. None if only the running script knows the option. */
  def stopsPatterns: Option[Boolean] = name match
    case Some("set")   => setsNoglob(args)
    case Some("shopt") =>
      val (options, names) = args.span:
        case ArgItem.Single(word) =>
          word.normal.headOption.exists { case WordPart.Lit(t) => t.startsWith("-"); case _ => false }
        case _ => true
      val letters = options.flatMap(_.literal).mkString
      if options.exists(_.literal.isEmpty) then None
      else if !letters.contains('s') || !letters.contains('o') then Some(false)
      else if names.exists(_.literal.contains("noglob")) then Some(true)
      else Option.when(names.forall(_.literal.isDefined))(false)
    case _ => Some(false)

  @tailrec
  private def setsNoglob(left: List[ArgItem]): Option[Boolean] = left match
    case Nil           => Some(false)
    case first :: rest => first.literal match
        case Some(Invocation.Letters(sign, letters)) =>
          // Each o takes the name of an option from the next argument.
          val names = if letters.contains('o') then rest.take(letters.count(_ == 'o')) else Nil
          if sign == "-" && (letters.contains('f') || names.exists(_.literal.contains("noglob"))) then Some(true)
          else if names.exists(_.literal.isEmpty) then None
          else setsNoglob(rest.drop(names.size))
        // The arguments of the script start here.
        case Some(_) => Some(false)
        case None    => Option.when(!Invocation.canStartWithDash(first))(false)

  /** What is written here and belongs to a newer shell than those of the target, if it does. */
  def tooNewFor(target: TargetId): Option[String] =
    val command = name.mkString
    val found   = options("")
    val isPosix = target == TargetId.Posix2017
    name match
      case Some("set") =>
        val pairs = args.map(_.literal.mkString).takeWhile(_ != "--")
        Option.when(isPosix && pairs.zip(pairs.drop(1)).exists((option, value) =>
          option.matches("[-+][A-Za-z]*o") && value == "pipefail"
        ))("set -o pipefail")
      case Some("mapfile" | "readarray")                                      => Some(command)
      case Some("local" | "declare" | "typeset" | "shopt" | "let") if isPosix => Some(command)
      case Some("local" | "declare" | "typeset" | "readonly")                 =>
        found.letters.find("Anglu".contains(_)).map(letter => s"$command -$letter")
      case Some("wait")       => options("p").letters.find("np".contains(_)).map(letter => s"wait -$letter")
      case Some("test" | "[") => args.zip(args.drop(1)).collectFirst:
          case (Invocation.IsSet(), of) if !of.literal.exists(Invocation.NoOperand) => s"$command -v"
      case _ => None

  /** Whether it keeps the shell from changing this variable again. */
  def locks(variable: String): Boolean = variables.contains(variable) &&
    (name match
      case Some("readonly")                      => true
      case Some("declare" | "typeset" | "local") => options("").letters.contains('r')
      case _                                     => false)

  /** Whether a builtin that declares variables gets one whose value holds a capture. */
  def assignsCapture: Boolean = name.exists(Invocation.Assigns) && Tree.all(args).exists:
    case WordPart.Capture(_, _) => true
    case _                      => false

  /** What a declaration in raw code does to every later value of its variables, also to those that emitsh gives them. */
  def lastingRisk: Option[String] =
    val found = options("")
    name.filter(Invocation.Declares - "unset" - "export").flatMap: command =>
      if found.letters.contains('i') then Some(s"$command -i")
      else if found.letters.contains('n') then Some(s"$command -n")
      // Options that only the running script knows. A `name=value` is none.
      else if !found.isOver && found.rest.exists(arg => arg.literal.isEmpty && Invocation.variable(arg).isEmpty) then
        Some(s"$command with an option that only the running script knows")
      else None

  /** The shell code that `eval` runs, if all of it is a plain text. */
  def evaluated: Option[String] =
    if name.contains("eval") && args.forall(_.literal.isDefined) then Some(args.flatMap(_.literal).mkString(" "))
    else None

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
          case None if !first.isInstanceOf[ArgItem.Single] || rest.isEmpty => Some(TrapChange(List(None), sets = true))
          case _ => Some(TrapChange(signals(rest), sets = true))

  /** The names as [[Signal]] has them: a shell takes `INT`, `2`, and some take `SIGINT` and `int`. */
  private def signals(words: List[ArgItem]): List[Option[String]] = words.map(_.literal.map: text =>
    val name = text.toUpperCase.stripPrefix("SIG")
    // A shell reads `02` as 2.
    val number = if name.matches("[0-9]+") then name.dropWhile(_ == '0') else name
    Signal.values.find(s => s.toString == name || s.number.toString == number || s.number == 0 && number.isEmpty)
      .fold(name)(_.toString))

  private def named(withValue: String, withVariable: String = ""): List[String] =
    named(options(withVariable, withValue)).flatMap(Invocation.variable)

  private def named(found: Options): List[ArgItem] = found.values ::: found.rest

  /** @param values the names of variables that options have
    * @param isOver whether `--` says that no option follows
    */
  private final case class Options(
      letters: String,
      values: List[ArgItem],
      rest: List[ArgItem],
      isOver: Boolean = false,
  ):
    def variables: List[String] = values.flatMap(Invocation.variable)

  /** Reads the options as the shell does: `-rp text` holds `r`, and `p` with a value.
    *
    * @param withVariable the options whose value is the name of a variable
    * @param withValue the options that have another value
    */
  private def options(withVariable: String, withValue: String = ""): Options =
    def next(left: List[ArgItem], letters: String, values: List[ArgItem]): Options =
      left.headOption.flatMap(_.literal) match
        case Some("--") => Options(letters, values, left.tail, isOver = true)
        case Some(text) if text.length > 1 && (text(0) == '-' || text(0) == '+') =>
          val flags = text.drop(1).takeWhile(c => !withVariable.contains(c) && !withValue.contains(c))
          text.drop(1 + flags.length) match
            case ""    => next(left.tail, letters + flags, values)
            case found =>
              val (value, rest) =
                if found.length > 1 then (Some(ArgItem.Single(Word.lit(found.drop(1)))), left.tail)
                else (left.tail.headOption, left.tail.drop(1))
              val more = if withVariable.contains(found(0)) then value.toList else Nil
              next(rest, letters + flags + found(0), values ::: more)
        case _ => attached(left, withVariable, withValue) match
            case Some((letter, value)) => next(left.tail, letters + letter, values ::: value.toList)
            case None                  => Options(letters, values, left)
    next(args, "", Nil)

  /** An option with a value in the same word that only the running script knows, as in `-v$name`. */
  private def attached(
      left: List[ArgItem],
      withVariable: String,
      withValue: String
  ): Option[(String, Option[ArgItem])] =
    left.headOption.collect { case ArgItem.Single(word) => word.normal }.collect:
      case WordPart.Lit(Invocation.Flags(flags)) :: value
          if flags.exists(c => (withVariable + withValue).contains(c)) =>
        val (before, found) = flags.span(c => !(withVariable + withValue).contains(c))
        val isVariable      = withVariable.contains(found.head)
        val name            = ArgItem.Single(Word(WordPart.Lit(found.tail) :: value))
        (before + found.head, Option.when(isVariable)(name))

/** How a text could get to where Bash runs the commands in it. */
private[emitsh] enum Risk:
  /** As the name of a variable: Bash calculates the index in `x[...]`. */
  case OpenName

  /** In a calculation. */
  case Calculation(by: String)

  /** As the items of an array, which Bash reads as it reads a script. */
  case Items(by: String)

  /** As the option of this letter, with the name of a variable after it. */
  case HiddenOption(letter: String)

/** A `trap` that an author writes as a plain command.
  *
  * @param signals None for one that only the running script knows
  * @param sets whether it gives them an action, and does not take one away
  * @param acts whether that action does something. With an empty one the shell ignores the signals
  */
private[emitsh] final case class TrapChange(signals: List[Option[String]], sets: Boolean, acts: Boolean = true)

private[emitsh] object Invocation:
  private val Identifier = "[A-Za-z_][A-Za-z0-9_]*".r
  private val Changes    = Set(
    "alias", "cd", "declare", "enable", "eval", "exec", "export", "getopts", "let", "local", "mapfile", "read",
    "readarray", "readonly",
    "set", "shift", "shopt", "test", "[", "trap", "typeset", "unalias", "unset", "wait", ".", "source",
  )
  private val Declares = Set("unset", "export", "readonly", "declare", "typeset", "local")

  /** The variable in `name`, `name=value`, `name+=value` or `name[index]`, where a value can be known only to the running script. */
  private val Named = "(?s)([A-Za-z_][A-Za-z0-9_]*)(?:\\[.*|\\+?=.*)?".r

  private def variable(arg: ArgItem): Option[String] = arg match
    case ArgItem.Single(word) => word.normal match
        case List(WordPart.Lit(Named(name))) => Some(name)
        // After a name alone, as in n$x, the rest is part of the name.
        case WordPart.Lit(text @ Named(name)) :: _ if text != name => Some(name)
        case _                                                     => None
    case ArgItem.AllPositional | ArgItem.AllArray(_, _) => None

  private val Flags = "(?s)[-+](.+)".r

  private val Letters = "([-+])([A-Za-z]+)".r

  /** `test -v name`, which also calculates the index in the name. */
  private object IsSet:
    def unapply(arg: ArgItem): Boolean = arg.literal.contains("-v")

  /** Before one of these, a `-v` is a text that is compared, or the last word of a test. */
  private val NoOperand = Set("]", "=", "==", "!=", "-a", "-o")

  private val Assigns = Declares - "unset"

  private val Calculated = "(?s)[A-Za-z_][A-Za-z0-9_]*\\[(?![0-9]+\\]|[@*]\\]).*".r

  /** `name=` and what follows it. A `=` inside the index of an element is no such thing. */
  private val Assigned = "(?s)[A-Za-z_][A-Za-z0-9_]*(\\[([0-9]+|[@*])\\])?\\+?=.*".r

  /** A name with a part, before any `=`, that only the running script knows, or with an index that is no plain number: the value of `i` in
    * `x[i]` is calculated in turn.
    */
  private def isOpenName(arg: ArgItem): Boolean = arg match
    case ArgItem.Single(word) => word.normal match
        case Nil                      => false
        case List(WordPart.Lit(text)) => Calculated.matches(text)
        case WordPart.Lit(text) :: _  => !Assigned.matches(text)
        case _                        => true
    case ArgItem.AllPositional | ArgItem.AllArray(_, _) => true

  private def isSpread(arg: ArgItem): Boolean = !arg.isInstanceOf[ArgItem.Single]

  /** Whether the word can turn out to be this text. */
  private def canBe(arg: ArgItem, text: String): Boolean = arg match
    case ArgItem.Single(word) =>
      val pattern = word.normal.map:
        case WordPart.Lit(written) => Pattern.quote(written)
        case _                     => ".*"
      text.matches(pattern.mkString("(?s)", "", ""))
    case _ => true

  private def canStartWithDash(arg: ArgItem): Boolean = arg match
    case ArgItem.Single(Word(WordPart.Lit(written) :: _)) if written.nonEmpty => written.startsWith("-")
    case _                                                                    => true

  /** The commands that this node runs itself, those in raw code as well. */
  def in(node: Node): List[Invocation] = node match
    case cmd: Pipeline.Cmd      => List(of(cmd))
    case Stmt.RawSh(snippet, _) => RawShell.statements(snippet).invocations
    case _                      => Nil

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
      case name =>
        val isRaw = Tree.all(words.take(1)).exists { case WordPart.RawExpr(_) => true; case _ => false }
        Invocation(name, words.drop(1), viaBuiltin, isQuestion = false, ignoresPath, isRaw)

  private def afterDashes(words: List[ArgItem]): List[ArgItem] =
    if words.headOption.flatMap(_.literal).contains("--") then words.tail else words
