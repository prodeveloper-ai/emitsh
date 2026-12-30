package emitsh.ast

import java.util.regex.Pattern
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import scala.util.Try

/** What can be seen of shell code that an author wrote by hand, without knowing what it does.
  *
  * @param commands its simple commands. A word that is no plain text is a [[WordPart.RawExpr]]
  * @param assigned the variables that it gives a value for good, and not for one command
  * @param defined the functions that it defines
  * @param lines its lines, so that each can be indented. Lines that are inside a quoted text or a here-document stay together
  * @param isOneCommand whether `|| return` can follow it on the same line and is about all of it
  */
private[emitsh] final case class RawShell(
    commands: List[RawShell.Command],
    assigned: Set[String],
    defined: Set[String],
    lines: List[String],
    isOneCommand: Boolean,
):
  /** The commands that the shell runs itself, and not in a copy. */
  def invocations: List[Invocation] = commands.filterNot(_.inCopy).map(command => Invocation.of(command.cmd))

/** Reads shell code only as far as is needed to know that it ends where it seems to end. Without that, an open quote or `if` would
  * take in the lines that emitsh writes after it.
  *
  * The shells of the targets do not agree on every text: `$'a\\'b'` is over in Bash and open in dash. What they could read in different
  * ways is refused, each time with a plain way to write the same.
  */
private[emitsh] object RawShell:
  final case class Command(cmd: Pipeline.Cmd, inCopy: Boolean)

  /** Statements, which end with a newline that emitsh writes. */
  def statements(text: String): RawShell =
    val _     = Word.lit(text)
    val scan  = new Scan(text)
    val found = scan.script()
    if found.commands.isEmpty && found.assigned.isEmpty && found.defined.isEmpty && !scan.hasCompound then
      refuse("it holds no command. An empty block or one with nothing but a comment is an error in every shell")
    found

  /** Fails unless the text is a part of one word, wherever that word stands. */
  def checkExpression(text: String): Unit =
    val _ = Word.lit(text)
    if text.isEmpty then refuse("it is empty, and nothing would stand in its place")
    if text.startsWith("#") then refuse("the # at its start would make a comment of the rest of the line")
    new Scan(text).expression()

  /** Whether an expansion in the text gives a variable a value: `${name:=word}`, or `${ commands; }` of Bash 5.3. */
  def assigns(expression: String): Boolean = Assigning.findFirstIn(expression).isDefined

  /** Whether Bash calculates in it. At a division by zero it leaves the statement, and goes on after it. */
  def calculates(expression: String): Boolean = expression.contains("$((")

  /** Whether the name stands anywhere in the text. A shell takes a word for a name in too many places to tell them apart. */
  def mentions(text: String, name: String): Boolean =
    s"(?<![A-Za-z0-9_])${Pattern.quote(name)}(?![A-Za-z0-9_])".r.findFirstIn(text).isDefined

  /** Whether it could call `mktemp`. */
  def makesFile(text: String): Boolean = "(?<![A-Za-z0-9_-])mktemp(?![A-Za-z0-9_-])".r.findFirstIn(text).isDefined

  /** The variables that shell code in this node itself reads or changes by their names, as far as emitsh can read it. A word that only
    * looks like a name is none, and neither is what stands in single quotes.
    */
  def variables(node: Node): Set[String] = node match
    case code: Stmt.RawSh       => ofStatements(code.snippet)
    case WordPart.RawExpr(text) =>
      val scan = new Scan(text)
      scan.expression()
      scan.read.toSet
    case cmd: Pipeline.Cmd => Invocation.of(cmd).evaluated.fold(Set.empty)(ofStatements)
    case _                 => Set.empty

  private def ofStatements(text: String): Set[String] =
    val scan = new Scan(text)
    // The text of an `eval` can be one that raw code may not be. Then what stands before that counts.
    val changed = Try(scan.script()).fold(_ => Nil, code => code.assigned ++ code.invocations.flatMap(_.variables))
    (scan.read ++ changed).toSet

  private val Name = "(?<![A-Za-z0-9_])[A-Za-z_][A-Za-z0-9_]*".r

  /** The start of `$name`, `${name}`, `${#name}` and `${!name}`. */
  private val Read = "\\$(?:\\{[#!]?)?([A-Za-z_][A-Za-z0-9_]*)".r

  private val Assigning = "\\$\\{!?[A-Za-z0-9_]+(\\[[^\\]]*\\])?:?=|\\$\\{[\\s|]".r

  private def refuse(why: String): Nothing = throw IllegalArgumentException(s"this raw shell code is refused: $why.")

  private val Assignment = "(?s)([A-Za-z_][A-Za-z0-9_]*)(\\[.*?\\])?\\+?=.*".r

  /** The start of `${name}`, `${#name}`, `${!name}`, `${name[i]}` or `${name:-text}`. */
  private val Parameter =
    "(?s)\\$\\{[#!]?([A-Za-z_][A-Za-z0-9_]*|[0-9]+|[-?#@*$!])(\\[[^\\]\\s]*\\])?([-:=?+%#/^,@*}].*)?".r

  private val ItemsStart = "[A-Za-z_][A-Za-z0-9_]*(\\[[^\\]]*\\])?\\+?=".r

  private val AssignmentStart = "(?s)([A-Za-z_][A-Za-z0-9_]*\\+?=)(.+)".r

  /** Bash reads this up to the next `]`, wherever that is. */
  private val Subscript = "(?s)[A-Za-z_][A-Za-z0-9_]*\\[[^\\]]*".r

  /** A word that ends a here-document, as every shell reads it: plain, or all of it in quotes. */
  private val Delimiter = "\\\\?([A-Za-z0-9_.-]+)|'([A-Za-z0-9_. -]+)'|\"([A-Za-z0-9_. -]+)\"".r

  /** @param declaredAt where the here-document is announced
    * @param expands whether the shell reads its text as it reads one in double quotes
    */
  private final case class HereDoc(delimiter: String, withoutTabs: Boolean, expands: Boolean, declaredAt: Int)

  /** The word that closes each compound statement, by the word that opens it. */
  private val Closed = Map("if" -> "fi", "do" -> "done", "case" -> "esac", "{" -> "}", "while" -> "do")
  private val Starts = Closed.keySet ++ Set("for", "until")
  private val Opened = Closed.map(_.swap)

  private def opener(closing: String): String =
    if closing == "do" then "\"while\", \"until\" or \"for\"" else s"\"${Opened(closing)}\""

  /** @param text as it stands in the script
    * @param value what it means, if it is a plain text
    */
  private final case class Token(text: String, value: Option[String]):
    def isPlain(word: String): Boolean = text == word
    def word: Word                     = value match
      case Some(plain) => Word.lit(plain)
      case None        => text match
          // So that `export PATH="$1"` still says which variable it is about.
          case AssignmentStart(start, rest) => Word(List(WordPart.Lit(start), WordPart.RawExpr(rest)))
          case _                            => Word(WordPart.RawExpr(text))

  private final class Scan(text: String):
    private var pos    = 0
    private var copies = 0

    /** How many `$(` are open. Bash 3.2 looks for their end without reading what is in them. */
    private var captures = 0
    private var isList   = false

    /** Whether this is between `[[` and `]]`, where a pattern such as `@(a|b)` needs no option of Bash. */
    private var isInTest = false

    /** Whether this is a part of a word, which cannot say when `$?` is read. */
    private var isExpression = false

    /** Whether it holds a compound statement, which is a command also when all that is in it are redirections. */
    var hasCompound = false

    private val commands = ListBuffer.empty[Command]
    private val assigned = mutable.Set.empty[String]
    private val defined  = mutable.Set.empty[String]

    /** The variables whose value it takes. */
    val read = mutable.Set.empty[String]

    /** The here-documents whose text starts on the next line. */
    private val hereDocs = mutable.Queue.empty[HereDoc]

    /** Where a new line starts, outside of any text. */
    private val starts = ListBuffer.empty[Int]

    def script(): RawShell =
      list(None)
      RawShell(commands.toList, assigned.toSet, defined.toSet, lines, !isList)

    def expression(): Unit =
      isExpression = true
      if text.startsWith("<(") || text.startsWith(">(") then
        pos = 2
        capture()
      else { val _ = word() }
      if !atEnd then
        refuse(
          s"the \"${shown(peek)}\" in it ends the word, and what follows would be more words or another command. Quote it, or write " +
            "the statement with unsafeRawSh"
        )

    private def lines: List[String] = (0 +: starts.toList :+ text.length).sliding(2).collect { case List(from, to) =>
      text.substring(from, to)
    }
      .map(_.stripSuffix("\n")).toList

    private def atEnd: Boolean         = pos >= text.length
    private def peek: Char             = if atEnd then '\u0000' else text(pos)
    private def looksAt(s: String)     = text.startsWith(s, pos)
    private def shown(c: Char): String = if c == '\n' then "\\n" else c.toString
    private def unclosed(what: String) =
      refuse(s"$what in it has no end, and would take in what the script has after it")
    private def isMeta(c: Char): Boolean  = " \t\n;&|<>()".contains(c)
    private def isBlank(c: Char): Boolean = c == ' ' || c == '\t'

    /** A line that ends with a backslash goes on in the next one, here between two words. */
    private def blanks(): Unit =
      while isBlank(peek) || looksAt("\\\n") && (pos == 0 || " \t\n".contains(text(pos - 1))) do
        pos += (if isBlank(peek) then 1 else 2)

    private def comment(): Unit =
      if captures > 0 then
        refuse(
          "a comment stands inside a \"$(\" in it, and Bash 3.2 would look for quotes and parentheses there. Put it before the statement"
        )
      while !atEnd && peek != '\n' do pos += 1

    /** Commands that a copy of the shell runs, up to this character. */
    private def copy(end: Char): Unit =
      val wasList = isList
      copies += 1
      list(Some(end))
      copies -= 1
      isList = wasList

    /** The rest of a `$(...)`. */
    private def capture(): Unit =
      captures += 1
      copy(')')
      captures -= 1

    /** From one backtick to the next, which ends it also inside quotes. */
    private def backticks(inQuotes: Boolean): Unit =
      val end = text.indexOf('`', pos + 1)
      if end < 0 then unclosed("the \"`\"")
      val inside = text.substring(pos + 1, end)
      if inside.contains('\\') || inQuotes && inside.contains('"') then
        refuse(
          "backticks hold a backslash, or stand in quotes and hold some, which the shells read in different ways. Write $(...)"
        )
      val scan = new Scan(inside)
      commands ++= scan.script().commands.map(_.copy(inCopy = true))
      read ++= scan.read
      pos = end + 1

    /** Commands up to the end of the text, or up to the character that closes them. */
    private def list(end: Option[Char]): Unit =
      var open      = List.empty[String]
      var words     = List.empty[Token]
      var env       = List.empty[(String, Word)]
      var atCommand = true
      var inPattern = false
      var isOver    = false

      // After a redirection or an assignment, "if" and "(" start no statement.
      var redirected = false
      def isFresh = env.isEmpty && !redirected

      // An operator or the head of a function, which takes the next command, also from a later line.
      var expecting = Option.empty[String]

      def finish(): Unit =
        words.reverse match
          case Nil => assigned ++= (if copies == 0 then env.map(_._1) else Nil)
          case Token("for" | "select", _) :: Token(name, Some(_)) :: _ => if copies == 0 then assigned += name
          case program :: args                                         =>
            val cmd = new Pipeline.Cmd(env.reverse, program.word, args.map(token => ArgItem.Single(token.word)), Nil)
            commands += Command(cmd, copies > 0)
        words = Nil
        env = Nil
        redirected = false
        atCommand = true

      def close(word: String): Unit = open match
        case top :: rest if top == word => open = rest
        case _                          => refuse(s"\"$word\" stands in it without its ${opener(word)}")

      def loops(token: Token): Unit =
        close("do")
        open ::= Closed(token.text)

      def keyword(token: Token): Boolean = token.text match
        case "if" | "{" =>
          open ::= Closed(token.text)
          hasCompound = true
          true
        case "while" | "until" =>
          open ::= "do"
          hasCompound = true
          true
        case "then" | "elif" | "else" =>
          if !open.headOption.contains("fi") then refuse(s"\"${token.text}\" stands in it without its \"if\"")
          true
        case "do" =>
          loops(token)
          true
        case "fi" | "done" | "esac" | "}" =>
          close(token.text)
          // Only a redirection or an operator can follow.
          atCommand = false
          true
        case "case" =>
          blanks()
          val _ = word()
          space()
          if !word().isPlain("in") then refuse("a \"case\" in it has no \"in\"")
          open ::= "esac"
          hasCompound = true
          inPattern = true
          true
        case "function" =>
          blanks()
          val name = word().text
          if copies == 0 then defined += name
          blanks()
          if looksAt("()") then pos += 2
          expecting = Some(s"$name()")
          true
        case "[[" =>
          test()
          words = List(Token("[[", Some("[[")))
          atCommand = false
          true
        case _ => false

      def space(): Unit =
        blanks()
        while peek == '\n' || peek == '#' do
          if peek == '#' then comment()
          else
            pos += 1
            starts += pos
          blanks()

      /** The patterns of a branch, with the parenthesis after them, or the end of the `case`. */
      def patterns(): Unit =
        space()
        val start = pos
        if atEnd then ()
        else if word().isPlain("esac") then
          close("esac")
          atCommand = false
        else
          pos = start
          if peek == '(' then pos += 1
          else if captures > 0 then
            refuse(
              "a \"case\" inside a \"$(\" in it has a pattern that Bash 3.2 cannot read there. Write it as (pattern)"
            )
          while !atEnd && peek != ')' do
            if isBlank(peek) || peek == '|' then pos += 1
            else if isMeta(peek) then refuse("a pattern of a \"case\" in it has no \")\"")
            else { val _ = word() }
          if atEnd then unclosed("a pattern")
          pos += 1
          atCommand = true
        inPattern = false

      while !isOver do
        if inPattern then patterns()
        blanks()
        if atEnd then
          finish()
          for operator <- expecting do
            refuse(s"nothing follows the \"$operator\" in it, and it would take the next command of the script")
          if end.isDefined then unclosed("the \"(\"")
          if hereDocs.nonEmpty then unclosed(s"the here-document \"${hereDocs.head.delimiter}\"")
          isOver = true
        else
          peek match
            case c if end.contains(c) =>
              for operator <- expecting do refuse(s"nothing follows the \"$operator\" in it")
              finish()
              pos += 1
              isOver = true
            case '\n' =>
              isList = true
              pos += 1
              finish()
              hereDocTexts()
              starts += pos
            case '#' =>
              isList = true
              comment()
            case ';' =>
              isList = true
              finish()
              pos += 1
              if ";&".contains(peek) && !atEnd then
                while ";&".contains(peek) && !atEnd do pos += 1
                inPattern = open.headOption.contains("esac")
            case '&' if text.startsWith("&>", pos) => pos += 1
            case '&' | '|'                         =>
              if peek == '&' && !looksAt("&&") then isList = true
              finish()
              val start = pos
              while "&|".contains(peek) && !atEnd do pos += 1
              expecting = Some(text.substring(start, pos)).filter(_ != "&")
            case '<' | '>' =>
              if (looksAt("<(") || looksAt(">(")) && words.isEmpty then
                refuse("a process substitution stands in it where no command has started")
              expecting = None
              redirected = true
              redirection().foreach(token => words ::= token)
            case '(' if words.isEmpty && isFresh && looksAt("((") =>
              hasCompound = true
              expecting = None
              pos += 2
              arithmetic(isStatement = true)
              atCommand = false
            case '(' if words.map(_.text) == List("for") =>
              pos += 2
              arithmetic(isStatement = true)
            case '(' if atCommand && isFresh =>
              hasCompound = true
              expecting = None
              pos += 1
              copy(')')
              atCommand = false
            case '(' if words.sizeIs == 1 =>
              pos += 1
              blanks()
              if peek != ')' then refuse("a \"(\" stands in it where the shell expects none")
              pos += 1
              if copies == 0 then defined += words.head.text
              expecting = Some(s"${words.head.text}()")
              words = Nil
              atCommand = true
              isList = true
            case '(' => refuse("a \"(\" stands in it where the shell expects none")
            case ')' => refuse("a \")\" stands in it without its \"(\"")
            case _   =>
              val token = word()
              val isFd  = token.text.forall(_.isDigit) && (peek == '<' || peek == '>')
              if !isFd then
                if token.isPlain("do") && words.sizeIs == 2 && words.last.isPlain("for") then
                  finish()
                  loops(token)
                else if !atCommand && words.isEmpty then
                  refuse(
                    s"\"${token.text}\" stands right after the end of a statement. Put a \";\" or a new line before it"
                  )
                else if !atCommand then words ::= token
                else if token.isPlain("!") || token.isPlain("time") then expecting = Some(token.text)
                else if { expecting = None; !isFresh || !keyword(token) } then
                  if Subscript.matches(token.text) then unclosed("the \"[\" of an array")
                  if token.isPlain("for") || token.isPlain("select") then open ::= "do"
                  token.text match
                    case Assignment(name, _) if env.nonEmpty || words.isEmpty =>
                      env ::= name -> token.word
                    case _ =>
                      words ::= token
                      atCommand = false
      open.headOption.foreach(word => refuse(s"${opener(word)} in it has no \"$word\""))

    private def hereDocTexts(): Unit =
      val line = pos - 1
      while hereDocs.nonEmpty do
        val HereDoc(delimiter, withoutTabs, expands, declaredAt) = hereDocs.dequeue()
        if text.substring(declaredAt, line).contains('\n') then
          refuse(
            s"the line that starts the here-document \"$delimiter\" goes on in the next one. Put all of the command on one line"
          )
        var isOver = false
        while !isOver do
          if atEnd then unclosed(s"the here-document \"$delimiter\"")
          val end = text.indexOf('\n', pos) match
            case -1 => text.length
            case i  => i
          val written = text.substring(pos, end)
          pos = math.min(end + 1, text.length)
          isOver = (if withoutTabs then written.dropWhile(_ == '\t') else written) == delimiter
          if !isOver && expands then
            if written.endsWith("\\") then
              refuse(
                s"a line of the here-document \"$delimiter\" ends with a backslash, which joins the next one to it, also the one that " +
                  s"ends the text. Write <<'$delimiter' if nothing in it is to be expanded"
              )
            val scan = new Scan(written)
            scan.hereDocLine(delimiter)
            read ++= scan.read

    /** One line of a here-document. What starts in it has to end in it: the shells look for the end of the text at different times. */
    private def hereDocLine(delimiter: String): Unit =
      try
        while !atEnd do step(inQuotes = true, inHereDoc = true)
      catch
        case refused: IllegalArgumentException =>
          throw IllegalArgumentException(
            s"${refused.getMessage} It stands in a line of the here-document \"$delimiter\". Give such a value to a variable before it",
            refused
          )

    /** The end of a here-document that is announced here. */
    private def delimiter(operator: String): Unit =
      val start = pos
      if captures > 0 then
        refuse(
          "a here-document stands inside a \"$(\" in it, where Bash 3.2 cannot find the end. Put it into a function or a file"
        )
      while !atEnd && !isMeta(peek) ||
        peek == ' ' && "'\"".contains(text(start)) && text.indexOf(text(start), start + 1) > pos
      do
        pos += 1
      text.substring(start, pos) match
        case written @ Delimiter(plain, single, double) =>
          isList = true
          hereDocs +=
            HereDoc(List(plain, single, double).find(_ != null).get, operator == "<<-", written == plain, start)
        case written =>
          refuse(s"the delimiter $written of a here-document in it is no plain word, such as EOF or 'EOF'")

    /** A redirection. It gives back a process substitution, which is a word. */
    private def redirection(): Option[Token] =
      val start = pos
      if looksAt("<(") || looksAt(">(") then
        if pos > 0 && !" \t\n(".contains(text(pos - 1)) then
          refuse("a process substitution stands in it right after a word. Put a blank before it")
        pos += 2
        capture()
        Some(Token(text.substring(start, pos), None))
      else
        val operator = List("<<<", "<<-", "<<", "<&", ">&", ">>", ">|", "<>", "<", ">").find(looksAt).get
        pos += operator.length
        blanks()
        if atEnd || peek == '\n' || peek == '#' then refuse(s"nothing follows the \"$operator\" in it")
        if looksAt("<(") || looksAt(">(") then { val _ = redirection() }
        else if operator == "<<" || operator == "<<-" then delimiter(operator)
        else { val _ = word() }
        None

    /** What stands between `[[` and `]]`. A shell that does not have it reads a command there, so it holds nothing that would open
      * something else in that.
      */
    private def test(): Unit =
      var isOver    = false
      var atCommand = false
      var parens    = 0
      isInTest = true
      while !isOver do
        if atEnd then unclosed("a \"[[\"")
        else if isBlank(peek) then pos += 1
        else if looksAt("<<") then refuse("a \"<<\" stands in a \"[[\" in it, where dash looks for a here-document")
        else if looksAt("&&") || looksAt("||") then
          pos += 2
          atCommand = true
        else if peek == '(' || peek == ')' && parens > 0 then
          parens += (if peek == '(' then 1 else -1)
          pos += 1
        else if "<>".contains(peek) && !looksAt("<(") && !looksAt(">(") then pos += 1
        else if isMeta(peek) || peek == '#' then
          refuse(
            s"a \"[[\" in it holds a \"${shown(peek)}\", which not every shell reads as a part of it. Put it on one line, and quote the texts"
          )
        else
          val token = word()
          if atCommand && Starts(token.text) then
            refuse(
              s"\"${token.text}\" stands in a \"[[\" in it, where dash takes it for the start of a statement. Quote it"
            )
          atCommand = atCommand && token.isPlain("!")
          isOver = token.isPlain("]]")
          if isOver && parens > 0 then unclosed("a \"(\"")
      isInTest = false

    /** A calculation, up to the two parentheses that end it. */
    private def arithmetic(isStatement: Boolean): Unit =
      val start = pos
      var depth = 2
      while depth > 0 do
        if atEnd then unclosed("a calculation")
        else if "'\"\\`\n".contains(peek) then
          refuse(
            "a calculation in it holds a quote, a backslash, a backtick or a new line. Give the value to a variable first"
          )
        else if peek == '#' && !(text(pos - 1).isLetterOrDigit || text(pos - 1) == '$') then
          refuse("a calculation in it holds a \"#\", which Bash 3.2 takes for the start of a comment")
        else if isStatement && looksAt("<<") then
          refuse("a \"<<\" stands in a \"((\" in it, where dash looks for a here-document. Write x=$((...))")
        else if depth == 2 && peek == ')' && !looksAt("))") then
          refuse(
            "two parentheses start in it like a calculation and do not end like one. For commands write $( (...) ) or ( (...) )"
          )
        else if peek == '(' || peek == ')' then
          depth += (if peek == '(' then 1 else -1)
          pos += 1
        else step(inQuotes = true)
      read ++= Name.findAllIn(text.substring(start, pos))
      // A shell without ((...)) reads two subshells here.
      if isStatement then
        for word <- "[a-z]+|\\{".r.findAllIn(text.substring(start, pos)) if Starts(word) do
          refuse(s"\"$word\" stands in a \"((\" in it, where dash takes it for the start of a statement")

    private def word(): Token =
      val start = pos
      val value = StringBuilder()
      var plain = true
      // After any other word than a name with "=", Bash takes "=(" for the head of a function.
      def takesItems = pos > start && !isExpression &&
        (isInTest && "?*+@!".contains(text(pos - 1)) ||
          text(pos - 1) == '=' && ItemsStart.matches(text.substring(start, pos)))
      while !atEnd && !isMeta(peek) || peek == '(' && takesItems do
        peek match
          case '(' =>
            // The items of an array, or a pattern of Bash such as @(a|b).
            plain = false
            pos += 1
            items()
          case '\\' =>
            if pos + 1 >= text.length then
              refuse("the backslash at its end would join it with what the script has after it")
            if text(pos + 1) == '\n' then
              refuse(
                "a backslash at the end of a line joins it with the next one in the middle of a word. Put a blank before the backslash"
              )
            value += text(pos + 1)
            pos += 2
          case '\'' =>
            val end = text.indexOf('\'', pos + 1)
            if end < 0 then unclosed("a single quote")
            value ++= text.substring(pos + 1, end)
            pos = end + 1
          case '"' =>
            val from = pos + 1
            quoted()
            val inside = text.substring(from, pos - 1)
            if inside.exists("$`\\".contains(_)) then plain = false else value ++= inside
          case '$' if isExpression && pos == text.length - 1 =>
            refuse("a $ at its end would join with the quotes that can follow it. Write '$'")
          case '$' | '`' =>
            plain = false
            step(inQuotes = false)
          case '#' if captures > 0 && pos > start && isBlank(text(pos - 1)) =>
            refuse(
              "a \"#\" stands after a blank inside a \"$(\" in it, where Bash 3.2 takes it for the start of a comment. Quote it"
            )
          case c =>
            if "*?[~{".contains(c) then plain = false
            value += c
            pos += 1
      Token(text.substring(start, pos), Option.when(plain)(value.result()))

    private def items(): Unit =
      while !atEnd && peek != ')' do
        if peek == '#' && " \t\n(".contains(text(pos - 1)) then comment()
        else if " \t\n".contains(peek) || isInTest && peek == '|' then pos += 1
        else if isMeta(peek) then refuse(s"the items of an array in it hold a \"${shown(peek)}\" without quotes")
        else
          val item = word()
          if item.text.startsWith("[") && !item.text.contains(']') then unclosed("the \"[\" of an array")
      if atEnd then unclosed("a \"(\"")
      pos += 1

    /** The rest of a text in double quotes. */
    private def quoted(): Unit =
      pos += 1
      while !atEnd && peek != '"' do step(inQuotes = true)
      if atEnd then unclosed("a double quote")
      pos += 1

    /** One character, or all that a quote, a backslash or a dollar stands for. */
    private def step(inQuotes: Boolean, inHereDoc: Boolean = false): Unit =
      if peek == '$' then Read.findPrefixMatchOf(text.substring(pos)).foreach(read += _.group(1))
      if looksAt("\\") then
        if pos + 1 >= text.length then
          refuse("the backslash at its end would join it with what the script has after it")
        if text(pos + 1) == '\n' && text(pos - 1) == '$' then
          refuse("a backslash at the end of a line stands between a $ and what belongs to it")
        pos += 2
      else if isExpression && copies == 0 && (looksAt("$?") || looksAt("${?")) then
        refuse(
          "it reads $?, which every command overwrites. Write defineLastStatus(\"status\") right after the command, and use the variable"
        )
      else if looksAt("$$") then
        pos += 2
        if !atEnd && ("{([".contains(peek) || !inQuotes && "'\"".contains(peek)) then
          refuse(
            "a \"$$\" in it stands right before a bracket or a quote, which Bash reads together. Write \"$$\" in quotes"
          )
      else if looksAt("$((") then calculation()
      else if looksAt("$[") then refuse("it has a \"$[\", which only Bash takes for a calculation. Write $((...))")
      else if looksAt("$(") then
        pos += 2
        capture()
      else if looksAt("${") then
        if !Parameter.matches(text.drop(pos)) then
          refuse("a \"${\" in it is not followed by the name of a variable and an operator that the shells know")
        pos += 2
        while !atEnd && peek != '}' do inBraces(inQuotes, inHereDoc)
        if atEnd then unclosed("a \"${\"")
        pos += 1
      else if looksAt("$'") && !inQuotes then
        pos += 2
        while !atEnd && peek != '\'' do
          if looksAt("\\'") then
            refuse("a \"$'\" in it holds a \\', where dash ends the text. Write \\047 for the quote")
          pos += (if peek == '\\' then 2 else 1)
        if atEnd then unclosed("a \"$'\"")
        pos += 1
      else if peek == '`' then backticks(inQuotes)
      else if peek == '"' && !inHereDoc then quoted()
      else if peek == '\'' && !inQuotes then
        val end = text.indexOf('\'', pos + 1)
        if end < 0 then unclosed("a single quote")
        pos = end + 1
      else pos += 1

    /** A part of what stands in `${...}`. In double quotes each shell has rules of its own for the quotes in there. */
    private def inBraces(inQuotes: Boolean, inHereDoc: Boolean): Unit =
      def refuseQuote() =
        refuse(
          "a quote stands in a \"${...}\" that is in quotes itself, which the shells read in different ways. Give the value to a variable first"
        )
      if peek == '\n' || looksAt("\\\n") then
        refuse("a \"${...}\" in it goes on in the next line. Give the value to a variable first")
      else if looksAt("<(") || looksAt(">(") then
        refuse("a \"${...}\" in it holds a process substitution. Give the value to a variable first")
      else if "()".contains(peek) || peek == '#' && isBlank(text(pos - 1)) then
        refuse(
          "a \"${...}\" in it holds a parenthesis or a \"#\" after a blank, which Bash 3.2 can read as code. Give the value to a variable first"
        )
      else if inHereDoc && "'\"".contains(peek) || inQuotes && peek == '\'' then refuseQuote()
      else if inQuotes && peek == '"' then
        val start = pos + 1
        quoted()
        // Whether the quotes nest or take turns, these texts end at the same place.
        val inside = text.substring(start, pos - 1)
        if inside.exists("'\\`".contains(_)) || inside.count(_ == '}') != "\\$\\{".r.findAllIn(inside).size then
          refuseQuote()
      else step(inQuotes, inHereDoc)

    private def calculation(): Unit =
      pos += 3
      arithmetic(isStatement = false)
