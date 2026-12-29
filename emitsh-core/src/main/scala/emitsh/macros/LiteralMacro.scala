package emitsh.macros

import scala.annotation.tailrec
import scala.quoted.*
import emitsh.types.{NonZero, NumArg}

/** Checks of literal values while the caller's code compiles. */
object LiteralMacro:
  // The rules a literal can be Checked by.
  sealed trait ExitCode
  sealed trait Divisor
  sealed trait HereDocDelimiter
  sealed trait AnsiCText

  /** An exit or return status. It is in range if it is a literal; any other is checked when the script is
    * compiled to shell.
    */
  inline def checkExitCode(inline code: Int): Checked[ExitCode, Int] = ${ exitCode('code) }

  /** What `/` and `%` divide by: a number that is known here and is not zero, or a NonZero. An Int that is no literal is
    * checked when the script is compiled to shell.
    */
  inline def checkDivisor(inline divisor: NumArg): Checked[Divisor, NumArg] = ${ LiteralMacro.divisor('divisor) }

  /** The delimiter of a here-document whose body is not text known here. */
  inline def checkHereDoc(inline delimiter: String): Checked[HereDocDelimiter, String] =
    ${ hereDocDelimiter('delimiter) }

  /** The delimiter of a here-document, checked against its body when that is a literal. Any other body is
    * checked when the script is compiled to shell.
    */
  inline def checkHereDoc(inline delimiter: String, inline body: String): Checked[HereDocDelimiter, String] =
    ${ hereDoc('delimiter, 'body) }

  /** What stands between the quotes of `$'...'`, with its escapes. */
  inline def checkAnsiC(inline escaped: String): Checked[AnsiCText, String] = ${ ansiC('escaped) }

  def exitCode(code: Expr[Int])(using Quotes): Expr[Checked[ExitCode, Int]] =
    code.value.filter(n => n < 0 || n > 255).foreach { n =>
      refuse(s"exit status $n is outside 0 to 255, the range the shell has. Choose a status in that range.", code)
    }
    Checked.certify(code)

  def divisor(value: Expr[NumArg])(using Quotes): Expr[Checked[Divisor, NumArg]] =
    import quotes.reflect.*
    value match
      case '{ $number: Int } if number.value.contains(0) =>
        refuse(
          "this divides by zero, which has no result. Divide by a number that is not zero, or leave the division out.",
          value
        )
      case _ => ()
    if !(value.asTerm.underlyingArgument.tpe.widen <:< TypeRepr.of[Int | emitsh.types.Expr[NonZero]]) then
      refuse(
        "the divisor is known only when the script runs, and it could be zero. Bash does not stop at a division by zero, even " +
          "under set -e: it goes on with the old value. Check in the script that the number is not zero, and then write " +
          "50 / unsafeNonZero(n) in place of 50 / n. A divisor that is known now is written as a number, as in n / 2.",
        value,
      )
    Checked.certify(value)

  def hereDocDelimiter(delimiter: Expr[String])(using Quotes): Expr[Checked[HereDocDelimiter, String]] =
    val d = Literals.string(delimiter, "here-document delimiter")
    if !"[A-Za-z_][A-Za-z0-9_]*".r.matches(d) then
      refuse(
        s"\"$d\" is not a valid here-document delimiter: it must start with a letter or an underscore, and contain " +
          "only letters, digits and underscores, as in \"EOF\".",
        delimiter,
      )
    Checked.certify(Expr(d))

  def hereDoc(delimiter: Expr[String], body: Expr[String])(using Quotes): Expr[Checked[HereDocDelimiter, String]] =
    val checked = hereDocDelimiter(delimiter)
    for d <- delimiter.value; text <- body.value do
      // The shell ends a line at a newline and at nothing else.
      if text.split("\n", -1).contains(d) then
        refuse(
          s"the here-document has a line \"$d\", which is its own delimiter, so the shell would end it there. " +
            s"Choose a delimiter that is no line of the text, such as \"${d}_END\".",
          body,
        )
    checked

  def ansiC(escaped: Expr[String])(using Quotes): Expr[Checked[AnsiCText, String]] =
    val text = Literals.string(escaped, "$'...' text")
    ansiCProblem(text).foreach(problem => refuse(s"this $$'...' text $problem", escaped))
    Checked.certify(Expr(text))

  private val Simple  = """[abeEfnrtv\\'"?]""".r
  private val Octal   = "[0-7]{1,3}".r
  private val Hex     = "x([0-9a-fA-F]{1,2})".r
  private val Control = """c[A-Za-z\[\]^_]""".r

  /** Control characters that are NUL: Bash keeps the low five bits of what follows `\c`. */
  private val ControlNul = "c[@` ]".r

  private val nulProblem = "holds a NUL character, which no shell word can contain. Remove it."

  /** Why Bash would not read `text` as it looks, in every version from 3.2 on. */
  private def ansiCProblem(text: String): Option[String] =
    @tailrec def from(i: Int): Option[String] =
      if i >= text.length then None
      else
        text(i) match
          case '\u0000' => Some(nulProblem)
          case '\''     => Some("has a single quote that would end it. Write \\' instead.")
          case '\\'     =>
            val rest = text.substring(i + 1)
            // Bash keeps the low eight bits of an octal escape, so \400 is NUL as well.
            val escape: Either[String, Int] =
              if ControlNul.findPrefixOf(rest).isDefined then Left(nulProblem)
              else if rest.startsWith("u") || rest.startsWith("U") then
                Left(s"has the escape \\${rest.head}, which Bash knows only since 4.2. Write the character itself.")
              else
                Octal.findPrefixOf(rest).map(o => (o, Integer.parseInt(o, 8) & 0xff))
                  .orElse(Hex.findPrefixMatchOf(rest).map(m => (m.matched, Integer.parseInt(m.group(1), 16))))
                  .map((matched, code) => if code == 0 then Left(nulProblem) else Right(matched.length))
                  .orElse(Simple.findPrefixOf(rest).orElse(Control.findPrefixOf(rest)).map(e => Right(e.length)))
                  .getOrElse(Left(
                    s"has \\${rest.take(1)}, which starts no escape that every Bash reads alike. Write \\\\ for a backslash."
                  ))
            escape match
              case Left(problem) => Some(problem)
              case Right(length) => from(i + 1 + length)
          case _ => from(i + 1)
    from(0)

  private def refuse(message: String, at: Expr[Any])(using Quotes): Nothing =
    quotes.reflect.report.errorAndAbort(message, at)

private[macros] object Literals:
  /** The value of a literal, which `what` names in the refusal of anything else. */
  def string(value: Expr[String], what: String)(using Quotes): String = value.value.getOrElse:
    quotes.reflect.report.errorAndAbort(
      s"a $what must be a string literal, so that it can be checked while this code compiles. Write it in place.",
      value,
    )
