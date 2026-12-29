package emitsh.types

import emitsh.ast as Ast
import emitsh.ast.WordPart

/** A redirection as a value, for a custom file descriptor or a compound statement. `Redirect` makes one. */
final class RedirectSpec private[emitsh] (private[emitsh] val node: Ast.Redirect) extends NoText

/** A text that a command reads from its standard input. `hereDocLiteral` and `hereDocExpanded` make one. */
final class HereDoc private[emitsh] (
    private[emitsh] val delimiter: String,
    private[emitsh] val body: Either[String, Ast.Word],
) extends NoText:
  private[emitsh] def on(fd: Ast.Fd): Ast.Redirect = Ast.Redirect.HereDoc(fd, delimiter, body)

/** What a here-document cannot hold in every shell. In each case the text can be given to a variable, because no shell looks
  * inside a value.
  */
private[emitsh] object HereDoc:
  private def refuse(why: String): Nothing = throw IllegalArgumentException(
    s"$why Give the text to a variable first, and write that: val text = define(\"text\", ...), and then " +
      "hereDocExpanded(\"EOF\", text)."
  )

  def checkExpanded(body: Ast.Word): Unit =
    val nodes = Ast.Tree.all(List(body)).toList
    for case WordPart.AnsiC(escaped) <- nodes if Ast.AnsiC.decode(escaped).isEmpty do
      refuse(
        s"this here-document holds $$'$escaped', with a byte that is no character of ASCII, and Bash does not know these quotes there."
      )
    if body.parts.exists(_.isInstanceOf[WordPart.RawExpr]) then
      refuse("this here-document holds raw shell code, and its quotes would be a part of the text there.")
    if texts(body).exists(_.contains('\u0001')) then
      refuse("this here-document holds the character U+0001, which Bash 3.2 drops there.")
    for case WordPart.ParamExpand(_, op) <- nodes; word <- Ast.Tree.operand(op); text <- texts(word) do
      if text.contains('"') || text.contains('\u0001') then
        refuse(
          "a value of this here-document has a default or message with a double quote in it, which Bash 3.2 reads in another way there."
        )
    for case WordPart.Capture(commands, _) <- nodes do
      if literals(commands).exists(_.contains("\\\n")) then
        refuse("a capture in this here-document has a backslash at the end of a line, and Bash would drop both.")

  /** Bash 3.2 looks for the end of `$(...)` without knowing here-documents, so a quote or a parenthesis in one leads it astray. */
  def checkCaptured(commands: Ast.AndOr): Unit =
    for case Ast.Redirect.HereDoc(_, _, body) <- Ast.Tree.all(List(commands)) do
      if body.fold(Iterator(_), literals).exists(_.exists("'\"()`\\".contains(_))) then
        refuse(
          "this capture or process substitution has a here-document with a quote, a parenthesis, a backtick or a backslash in its text, and Bash 3.2, the sh " +
            "of macOS, cannot find the end of such a capture."
        )

  private def texts(word: Ast.Word): List[String] = word.parts.collect {
    case WordPart.Lit(text)      => text
    case WordPart.AnsiC(escaped) => Ast.AnsiC.decode(escaped).getOrElse("")
  }

  /** The texts in these commands, and raw code, which can hold a here-document of its own. */
  private def literals(node: Ast.Node): Iterator[String] = Ast.Tree.all(List(node)).collect {
    case WordPart.RawExpr(text)  => text
    case WordPart.Lit(text)      => text
    case WordPart.AnsiC(escaped) => Ast.AnsiC.decode(escaped).getOrElse("")
  }
