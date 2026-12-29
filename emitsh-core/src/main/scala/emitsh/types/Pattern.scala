package emitsh.types

import emitsh.ast.CasePattern

/** A pattern for `caseOf` and for the `strip` methods. `glob` and `lit` make one. */
final class Pattern private[emitsh] (private[emitsh] val node: CasePattern) extends NoText

private[emitsh] object Pattern:
  /** One piece of a glob pattern. */
  enum Piece:
    case Text(value: String)

    /** `*` or `?` */
    case Wildcard(symbol: Char)

    /** `[...]`: `members` are classes such as `[:digit:]`, and single characters. */
    case Bracket(negated: Boolean, members: List[String])

  private val Classes =
    Set("alnum", "alpha", "blank", "cntrl", "digit", "graph", "lower", "print", "punct", "space", "upper", "xdigit")

  /** The pieces of a pattern, or an exception that says why the shells would not agree on what it matches. */
  def pieces(pattern: String): List[Piece] =
    def refuse(why: String) = throw IllegalArgumentException(s"the pattern \"$pattern\" $why")

    /** The members from `i` on, and where the `]` is. One that comes first is a member. */
    def members(i: Int, found: List[String]): (List[String], Int) =
      if i >= pattern.length then
        refuse(
          "has a [ without its ]. For a [ that stands for itself, write [[], or lit(...) if nothing in the text is a pattern."
        )
      else if pattern(i) == ']' && found.nonEmpty then (found.reverse, i)
      else if pattern(i) == '[' && pattern.lift(i + 1).exists(".=:".contains(_)) then
        val end = pattern.indexOf(s"${pattern(i + 1)}]", i + 2)
        if pattern(i + 1) != ':' || end < 0 || !Classes(pattern.substring(i + 2, end)) then
          refuse(
            "has a class that POSIX does not define for every locale. Write one such as [[:digit:]] or [[:alpha:]]."
          )
        members(end + 2, pattern.substring(i, end + 2) :: found)
      else members(i + 1, pattern(i).toString :: found)

    def from(i: Int, text: String): List[Piece] =
      def before(rest: List[Piece]) = if text.isEmpty then rest else Piece.Text(text) :: rest
      if i >= pattern.length then before(Nil)
      else
        pattern(i) match
          case c @ ('*' | '?') => before(Piece.Wildcard(c) :: from(i + 1, ""))
          case '['             =>
            val negated = pattern.startsWith("!", i + 1)
            if pattern.startsWith("^", i + 1) then
              refuse(
                "starts a set with ^, which dash takes for a character and other shells for \"not\". Write [!...] for \"not\", and put ^ later in the set for the character."
              )
            val (found, end) = members(if negated then i + 2 else i + 1, Nil)
            before(Piece.Bracket(negated, found) :: from(end + 1, ""))
          case c => from(i + 1, text + c)
    from(0, "")
