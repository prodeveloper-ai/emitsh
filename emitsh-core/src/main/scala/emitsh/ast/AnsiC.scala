package emitsh.ast

import scala.annotation.tailrec

/** The text of a `$'...'`, for the places where Bash does not know the quotes: a here-document, and the word in `${name:-word}`. */
private[emitsh] object AnsiC:
  private val Simple = Map(
    'a'  -> 7,
    'b'  -> 8,
    'e'  -> 27,
    'E'  -> 27,
    'f'  -> 12,
    'n'  -> 10,
    'r'  -> 13,
    't'  -> 9,
    'v'  -> 11,
    '\\' -> 92,
    '\'' -> 39,
    '"'  -> 34,
    '?'  -> 63,
  )

  /** The text that `escaped` means, which the macro has checked. None if it holds a byte that is no character of ASCII: what
    * character it belongs to depends on the bytes around it.
    */
  def decode(escaped: String): Option[String] =
    @tailrec def from(i: Int, text: StringBuilder): Option[String] =
      if i >= escaped.length then Some(text.result())
      else if escaped(i) != '\\' then from(i + 1, text += escaped(i))
      else
        val rest           = escaped.substring(i + 1)
        val octal          = rest.takeWhile(c => c >= '0' && c <= '7').take(3)
        val (code, length) =
          if octal.nonEmpty then (Integer.parseInt(octal, 8) & 0xff, octal.length)
          else if rest(0) == 'x' then
            val hex = rest.drop(1).takeWhile("0123456789abcdefABCDEF".contains(_)).take(2)
            (Integer.parseInt(hex, 16), 1 + hex.length)
          else if rest(0) == 'c' then (rest(1) & 0x1f, 2)
          else (Simple(rest(0)), 1)
        if code > 127 then None else from(i + 1 + length, text += code.toChar)
    from(0, StringBuilder())
