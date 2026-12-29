package externalcaller

import org.scalactic.source.Position
import org.scalatest.Assertions
import scala.compiletime.testing.{Error, typeCheckErrors}

/** Snippets that must compile and snippets that must not. A refusal names its reason, so a snippet
  * cannot pass because of a typo; the accepted one beside it differs in the offending part only.
  */
trait CompileChecks extends Assertions:
  // Members and not an import, which would count as unused in a suite that names them in snippets only.
  export emitsh.Fixtures.*

  // Transparent, so that a snippet is checked by the type checker itself, as ordinary code is. Expanded in
  // the later inlining phase, it would get no context parameters, and every script would be refused.
  transparent inline def accepts(inline code: String)(using Position): Unit = expectNone(code, typeCheckErrors(code))

  transparent inline def refuses(inline code: String)(reasons: String*)(using Position): Unit =
    expectReasons(code, typeCheckErrors(code), reasons)

  def expectNone(code: String, errors: List[Error])(using Position): Unit =
    assert(errors.isEmpty, s"must compile: $code\n${errors.map(_.message).mkString("\n")}")

  def expectReasons(code: String, errors: List[Error], reasons: Seq[String])(using Position): Unit =
    assert(errors.nonEmpty, s"must not compile: $code")
    val said = errors.map(_.message).mkString("\n")
    // The compiler breaks long types over several lines, and names a type by its own package or by the
    // one that exports it.
    val flat = said.replaceAll("\\s+", " ").replaceAll("emitsh\\.(types|target|dsl)\\.", "emitsh.")
    for reason <- reasons do assert(flat.contains(reason), s"no \"$reason\" in the errors of: $code\n$said")
