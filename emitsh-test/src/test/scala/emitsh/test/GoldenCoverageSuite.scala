package emitsh.test

import scala.compiletime.constValue
import scala.compiletime.ops.string.+
import scala.deriving.Mirror
import org.scalatest.funsuite.AnyFunSuite
import emitsh.{Library, Script}
import emitsh.ast.*
import externalcaller.Goldens

/** Whether the golden scripts show how every kind of node is written as shell (VR-2). */
class GoldenCoverageSuite extends AnyFunSuite:
  /** The names with a space after each. The type is computed in one step, where `constValueTuple` inlines one call for each name and
    * reaches a limit of the compiler at 31 kinds.
    */
  private type Joined[Names <: Tuple] <: String = Names match
    case EmptyTuple    => ""
    case first *: rest => (first & String) + " " + Joined[rest]

  private inline def kinds[T](using m: Mirror.SumOf[T]): Set[String] =
    constValue[Joined[m.MirroredElemLabels]].split(" ").toSet.ensuring(_.size ==
      constValue[Tuple.Size[m.MirroredElemLabels]])

  private def nameOf(node: Any): String = node.asInstanceOf[Product].productPrefix

  /** All nodes of the golden scripts, with those of the functions that they call. */
  private lazy val nodes: List[Node] =
    def functions(left: List[FnDef], found: Map[FnId, FnDef]): Iterable[FnDef] = left match
      case Nil                                 => found.values
      case fn :: rest if found.contains(fn.id) => functions(rest, found)
      case fn :: rest                          => functions(fn.calls ::: rest, found.updated(fn.id, fn))
    Goldens.all.map(_.script()).flatMap:
      case script: Script[?, ?] =>
        val called = functions(Tree.calls(script.main) ::: script.extraFns, Map.empty)
        Tree.all(script.main ::: called.toList.flatMap(_.body))
      case library: Library[?, ?] => Tree.all(functions(library.exports, Map.empty).toList.flatMap(_.body))

  private def check(name: String, all: Set[String])(found: PartialFunction[Node, Any]): Unit =
    test(s"VR-2: the golden scripts hold every kind of $name"):
      assert(all.diff(nodes.collect(found).map(nameOf).toSet) == Set.empty)

  test("VR-2: the golden scripts hold a loop over files"):
    assert(nodes.exists { case Files(_, _) => true; case _ => false })

  check("Stmt", kinds[Stmt]) { case node: Stmt => node }
  check("Cond", kinds[Cond]) { case node: Cond => node }
  check("AndOr", kinds[AndOr]) { case node: AndOr => node }
  check("Pipeline", kinds[Pipeline]) { case node: Pipeline => node }
  check("Redirect", kinds[Redirect]) { case node: Redirect => node }
  check("ArgItem", kinds[ArgItem]) { case node: ArgItem => node }
  check("WordPart", kinds[WordPart]) { case node: WordPart => node }
  check("ArithExpr", kinds[ArithExpr]) { case node: ArithExpr => node }
  check("AssignRhs", kinds[AssignRhs]) { case node: AssignRhs => node }
  check("NumFallback", kinds[NumFallback]) { case node: NumFallback => node }
  check("ParamOp", kinds[ParamOp]) { case WordPart.ParamExpand(_, op) => op }
