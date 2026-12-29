package emitsh.ast

import emitsh.target.{CapSpec, TargetId}

/** Tells one shell function from another, whatever their names are. */
private[emitsh] final case class FnId(value: Long)

private[emitsh] object FnId:
  /** From the numbers of the scopes, because only equality counts here too. */
  def fresh(): FnId = FnId(ScopeId.fresh().value)

/** A shell function. Its statements are made once, when something asks for them first: a function that calls itself does not
  * exist yet while its definition is evaluated.
  *
  * @param name with the prefix of the namespace
  * @param scopeId the scope of the body, which owns the parameters as well
  * @param fixedArity how many parameters it has before `"$@"`
  * @param takesMore whether it takes any number of arguments after them
  * @param numParams which of the parameters are numbers, counted from 1
  */
private[emitsh] final class FnDef(
    val id: FnId,
    val name: String,
    val targetId: TargetId,
    val caps: CapSpec[?],
    val scopeId: ScopeId,
    val fixedArity: Int,
    val takesMore: Boolean,
    val numParams: Set[Int],
    build: () => List[Stmt],
):
  lazy val body: List[Stmt] = build()

  /** A caller that emitsh does not check could pass a text for a number. */
  def hasNumParam: Boolean      = numParams.nonEmpty
  def capIds: Vector[String]    = caps.ids
  def calls: List[FnDef]        = Tree.calls(body)
  override def toString: String = s"$name()"
