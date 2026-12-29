package emitsh.macros

import scala.quoted.*
import emitsh.target.{Capability, Mktemp}
import emitsh.types.{Num, Path, Silent, Str}

/** Checks of a type argument while the caller's code compiles. */
object TypeMacro:
  /** The rule a text is Checked by when it may be given the type `A`. */
  sealed trait CustomStr[A <: Str]

  /** Lets `value`, whatever it is, be an `A`, if `A` is a concrete type of the caller's own. The text goes
    * through the check so that it can be had from its proof only.
    */
  inline def checkCustomStr[A <: Str](value: String): Checked[CustomStr[A], String] = ${ customStr[A]('value) }

  def customStr[A <: Str: Type](value: Expr[String])(using Quotes): Expr[Checked[CustomStr[A], String]] =
    import quotes.reflect.*
    def refuse(why: String): Nothing = report.errorAndAbort(
      s"typedLit[${name[A]}] is refused: $why. It takes a concrete type of your own, declared as in `trait GitSha extends Str`."
    )
    val meant = concrete(TypeRepr.of[A], refuse)
    if meant =:= TypeRepr.of[Str] && !isOpaque(TypeRepr.of[A]) then refuse("Str is any text, so pass the string itself")
    if meant <:< TypeRepr.of[Num] || meant <:< TypeRepr.of[Path] || meant <:< TypeRepr.of[Silent] then
      refuse("Num, Path and Silent carry guarantees of emitsh that an unchecked text cannot give")
    Checked.certify(value)

  /** Refuses a type that is not one capability of the caller's own. */
  private[macros] def customCapability[C <: Capability: Type](using Quotes): Unit =
    import quotes.reflect.*
    def refuse(why: String): Nothing = report.errorAndAbort(
      s"declareCapability[${name[C]}] is refused: $why. Name a trait of your own, as in " +
        "`trait Timeout extends Capability` and `declareCapability[Timeout](\"timeout\")`."
    )
    val meant = concrete(TypeRepr.of[C], refuse)
    if meant =:= TypeRepr.of[Capability] then refuse("Capability alone names no utility")
    if meant <:< TypeRepr.of[Mktemp] then refuse("Mktemp belongs to emitsh; opt in to it with Caps.mktemp")

  private def name[A: Type](using Quotes): String =
    import quotes.reflect.*
    TypeRepr.of[A].show(using Printer.TypeReprShortCode)

  private def isOpaque(using Quotes)(tpe: quotes.reflect.TypeRepr): Boolean =
    tpe.dealias.typeSymbol.flags.is(quotes.reflect.Flags.Opaque)

  /** The class behind a type, or a refusal when there is not exactly one. A type that is not known here
    * could turn out to be a forbidden one where it is used.
    *
    * An opaque type is looked into: the scope that defines it can convert between it and its definition,
    * so `opaque type Fake <: Str = Num` would otherwise turn any text into a Num.
    */
  private def concrete(using Quotes)(tpe: quotes.reflect.TypeRepr, refuse: String => Nothing): quotes.reflect.TypeRepr =
    import quotes.reflect.*
    def resolve(t: TypeRepr): TypeRepr = t.dealias.simplified match
      // A value can have more types than the one its declaration shows, as the null of `A & Num` has.
      case single if single.isSingleton => refuse("it is the type of a single value")
      case AnnotatedType(inner, _) => resolve(inner)
      case Refinement(parent, _, _) => resolve(parent)
      case ref: TypeRef if ref.isOpaqueAlias => resolve(ref.translucentSuperType)
      case AppliedType(ref: TypeRef, args) if ref.isOpaqueAlias => resolve(ref.translucentSuperType.appliedTo(args))
      case other => other
    val meant = resolve(tpe)
    meant match
      case _: OrType  => refuse("it is a union of types")
      case _: AndType => refuse("it is an intersection of types")
      case _          => ()
    if meant =:= TypeRepr.of[Nothing] then refuse("the type is missing, or it is Nothing")
    if !meant.typeSymbol.isClassDef then refuse("it is an abstract type, which could stand for any other")
    meant
