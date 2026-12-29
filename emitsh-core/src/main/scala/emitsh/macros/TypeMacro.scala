package emitsh.macros

import scala.quoted.*
import scala.util.boundary
import emitsh.Product
import emitsh.dsl.ShFn
import emitsh.target.{Capability, Mktemp, ShellTarget}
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
      refuse(s"Num, Path and Silent carry guarantees of ${Product.name} that an unchecked text cannot give")
    Checked.certify(value)

  /** The rule that lets an author say what a command prints: `A` is one known type, and no number. */
  sealed trait Claimable[A <: Str]

  /** The rule that lets an author say what an argument or a variable of the environment holds: as [[Claimable]], and not
    * Silent either, which is said of commands.
    */
  sealed trait Readable[A <: Str]

  /** Checks the type in `call[A]`, such as `typedCmd[A]`. The token has to have a value, and that is the name of the call. */
  inline def checkClaimable[A <: Str](inline call: String): Checked[Claimable[A], String] = ${ claimable[A]('call) }
  inline def checkReadable[A <: Str](inline call: String): Checked[Readable[A], String]   = ${ readable[A]('call) }

  def claimable[A <: Str: Type](call: Expr[String])(using Quotes): Expr[Checked[Claimable[A], String]] =
    claimed[A](
      call.valueOrAbort,
      "what a program prints",
      "Name the type of what the program prints: typedCmd[Str](...) for any text, or a more exact one such as typedCmd[Path](...)",
      "val n = define(\"n\", parseNum(capture(cmd(...))) orElse exit(1))",
    )
    Checked.certify(call)

  def readable[A <: Str: Type](call: Expr[String])(using Quotes): Expr[Checked[Readable[A], String]] =
    import quotes.reflect.*
    val (what, example, read) = call.valueOrAbort match
      case "arg" => ("an argument", "arg[Str](1) for any text, or a more exact one such as arg[Path](1)", "arg[Str](1)")
      case _     =>
        (
          "a variable of the environment",
          "envVar[Str](\"NAME\") for any text, or a more exact one such as envVar[Path](\"HOME\")",
          "envVar[Str](\"NAME\")"
        )
    val advice = s"Name the type of the value: $example"
    val meant  = claimed[A](call.valueOrAbort, what, advice, s"val n = define(\"n\", parseNum($read) orElse exit(1))")
    if meant <:< TypeRepr.of[Silent] then
      report.errorAndAbort(
        s"${call.valueOrAbort}[${name[A]}] is refused: Silent is said of a command that prints nothing. $advice."
      )
    Checked.certify(call)

  /** The rule that lets an author say what raw shell code gives: one known type. A number is allowed, because nothing about raw code
    * is checked, and the name of the operation says so.
    */
  sealed trait Raw[A <: Str]

  /** Checks the type in `call[A]`, where nobody has to name it: a missing one would be Nothing, which fits everywhere. */
  inline def checkRaw[A <: Str](inline call: String): Checked[Raw[A], String] = ${ raw[A]('call) }

  def raw[A <: Str: Type](call: Expr[String])(using Quotes): Expr[Checked[Raw[A], String]] =
    import quotes.reflect.*
    def refuse(why: String): Nothing = report.errorAndAbort(
      s"${call.valueOrAbort}[${name[A]}] is refused: $why. Name the type of what the raw code gives, as in ${call.valueOrAbort}[Str](...). " +
        "A generic helper must be an `inline def`, so that the type is known here."
    )
    val meant = concrete(TypeRepr.of[A], refuse)
    if meant <:< TypeRepr.of[Silent] then refuse("Silent is said of a command that prints nothing")
    Checked.certify(call)

  /** The rule that a parameter of a function has one known type. The value says whether it is a number. */
  sealed trait Param[A <: Str]

  /** Checks the type of the parameter `call`, such as `shFn1`. */
  inline def checkParam[A <: Str](inline call: String): Checked[Param[A], String] = ${ param[A]('call) }

  /** What [[checkParam]] gives for a number. */
  private[emitsh] val NumberParam = "number"

  def param[A <: Str: Type](call: Expr[String])(using Quotes): Expr[Checked[Param[A], String]] =
    import quotes.reflect.*
    def refuse(why: String): Nothing = report.errorAndAbort(
      s"a parameter of type ${name[A]} in ${call.valueOrAbort} is refused: $why. Name one type for each parameter, such as Str, Path, " +
        "Num or one of your own. A generic helper must be an `inline def`, so that the type is known here."
    )
    val meant = concrete(TypeRepr.of[A], refuse)
    if meant <:< TypeRepr.of[Silent] then refuse("Silent is said of a command that prints nothing")
    Checked.certify(Expr(if meant <:< TypeRepr.of[Num] then NumberParam else "text"))

  /** The rule that says whether a variable is a number. */
  sealed trait Kind[A <: Str]

  /** Finds out whether a variable of type `A` holds a number. One whose type is not known here counts as a number, because it
    * could be one.
    */
  inline def kindOf[A <: Str]: Checked[Kind[A], String] = ${ kind[A] }

  def kind[A <: Str: Type](using Quotes): Expr[Checked[Kind[A], String]] =
    import quotes.reflect.*
    val isText = boundary[Boolean]:
      !(concrete(TypeRepr.of[A], _ => boundary.break(false)) <:< TypeRepr.of[Num])
    Checked.certify(Expr(if isText then "text" else NumberParam))

  /** The rule that no function of a library takes a number. */
  sealed trait LibraryExports

  /** Checks the types of functions that other shell scripts will call. */
  inline def checkLibraryExports[T <: ShellTarget, C <: Capability](
      inline exports: Seq[ShFn[T, C, ?, ?]]
  ): Checked[LibraryExports, Seq[ShFn[T, C, ?, ?]]] = ${ libraryExports[T, C]('exports) }

  def libraryExports[T <: ShellTarget: Type, C <: Capability: Type](exports: Expr[Seq[ShFn[T, C, ?, ?]]])(using
      Quotes
  ): Expr[Checked[LibraryExports, Seq[ShFn[T, C, ?, ?]]]] =
    import quotes.reflect.*
    def takesNumber(tpe: TypeRepr): Boolean = tpe.dealias match
      case AppliedType(_, args) => args.exists(takesNumber)
      case single               => !(single =:= TypeRepr.of[Nothing]) && single <:< TypeRepr.of[Num]
    exports match
      // Functions that come in a list have no types here. Compiling the library checks them.
      case Varargs(each) => each.foreach: fn =>
          fn.asTerm.tpe.widen.baseType(TypeRepr.of[ShFn].typeSymbol) match
            case AppliedType(_, List(_, _, args, _)) if takesNumber(args) =>
              report.errorAndAbort(
                "a library cannot export a function with a Num parameter: other shell scripts call it, nothing checks what they pass, and " +
                  "Bash runs the commands in a text that it calculates with. Take a Str, and check it inside the function: " +
                  "val n = define(\"n\", parseNum(text) orElse returnCode(2)).",
                fn,
              )
            case _ => ()
      case _ => ()
    Checked.certify(exports)

  /** The class behind `A`, unless it is a number or not known. */
  private def claimed[A <: Str: Type](call: String, what: String, advice: String, number: String)(using
      Quotes
  ): quotes.reflect.TypeRepr =
    import quotes.reflect.*
    def refuse(why: String): Nothing = report.errorAndAbort(
      s"$call[${name[A]}] is refused: $why. $advice. A generic helper must be an `inline def`, so that the type is known here."
    )
    val meant = concrete(TypeRepr.of[A], refuse)
    if meant <:< TypeRepr.of[Num] then
      report.errorAndAbort(
        s"$call[${name[A]}] is refused: $what can be any text, and Bash runs the commands in a text such as n[$$(id)] when it " +
          s"calculates with it. Read it as text and check it in the script: $number. In place of orElse, " +
          "`orDefault 4` goes on with another number."
      )
    meant

  /** Refuses a type that is not one capability of the caller's own. */
  private[macros] def customCapability[C <: Capability: Type](using Quotes): Unit =
    import quotes.reflect.*
    def refuse(why: String): Nothing = report.errorAndAbort(
      s"declareCapability[${name[C]}] is refused: $why. Name a trait of your own, as in " +
        "`trait Timeout extends Capability` and `declareCapability[Timeout](\"timeout\")`."
    )
    val meant = concrete(TypeRepr.of[C], refuse)
    if meant =:= TypeRepr.of[Capability] then refuse("Capability alone names no utility")
    if meant <:< TypeRepr.of[Mktemp] then refuse(s"Mktemp belongs to ${Product.name}; opt in to it with Caps.mktemp")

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
      case single if single.isSingleton                         => refuse("it is the type of a single value")
      case AnnotatedType(inner, _)                              => resolve(inner)
      case Refinement(parent, _, _)                             => resolve(parent)
      case ref: TypeRef if ref.isOpaqueAlias                    => resolve(ref.translucentSuperType)
      case AppliedType(ref: TypeRef, args) if ref.isOpaqueAlias => resolve(ref.translucentSuperType.appliedTo(args))
      case other                                                => other
    val meant = resolve(tpe)
    meant match
      case _: OrType  => refuse("it is a union of types")
      case _: AndType => refuse("it is an intersection of types")
      case _          => ()
    if meant =:= TypeRepr.of[Nothing] then refuse("the type is missing, or it is Nothing")
    if !meant.typeSymbol.isClassDef then refuse("it is an abstract type, which could stand for any other")
    meant
