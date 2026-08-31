package dotty.tools
package dotc
package core

import Symbols.*, Types.*, Contexts.*, Flags.*, Names.*, StdNames.*, Phases.*
import Flags.JavaDefined
import Uniques.unique
import backend.sjs.JSDefinitions
import transform.ExplicitOuter.*
import transform.Specialization
import transform.ValueClasses.*
import transform.ContextFunctionResults.*
import unpickleScala2.Scala2Erasure
import Decorators.*
import Definitions.MaxImplementedFunctionArity
import scala.annotation.tailrec
import dotty.tools.dotc.transform.DesugarSpecializedTraits
import dotty.tools.dotc.util.Property

/** The language in which the definition being erased was written. */
enum SourceLanguage:
  case Java, Scala2, Scala3
  def isJava: Boolean = this eq Java
  def isScala2: Boolean = this eq Scala2
  def isScala3: Boolean = this eq Scala3
object SourceLanguage:
  /** The language in which `sym` was defined. */
  def apply(sym: Symbol)(using Context): SourceLanguage =
    // We might be using this method while recalculating the denotation,
    // so let's use `lastKnownDenotation`.
    // This is ok as the source of the symbol and whether it is inline should
    // not change between runs/phases.
    val denot = sym.lastKnownDenotation
    if denot.is(JavaDefined) then
      SourceLanguage.Java
    // Scala 2 methods don't have Inline set, except for the ones injected with `patchStdlibClass`
    // which are really Scala 3 methods.
    else if denot.isClass && denot.is(Scala2x)
          || (denot.maybeOwner.lastKnownDenotation.is(Scala2x) && !denot.is(Inline))
          || denot.is(Param) && denot.maybeOwner.is(Method)  && denot.maybeOwner.maybeOwner.lastKnownDenotation.is(Scala2x) then
      SourceLanguage.Scala2
    else
      SourceLanguage.Scala3

  /** Number of bits needed to represent this enum. */
  def bits: Int =
    val len = values.length
    val log2 = 31 - Integer.numberOfLeadingZeros(len)
    if len == 1 << log2 then
      log2
    else
      log2 + 1

   /** A common language to use when matching definitions written in different
    *  languages.
    */
  def commonLanguage(x: SourceLanguage, y: SourceLanguage): SourceLanguage =
    if x.ordinal > y.ordinal then x else y
end SourceLanguage

/** Erased types are:
 *
 *  ErasedValueType
 *  TypeRef(prefix is ignored, denot is ClassDenotation)
 *  TermRef(prefix is ignored, denot is SymDenotation)
 *  JavaArrayType
 *  AnnotatedType
 *  MethodType
 *  ThisType
 *  SuperType
 *  ClassInfo (NoPrefix, ...)
 *  NoType
 *  NoPrefix
 *  WildcardType
 *  ErrorType
 *
 *  only for isInstanceOf, asInstanceOf: PolyType, TypeParamRef, TypeBounds
 *
 */
object TypeErasure:

  private val DisallowSpecialized = Property.Key[Unit]

  private def erasureDependsOnArgs(sym: Symbol)(using Context) =
    sym == defn.ArrayClass
    || sym == defn.PairClass
    || sym == defn.MaybeClass
    || sym.isDerivedValueClass
    || sym.isSpecializedTrait

  /** The arity of this tuple type, which can be made up of EmptyTuple, TupleX and `*:` pairs.
   *
   *  NOTE: This method is used to determine how to erase tuples, so it can
   *        only be changed in very limited ways without breaking
   *        binary-compatibility. In particular, note that it returns -1 for
   *        all tuples that end with the `EmptyTuple` type alias instead of
   *        `EmptyTuple.type` because of a missing dealias, but this is now
   *        impossible to fix.
   *
   *  @return  The arity if it can be determined, or:
   *           -1 if this type does not have a fixed arity
   *           -2 if the arity depends on an uninstantiated type variable or WildcardType.
   */
  def tupleArity(tp: Type)(using Context): Int = tp/*.dealias*/ match
    case AppliedType(tycon, _ :: tl :: Nil) if tycon.isRef(defn.PairClass) =>
      val arity = tupleArity(tl)
      if (arity < 0) arity else arity + 1
    case tp: SingletonType =>
      if tp.termSymbol == defn.EmptyTupleModule then 0 else -1
    case tp: AndOrType =>
      val arity1 = tupleArity(tp.tp1)
      val arity2 = tupleArity(tp.tp2)
      if arity1 == arity2 then arity1 else math.min(-1, math.min(arity1, arity2))
    case tp: WildcardType => -2
    case tp: TypeVar if !tp.isInstantiated => -2
    case _ =>
      if defn.isTupleNType(tp) then tp.dealias.argInfos.length
      else tp.dealias match
        case tp: TypeVar if !tp.isInstantiated => -2
        case _ => -1

  def normalizeClass(cls: ClassSymbol)(using Context): ClassSymbol =
    defn.specialErasure.get(cls) match
      case Some(se) => se
      case None =>
        if cls.owner == defn.ScalaPackageClass && cls == defn.UnitClass then defn.BoxedUnitClass
        else cls

  /** A predicate that tests whether a type is a legal erased type. Only asInstanceOf and
   *  isInstanceOf may have types that do not satisfy the predicate.
   *  ErasedValueType is considered an erased type because it is valid after Erasure (it is
   *  eliminated by ElimErasedValueType).
   */
  def isErasedType(tp: Type)(using Context): Boolean = tp match {
    case _: ErasedValueType =>
      true
    case tp: TypeRef =>
      val sym = tp.symbol
      sym.isClass &&
      (!erasureDependsOnArgs(sym) || sym.isDerivedValueClass) &&
      !defn.specialErasure.contains(sym) &&
      !defn.isSyntheticFunctionClass(sym)
    case _: TermRef =>
      true
    case JavaArrayType(elem) =>
      isErasedType(elem)
    case AnnotatedType(tp, _) =>
      isErasedType(tp)
    case ThisType(tref) =>
      isErasedType(tref)
    case tp: MethodType =>
      tp.paramInfos.forall(isErasedType) && isErasedType(tp.resultType)
    case tp @ ClassInfo(pre, _, parents, decls, _) =>
      isErasedType(pre) && parents.forall(isErasedType) //&& decls.forall(sym => isErasedType(sym.info)) && isErasedType(tp.selfType)
    case NoType | NoPrefix | WildcardType | _: ErrorType | SuperType(_, _) =>
      true
    case _ =>
      false
  }

  /** A type representing the semi-erasure of a derived value class, see SIP-15
   *  where it's called "C\$unboxed" for a class C.
   *  Derived value classes are erased to this type during Erasure (when
   *  semiEraseVCs = true) and subsequently erased to their underlying type
   *  during ElimErasedValueType. This type is outside the normal Scala class
   *  hierarchy: it is a subtype of no other type and is a supertype only of
   *  Nothing. This is because this type is only useful for type adaptation (see
   *  `Erasure.Boxing#adaptToType`).
   *
   *  @param   tycon             A TypeRef referring to the value class symbol
   *  @param   erasedUnderlying  The erased type of the single field of the value class
   */
  abstract case class ErasedValueType(tycon: TypeRef, erasedUnderlying: Type)
  extends CachedGroundType with ValueType {
    override def computeHash(bs: Hashable.Binders): Int = doHash(bs, tycon, erasedUnderlying)
  }

  final class CachedErasedValueType(tycon: TypeRef, erasedUnderlying: Type)
    extends ErasedValueType(tycon, erasedUnderlying)

  object ErasedValueType {
    def apply(tycon: TypeRef, erasedUnderlying: Type)(using Context): ErasedValueType = {
      assert(erasedUnderlying.exists)
      unique(new CachedErasedValueType(tycon, erasedUnderlying))
    }
  }

  private def erasureIdx(sourceLanguage: SourceLanguage, semiEraseVCs: Boolean, isConstructor: Boolean, isSymbol: Boolean, inSigName: Boolean) =
    extension (b: Boolean) def toInt = if b then 1 else 0
    inSigName.toInt
    + (isSymbol.toInt         << 1)
    + (isConstructor.toInt    << 2)
    + (semiEraseVCs.toInt     << 3)
    + (sourceLanguage.ordinal << 4)

  private val erasures = new Array[TypeErasure](1 << (SourceLanguage.bits + 4))

  for
    sourceLanguage <- SourceLanguage.values
    semiEraseVCs <- List(false, true)
    isConstructor <- List(false, true)
    isSymbol <- List(false, true)
    inSigName <- List(false, true)
  do
    erasures(erasureIdx(sourceLanguage, semiEraseVCs, isConstructor, isSymbol, inSigName)) =
      new TypeErasure(sourceLanguage, semiEraseVCs, isConstructor, isSymbol, inSigName)

  /** Produces an erasure function. See the documentation of the class [[TypeErasure]]
   *  for a description of each parameter.
   */
  private def erasureFn(sourceLanguage: SourceLanguage, semiEraseVCs: Boolean, isConstructor: Boolean, isSymbol: Boolean, inSigName: Boolean): TypeErasure =
    erasures(erasureIdx(sourceLanguage, semiEraseVCs, isConstructor, isSymbol, inSigName))

  /** The current context with a phase no later than erasure */
  def preErasureCtx(using Context) =
    if (ctx.erasedTypes) ctx.withPhase(erasurePhase) else ctx

  /** The current context but with `Foo[Int]` erasing to `Foo` instead of
   *  `Foo$sp$Int` when `Foo` is a specialized trait. */
  def disallowSpecializedCtx(using Context) = ctx.fresh.setProperty(DisallowSpecialized, ())

  /** The current context but with `Foo[Int]` erasing to `Foo$sp$Int` instead of
   *  `Foo` when `Foo` is a specialized trait. */
  def allowSpecializedCtx(using Context) = ctx.fresh.dropProperty(DisallowSpecialized)

  /** The standard erasure of a Scala type. Value classes are erased as normal classes.
   *
   *  @param tp            The type to erase.
  */
  def erasure(tp: Type)(using Context): Type =
    erasureFn(sourceLanguage = SourceLanguage.Scala3, semiEraseVCs = false, isConstructor = false, isSymbol = false, inSigName = false)(tp)(using preErasureCtx)

  /** The value class erasure of a Scala type, where value classes are semi-erased to
   *  ErasedValueType (they will be fully erased in `ElimErasedValueType`).
   *
   *  @param tp            The type to erase.
   */
  def valueErasure(tp: Type)(using Context): Type =
    erasureFn(sourceLanguage = SourceLanguage.Scala3, semiEraseVCs = true, isConstructor = false, isSymbol = false, inSigName = false)(tp)(using preErasureCtx)

  /** The erasure that Scala 2 would use for this type. */
  def scala2Erasure(tp: Type)(using Context): Type =
    erasureFn(sourceLanguage = SourceLanguage.Scala2, semiEraseVCs = true, isConstructor = false, isSymbol = false, inSigName = false)(tp)(using preErasureCtx)

  /** Like value class erasure, but value classes erase to their underlying type erasure */
  def fullErasure(tp: Type)(using Context): Type =
    valueErasure(tp) match
      case ErasedValueType(_, underlying) => erasure(underlying)
      case etp => etp

  /** Rewrite a `JavaArrayType` (the post-erasure representation of `T[]`) to its
   *  source-level Scala `Array[T]` form. Other types are returned unchanged. Used
   *  when an erased type has to flow back into a tree where only Scala-level types
   *  are valid, e.g. the type argument of a class literal.
   */
  def escapeJavaArray(tp: Type)(using Context): Type = tp match
    case JavaArrayType(elemTp) => defn.ArrayOf(escapeJavaArray(elemTp))
    case _                     => tp

  def sigName(tp: Type, sourceLanguage: SourceLanguage)(using Context): TypeName = {
    val normTp = tp.translateFromRepeated(toArray = sourceLanguage.isJava)
    val erase = erasureFn(sourceLanguage, semiEraseVCs = !sourceLanguage.isJava, isConstructor = false, isSymbol = false, inSigName = true)
    erase.sigName(normTp)(using preErasureCtx)
  }

  /** The erasure of a top-level reference. Differs from normal erasure in that
   *  TermRefs are kept instead of being widened away.
   */
  def erasedRef(tp: Type)(using Context): Type = tp match {
    case tp: TermRef if tp.symbol.exists =>
      val tp1 = makePackageObjPrefixExplicit(tp)
      if (tp1 ne tp) erasedRef(tp1)
      else TermRef(erasedRef(tp.prefix), tp.symbol.asTerm)
    case tp: ThisType =>
      tp
    case tp =>
      valueErasure(tp)
  }

  /**  The symbol's erased info. This is the type's erasure, except for the following symbols:
   *
   *   - For `$asInstanceOf`         : `[T]T`
   *   - For `$isInstanceOf`         : `[T]Boolean`
   *   - For all abstract types      : = `?`
   *
   *   `sourceLanguage`, `isConstructor` and `semiEraseVCs` are set based on the symbol.
   */
  def transformInfo(sym: Symbol, tp: Type)(using Context): Type = {
    val sourceLanguage = SourceLanguage(sym)
    val semiEraseVCs = !sourceLanguage.isJava // Java sees our value classes as regular classes.
    val erase = erasureFn(sourceLanguage, semiEraseVCs, sym.isConstructor, isSymbol = true, inSigName = false)

    def eraseParamBounds(tp: PolyType): Type =
      tp.derivedLambdaType(
        tp.paramNames, tp.paramNames map (Function.const(TypeBounds.upper(defn.ObjectType))), tp.resultType)

    if (defn.isPolymorphicAfterErasure(sym)) eraseParamBounds(sym.info.asInstanceOf[PolyType])
    else if (sym.isAbstractOrParamType) TypeAlias(WildcardType)
    else if sym.is(PhantomSymbol) then NoType
    else if (sym.isConstructor) outer.addParam(sym.owner.asClass, erase(tp)(using preErasureCtx))
    else if (sym.is(Label)) erase.eraseResult(sym.info)(using preErasureCtx)
    else erase.eraseInfo(tp, sym)(using preErasureCtx) match {
      case einfo: MethodType =>
        if (sym.isGetter && einfo.resultType.isRef(defn.UnitClass))
          MethodType(Nil, defn.BoxedUnitClass.typeRef)
        else if (sym.isAnonymousFunction && einfo.paramInfos.length > MaxImplementedFunctionArity)
          MethodType(nme.ALLARGS :: Nil, JavaArrayType(defn.ObjectType) :: Nil, einfo.resultType)
        else if (sym.name == nme.apply && sym.owner.derivesFrom(defn.PolyFunctionClass))
          // The erasure of `apply` in subclasses of PolyFunction has to match
          // the erasure of FunctionN#apply, since after `ElimPolyFunction` we replace
          // a `PolyFunction` parent by a `FunctionN` parent.
          einfo.derivedLambdaType(
            paramInfos = einfo.paramInfos.map(_ => defn.ObjectType),
            resType = defn.ObjectType
          )
        else
          einfo
      case einfo =>
        // Erase the parameters of `apply` in subclasses of PolyFunction
        // Preserve PolyFunction argument types to support PolyFunctions with
        // PolyFunction arguments
        if (sym.is(TermParam) && sym.owner.name == nme.apply
            && sym.owner.owner.derivesFrom(defn.PolyFunctionClass)
            && !(tp <:< defn.PolyFunctionType))
          defn.ObjectType
        else
          einfo
    }
  }

  /** Is `Array[tp]` a generic Array that needs to be erased to `Object`?
   *  This is true if among the subtypes of `Array[tp]` there is either:
   *  - both a reference array type and a primitive array type
   *    (e.g. `Array[_ <: Int | String]`, `Array[_ <: Any]`)
   *  - or two different primitive array types (e.g. `Array[_ <: Int | Double]`)
   *  In both cases the erased lub of those array types on the JVM is `Object`.
   *
   *  In addition, if `isScala2` is true, we mimic the Scala 2 erasure rules and
   *  also return true for element types upper-bounded by a non-reference type
   *  such as in `Array[_ <: Int]` or `Array[_ <: UniversalTrait]`.
   */
  def isGenericArrayElement(tp: Type, isScala2: Boolean)(using Context): Boolean = {
    /** A symbol that represents the sort of JVM array that values of type `t` can be stored in:
     *  - If we can always store such values in a reference array, return Object
     *  - If we can always store them in a specific primitive array, return the
     *    corresponding primitive class
     *  - Otherwise, return `NoSymbol`.
     */
    def arrayUpperBound(t: Type): Symbol = t.dealias match
      case t: TypeRef if t.symbol.isClass =>
        val sym = t.symbol
        // Only a few classes have both primitives and references as subclasses.
        if (sym eq defn.AnyClass) || (sym eq defn.AnyValClass) || (sym eq defn.MatchableClass) || (sym eq defn.SingletonClass)
           || isScala2 && !(t.derivesFrom(defn.ObjectClass) || t.isNullType | t.isNothingType) then
          NoSymbol
        // We only need to check for primitives because derived value classes in arrays are always boxed.
        else if sym.isPrimitiveValueClass then
          sym
        else
          defn.ObjectClass
      case tp: TypeProxy =>
        arrayUpperBound(tp.translucentSuperType)
      case tp: AndOrType =>
        val repr1 = arrayUpperBound(tp.tp1)
        val repr2 = arrayUpperBound(tp.tp2)
        if repr1 eq repr2 then
          repr1
        else if tp.isAnd then
          repr1.orElse(repr2)
        else
          NoSymbol
      case _ =>
        NoSymbol

    /** Can one of the JVM Array type store all possible values of type `t`?  */
    def fitsInJVMArray(t: Type): Boolean = arrayUpperBound(t).exists

    tp.dealias match {
      case tp: TypeRef if !tp.symbol.isOpaqueAlias =>
        !tp.symbol.isClass &&
        !tp.symbol.is(JavaDefined) && // In Java code, Array[T] can never erase to Object
        !fitsInJVMArray(tp)
      case tp: TypeParamRef =>
        !fitsInJVMArray(tp)
      case tp: TypeAlias =>
        isGenericArrayElement(tp.alias, isScala2)
      case tp: TypeBounds =>
        !fitsInJVMArray(tp.hi)
      case tp: MatchType =>
        val alts = tp.alternatives
        alts.nonEmpty && !fitsInJVMArray(alts.reduce(OrType(_, _, soft = true)))
      case tp @ AppliedType(tycon, _) if tycon.isLambdaSub =>
        !fitsInJVMArray(tp.translucentSuperType)
      case tp: TypeProxy =>
        isGenericArrayElement(tp.translucentSuperType, isScala2)
      case tp: AndType =>
        isGenericArrayElement(tp.tp1, isScala2) && isGenericArrayElement(tp.tp2, isScala2)
      case tp: OrType =>
        isGenericArrayElement(tp.tp1, isScala2) || isGenericArrayElement(tp.tp2, isScala2)
      case _ => false
    }
  }

  /** Is `tp` an abstract type or polymorphic type parameter, or another unbounded generic type? */
  def isGeneric(tp: Type)(using Context): Boolean = tp.dealias match {
    case tp: TypeRef if !tp.symbol.isOpaqueAlias => !tp.symbol.isClass
    case tp: TypeParamRef => true
    case tp: TypeProxy => isGeneric(tp.translucentSuperType)
    case tp: AndType => isGeneric(tp.tp1) || isGeneric(tp.tp2)
    case tp: OrType => isGeneric(tp.tp1) || isGeneric(tp.tp2)
    case _ => false
  }

  /** Is `tp` of the form `Array^N[T]` where T is generic? */
  def isGenericArrayArg(tp: Type)(using Context): Boolean = tp.dealias match
    case defn.ArrayOf(elem) => isGenericArrayArg(elem)
    case _ => isGeneric(tp)
  end isGenericArrayArg

  /** The erased least upper bound of two erased types is computed as follows
   *  - if both argument are arrays of objects, an array of the erased lub of the element types
   *  - if both arguments are arrays of same primitives, an array of this primitive
   *  - if one argument is array of primitives and the other is array of objects, Object
   *  - if one argument is an array, Object
   *  - otherwise a common superclass or trait S of the argument classes, with the
   *    following two properties:
   *      S is minimal: no other common superclass or trait derives from S
   *      S is last   : in the linearization of the first argument type `tp1`
   *                    there are no minimal common superclasses or traits that
   *                    come after S.
   *  The reason to pick last is that we prefer classes over traits that way,
   *  which leads to more predictable bytecode and (?) faster dynamic dispatch.
   */
  def erasedLub(tp1: Type, tp2: Type)(using Context): Type = {
    // We need to short-circuit the following 2 case because the regular lub logic in the else relies on
    // the class hierarchy, which doesn't properly capture `Nothing`/`Null` subtyping behaviour.
    if tp1.isRef(defn.NothingClass) || (tp1.isRef(defn.NullClass) && tp2.derivesFrom(defn.ObjectClass)) then
      tp2 // After erasure, Nothing | T is just T and Null | C is just C, if C is a reference type.
    else if tp2.isRef(defn.NothingClass) || (tp2.isRef(defn.NullClass) && tp1.derivesFrom(defn.ObjectClass)) then
      tp1 // After erasure, T | Nothing is just T and C | Null is just C, if C is a reference type.
    else tp1 match {
      case JavaArrayType(elem1) =>
        tp2 match {
          case JavaArrayType(elem2) =>
            if (elem1.isPrimitiveValueType || elem2.isPrimitiveValueType)
              if (elem1.classSymbol eq elem2.classSymbol) // same primitive
                JavaArrayType(elem1)
              else defn.ObjectType
            else JavaArrayType(erasedLub(elem1, elem2))
          case _ => defn.ObjectType
        }
      case _ =>
        tp2 match {
          case JavaArrayType(_) => defn.ObjectType
          case _ =>
            val cls2 = tp2.classSymbol

            /** takeWhile+1 */
            def takeUntil[T](l: List[T])(f: T => Boolean): List[T] = {
              @tailrec def loop(tail: List[T], acc: List[T]): List[T] =
                tail match {
                  case h :: t => loop(if (f(h)) t else Nil, h :: acc)
                  case Nil    => acc.reverse
                }
              loop(l, Nil)
            }

            // We are not interested in anything that is not a supertype of tp2
            val tp2superclasses = tp1.baseClasses
              // We filter out Pure from the base classes since CC should not affect binary compatibitlity
              // and the algorithm here sometimes will take the erasure of Pure
              // The root problem is described here: https://github.com/scala/scala3/issues/24148
              .filter(_ != defn.PureClass)
              .filter(cls2.derivesFrom)

            // From the spec, "Linearization also satisfies the property that a
            // linearization of a class always contains the linearization of its
            // direct superclass as a suffix"; it's enough to consider every
            // candidate up to the first class.
            val candidates = takeUntil(tp2superclasses)(!_.is(Trait))

            // Candidates st "no other common superclass or trait derives from S"
            // Also, drop `PairClass` since it is not valid after erasure
            val minimums = candidates.filter { cand =>
              cand != defn.PairClass
              && candidates.forall(x => !x.derivesFrom(cand) || x.eq(cand))
            }

            // Pick the last minimum to prioritise classes over traits
            minimums.lastOption match {
              case Some(lub) => valueErasure(lub.typeRef)
              case _ => defn.ObjectType
            }
        }
    }
  }

  /** The erased greatest lower bound of two erased type picks one of the two argument types.
   *
   *  This operation has the following the properties:
   *  - Associativity and commutativity, because this method acts as the minimum
   *    of the total order induced by `compareErasedGlb`.
   */
  def erasedGlb(tp1: Type, tp2: Type)(using Context): Type =
    if compareErasedGlb(tp1, tp2) <= 0 then tp1 else tp2

  /** Overload of `erasedGlb` to compare more than two types at once. */
  def erasedGlb(tps: Iterable[Type])(using Context): Type =
    tps.min(using (a,b) => compareErasedGlb(a, b))

  /** A comparison function that induces a total order on erased types,
   *  where `A <= B` implies that the erasure of `A & B` should be A.
   *
   *  This order respects the following properties:
   *  - ErasedValueTypes <= non-ErasedValueTypes
   *  - arrays <= non-arrays
   *  - primitives <= non-primitives
   *  - real classes <= traits
   *  - subtypes <= supertypes
   *
   *  Since this isn't enough to order to unrelated classes, we use
   *  lexicographic ordering of the class symbol full name as a tie-breaker.
   *  This ensure that `A <= B && B <= A` iff `A =:= B`.
   *
   *  @see erasedGlb
   */
  private def compareErasedGlb(tp1: Type, tp2: Type)(using Context): Int =
    // this check is purely an optimization.
    if tp1 eq tp2 then
      return 0

    val isEVT1 = tp1.isInstanceOf[ErasedValueType]
    val isEVT2 = tp2.isInstanceOf[ErasedValueType]
    if isEVT1 && isEVT2 then
      return compareErasedGlb(tp1.asInstanceOf[ErasedValueType].tycon, tp2.asInstanceOf[ErasedValueType].tycon)
    else if isEVT1 then
      return -1
    else if isEVT2 then
      return 1

    val isArray1 = tp1.isInstanceOf[JavaArrayType]
    val isArray2 = tp2.isInstanceOf[JavaArrayType]
    if isArray1 && isArray2 then
      return compareErasedGlb(tp1.asInstanceOf[JavaArrayType].elemType, tp2.asInstanceOf[JavaArrayType].elemType)
    else if isArray1 then
      return -1
    else if isArray2 then
      return 1

    val sym1 = tp1.classSymbol
    val sym2 = tp2.classSymbol
    def compareClasses: Int =
      if sym1.isSubClass(sym2) then
        -1
      else if sym2.isSubClass(sym1) then
        1
      // Intentionally compare Strings and not Names, since the ordering on
      // Names depends on implementation details like `NameKind#tag`.
      else
        sym1.fullName.toString.compareTo(sym2.fullName.toString)

    val isPrimitive1 = sym1.isPrimitiveValueClass
    val isPrimitive2 = sym2.isPrimitiveValueClass
    if isPrimitive1 && isPrimitive2 then
      return compareClasses
    else if isPrimitive1 then
      return -1
    else if isPrimitive2 then
      return 1

    val isRealClass1 = sym1.isRealClass
    val isRealClass2 = sym2.isRealClass
    if isRealClass1 && isRealClass2 then
      return compareClasses
    else if isRealClass1 then
      return -1
    else if isRealClass2 then
      return 1

    compareClasses
  end compareErasedGlb

  /** Does the (possibly generic) type `tp` have the same erasure in all its
   *  possible instantiations?
   */
  def hasStableErasure(tp: Type)(using Context): Boolean = tp match {
    case tp: TypeRef if !tp.symbol.isOpaqueAlias =>
      tp.info match {
        case TypeAlias(alias) => hasStableErasure(alias)
        case _: ClassInfo => true
        case _ => false
      }
    case _: TypeParamRef => false
    case _: TypeBounds => false
    case _: MatchType => false
    case tp: TypeProxy => hasStableErasure(tp.translucentSuperType)
    case tp: AndType => hasStableErasure(tp.tp1) && hasStableErasure(tp.tp2)
    case tp: OrType  => hasStableErasure(tp.tp1) && hasStableErasure(tp.tp2)
    case _ => false
  }

  /** The erasure of `PolyFunction { def apply ... }, given the type of the
   *  `apply` method `applyInfo`.
   *   - `PolyFunction { def apply(x_1: P_1, ..., x_N: P_N): R }` erases to FunctionN
   *     with erased parameters dropped.
   *   - `PolyFunction { def apply[T_1, T_N]: R }` erases to |R|
   */
  def erasePolyFunction(applyInfo: Type)(using Context): Type = applyInfo match
    case info: PolyType =>
      erasure(info.resultType)
    case info: MethodType =>
      erasure(defn.FunctionType(info.nonErasedParamCount))

  /** Check if LambdaMetaFactory can handle signature adaptation between two method types.
   *
   *  LMF has limitations on what type adaptations it can perform automatically.
   *  This method checks whether manual bridging is needed for params and/or result.
   *
   *  The adaptation rules are:
   *  - For parameters: primitives and value classes cannot be auto-adapted by LMF
   *    because the Scala spec requires null to be "unboxed" to the default value,
   *    but LMF throws `NullPointerException` instead.
   *  - For results: value classes and Unit cannot be auto-adapted by LMF.
   *    Non-Unit primitives can be auto-adapted since LMF only needs to box (not unbox).
   *  - LMF cannot auto-adapt between Object and Array types.
   *
   *  @param implParamTypes  Parameter types of the implementation method
   *  @param implResultType  Result type of the implementation method
   *  @param samParamTypes   Parameter types of the SAM method
   *  @param samResultType   Result type of the SAM method
   *
   *  @return (paramNeeded, resultNeeded) indicating what needs bridging
   */
  def additionalAdaptationNeeded(
      implParamTypes: List[Type],
      implResultType: Type,
      samParamTypes: List[Type],
      samResultType: Type
  )(using Context): (paramNeeded: Boolean, resultNeeded: Boolean) =
    def sameClass(tp1: Type, tp2: Type) = tp1.classSymbol == tp2.classSymbol

    /** Can the implementation parameter type `tp` be auto-adapted to a different
     *  parameter type in the SAM?
     *
     *  For derived value classes, we always need to do the bridging manually.
     *  For primitives, we cannot rely on auto-adaptation on the JVM because
     *  the Scala spec requires null to be "unboxed" to the default value of
     *  the value class, but the adaptation performed by LambdaMetaFactory
     *  will throw a `NullPointerException` instead.
     */
    def autoAdaptedParam(tp: Type) = !tp.isErasedValueType && !tp.isPrimitiveValueType

    /** Can the implementation result type be auto-adapted to a different result
     *  type in the SAM?
     *
     *  For derived value classes, it's the same story as for parameters.
     *  For non-Unit primitives, we can actually rely on the `LambdaMetaFactory`
     *  adaptation, because it only needs to box, not unbox, so no special
     *  handling of null is required.
     */
    def autoAdaptedResult(tp: Type) =
      !tp.isErasedValueType && !(tp.classSymbol eq defn.UnitClass)

    val paramAdaptationNeeded =
      implParamTypes.lazyZip(samParamTypes).exists((implType, samType) =>
        !sameClass(implType, samType) && (!autoAdaptedParam(implType)
          // LambdaMetaFactory cannot auto-adapt between Object and Array types
          || samType.isInstanceOf[JavaArrayType]))

    val resultAdaptationNeeded =
      !sameClass(implResultType, samResultType) && !autoAdaptedResult(implResultType)

    (paramAdaptationNeeded, resultAdaptationNeeded)
  end additionalAdaptationNeeded

  /** Check if LambdaMetaFactory can handle the SAM method's required signature adaptation.
   *
   *  When a SAM method overrides other methods, the erased signatures must be compatible
   *  to be qualifies as a valid functional interface on JVM.
   *  This method returns true if all overridden methods have compatible erased signatures
   *  that LMF can auto-adapt (or don't need adaptation).
   *
   *  Additionally, all abstract methods from parent traits must be either:
   *  - Still abstract in the SAM class (so they are the SAM method), or
   *  - Overridden by the SAM method (so the lambda implements them via the SAM)
   *  Otherwise, a lambda generated by LMF won't inherit the concrete implementation
   *  and will fail with AbstractMethodError at runtime.
   *
   *  When this returns true, the SAM class does not need to be expanded.
   *
   *  @param cls  The SAM class to check
   *  @return     true if LMF can handle the required adaptation
   */
  def samExpansionNotNeeded(cls: ClassSymbol)(using Context): Boolean = cls.typeRef.possibleSamMethods match
    case Seq(samMeth) =>
      val samMethSym = samMeth.symbol

      // Check that all abstract methods from parent traits are covered by the SAM method
      // or remain abstract in the SAM class.
      // If a parent trait's abstract method is implemented by a non-SAM method,
      // the lambda generated by LMF won't inherit that implementation (see i24826).
      val parentAbstractMethodsCoveredBySam = {
        cls.directlyInheritedTraits.forall: parentTrait =>
          parentTrait.typeRef.possibleSamMethods.forall: absMethod =>
            // Either the SAM method overrides this abstract method
            // Or the method remains abstract in the SAM class
            val absMethodSym = absMethod.symbol
            samMethSym.allOverriddenSymbols.contains(absMethodSym)
            || cls.typeRef.member(absMethodSym.name).alternatives.exists(_.symbol.is(Deferred))
      }
      if !parentAbstractMethodsCoveredBySam then
        return false

      val erasedSamInfo = transformInfo(samMethSym, samMeth.info)

      val (erasedSamParamTypes, erasedSamResultType) = erasedSamInfo match
        case mt: MethodType => (mt.paramInfos, mt.resultType)
        case _ => return false

      samMethSym.allOverriddenSymbols.forall { overridden =>
        val erasedOverriddenInfo = transformInfo(overridden, overridden.info)
        erasedOverriddenInfo match
          case mt: MethodType =>
            val (paramNeeded, resultNeeded) =
              additionalAdaptationNeeded(erasedSamParamTypes, erasedSamResultType, mt.paramInfos, mt.resultType)
            !(paramNeeded || resultNeeded)
          case _ => true
      }
    case _ => false
  end samExpansionNotNeeded
end TypeErasure

import TypeErasure.*

/**
 *  @param sourceLanguage Adapt our erasure rules to mimic what the given language
 *                        would do.
 *  @param semiEraseVCs   If true, value classes are semi-erased to ErasedValueType
 *                        (they will be fully erased in `ElimErasedValueType`).
 *                        If false, they are erased like normal classes.
 *  @param isConstructor  Argument forms part of the type of a constructor
 *  @param isSymbol       If true, the type being erased is the info of a symbol.
 *  @param inSigName      This eraser is used for `TypeErasure.sigName`,
 *                        see `TypeErasure#apply` for more information.
 */
class TypeErasure(sourceLanguage: SourceLanguage, semiEraseVCs: Boolean, isConstructor: Boolean, isSymbol: Boolean, inSigName: Boolean) {

  /**  The erasure |T| of a type T.
   *
   *   If computing the erasure of T requires erasing a WildcardType or an
   *   uninstantiated type variable, then an exception signaling an internal
   *   error will be thrown, unless `inSigName` is set in which case WildcardType
   *   will be returned.
   *
   *  In all other situations, |T| will be computed as follow:
   *   - For a refined type scala.Array[T]:
   *      - {Scala 2} if T is Nothing or Null, []Object
   *      - otherwise, if T <: Object, []|T|
   *      - otherwise, if T is a type parameter coming from Java, []Object
   *      - otherwise, Object
   *   - For a term ref p.x, the type <noprefix> # x.
   *   - For a refined type scala.PolyFunction { def apply[...]: R }, |R|
   *   - For a refined type scala.PolyFunction { def apply(...): R }, FunctionN where N is # non-erased params in (...)
   *   - For a typeref scala.Any, scala.AnyVal, scala.Singleton, scala.Tuple, or scala.*: : |java.lang.Object|
   *   - For a typeref scala.Unit, |scala.runtime.BoxedUnit|.
   *   - For a typeref scala.FunctionN, where N > MaxImplementedFunctionArity, scala.FunctionXXL
   *   - For a typeref scala.ContextFunctionN, | scala.FunctionN |
   *   - For a typeref P.C where C refers to a class, <noprefix> # C.
   *   - For a typeref P.C where C refers to an alias type, the erasure of C's alias.
   *   - For a typeref P.C where C refers to an abstract type, the erasure of C's upper bound.
   *   - For a this-type C.this, the type itself.
   *   - For all other type proxies: The erasure of the underlying type.
   *   - For T1 & T2, the erased glb of |T1| and |T2| (see erasedGlb)
   *   - For T1 | T2, the first base class in the linearization of T which is also a base class of T2
   *   - For => T, ()T
   *   - For a method type (Fs)scala.Unit, (|Fs|)scala.Unit.
   *   - For any other uncurried method type (Fs)T, (|Fs|)|T|.
   *   - For a curried method type (Fs1)(Fs2)T, (|Fs1|,Es2)ET where (Es2)ET = |(Fs2)T|.
   *   - For a polymorphic type [Ts](Ps)T, |(Ps)T|
   *   _ For a polymorphic type [Ts]T where T is not a method type, ()|T|
   *   - For the class info type of java.lang.Object, the same type without any parents.
   *   - For a class info type of a value class, the same type without any parents.
   *   - For any other class info type with parents Ps, the same type with
   *     parents |Ps|, but with duplicate references of Object removed.
   *   - For NoType or NoPrefix, the type itself.
   *   - For any other type, exception.
   */
  private def apply(tp: Type)(using Context): Type =
    val etp = tp match
      case _: ErasedValueType =>
        tp
      case tp: TypeRef =>
        val sym = tp.symbol
        if !sym.isClass then this(checkedSuperType(tp))
        else if semiEraseVCs && sym.isDerivedValueClass then eraseDerivedValueClass(tp)
        else if defn.isSyntheticFunctionClass(sym) then defn.functionTypeErasure(sym)
        else if sym == defn.PolyFunctionClass then defn.ObjectType
        else eraseNormalClassRef(tp)
      // At the beginning the $sp$ trait symbols are not present so up until
      // erasure need to consider the signature of def foo(x: Foo[Int]): Int as
      // foo(Foo):Int. Only at erasure do the symbols swap. This ensures
      // the signatures don't change before erasure which is required (meta-ordering
      // constraint in Compiler.scala)
      case Specialization(spec) if ((ctx.phase == erasurePhase || ctx.erasedTypes) &&
        spec.isSpecialized && ctx.property(DisallowSpecialized).isEmpty &&
        !spec.hasVariantSpecializedParams) =>
          val specName = spec.newSpecializedTraitName
          val interfaceSymbol = spec.symbol.owner.enclosingPackageClass.info.decls.lookup(specName)
          assert(interfaceSymbol.exists && interfaceSymbol.isClass)
          this(interfaceSymbol.typeRef.appliedTo(spec.unspecializedTypeArgs))
      case tp: AppliedType =>
        val tycon = tp.tycon
        if (tycon.isRef(defn.ArrayClass)) eraseArray(tp)
        else if (tycon.isRef(defn.PairClass)) erasePair(tp)
        else if (tp.isRepeatedParam) apply(tp.translateFromRepeated(toArray = sourceLanguage.isJava))
        else if (semiEraseVCs && tycon.classSymbol.isDerivedValueClass) eraseDerivedValueClass(tp)
        else if tycon.isRef(defn.MaybeClass) then eraseMaybe(tp)
        else this(checkedSuperType(tp))
      case tp: TermRef =>
        this(underlyingOfTermRef(tp))
      case _: ThisType =>
        this(tp.widen)
      case SuperType(thistpe, supertpe) =>
        val eThis = this(thistpe)
        val eSuper = this(supertpe)
        if eThis.isInstanceOf[WildcardType] || eSuper.isInstanceOf[WildcardType] then WildcardType
        else SuperType(eThis, eSuper)
      case ExprType(rt) =>
        defn.FunctionType(0)
      case defn.PolyFunctionOf(mt) =>
        erasePolyFunction(mt)
      case tp: TypeVar if !tp.isInstantiated =>
        assert(inSigName, i"Cannot erase uninstantiated type variable $tp")
        WildcardType
      case tp: TypeProxy =>
        this(tp.underlying)
      // When erasing something that is `A & Pure` or `Pure & A`, we should take the erasure of A
      // This also work for [T <: Pure] `T & A` or `A & T`
      // The root problem is described here: https://github.com/scala/scala3/issues/24113
      case AndType(tp1, tp2) if tp1.dealias.classSymbol == defn.PureClass =>
        this(tp2)
      case AndType(tp1, tp2) if tp2.dealias.classSymbol == defn.PureClass =>
        this(tp1)
      case tp @ AndType(tp1, tp2) =>
        if sourceLanguage.isJava then
          this(tp1)
        else if sourceLanguage.isScala2 then
          this(Scala2Erasure.intersectionDominator(Scala2Erasure.flattenedParents(tp)))
        else
          val e1 = this(tp1)
          val e2 = this(tp2)
          if e1.isInstanceOf[WildcardType] || e2.isInstanceOf[WildcardType] then WildcardType
          else erasedGlb(e1, e2)
      case OrType(tp1, tp2) =>
        val e1 = this(tp1)
        val e2 = this(tp2)
        val result = if e1.isInstanceOf[WildcardType] || e2.isInstanceOf[WildcardType]
          then WildcardType
          else TypeComparer.orType(e1, e2, isErased = true)
        def isNullStripped =
          tp2.isNullType && e1.derivesFrom(defn.ObjectClass)
          || tp1.isNullType && e2.derivesFrom(defn.ObjectClass)
        if isSymbol && sourceLanguage.isScala2 && ctx.settings.scalajs.value && !isNullStripped then
          // In Scala2Unpickler we unpickle Scala.js pseudo-unions as if they were
          // real unions, but we must still erase them as Scala 2 would to emit
          // the correct signatures in SJSIR.
          // We only do this when `isSymbol` is true since in other situations we
          // cannot distinguish a Scala.js pseudo-union from a Scala 3 union that
          // has been substituted into a Scala 2 type (e.g., via `asSeenFrom`),
          // erasing these unions as if they were pseudo-unions could have an
          // impact on overriding relationships so it's best to leave them
          // alone (and this doesn't impact the SJSIR we generate).
          JSDefinitions.jsdefn.PseudoUnionType
        else result
      case tp: MethodType =>
        def paramErasure(tpToErase: Type) =
          erasureFn(sourceLanguage, semiEraseVCs, isConstructor, isSymbol, inSigName = false)(tpToErase)
        val (names, formals0) = if tp.hasErasedParams then
          tp.paramNames
            .zip(tp.paramInfos)
            .zip(tp.paramErasureStatuses)
            .collect{ case (param, isErased) if !isErased => param }
            .unzip
        else (tp.paramNames, tp.paramInfos)
        val formals = formals0.mapConserve(paramErasure)
        eraseResult(tp.resultType) match {
          case rt: MethodType =>
            tp.derivedLambdaType(names ++ rt.paramNames, formals ++ rt.paramInfos, rt.resultType)
          case NoType =>
            // Can happen if we smuggle in a Nothing in the qualifier. Normally we prevent that
            // in Checking.checkMembersOK, but compiler-generated code can bypass this test.
            // See i15377.scala for a test case.
            NoType
          case rt =>
            tp.derivedLambdaType(names, formals, rt)
        }
      case tp: PolyType =>
        this(tp.resultType)
      case tp @ ClassInfo(pre, cls, parents, decls, _) =>
        if (cls.is(Package)) tp
        else {
          def eraseParent(tp: Type)(using Context) = tp.dealias match { // note: can't be opaque, since it's a class parent
            case tp: AppliedType if tp.tycon.isRef(defn.PairClass) => defn.ObjectType
            case _ => apply(tp)
          }
          val erasedParents: List[Type] =
            if ((cls eq defn.ObjectClass) || cls.isPrimitiveValueClass) Nil
            else
              // Match corresponding tree erasure in Erasure::typedClassDef
              val parents1 =
                if cls.isSpecializedTraitInterface then // {source: inline trait Bar[T: Specialized] extends Foo[T] both specialized traits} inline trait Bar$sp$Int extends Object, Bar, Foo$sp$Int
                  val (obj :: originalTrait :: inheritedParents) = parents : @unchecked
                  eraseParent(obj) :: apply(originalTrait)(using disallowSpecializedCtx) :: inheritedParents.mapConserve(eraseParent(_)(using allowSpecializedCtx))
                else if cls.isSpecializedTraitImplementationClass && !cls.isRawSpecializedTraitImplementationClass then // {source: Bar, Foo both specialized traits} class Bar$impl$Int extends Object, Bar$sp$Int, Bar(10)
                  val (objectParent :: traitSpParent :: originalTraitSpecializedParent :: Nil) = parents : @unchecked
                  eraseParent(objectParent) :: eraseParent(traitSpParent)(using allowSpecializedCtx) :: apply(originalTraitSpecializedParent)(using disallowSpecializedCtx) :: Nil
                else
                  val originalSpecializedTraits = parents.filter(p => p.typeSymbol.isSpecializedTrait).map(eraseParent(_)(using allowSpecializedCtx))

                // {source: class Bar extends Foo[Int](10) with Baz[Int](10)}
                // class Bar extends Object, Foo(10), Baz(10), Foo$sp$Int, Baz$sp$Int
                  parents.mapConserve(p => if p.typeSymbol.isSpecializedTrait then
                                             apply(p)(using disallowSpecializedCtx)
                                           else eraseParent(p)) ::: originalSpecializedTraits
              parents1 match {
                case tr :: trs1 =>
                  assert(!tr.classSymbol.is(Trait), i"$cls has bad parents $parents%, %")
                  val tr1 = if (cls.is(Trait)) defn.ObjectType else tr
                  tr1 :: trs1.filterNot(_.isAnyRef)
                case nil => nil
              }
          val erasedDecls = decls.filteredScope(
              keep = sym => !sym.isType || sym.isClass,
              rename = sym =>
                if sym.lastKnownDenotation.unforcedAnnotation(defn.TargetNameAnnot).isDefined
                  && sym.targetName != sym.name
                then sym.targetName
                else null
            )
          val selfType1 = if cls.is(Module) then cls.sourceModule.termRef else NoType
          tp.derivedClassInfo(NoPrefix, erasedParents, erasedDecls, selfType1)
            // can't replace selftype by NoType because this would lose the sourceModule link
        }
      case _: ErrorType | JavaArrayType(_) =>
        tp
      case tp: WildcardType =>
        assert(inSigName, i"Cannot erase wildcard type $tp")
        WildcardType
      case tp if (tp `eq` NoType) || (tp `eq` NoPrefix) =>
        tp
    assert(!etp.isInstanceOf[WildcardType] || inSigName, i"Unexpected WildcardType erasure for $tp")
    etp

  /** Like translucentSuperType, but issue a fatal error if it does not exist.
   *  If using the best-effort option, the fatal error will not be issued.
  */
  private def checkedSuperType(tp: TypeProxy)(using Context): Type =
    val tp1 = tp.translucentSuperType
    if !tp1.exists then
      val typeErr = tp.typeConstructor match
        case tycon: TypeRef =>
          MissingType(tycon.prefix, tycon.name)
        case _ =>
          TypeError(em"Cannot resolve reference to $tp")
      if ctx.isBestEffort then report.error(typeErr.toMessage)
      else throw typeErr
    tp1

  /** Widen term ref, skipping any `()` parameter of an eventual getter. Used to erase a TermRef.
   *  Since getters are introduced after erasure, one would think that erasing a TermRef
   *  could just use `widen`. However, it's possible that the TermRef got read from a class
   *  file after Getters (i.e. in the backend). In that case, the reference will not get
   *  an earlier denotation even when time travelling forward to erasure. Hence, we
   *  need to take the extra precaution of going from nullary method types to their resuls.
   *  A test case where this is needed is pos/i15649.scala, which fails non-deterministically
   *  if `underlyingOfTermRef` is replaced by `widen`.
   */
  private def underlyingOfTermRef(tp: TermRef)(using Context) = tp.widen match
    case tpw @ MethodType(Nil) if tp.symbol.isGetter => tpw.resultType
    case tpw => tpw

  private def eraseArray(tp: Type)(using Context) = {
    val defn.ArrayOf(elemtp) = tp: @unchecked
    if isGenericArrayElement(elemtp, isScala2 = sourceLanguage.isScala2) then
      defn.ObjectType
    else if sourceLanguage.isScala2 && (elemtp.hiBound.isNullType || elemtp.hiBound.isNothingType) then
      JavaArrayType(defn.ObjectType)
    else
      ctx.handleRecursive("erase array type", tp):
        erasureFn(sourceLanguage, semiEraseVCs = false, isConstructor, isSymbol, inSigName)(elemtp) match
          case _: WildcardType => WildcardType
          case elem => JavaArrayType(elem)
  }

  private def erasePair(tp: Type)(using Context): Type = {
    val arity = tupleArity(tp)
    if arity == -2 then WildcardType // erasure depends on an uninstantiated type variable or WildcardType
    else if arity == -1 then defn.ProductClass.typeRef
    else if arity <= Definitions.MaxTupleArity then defn.TupleType(arity).nn
    else defn.TupleXXLClass.typeRef
  }

  /** The erasure of `T ? E`. A value of that type is represented at runtime either
   *  as a value of type `T`, or, if `E` is `Unit`, as `null`, or otherwise as a
   *  `runtime.Fail` wrapping the error. So we can erase to the erasure of `T` only
   *  if `T` cannot be `null` and no `Fail` can arise, i.e. `E` is `Unit`.
   */
  private def eraseMaybe(tp: AppliedType)(using Context): Type =
    val arg :: errArg :: Nil = tp.args: @unchecked
    if arg.isNotNull && arg.derivesFrom(defn.ObjectClass)
       && (errArg.isRef(defn.UnitClass) || errArg.isRef(defn.NothingClass))
    then apply(arg)
    else defn.ObjectType

  /** The erasure of a symbol's info. This is different from `apply` in the way `ExprType`s and
   *  `PolyType`s are treated. `eraseInfo` maps them to method types, whereas `apply` maps them
   *  to the underlying type.
   */
  def eraseInfo(tp: Type, sym: Symbol)(using Context): Type =
    val tp1 = tp match
      case tp: MethodicType => integrateContextResults(tp, contextResultCount(sym))
      case _ => tp
    tp1 match
      case ExprType(rt) =>
        if sym.is(Param) then apply(tp1)
            // Note that params with ExprTypes are eliminated by ElimByName,
            // but potentially re-introduced by ResolveSuper, when we add
            // forwarders to mixin methods.
            // See doc comment for ElimByName for speculation how we could improve this.
        else
          MethodType(Nil, Nil,
            eraseResult(rt.translateFromRepeated(toArray = sourceLanguage.isJava)))
      case tp1: PolyType =>
        if sym.isAnonymousFunction then
          val defn.FunctionTypeOfMethod(mt) = tp1.resType.dealias.runtimeChecked
          this(mt)
        else eraseResult(tp1.resType) match
          case rt: MethodType => rt
          case rt => MethodType(Nil, Nil, rt)
      case tp1 =>
        this(tp1)

  private def eraseDerivedValueClass(tp: Type)(using Context): Type = {
    val cls = tp.classSymbol.asClass
    val unbox = valueClassUnbox(cls)
    if unbox.exists then
      val genericUnderlying = unbox.info.resultType
      val underlying = tp.select(unbox).widen.resultType

      // The underlying part of an ErasedValueType cannot be an ErasedValueType itself
      val erase = erasureFn(sourceLanguage, semiEraseVCs = false, isConstructor, isSymbol, inSigName)
      val erasedUnderlying = erase(underlying)
      if erasedUnderlying.isInstanceOf[WildcardType] then return WildcardType

      // Ideally, we would just use `erasedUnderlying` as the erasure of `tp`, but to
      // be binary-compatible with Scala 2 we need two special cases for polymorphic
      // value classes:
      // - Given `class Foo[A](x: A) extends AnyVal`, `Foo[X]` should erase like
      //   `X`, except if its a primitive in which case it erases to the boxed
      //   version of this primitive.
      // - Given `class Bar[A](x: Array[A]) extends AnyVal`, `Bar[X]` will be
      //   erased like `Array[A]` as seen from its definition site, no matter
      //   the `X` (same if `A` is bounded).
      //
      // The binary compatibility is checked by tests/run/i8001
      val erasedValueClass =
        if erasedUnderlying.isPrimitiveValueType && !genericUnderlying.isPrimitiveValueType then
          defn.boxedType(erasedUnderlying)
        else if genericUnderlying.derivesFrom(defn.ArrayClass) then
          erasure(genericUnderlying)
        else erasedUnderlying

      if erasedValueClass.exists then ErasedValueType(cls.typeRef, erasedValueClass)
      else
        assert(ctx.reporter.errorsReported, i"no erasure for $underlying")
        NoType
    else NoType
  }

  private def eraseNormalClassRef(tref: TypeRef)(using Context): Type = {
    val cls = tref.symbol.asClass
    (if (cls.owner.is(Package)) normalizeClass(cls) else cls).typeRef
  }

  /** The erasure of a function result type. */
  def eraseResult(tp: Type)(using Context): Type =
    // For a value class V, "new V(x)" should have type V for type adaptation to work
    // correctly (see SIP-15 and [[Erasure.Boxing.adaptToType]]), so the result type of a
    // constructor method should not be semi-erased.
    if semiEraseVCs && isConstructor && !tp.isInstanceOf[MethodOrPoly] then
      erasureFn(sourceLanguage, semiEraseVCs = false, isConstructor, isSymbol, inSigName).eraseResult(tp)
    else if isErasedToVoid(tp) then
      // This should always be UnitType. However, there is one exception: if we
      // are computing the erasure of a Scala 2 symbol whose result type is a
      // Scala.js pseudo-union type, we must preserve the pseudo-union.
      // Typical example: js.undefined, which returns a `Unit | Nothing`.
      if ctx.settings.scalajs.value && isSymbol && sourceLanguage.isScala2 then
        apply(tp) match {
          case erased if erased.isRef(JSDefinitions.jsdefn.PseudoUnionClass) =>
            erased
          case _ =>
            defn.UnitType
        }
      else
        defn.UnitType
    else
      apply(tp)

  /** True if a result type should erase to JVM void.
   *
   *  `isRef(UnitClass)` covers `Unit` and aliases of `Unit` without full equality.
   *  `=:=` is kept for remaining Unit-equivalent types, but must not be used on
   *  class TypeRefs: comparing them to `Unit` forces base classes, which is cyclic
   *  for nested self-typed traits loaded from TASTy (#26959, introduced by #26252).
   */
  private def isErasedToVoid(tp: Type)(using Context): Boolean =
    tp.isRef(defn.UnitClass) || nonClassEqUnit(tp)

  private def nonClassEqUnit(tp: Type)(using Context): Boolean = tp.stripTypeVar match
    case tref: TypeRef if tref.symbol.isClass => false
    case AnnotatedType(tp1, _) => nonClassEqUnit(tp1)
    case _ => tp =:= defn.UnitType

  /** The name of the type as it is used in `Signature`s.
   *
   *  If `tp` is WildcardType, or if computing its erasure requires erasing a
   *  WildcardType or an uninstantiated type variable, then the special name
   *  `tpnme.Uninstantiated` which is used to signal an underdefined signature
   *  is used.
   *
   *  Note: Need to ensure correspondence with erasure!
   */
  private def sigName(tp: Type)(using Context): TypeName = printOnAssertionError(s"no sig for $tp"):
    tp match {
      case tp: TypeRef =>
        if (!tp.denot.exists)
          throw new MissingType(tp.prefix, tp.name)
        val sym = tp.symbol
        if (!sym.isClass) {
          val info = checkedSuperType(tp)
          if (!info.exists) assert(false, i"undefined: $tp with symbol $sym")
          return sigName(info)
        }
        if (semiEraseVCs && sym.isDerivedValueClass) {
          val erasedVCRef = eraseDerivedValueClass(tp)
          if (erasedVCRef.exists) return sigName(erasedVCRef)
        }
        if (defn.isSyntheticFunctionClass(sym))
          sigName(defn.functionTypeErasure(sym))
        else
          val cls = normalizeClass(sym.asClass)
          val fullName =
            if !ctx.erasedTypes then
              // It's important to use the initial symbol to compute the full name
              // because the current symbol might have a different name or owner
              // and signatures are required to be stable before erasure.
              cls.initial.fullName
            else
              cls.fullName
          fullName.asTypeName
      case tp: AppliedType =>
        val sym = tp.tycon.typeSymbol
        sigName( // todo: what about repeatedParam?
          if (erasureDependsOnArgs(sym)) this(tp)
          else if (sym.isClass) tp.underlying
          else checkedSuperType(tp))
      case ErasedValueType(_, underlying) =>
        sigName(underlying)
      case JavaArrayType(elem) =>
        val elemName = sigName(elem)
        if elemName eq tpnme.Uninstantiated then elemName
        else elemName ++ "[]"
      case tp: TermRef =>
        sigName(underlyingOfTermRef(tp))
      case ExprType(rt) =>
        sigName(defn.FunctionNOf(Nil, rt))
      case tp: TypeVar if !tp.isInstantiated =>
        tpnme.Uninstantiated
      case tp @ defn.PolyFunctionOf(_) =>
        // we need this case rather than falling through to the default
        // because RefinedTypes <: TypeProxy and it would be caught by
        // the case immediately below
        sigName(this(tp))
      case tp: TypeProxy =>
        sigName(tp.underlying)
      case tp: WildcardType =>
        tpnme.Uninstantiated
      case _: ErrorType | NoType =>
        tpnme.ERROR
      case _ =>
        val erasedTp = this(tp)
        assert(erasedTp ne tp, tp)
        sigName(erasedTp)
    }
}
