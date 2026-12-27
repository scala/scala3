package dotty.tools
package dotc
package cc

import core.*
import Types.*, Symbols.*, Contexts.*, Annotations.*, Flags.*
import Names.{Name, TermName}
import ast.{tpd, untpd}
import Decorators.*, NameOps.*
import config.Printers.capt
import util.Property.Key
import tpd.*
import Annotations.Annotation
import scala.util.control.NonFatal
import CaptureSet.VarState
import Capabilities.*
import Mutability.isStatefulType
import StdNames.{nme, tpnme}
import config.Feature
import NameKinds.{TryOwnerName, DefaultGetterName}
import TypeOps.AsSeenFromMap
import typer.ProtoTypes.WildcardSelectionProto
import scala.collection.mutable

/** Are we at checkCaptures phase? */
def isCaptureChecking(using Context): Boolean =
  ctx.phaseId == Phases.checkCapturesPhaseId

/** Are we in the Setup phase preceding CheckCaptures? */
def isCaptureSetup(using Context): Boolean =
  ctx.phaseId == Phases.checkCapturesPhaseId - 1 && ccState.iterationId > 0
    // Note: just checking phase id is not enough since Setup is
    // also the phase after PostTyper.

/** Are we in the CheckCaptures or Setup phase?
 *  Optimized version of `isCaptureChecking || isCaptureSetup
 */
def isCaptureCheckingOrSetup(using Context): Boolean =
  val ccId = Phases.checkCapturesPhaseId
  val ctxId = ctx.phaseId
  ctxId == ccId || ctxId == ccId - 1 && ccState.iterationId > 0


/** A dependent function type with given arguments and result type
 *  TODO Move somewhere else where we treat all function type related ops together.
 */
def depFun(args: List[Type], resultType: Type, isContextual: Boolean, paramNames: List[TermName] = Nil)(using Context): Type =
  val make = MethodType.companion(isContextual = isContextual)
  val mt =
    if paramNames.length == args.length then make(paramNames, args, resultType)
    else make(args, resultType)
  mt.toFunctionType(alwaysDependent = true)

/** An exception thrown if a @retains argument is not syntactically a Capability */
class IllegalCaptureRef(tpe: Type)(using Context) extends Exception(tpe.show)

/** The currently valid CCState */
def ccState(using Context): CCState =
  Phases.checkCapturesPhase.asInstanceOf[CheckCaptures].ccState1

extension (tree: Tree)

  /** The type representing the capture set of @retains, @retainsCap or @retainsByName
   *  annotation tree (represented as an Apply node).
   */
  def retainedSet(using Context): Type = tree match
    case Apply(TypeApply(_, refs :: Nil), _) => refs.tpe
    case _ =>
      if tree.symbol.maybeOwner == defn.RetainsCapAnnot
      then defn.Caps_any.termRef
      else NoType

extension (tp: Type)

  def toCapability(using Context): Capability = tp match
    case ReadOnlyCapability(tp1) =>
      tp1.toCapability.readOnly
    case OnlyCapability(tp1, cls) =>
      tp1.toCapability.restrict(cls)
    case ExceptCapability(tp1, cls) =>
      tp1.toCapability.exclude(cls)
    case ref: TermRef if ref.isCapsAnyRef =>
      GlobalAny
    case ref: TermRef if ref.isCapsFreshRef =>
      GlobalFresh
    case ref: Capability if ref.isTrackableRef =>
      ref
    case ref: TermRef if ref.isLocalMutable =>
      ref.mapLocalMutable
    case _ =>
      // if this was compiled from cc syntax, problem should have been reported at Typer
      throw IllegalCaptureRef(tp)

  /** A list of raw elements of a retained set.
   *  This will not crash even if it contains a non-wellformed Capability.
   */
  def retainedElementsRaw(using Context): List[Type] = tp match
    case OrType(tp1, tp2) =>
      tp1.retainedElementsRaw ++ tp2.retainedElementsRaw
    case AnnotatedType(tp1, ann: RetainingAnnotation) if tp1.derivesFromCapSet =>
      ann.retainedType.retainedElementsRaw
    case tp =>
      tp.dealiasKeepAnnots match
        case tp: TypeRef if tp.symbol == defn.Caps_CapSet =>
          // This can happen in cases where we try to type an eta expansion `$x => f($x)`
          // from a polymorphic target type using capture sets. In that case the parameter type
          // of $x is not treated as inferred and is approximated to CapSet. An example is
          // capset-problem.scala. We handle these cases by appromxating to the empty set.
          Nil
        case _ =>
          // Nothing is a special type to represent the empty set
          if tp.isNothingType then Nil
          else tp :: Nil // should be checked by wellformedness

  /** A list of capabilities of a retained set. */
  def retainedElements(using Context): List[Capability] =
    retainedElementsRaw.flatMap: elem =>
      elem match
        case CapturingType(parent, refs) if parent.derivesFromCapSet =>
          refs.elems.toList
        case ExceptCapability(_, cls) if cls.isTopClassifier =>
          Nil // empty projection
        case _ =>
          elem.toCapability :: Nil

  /** Is this type a Capability that can be tracked?
   *  This is true for
   *    - all ThisTypes and all TermParamRefs,
   *    - stable TermRefs with NoPrefix or ThisTypes as prefixes,
   *    - TypeRefs with CapSet bounds
   */
  final def isTrackableRef(using Context): Boolean = tp match
    case _: (ThisType | TermParamRef) => true
    case tp: TermRef =>
      !tp.underlying.exists // might happen during construction of lambdas with annotations on parameters
      ||
        ((tp.prefix eq NoPrefix)
        || tp.symbol.isField && tp.prefix.isPrefixOfTrackableRef
        ) && !tp.symbol.isOneOf(UnstableValueFlags)
    case tp: TypeRef =>
      tp.symbol.isType && tp.derivesFromCapSet
    case tp: TypeParamRef =>
      !tp.underlying.exists // might happen during construction of lambdas
      || tp.derivesFromCapSet
    case _ =>
      false

  private def isPrefixOfTrackableRef(using Context): Boolean =
    isTrackableRef || tp.refersToPackage

  /** The capture set of a type. This is:
    *   - For object capabilities: The singleton capture set consisting of
    *     just the reference, provided the underlying capture set of their info is not empty.
    *   - For other capabilities: The capture set of their info
    *   - For all other types: The result of CaptureSet.ofType
    */
  final def captureSet(using Context): CaptureSet = tp match
    case tp: CoreCapability if tp.isTrackableRef =>
      val cs = tp.captureSetOfInfo
      if cs.isAlwaysEmpty then cs else tp.singletonCaptureSet
    case tp: ObjectCapability => tp.captureSetOfInfo
    case _ => CaptureSet.ofType(tp, followResult = false)

  /** Compute a captureset by traversing parts of this type. This is by default the union of all
   *  covariant capture sets embedded in the widened type, as computed by
   *  `CaptureSet.ofTypeDeeply`.
   *  @param includeTypevars  if true, return a new LocalCap for every type parameter
   *                          or abstract type with an Any upper bound. Types with
   *                          defined upper bound are always mapped to the dcs of their bound
   *  @param includeBoxed     if true, include capture sets found in boxed parts of this type
   */
  def computeDeepCaptureSet(includeTypevars: Boolean, includeBoxed: Boolean = true)(using Context): CaptureSet =
    tp.captureSet ++ CaptureSet.ofTypeDeeply(tp.widen.stripOneCapturing, includeTypevars, includeBoxed)

  /** The deep capture set of a type. This is by default the union of all
   *  covariant capture sets embedded in the widened type, as computed by
   *  `CaptureSet.ofTypeDeeply`.
   */
  def deepCaptureSet(using Context): CaptureSet =
    computeDeepCaptureSet(includeTypevars = false)

  /** The span capture set of a type. This is analogous to deepCaptureSet but ignoring
   *  capture sets in boxed parts.
   */
  def spanCaptureSet(using Context): CaptureSet =
    computeDeepCaptureSet(includeTypevars = false, includeBoxed = false)

  /** A type capturing `ref` */
  def capturing(ref: Capability)(using Context): Type =
    if tp.captureSet.accountsFor(ref) then tp
    else CapturingType(tp, ref.singletonCaptureSet)

  /** A type capturing the capture set `cs`. If this type is already a capturing type
   *  the two capture sets are combined.
   */
  def capturing(cs: CaptureSet)(using Context): Type =
    if (cs.isAlwaysEmpty && !tp.isAny
        || cs.isConst && cs.subCaptures(tp.captureSet, VarState.Separate)
        )
        && !cs.keepAlways
    then tp
    else tp match
      case CapturingType(parent, cs1) => parent.capturing(cs1 ++ cs)
      case _ => CapturingType(tp, cs)

  /** @pre `tp` is a CapturingType */
  def derivedCapturingType(parent: Type, refs: CaptureSet)(using Context): Type = tp match
    case tp @ CapturingType(p, r) =>
      if (parent eq p) && (refs eq r) then tp
      else CapturingType(parent, refs, tp.isBoxed)

  /** If this is a unboxed capturing type with nonempty capture set, its boxed version.
   *  Or, if type is a TypeBounds of capturing types, the version where the bounds are boxed.
   *  The identity for all other types.
   */
  def boxed(using Context): Type = tp.dealias match
    case tp @ CapturingType(parent, refs) if !tp.isBoxed && !refs.isAlwaysEmpty =>
      tp.annot match
        case ann: CaptureAnnotation if !parent.derivesFromCapSet =>
          AnnotatedType(parent, ann.boxedAnnot)
        case ann => tp
    case tp: RealTypeBounds =>
      tp.derivedTypeBounds(tp.lo.boxed, tp.hi.boxed)
    case _ =>
      tp

  /** If this is a unboxed capturing type with nonempty capture set, its boxed version.
   *  Or, if type is a TypeBounds of capturing types, the version where the bounds are boxed.
   *  The identity for all other types.
   */
  def unboxed(using Context): Type = tp.dealias match
    case tp @ CapturingType(parent, refs) if tp.isBoxed && !refs.isAlwaysEmpty =>
      CapturingType(parent, refs)
    case tp: RealTypeBounds =>
      tp.derivedTypeBounds(tp.lo.unboxed, tp.hi.unboxed)
    case _ =>
      tp

  /** If `tp` is an unboxed capturing type or a function returning an unboxed capturing type,
   *  convert it to be boxed.
   */
  def boxDeeply(using Context): Type =
    def recur(tp: Type): Type = tp.dealiasKeepAnnotsAndOpaques match
      case tp @ CapturingType(parent, refs) =>
        if tp.isBoxed || parent.derivesFromCapSet then tp
        else tp.boxed
      case tp @ AnnotatedType(parent, ann: RetainingAnnotation)
      if !parent.derivesFromCapSet =>
        assert(ann.isStrict)
        CapturingType(parent, ann.toCaptureSet, boxed = true)
      case tp @ AnnotatedType(parent, ann) =>
        tp.derivedAnnotatedType(parent.boxDeeply, ann)
      case tp: (Capability & SingletonType) if tp.isTrackableRef && !tp.isAlwaysPure =>
        recur(CapturingType(tp, CaptureSet(tp)))
      case tp1 @ AppliedType(tycon, args) if defn.isNonRefinedFunction(tp1) =>
        val res = args.last
        val boxedRes = recur(res)
        if boxedRes eq res then tp
        else tp1.derivedAppliedType(tycon, args.init :+ boxedRes)
      case tp1 @ defn.RefinedFunctionOf(rinfo: MethodType) =>
        val boxedRinfo = recur(rinfo)
        if boxedRinfo eq rinfo then tp
        else boxedRinfo.toFunctionType(alwaysDependent = true)
      case tp1: MethodOrPoly =>
        val res = tp1.resType
        val boxedRes = recur(res)
        if boxedRes eq res then tp
        else tp1.derivedLambdaType(resType = boxedRes)
      case _ => tp
    tp match
      case tp: MethodOrPoly => tp // don't box results of methods outside refinements
      case tp: LazyRef => LazyRef.of(tp.ref.boxDeeply)
      case _ => recur(tp)

  /** Is this type boxed (i.e its outmost capturing type is boxed,
   *  skipping any capturing types with empty capsets)?
   */
  def isBoxed(using Context): Boolean = tp match
    case tp @ CapturingType(parent, refs) =>
      tp.annot match
        case annot: CaptureAnnotation =>
          annot.boxed && (!refs.isAlwaysEmpty || parent.isBoxed)
        case _ =>
          false
    case tp: TypeRef if tp.symbol.isAbstractOrParamType => false
    case tp: TypeProxy => tp.superType.isBoxed
    case tp: AndType => tp.tp1.isBoxed && tp.tp2.isBoxed
    case tp: OrType => tp.tp1.isBoxed || tp.tp2.isBoxed
    case _ => false

  /** The capture set consisting of all top-level captures of `tp` that appear under a box.
   *  Unlike for `boxed` this also considers parents of capture types, unions and
   *  intersections, and type proxies other than abstract types.
   */
  def boxedCaptureSet(using Context): CaptureSet =
    def getBoxed(tp: Type, pre: Type): CaptureSet = tp match
      case tp @ CapturingType(parent, refs) =>
        val pcs = getBoxed(parent, pre)
        if !tp.isBoxed then pcs else pcs ++ refs
      case ref: Capability if ref.isTracked && !pre.exists => getBoxed(ref, ref)
      case tp: TypeRef if tp.symbol.isAbstractOrParamType => CaptureSet.empty
      case tp: TypeProxy => getBoxed(tp.superType, pre)
      case tp: AndType => getBoxed(tp.tp1, pre) ** getBoxed(tp.tp2, pre)
      case tp: OrType => getBoxed(tp.tp1, pre) ++ getBoxed(tp.tp2, pre)
      case _ => CaptureSet.empty
    getBoxed(tp, NoType)

  /** Is the boxedCaptureSet of this type nonempty?
   *  Unlike for `isBoxed` that also includes types with a boxed
   *  capset wrapped in an unboxed capturing type.
   */
  def hasBoxedCapset(using Context): Boolean =
    tp match
      case tp @ CapturingType(parent, refs) =>
        tp.isBoxed && !refs.isAlwaysEmpty || parent.hasBoxedCapset
      case tp: TypeRef if tp.symbol.isAbstractOrParamType => false
      case tp: TypeProxy => tp.superType.hasBoxedCapset
      case tp: AndType => tp.tp1.hasBoxedCapset && tp.tp2.hasBoxedCapset
      case tp: OrType => tp.tp1.hasBoxedCapset || tp.tp2.hasBoxedCapset
      case _ => false

  /** Is the box status of `tp` and `tp2` compatible? I.e. they are
   *  both boxed, or both unboxed, or one of them has an empty capture set.
   */
  def isBoxCompatibleWith(tp2: Type)(using Context): Boolean =
    isBoxed == tp2.isBoxed
    || tp.captureSet.isAlwaysEmpty
    || tp2.captureSet.isAlwaysEmpty

  /** If this type is a capturing type, the version with boxed statues as given by `boxed`.
   *  If it is a tracked singleton capability `x` of a capturing type, and the box status
   *  flips, the capturing type `x.type^{x}` with the given box status.
   */
  def forceBoxStatus(boxed: Boolean)(using Context): Type = tp.widenDealias match
    case wtp @ CapturingType(parent, refs) if wtp.isBoxed != boxed =>
      tp match
        case ref: Capability
        if tp.isSingleton && (ref.isTracked || ref.isInstanceOf[DerivedCapability]) =>
          CapturingType(tp, ref.singletonCaptureSet, boxed)
        case _ =>
          CapturingType(parent, refs, boxed)
    case _ =>
      tp

  /** Map capturing type to their parents. Capturing types accessible
   *  via dealising are also stripped.
   */
  def stripCapturing(using Context): Type = tp.dealiasKeepAnnots match
    case tp @ CapturingType(parent, _) =>
      parent.stripCapturing
    case atd @ AnnotatedType(parent, annot) =>
      atd.derivedAnnotatedType(parent.stripCapturing, annot)
    case _ =>
      tp

  /** Strip capture set of type, leaving possible boxed nested capture sets in place.
   */
  def stripOneCapturing(using Context): Type = tp.dealiasKeepAnnots match
    case tp @ CapturingType(parent, _) =>
      if parent.isBoxed && !tp.isBoxed then parent
      else parent.stripOneCapturing
    case atd @ AnnotatedType(parent, annot) =>
      atd.derivedAnnotatedType(parent.stripOneCapturing, annot)
    case _ =>
      tp

  /** Is type known to be always pure by its class structure?
   *  In that case, adding a capture set to it would not make sense.
   */
  def isAlwaysPure(using Context): Boolean = tp.dealias match
    case tp: (TypeRef | AppliedType) =>
      val sym = tp.typeSymbol
      if sym.isClass then sym.isPureClass
      else !tp.superType.isAny && tp.superType.isAlwaysPure
    case tp: TypeProxy =>
      !tp.superType.isAny && tp.superType.isAlwaysPure
    case tp: AndType =>
      tp.tp1.isAlwaysPure || tp.tp2.isAlwaysPure
    case tp: OrType =>
      tp.tp1.isAlwaysPure && tp.tp2.isAlwaysPure
    case _ =>
      false

  /** Is this a reference to caps.any? Note this is _not_ the GlobalAny capability. */
  def isCapsAnyRef(using Context): Boolean = tp match
    case tp: TermRef => tp.name == nme.any && tp.symbol == defn.Caps_any
    case _ => false

  /** Is this a reference to caps.any? Note this is _not_ the GlobalFresh capability. */
  def isCapsFreshRef(using Context): Boolean = tp match
    case tp: TermRef => tp.name == nme.fresh && tp.symbol == defn.Caps_fresh
    case _ => false

  /** Knowing that `tp` is a function type, is it an alias to a function other
   *  than `=>`?
   */
  def isAliasFun(using Context): Boolean = tp match
    case AppliedType(tycon, _) => !defn.isFunctionSymbol(tycon.typeSymbol)
    case _ => false

  /** Tests whether all CapturingType parts of the type that are traversed for
   *  dcs computation satisfy at least one of two conditions:
   *   1. They decorate classes that extend the given capability class `cls`, or
   *   2. Their capture set is constant and consists only of capabilities
   *      the derive from `cls` in the sense of `derivesFromCapTrait`.
   */
  def derivesFromCapTraitDeeply(cls: ClassSymbol)(using Context): Boolean =
    val accumulate = new DeepTypeAccumulator[Boolean]:
      def capturingCase(acc: Boolean, parent: Type, refs: CaptureSet, boxed: Boolean) =
        this(acc, parent)
        && (parent.derivesFromCapTrait(cls)
            || refs.isConst && refs.elems.forall(_.derivesFromCapTrait(cls)))
      def abstractTypeCase(acc: Boolean, t: TypeRef, upperBound: Type) =
        this(acc, upperBound)
    accumulate(true, tp)

  /** Tests whether the type derives from capability class `cls`.
   *  @param keepOpaques  if true, opaque types are seen from the outside: they derive
   *                      from `cls` only if their declared upper bound does, even if
   *                      their prefix reveals the alias.
   */
  def derivesFromCapTrait(cls: ClassSymbol, keepOpaques: Boolean = false)(using Context): Boolean =
    val dealiased = if keepOpaques then tp.dealiasKeepAnnotsAndOpaques else tp.dealiasKeepAnnots
    dealiased match
      case tp: (TypeRef | AppliedType) =>
        val sym = tp.typeSymbol
        if sym.isClass
        then (if sym.isArrayUnderStrictMut then defn.Caps_Mutable else sym).derivesFrom(cls)
        else if keepOpaques && sym.isOpaqueAlias then
          val bound = sym.info.hiBound match
            case hi: HKTypeLambda => hi.resType
            case hi => hi
          bound.derivesFromCapTrait(cls, keepOpaques)
        else tp.superType.derivesFromCapTrait(cls, keepOpaques)
      case tp: (TypeProxy & ValueType) =>
        tp.superType.derivesFromCapTrait(cls, keepOpaques)
      case tp: AndType =>
        tp.tp1.derivesFromCapTrait(cls, keepOpaques) || tp.tp2.derivesFromCapTrait(cls, keepOpaques)
      case tp: OrType =>
        tp.tp1.derivesFromCapTrait(cls, keepOpaques) && tp.tp2.derivesFromCapTrait(cls, keepOpaques)
      case _ =>
        false

  def derivesFromStateful(using Context): Boolean = derivesFromCapTrait(defn.Caps_Stateful)
  def derivesFromCapability(using Context): Boolean = derivesFromCapTrait(defn.Caps_Capability)

  /** Does this type derive from `Capability`, where opaque types are seen from the outside? */
  def derivesFromCapabilityKeepOpaques(using Context): Boolean =
    derivesFromCapTrait(defn.Caps_Capability, keepOpaques = true)

  def derivesFromCapSet(using Context) = tp.derivesFrom(defn.Caps_CapSet)

  def isArrayUnderStrictMut(using Context): Boolean = tp.classSymbol.isArrayUnderStrictMut

  private def containsGlobal(c: GlobalCap, directly: Boolean)(using Context): Boolean =
    val search = new TypeAccumulator[Boolean]:
      def apply(x: Boolean, t: Type) =
        if x then true
        else if variance <= 0 then false
        else if directly && defn.isFunctionSymbol(t.typeSymbol) then false
        else t match
          case CapturingType.OrRetains(_, refs) if refs.elems.exists(_.core == c) =>
            true
          case t @ AnnotatedType(parent, ann) =>
            // Don't traverse annotations, which includes capture sets
            this(x, parent)
          case _ =>
            foldOver(x, t)
    search(false, tp)

  /** Does this type contain no-flip covariant occurrences of `any`? */
  def containsGlobalAny(using Context): Boolean =
    containsGlobal(GlobalAny, directly = false)

  /** Does `tp` contain contain no-flip covariant occurrences of `fresh` directly,
   *  which are not in the result of some function type?
   */
  def containsGlobalFreshDirectly(using Context): Boolean =
    containsGlobal(GlobalFresh, directly = true)

  def refinedOverride(name: Name, rinfo: Type)(using Context): Type =
    RefinedType.precise(tp, name, rinfo)

  /** If `tp` is a function or method, a type of the same kind with the given
   *  argument and result types.
  */
  def derivedFunctionOrMethod(argTypes: List[Type], resType: Type)(using Context): Type = tp match
    case tp @ AppliedType(tycon, args) if defn.isNonRefinedFunction(tp) =>
      val args1 = argTypes :+ resType
      if args.corresponds(args1)(_ eq _) then tp
      else tp.derivedAppliedType(tycon, args1)
    case tp @ defn.RefinedFunctionOf(rinfo) =>
      val rinfo1 = rinfo.derivedFunctionOrMethod(argTypes, resType)
      if rinfo1 eq rinfo then tp
      else if rinfo1.isInstanceOf[PolyType] then tp.derivedRefinedType(refinedInfo = rinfo1)
      else rinfo1.toFunctionType(alwaysDependent = true)
    case tp: MethodType =>
      tp.derivedLambdaType(paramInfos = argTypes, resType = resType)
    case tp: PolyType =>
      assert(argTypes.forall(_.isInstanceOf[TypeBounds]))
      tp.derivedLambdaType(paramInfos = argTypes.asInstanceOf[List[TypeBounds]], resType = resType)
    case _ =>
      tp

  /** The classifier inherited by instances of `tp`. For a union type, this is the
   *  least classifier that the classifiers of both alternatives extend, where
   *  alternatives `Null` and `Nothing` are ignored since they carry no capabilities.
   *  E.g. `A | Null` and `A | B` are classified as `Unscoped` if `A` and `B` are.
   *  Unions need this special treatment since `classSymbols` of a union keeps only
   *  the class symbols shared by both alternatives, so it would lose the classifier.
   */
  def inheritedClassifier(using Context): ClassSymbol = tp.dealias match
    case OrType(tp1, tp2) =>
      def isEmptyAlt(alt: Type) = alt.isNullType || alt.isNothingType
      if isEmptyAlt(tp1) then tp2.inheritedClassifier
      else if isEmptyAlt(tp2) then tp1.inheritedClassifier
      else greatestClassifier(tp1.inheritedClassifier, tp2.inheritedClassifier)
    case _ =>
      if tp.isArrayUnderStrictMut then defn.Caps_Unscoped
      else leastInheritedClassifier(tp.classSymbols.flatMap(_.classifierBases))

  /** The classifiers of all terminal capabilities in the span capture set of `tp` */
  def embeddedLocalCaps(using Context): List[Capability] =
    tp.spanCaptureSet.elems.filter(_.core.isInstanceOf[LocalCap]).toList

  /** If classifier `clsfier` exists: A localCap instance with this classifier,
   *  possibly wrapped in a readOnly. The classifier is frozen, so that it
   *  cannot be narrowed later by comparisons with classified capture sets.
   */
  def impliedCaptures(clsfier: Symbol, contributing: List[Symbol], readOnly: => Boolean)(using Context): CaptureSet =
    clsfier match
    case clsfier: ClassSymbol =>
      val lcap = LocalCap(Origin.NewInstance(tp, contributing))
      lcap.adoptClassifier(clsfier, freeze = true)
      (if readOnly then lcap.readOnly else lcap).singletonCaptureSet
    case _ =>
      CaptureSet.empty

  /** Does this (methodic) type have `any` in the span capture set of its
   *  result type?
   */
  def hasCapInResult(using Context): Boolean =
    tp.asInstanceOf[MethodOrPoly].resType.spanCaptureSet.containsGlobalOrLocalCap

  /** The implied captures of a lambda that come from its result type.
   *  This is the set that needs to be added to a lambda type to ensure
   *  monotonicity of function types.
   */
  def impliedLambdaCaptures(using Context): CaptureSet = tp match
    case tp: PolyType =>
      tp.resType.impliedLambdaCaptures
    case tp: MethodicType =>
      val localCaps = tp.resType.embeddedLocalCaps
      val impliedClr = localCaps
        .map(_.classifier)
        .collect:
          case cl: ClassSymbol => cl
        .commonAncestor
      tp.impliedCaptures(impliedClr, Nil, localCaps.forall(_.isReadOnly))
        .showing(i"implied lambda captures of $tp = $result", capt)
    case RefinedType(_, rname, rinfo) if rname == nme.apply =>
      rinfo.impliedLambdaCaptures
    case CapturingType(parent, _) =>
      parent.impliedLambdaCaptures
    case _ =>
      CaptureSet.empty

extension (tp: MethodOrPoly)
  /** A method marks an existential scope unless it is the prefix of a curried method */
  def marksExistentialScope(using Context): Boolean =
    !tp.resType.isInstanceOf[MethodOrPoly]

extension (ref: TermRef | ThisType)
  /** Map a local mutable var to its mirror */
  def mapLocalMutable(using Context): TermRef | ThisType = ref match
    case ref: TermRef if ref.isLocalMutable => ref.symbol.varMirror.termRef
    case _ => ref

extension (cls: ClassSymbol) {

  def pureBaseClass(using Context): Option[Symbol] =
    cls.baseClasses.find: bc =>
      defn.pureBaseClasses.contains(bc)
      || bc.is(CaptureChecked)
          && bc.givenSelfType.dealiasKeepAnnots.match
            case CapturingType.OrRetains(_, refs) => refs.isAlwaysEmpty
            case selfType =>
              (isCaptureChecking || !bc.isDefinedInCurrentRun)
              // For classes in the current run, Setup has not processed self types yet, so
              // unless a self type is explicitly given, we can't tell
              // and err on the side of impure.
              && selfType.exists && selfType.captureSet.isAlwaysEmpty

  def baseClassHasExplicitNonUniversalSelfType(using Context): Boolean =
    cls.baseClasses.exists: bc =>
      bc.is(CaptureChecked)
      && bc.givenSelfType.exists
      && !bc.givenSelfType.captureSet.isUniversal

  def matchesExplicitRefsInBaseClass(refs: CaptureSet)(using Context): Boolean =
    cls.baseClasses.tail.exists: bc =>
      val selfType = bc.givenSelfType
      bc.is(CaptureChecked) && selfType.exists && selfType.captureSet.elems == refs.elems

  def isClassifiedCapabilityClass(using Context): Boolean =
    cls.parentSyms.contains(defn.Caps_Classifier) && cls.derivesFromCapability

  /** `Any`, the top of the classifier tree: not a classifier class, but accepted as a
   *  projection argument (`only[Any]` = identity, `except[Any]` = empty). */
  def isTopClassifier(using Context): Boolean =
    cls == defn.AnyClass

  /** The classifier classes among the base classes of this capability class */
  def classifierBases(using Context): List[ClassSymbol] =
    if !cls.derivesFromCapability then Nil
    else if cls.isArrayUnderStrictMut then defn.Caps_Unscoped :: Nil
    else if !cls.derivesFrom(defn.Caps_Classifier) then Nil
    else cls.baseClasses.filter(_.isClassifiedCapabilityClass)

  /** The least of `classifierBases`, see `leastInheritedClassifier` */
  def classifier(using Context): ClassSymbol =
    leastInheritedClassifier(cls.classifierBases)

  /** The additional capture set implied by the capture sets of its fields. This
   *  is either empty or, if some fields have a terminal capability in their span
   *  capture sets, it consists of a single LocalCap that subsumes all these terminal
   *  capabilities. Class parameters are not counted. If the type extends Separate,
   *  we add a LocalCap in any case -- this is because we can currently hide
   *  mutability in array vals if separation checking is off, an example is
   *  neg-customargs/captures/matrix.scala.
   *  @return  the implied capture set, and the list of fields contributing to it
   */
  def capturesImpliedByFields(core: Type)(using Context): (refs: CaptureSet, fields: List[Symbol]) = {
    def knownFields(cls: ClassSymbol) =
      ccState.fieldsWithExplicitTypes             // pick fields with explicit types for classes in this compilation unit
        .getOrElse(cls, cls.info.decls.toList)  // pick all symbols in class scope for other classes

    /** The implied classifier of the LocalCap of the class instance, derived from
     *    - the classifiers of the LocalCaps in the span capture sets of all fields
     *    - the implied classifiers of the parent classes
     *    - if `cls` is a stateful class, the classifier of `cls` itself
     *  @return The implied classidier, or NoSymbol is there is no LocalCap
     *          to be generated for the instance.
     */
    def impliedClassifier(cls: Symbol): Symbol = cls match
      case cls: ClassSymbol =>
        val fieldClassifiers =
          knownFields(cls).flatMap(classifiersOfLocalCapsInInfo)
        val parentClassifiers =
          cls.parentSyms.map(impliedClassifier).collect:
            case cl: ClassSymbol => cl
        val stateClassifiers =
          if cls.typeRef.isStatefulType(varsOnly = true)
          then cls.classifier :: Nil
          else Nil
        (fieldClassifiers ++ parentClassifiers ++ stateClassifiers).commonAncestor
      case _ => NoSymbol

    def contributingFields(cls: Symbol): List[Symbol] = cls match
      case cls: ClassSymbol =>
        var ownFields = knownFields(cls).filter(memberCaps(_).nonEmpty)
        val parentFields = cls.parentSyms.flatMap(contributingFields)
        ownFields ++ parentFields
      case _ => Nil

    val impliedClr = impliedClassifier(cls)
    val contributing = contributingFields(cls)
    def readOnly =
      !cls.typeRef.isStatefulType() && contributing.forall(allLocalCapsInTypeAreRO)
    val impliedSet = core.impliedCaptures(impliedClr, contributing, readOnly)
    (impliedSet, contributing)
  }

  /** Is `cls` a class read from a capture-checked TASTy file that was exempt
   *  from explicit type and uses checks when it was compiled? No inferred
   *  capture information is pickled for such classes, since the capture checker
   *  runs after the pickler; their use sets are reconstructed from the pickled
   *  member bodies instead, see `usesFromTasty`.
   *  Exemption is decided from the symbol alone: classes in the empty package
   *  (unless under `@assumeSafe`) and REPL wrappers. This also excludes the
   *  standard library, whose classes all live under named packages.
   */
  def isBinaryExemptClass(using Context): Boolean =
    cls.isDefinedInBinary
    && cls.is(CaptureChecked)
    && (cls.enclosingPackageClass.isEmptyPackage || cls.name.isReplWrapperName)
    && !cls.ownersIterator.takeWhile(!_.is(Package))
        .exists(_.hasAnnotation(defn.AssumeSafeAnnot))

  def creationCapset(using Context)(core: Type = cls.appliedRef): CaptureSet =
    if cls.derivesFromCapability then
      val lcap = LocalCap(Origin.NewInstance(core, Nil))
      lcap.adoptClassifier(cls.classifier, freeze = true)
      lcap.singletonCaptureSet
    else cls.capturesImpliedByFields(core).refs

  /** Map locals set with an as-seen-from relative to the prefix path of the created class
   *  reference `core` if that prefix is non-trivial.
   */
  def mapClassCaptures(core: Type, locals: CaptureSet)(using Context): CaptureSet =
    if cls.isStatic || cls.owner.isTerm then locals
    else core match
      case core: MethodType => mapClassCaptures(core.resType, locals)
      case _ =>
        core.underlyingClassRef(refinementOK = true) match
          case TypeRef(prefix: ThisType, _) if prefix.cls == cls => locals
          case TypeRef(prefix, _) => locals.map(AsSeenFromMap(prefix, cls.owner))
          case _ => locals

  def refiningGetterNamed(name: Name)(using Context): Symbol =
    cls.info.decls.lookup(name).suchThat(_.isRefiningParamAccessor).symbol

  def consumeGetterNamed(name: Name)(using Context): Symbol =
    cls.info.decls.lookup(name).suchThat: sym =>
        sym.is(ParamAccessor) && sym.isConsume
      .symbol
}

/** Reconstruct the use set of a class read from TASTy by walking its pickled
 *  member bodies. Use sets are inferred by the capture checker, which runs
 *  after the pickler, so they are not recorded in TASTy; without reconstruction
 *  an exempt class would silently become pure under separate compilation.
 *  Only top-level classes have a root tree, but that suffices: uses inside
 *  nested classes are walked as part of the enclosing top-level class's body,
 *  and accesses to nested entities from other compilation units go through a
 *  path rooted in the top-level entity, which is charged at the use site.
 *  Returns `None` if no reconstruction is possible or no uses were found.
 */
private def usesFromTasty(cls: ClassSymbol)(using Context): Option[CaptureSet] =
  if !cls.isBinaryExemptClass
      || ccState.tastyUsesInProgress.contains(cls) // break cycles between mutually referring classes
  then None
  else
    ccState.tastyUsesInProgress += cls
    try
      val tree = cls.rootTree // EmptyTree if `cls` is not top-level or its tree was not retained
      if tree.isEmpty then None
      else
        val uses = usesInTree(tree)
        if uses.isEmpty then None else Some(CaptureSet(uses*))
    catch case NonFatal(_) => None // best-effort reconstruction: never crash the checker
    finally
      ccState.tastyUsesInProgress -= cls

/** The tracked references used in `tree`, the pickled body of a top-level
 *  class: for each reference to a term defined outside the class, the
 *  outermost tracked capability on its path. Paths are taken from the pickled
 *  types, which spell out the full prefix chain even for bare `Ident`s of
 *  imported members. References inside imports and exports are skipped, and so
 *  are paths rooted in a non-package `this`: these refer to the class's own
 *  members, whose capabilities are accounted for by `capturesImpliedByFields`.
 */
private def usesInTree(tree: tpd.Tree)(using Context): List[Capability] =
  var refs: List[Capability] = Nil

  def isSelfRooted(tp: Type): Boolean = tp match
    case tp: TermRef => isSelfRooted(tp.prefix)
    case tp: ThisType => !tp.cls.is(Package)
    case _ => false

  /** The outermost capability on the path `tp` that is tracked and visible
   *  outside the compilation unit that defined it, if any.
   */
  def outermostTracked(tp: Type): Option[Capability] = tp match
    case tp: TermRef =>
      outermostTracked(tp.prefix).orElse:
        if tp.symbol.isTerm && !tp.symbol.is(Method)
            && !tp.symbol.isLocalToCompilationUnit
            && tp.isTracked
        then Some(tp)
        else None
    case _ => None

  val traverser = new TreeTraverser:
    def traverse(t: tpd.Tree)(using Context): Unit = t match
      case _: Import | _: Export =>
      case _: (Ident | Select) =>
        t.tpe match
          case tp: TermRef if !isSelfRooted(tp) =>
            for ref <- outermostTracked(tp) do
              if !refs.contains(ref) then refs = ref :: refs
          case _ =>
        traverseChildren(t)
      case _ =>
        traverseChildren(t)
  traverser.traverse(tree)
  refs

extension (sym: Symbol) {

  private def inScalaAnnotation(using Context): Boolean =
    sym.maybeOwner.name == tpnme.annotation
    && sym.owner.owner == defn.ScalaPackageClass

  /** Is this symbol one of `retains` or `retainsCap`?
   *  Try to avoid cycles by not forcing definition symbols except scala package.
   */
  def isRetains(using Context): Boolean =
    (sym.name == tpnme.retains || sym.name == tpnme.retainsCap)
    && inScalaAnnotation

  /** Is this symbol one of `retains`, `retainsCap`, or`retainsByName`?
   *  Try to avoid cycles by not forcing definition symbols except scala package.
   */
  def isRetainsLike(using Context): Boolean =
    (sym.name == tpnme.retains || sym.name == tpnme.retainsCap || sym.name == tpnme.retainsByName)
    && inScalaAnnotation

  /** A class is pure if:
   *   - one its base types has an explicitly declared self type with an empty capture set
   *   - or it is a value class
   *   - or it is an exception
   *   - or it is one of Nothing, Null, or String
   *  Arrays are not pure under strict mutability even though their self type is declared pure
   *  in Arrays.scala.
   */
  def isPureClass(using Context): Boolean = sym match
    case cls: ClassSymbol =>
      (cls.pureBaseClass.isDefined || defn.pureSimpleClasses.contains(cls))
      && !cls.isArrayUnderStrictMut
    case _ =>
      false

  /** Does this symbol allow results carrying the universal capability?
   *  Currently this is true only for function type applies (since their
   *  results are unboxed) and `caps.{$internal,unsafe}.erasedValue` since
   *  these function are magic in that they allow to conjure global capabilies from nothing.
   *  But it could be generalized to other functions that so that they can take capability
   *  classes as arguments.
   */
  def allowsRootCapture(using Context): Boolean =
    defn.capsErasedValueMethods.contains(sym) || defn.isFunctionClass(sym.maybeOwner)

  /** When applying `sym`, would the result type be unboxed?
   *  This is the case if the result type contains a top-level reference to an enclosing
   *  class or method type parameter and the method does not allow root capture.
   *  If the type parameter is instantiated to a boxed type, that type would
   *  have to be unboxed in the method's result.
   */
  def unboxesResult(using Context): Boolean =
    def containsEnclTypeParam(tp: Type): Boolean = tp.strippedDealias match
      case tp @ TypeRef(pre: ThisType, _) => tp.symbol.is(Param)
      case tp: TypeParamRef => true
      case tp: AndOrType => containsEnclTypeParam(tp.tp1) || containsEnclTypeParam(tp.tp2)
      case tp: RefinedType => containsEnclTypeParam(tp.parent) || containsEnclTypeParam(tp.refinedInfo)
      case _ => false
    containsEnclTypeParam(sym.info.finalResultType)
    && !sym.allowsRootCapture
    && !defn.isPolymorphicAfterErasure(sym)
    && !defn.isTypeTestOrCast(sym)

  /** If `sym` is a case class selector `_i`, the corresponding parameter accessor,
   *  otherwise `sym` itself.
   */
  def mapCaseAccessor(using Context): Symbol =
    val cls = sym.maybeOwner
    if cls.is(CaseClass) && sym.name.isSelectorName then
      sym.name.selectorIndex match
        case Some(idx) if idx < cls.caseAccessors.length => cls.caseAccessors(idx)
        case _ => sym
    else sym

  /** It's a parameter accessor for a parameter that that is not annotated
   *  @constructorOnly or @uncheckedCaptures and that is not a consume parameter.
   */
  def isRefiningParamAccessor(using Context): Boolean =
    sym.is(ParamAccessor)
    && {
      val param = sym.owner.primaryConstructor.paramNamed(sym.name)
      !param.hasAnnotation(defn.ConstructorOnlyAnnot)
      && !param.hasAnnotation(defn.UntrackedCapturesAnnot)
      && !param.hasAnnotation(defn.ConsumeAnnot)
    }

  /** It's a parameter accessor that is tracked for capture checking. Excluded are
   *  accessors for parameters annotated with constructorOnly or @uncheckedCaptures.
   */
  def isTrackedParamAccessor(using Context): Boolean =
    sym.is(ParamAccessor)
    && {
      val param = sym.owner.primaryConstructor.paramNamed(sym.name)
      !param.hasAnnotation(defn.ConstructorOnlyAnnot)
      && !param.hasAnnotation(defn.UntrackedCapturesAnnot)
    }

  def hasTrackedParts(using Context): Boolean =
    !CaptureSet.ofTypeDeeply(sym.info).isAlwaysEmpty

  /** `sym` is a capset parameter
   */
  def isCapsetParam(using Context): Boolean =
    sym.is(TypeParam) && sym.info.derivesFromCapSet

  /** `sym` or its info is annotated with `@consume`. */
  def isConsume(using Context): Boolean =
    sym.hasAnnotation(defn.ConsumeAnnot)
    || sym.info.hasAnnotation(defn.ConsumeAnnot)

  def qualString(prefix: String)(using Context): String =
    if !sym.exists then "" else i" $prefix ${sym.ownerString}"

  def ownerString(using Context): String =
    if !sym.exists then ""
    else if sym.isAnonymousFunction then i"an enclosing function"
    else if sym.name.is(TryOwnerName) then i"an enclosing try expression"
    else sym.show

  def isArrayUnderStrictMut(using Context): Boolean =
    sym == defn.ArrayClass && ccConfig.strictMutability

  def derivesFromCapability(using Context): Boolean =
    sym.derivesFrom(defn.Caps_Capability) || sym.isArrayUnderStrictMut

  def isDisallowedInCapset(using Context): Boolean =
    sym.isOneOf(if ccConfig.strictMutability then Method else UnstableValueFlags)

  def isScalaDocSnippet(using Context): Boolean =
    sym.is(ModuleClass)
    && (sym.sourceModule.name == nme.Snippet)
    && sym.owner.is(Package)
    && sym.owner.name.toString.contains("snippet")

  /** Is symbol exempt from checking that its type or uses clause must
   *  be given explicitly? This is the case for symbols that are not
   *  visible outside the compilation unit where they are defined,
   *  and also for two pragmatic exemptions, explained below.
   */
  def isExemptFromExplicitChecks(using Context): Boolean =
    sym.isLocalToCompilationUnit
    || sym.ownersIterator.exists(_.isScalaDocSnippet)
    || sym.name.isReplWrapperName
    || sym.isConstructor && sym.owner.name.isReplWrapperName
    || ctx.owner.enclosingPackageClass.isEmptyPackage
        && !sym.ownersIterator.takeWhile(!_.is(Package))
            .exists(_.hasAnnotation(defn.AssumeSafeAnnot))
      // We make an exception for symbols in the empty package unless they are
      // compiled in safe mode or wrapped in @assumeSafe. These could theoretically
      // be accessed from other files in the empty package, but usually it would
      // be too annoying to require explicit types. @assumeSafe symbols are not exempt,
      // since for them precise recording of capabilities is essential.
    || sym.name.is(DefaultGetterName)
      // Default getters are exempted since otherwise it would be
      // too annoying. This is a hole since a default getter's result type
      // might leak into a type variable.

  /** If `sym` is a method or a non-static inner class, a capture set
   *  representing the captured references of the environment associated with `sym`.
   */
  def useSet(using Context): CaptureSet =
    // Don't use `getOrElseUpdate`: `usesFromTasty` can reentrantly add other
    // symbols' use sets to the cache while this use set is being computed.
    val cached = ccState.useSetCache.lookup(sym)
    if cached != null then cached
    else
      val computed = computeUseSet
      ccState.useSetCache(sym) = computed
      computed

  private def computeUseSet(using Context): CaptureSet =
    sym.getAnnotation(defn.RetainsAnnot) match
      case Some(ann) =>
        // If we read from Tasty, the annotation is not a RetainingAnnotation but is
        // instead a regular annotation of type TreeUnpickler#DeferredSymAndTree.
        // Map it to a RetainingAnnotation now.
        try RetainingAnnotation.fromAnnotation(ann).toCaptureSet
        catch case ex: IllegalCaptureRef =>
          report.error(em"Illegal capture reference: ${ex.getMessage}", sym.srcPos)
          CaptureSet.empty
      case _ =>
        val reconstructed = sym match
          case cls: ClassSymbol => usesFromTasty(cls)
          case _ => None
        reconstructed match
          case Some(cs) => cs
          case None =>
            if sym.is(Package)
              || (sym.isClass || sym.isConstructor) && !sym.isExemptFromExplicitChecks
              // If `sym` does not have a `uses` clause, set its capture set to the empty set,
              // unless it is local to the current compilation unit.
              // For local classes and constructors we infer their use set.
            then CaptureSet.empty
            else CaptureSet.Var(sym, nestedOK = false)

  def varMirror(using Context): Symbol =
    ccState.varMirrors.getOrElseUpdate(sym,
      sym.copy(
        flags = Flags.EmptyFlags,
        info = defn.Caps_Var.typeRef.appliedTo(sym.info)
            .capturing(LocalCap(sym, Origin.InDecl(sym)))))

  /** Do terminal capabilities in the type of this symbol contribute to the capture set
   *  of the enclosing class? This is the case for concrete, non-parameter fields
   *  that are not marked with @uncheckedCapturs. Also included are consume parameter
   *  fields.
   */
  def contributesLocalCapsToClass(using Context): Boolean =
    def isExempt =
      if sym.is(ParamAccessor) then !sym.isConsume
      else sym.isOneOf(DeferredOrTermParamOrAccessor)
    sym.isField && !isExempt && !sym.hasAnnotation(defn.UntrackedCapturesAnnot)

  /** The terminal capabilities that this symbol contributes to the capture set of the
   *  enclosing class.
   */
  def memberCaps(using Context): List[Capability] =
    if sym.contributesLocalCapsToClass then sym.info.embeddedLocalCaps else Nil

  /** The classifiers of all terminal capabilities comntributed by this symbol
   *  to the capture set of the enclosing class.
   */
  def classifiersOfLocalCapsInInfo(using Context): List[ClassSymbol] =
    memberCaps.map(_.classifier).collect:
      case cl: ClassSymbol => cl

  /** Are all terminal capabilities comntributed by this symbol to the capture set
   *  of the enclosing class read only?
   */
  def allLocalCapsInTypeAreRO(using Context): Boolean =
    memberCaps.forall(_.isReadOnly)

  /** Does the result type of this method need to be treated with refineConstructorInstance? */
  def needsResultRefinement(using Context): Boolean =
    sym.isPrimaryConstructor
    || Synthetics.isSyntheticCopyMethod(sym)
    || Synthetics.isSyntheticCompanionMethod(sym, nme.apply)

  def widenOwner(skipModules: Boolean)(using Context): Symbol =
    if sym.is(Package) then defn.RootClass
    else if !sym.exists
        || sym.isClass && !(skipModules && sym.is(Module))
        || sym.is(Method, butNot = Flags.Accessor)
    then sym
    else sym.owner.widenOwner(skipModules)
}

extension (clss: List[ClassSymbol])
  def commonAncestor(using Context): Symbol =
    if clss.isEmpty then NoSymbol else clss.reduce(greatestClassifier)

/** A prototype that indicates selection */
class PathSelectionProto(val selector: Symbol, val pt: Type, val tree: Tree) extends typer.ProtoTypes.WildcardSelectionProto

/** Drop retains annotations in the inferred type if CC is not enabled
 *  or transform them into retains annotations with Nothing (i.e. empty set) as
 *   argument if CC is enabled (we need to do that to keep by-name status).
 */
class CleanupRetains(using Context) extends TypeMap:
  var retainsFound: Boolean = false
  def apply(tp: Type): Type = tp match
    case tp @ AnnotatedType(parent, annot: RetainingAnnotation) =>
      if Feature.ccEnabled then
        retainsFound = true
        if annot.symbol == defn.RetainsCapAnnot then tp
        else AnnotatedType(this(parent), RetainingAnnotation(annot.symbol.asClass, defn.NothingType))
      else this(parent)
    case tp @ AnnotatedType(parent, annot) if annot.symbol == defn.DeclaredAnnot =>
      tp
    case _ => mapOver(tp)

/** A base class for extractors that match annotated types with a specific
 *  Capability annotation.
 */
abstract class AnnotatedCapability(annotCls: Context ?=> ClassSymbol):
  def apply(tp: Type)(using Context): AnnotatedType =
    AnnotatedType(tp, Annotation(annotCls, util.Spans.NoSpan))

  def unapply(tree: AnnotatedType)(using Context): Option[Type] = tree match
    case AnnotatedType(parent: Type, ann) if ann.hasSymbol(annotCls) => Some(parent)
    case _ => None
end AnnotatedCapability

/** An extractor for `ref @readOnlyCapability`, which is used to express
 *  the read-only capability `ref.rd` as a type.
 */
object ReadOnlyCapability extends AnnotatedCapability(defn.ReadOnlyCapabilityAnnot)

/** An extractor for `ref @amaybeCapability`, which is used to express
 *  the maybe capability `ref?` as a type.
 */
object MaybeCapability extends AnnotatedCapability(defn.MaybeCapabilityAnnot)

/** A base class for extractors that match annotated types carrying a classifier
 *  class as type argument of their annotation.
 */
abstract class ClassifiedCapability(annotCls: Context ?=> ClassSymbol):
  def apply(tp: Type, cls: ClassSymbol)(using Context): AnnotatedType =
    AnnotatedType(tp,
      Annotation(annotCls.typeRef.appliedTo(cls.typeRef), Nil, util.Spans.NoSpan))

  def unapply(tree: AnnotatedType)(using Context): Option[(Type, ClassSymbol)] = tree match
    case AnnotatedType(parent: Type, ann) if ann.hasSymbol(annotCls) =>
      ann.tree.tpe.argTypes.head.dealias.typeSymbol match
        case cls: ClassSymbol => Some((parent, cls))
        case _ => None
    case _ => None
end ClassifiedCapability

/** An extractor for `ref @onlyCapability[C]`, which is used to express
 *  the restricted capability `ref.only[C]` as a type.
 */
object OnlyCapability extends ClassifiedCapability(defn.OnlyCapabilityAnnot)

/** An extractor for `ref @exceptCapability[C]`, which is used to express
 *  the excluded capability `ref.except[C]` as a type.
 */
object ExceptCapability extends ClassifiedCapability(defn.ExceptCapabilityAnnot)

/** An extractor for all kinds of function types as well as method and poly types.
 *  It includes aliases of function types such as `=>`. TODO: Can we do without?
 *  @return  1st half: The argument types or type bounds if this is a type function
 *           2nd half: The result type
 */
object FunctionOrMethod:
  def unapply(tp: Type)(using Context): Option[(List[Type], Type)] = tp match
    case defn.FunctionOf(args, res, isContextual) => Some((args, res))
    case mt: MethodOrPoly => Some((mt.paramInfos, mt.resType))
    case defn.RefinedFunctionOf(rinfo) => unapply(rinfo)
    case _ => None

/** An extractor for a contains argument */
object ContainsImpl:
  def unapply(tree: TypeApply)(using Context): Option[(Tree, Tree)] =
    tree.fun.tpe.widen match
      case fntpe: PolyType if tree.fun.symbol == defn.Caps_containsImpl =>
        tree.args match
          case csArg :: refArg :: Nil => Some((csArg, refArg))
          case _ => None
      case _ => None

/** An extractor for a contains parameter */
object ContainsParam:
  def unapply(sym: Symbol)(using Context): Option[(TypeRef, Capability)] =
    sym.info.dealias match
      case AppliedType(tycon, (cs: TypeRef) :: arg2 :: Nil)
      if tycon.typeSymbol == defn.Caps_ContainsTrait
          && cs.typeSymbol.isAbstractOrParamType =>
        arg2.stripCapturing match // ref.type was converted to box ref.type^{ref} by boxing
          case ref: Capability => Some((cs, ref))
          case _ => None
      case _ => None

/** A class encapsulating the accumulator logic needed for `CaptureSet.ofTypeDeeply`.
 */
abstract class DeepTypeAccumulator[T](using Context) extends TypeAccumulator[T]:
  val seen = mutable.Set.empty[Symbol]

  protected def capturingCase(acc: T, parent: Type, refs: CaptureSet, boxed: Boolean): T

  protected def abstractTypeCase(acc: T, t: TypeRef, upperBound: Type): T

  def apply(acc: T, t: Type) =
    if variance < 0 then acc
    else t.dealias match
      case t @ CapturingType(parent, cs) =>
        capturingCase(acc, parent, cs, t.isBoxed)
      case t: TypeRef if t.symbol.isAbstractOrParamType && !seen.contains(t.symbol) =>
        seen += t.symbol
        abstractTypeCase(acc, t, t.info.bounds.hi)
      case AnnotatedType(parent, _) =>
        this(acc, parent)
      case t @ FunctionOrMethod(args, res) =>
        this(acc, res)
      case _ =>
        foldOver(acc, t)
end DeepTypeAccumulator

