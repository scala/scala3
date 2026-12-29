package dotty.tools
package dotc
package cc

import core.*
import Types.*, Symbols.*, Contexts.*, Decorators.*
import util.{SimpleIdentitySet, MutableIdentitySet, EqHashMap}
import util.common.alwaysTrue
import scala.collection.mutable
import CCState.*
import Periods.{NoRunId, RunId, RunWidth}
import StdNames.nme
import CaptureSet.{Refs, emptyRefs, VarState}
import Annotations.Annotation
import Flags.*
import config.Printers.capt
import annotation.constructorOnly
import ast.tpd
import tpd.*
import printing.{Printer, Showable}
import printing.Texts.Text
import reporting.{Message, trace}
import NameOps.isImpureFunction
import annotation.internal.sharable
import collection.immutable

/** Capabilities are members of capture sets. They partially overlap with types
 *  as shown in the trait hierarchy below.
 *
 *  Capability --+-- RootCapabilty -----+-- GlobalCap  --------+-- GlobalAny
 *               |                      |                      +-- GlobalFresh
 *               |                      +-- LocalCap
 *               |                      +-- ResultCap
 *               |
 *               +-- CoreCapability ----+-- ObjectCapability --+-- TermRef
 *               |                      |                      +-- ThisType
 *               |                      |                      +-- TermParamRef
 *               |                      |
 *               |                      +-- SetCapability -----+-- TypeRef
 *               |                                             +-- TypeParamRef
 *               |
 *               +-- DerivedCapability -+-- Classified
 *                                      +-- ReadOnly
 *                                      +-- Maybe
 *
 *  All CoreCapabilities are Types, or, more specifically instances of TypeProxy.
 */
object Capabilities:
  opaque type Validity = Int
  def validId(runId: RunId, iterId: Int): Validity =
    runId + (iterId << RunWidth)
  def currentId(using Context): Validity = validId(ctx.runId, ccState.iterationId)
  val invalid: Validity = validId(NoRunId, 0)

  @sharable private var nextRootId = 0

  // Per-capability caches, allocated on first use.
  private final class CapabilityCaches:
    var myCaptureSet: CaptureSet | Null = null
    var captureSetValid: Validity = invalid
    var mySingletonCaptureSet: CaptureSet.Const | Null = null
    var myDerived: List[DerivedCapability] = Nil
    var myClassifiers: Classifiers = UnknownClassifier
    var classifiersValid: Validity = invalid
    // Recursion brake for `captureSetOfInfo`
    var computingInfo: Boolean = false

  /** The base trait of all root capabilities */
  trait RootCapability extends Capability:
    val rootId = nextRootId
    nextRootId += 1
    def descr(using Context): String

  /** The base trait of all capabilities represented as types */
  trait CoreCapability extends TypeProxy, Capability:
    override def toText(printer: Printer): Text = printer.toText(this)

  trait ObjectCapability extends CoreCapability

  trait SetCapability extends CoreCapability

  trait DerivedCapability extends Capability {
    def underlying: Capability

    /** A new capability like this one but with `c` as underlying.
     *  @pre: `c` is of an acceptable type for this capabilitty class
     */
    def newLikeThis(c: Capability): DerivedCapability

    /** The same capability but with `c` as underlying.
     *  @pre: `c` is of an acceptable type for this capabilitty class
     */
    def derivedCapability(c: Capability): DerivedCapability =
      if c eq underlying then this else newLikeThis(c)
  }

  /** If `x` is a capability, its maybe capability `x?`. `x?` stands for a capability
   *  `x` that might or might not be part of a capture set. We have `{} <: {x?} <: {x}`.
   *  Maybe capabilities cannot be propagated between sets. If `a <: b` and `a`
   *  acquires `x?` then `x` is propagated to `b` as a conservative approximation.
   *
   *  Maybe capabilities should only arise for capture sets that appear in invariant
   *  position in their surrounding type. They are similar to TypeBounds types, but
   *  restricted to capture sets. For instance,
   *
   *      Array[C^{x?}]
   *
   *  should be morally equivalent to
   *
   *      Array[_ >: C^{} <: C^{x}]
   *
   *   but it has fewer issues with type inference.
   */
  case class Maybe(underlying: Capability) extends DerivedCapability:
    def newLikeThis(c: Capability) = Maybe(c)

  /** The readonly capability `x.rd`. We have {x.rd} <: {x}.
   *
   *  Read-only capabilities cannot wrap maybe capabilities.
   */
  case class ReadOnly(underlying: CoreCapability | RootCapability | Classified)
  extends DerivedCapability:
    def newLikeThis(c: Capability) = ReadOnly(c.asInstanceOf)

  /** A classified capability `x.only[O].except[E1]...except[En]`, in normal form.
   *  It stands for the parts of `x` that are classified as `only` but as none of
   *  the `except` classifiers. We have {x.only[O].except[...]} <: {x}.
   *
   *  Invariants of a normalized node (established by `restrict`/`exclude`):
   *   - `only` is `AnyClass` if there is no `.only` restriction (the identity),
   *     `NothingClass` if the capability is known empty, otherwise a classifier class.
   *   - `except` is a canonical antichain (sorted, dominator-pruned, deduplicated) of
   *     classifiers strictly below `only`. If `only` is `NothingClass`, `except` is `Nil`.
   *
   *  Classified capabilities cannot wrap maybe or read-only capabilities. We have
   *      (x?).only[O]  = (x.only[O])?
   *      (x.rd).only[O] = (x.only[O]).rd
   *  and likewise for `.except`. The case class constructor does NOT normalize;
   *  use `restrict`/`exclude` (or `mkClassified`) to build normalized nodes.
   */
  case class Classified(
      underlying: CoreCapability | RootCapability,
      only: ClassSymbol,
      except: List[ClassSymbol])
  extends DerivedCapability:
    def newLikeThis(c: Capability) = Classified(c.asInstanceOf, only, except)

  /** Build the normal form of `ref.only[only].except[rawExcept...]`:
   *   - collapse to empty (`only = NothingClass`) if `only` is empty or some exclusion
   *     covers the whole `only` subtree;
   *   - keep only exclusions strictly inside the `only` subtree (drop vacuous ones);
   *   - dominator-prune the exclusions to a maximal antichain and sort them canonically;
   *   - drop the wrapper entirely if it is the identity (`only = AnyClass`, no exclusions).
   */
  def mkClassified(ref: CoreCapability | RootCapability, only: ClassSymbol, rawExcept: List[ClassSymbol])(using Context): CoreCapability | RootCapability | Classified =
    if only == defn.NothingClass || rawExcept.exists(e => only.isSubClass(e)) then
      ref.cached(Classified(ref, defn.NothingClass, Nil))
    else
      // Exclusions covering the whole `only` subtree were collapsed above; `inside` now
      // drops any unrelated to `only`, keeping those strictly below it.
      val inside = rawExcept.filter(_.isSubClass(only)).distinct
      val maximal = inside.filter(e => !inside.exists(o => (o ne e) && e.isSubClass(o)))
      val canon = maximal.sortBy(_.fullName.toString)
      if only.isTopClassifier && canon.isEmpty then ref
      else ref.cached(Classified(ref, only, canon))

  /** A class for the global root capabilities referenced as `caps.any` and `caps.fresh`.
   *  They do not subsume other capabilities, except in arguments of `withCapAsRoot` calls.
   */
  class GlobalCap(val fullName: String) extends RootCapability:
    def descr(using Context) = s"the root capability $fullName"
    override val maybe = Maybe(this)
    override val readOnly = ReadOnly(this)
    override def restrict(cls: ClassSymbol)(using Context) = mkClassified(this, cls, Nil)
    override def exclude(cls: ClassSymbol)(using Context) = mkClassified(this, defn.AnyClass, cls :: Nil)
    override def singletonCaptureSet(using Context) = CaptureSet(SimpleIdentitySet(this))
    override def captureSetOfInfo(using Context) = singletonCaptureSet
    override def transClassifiers(using Context) = Unclassified
    private[Capabilities] override def cached[C <: DerivedCapability](newRef: C): C = newRef
    override def invalidateCaches() = ()

  /** The global root capability referenced as `caps.any` */
  @sharable // We override in GlobalCap all operations that access internal capability state
  object GlobalAny extends GlobalCap("caps.any")

  /** The global root capability referenced as `caps.fresh` */
  @sharable // We override in GlobalCap all operations that access internal capability state
  object GlobalFresh extends GlobalCap("caps.fresh")

  /** The class of local roots named "any". These do subsume other capabilties in scope.
   *  They track with hidden sets which other capabilities were subsumed.
   *  Hidden sets are inspected by separation checking.
   *  @param owner   the owner of the context in which the LocalCap was created
   *  @param origin  an indication where and why the LocalCap was created, used
   *                 for diagnostics
   *  @param atInvariantPos  the LocalCap was created for a `caps.any` at an invariant
   *                 position; such roots are not adopted into closure parameter
   *                 types, see `localCapToGlobal`
   */
  case class LocalCap(val prefix: Type)
      (val owner: Symbol, val origin: Origin, origHidden: CaptureSet.HiddenSet | Null,
       val atInvariantPos: Boolean = false)
      (using @constructorOnly ctx: Context)
  extends RootCapability:
    val hiddenSet =
      if origHidden == null then CaptureSet.HiddenSet(owner, this: @unchecked)
      else origHidden
      // fails initialization check without the @unchecked

    def derivedLocalCap(newPrefix: Type)(using Context): LocalCap =
      if newPrefix eq prefix then this
      else if newPrefix eq hiddenSet.owningCap.prefix then
        hiddenSet.owningCap
      else
        hiddenSet.derivedCaps
          .getOrElseUpdate(newPrefix, LocalCap(newPrefix)(owner, origin, hiddenSet, atInvariantPos))

    /** A map from context owners to skolem TermRefs that were created by ensurePath
     *  TypeMap's mapCapability.
     */
    var skolems: immutable.Map[Symbol, TermRef] = immutable.Map.empty

    //assert(rootId != 4, i"any $prefix, $origin, ${ctx.owner}")

    /** Is this LocalCap (definitely) classified? If that's the case, the
     *  classifier cannot be changed anymore.
     *  We need to distinguish LocalCaps that can still be classified from
     *  ones that cannot. Once a LocalCap is part of a constant capture set,
     *  it gets classified by the type that prefixes the set and that classification
     *  cannot be changed anymore. But other LocalCaps are created as members of
     *  variable sets and then their classification status is open and can be
     *  constrained further.
     */
    private[Capabilities] var isClassified = false

    override def equals(that: Any) = that match
      case that: LocalCap => this eq that
      case _ => false

    /** Is this LocalCap at the right level to be able to subsume `ref`?
     */
    def acceptsLevelOf(ref: Capability)(using Context): Boolean =
      ref.core match
        case ResultCap(_) | _: ParamRef => false
        case _ =>
          !ccConfig.useLocalCapLevels
          || CCState.collapseLocalCaps
          || ccOwner.isContainedIn(ref.levelOwner.widenOwner(skipModules = true))
          || classifier.derivesFrom(defn.Caps_Unscoped)

    /** Classify this LocalCap as `cls`, provided `isClassified` is still false.
     *  @param  freeze  Determines future `isClassified` state.
     */
    def adoptClassifier(cls: ClassSymbol, freeze: Boolean)(using Context): Unit =
      if !isClassified then
        hiddenSet.adoptClassifier(cls)
        if freeze then isClassified = true

    def ccOwnerStr(using Context): String =
      val owner = ccOwner
      if owner.name == nme.SKOLEM then i"a new instance of ${hiddenSet.owner}"
      else owner.show

    def descr(using Context) =
      val originStr = origin match
        case Origin.InDecl(sym, _) if sym.exists =>
          origin.explanation
        case _ =>
          i" created in ${hiddenSet.owner.sanitizedDescription}${origin.explanation}"
      val classifierStr =
        if !hiddenSet.classifier.isTopClassifier
        then i" classified as ${hiddenSet.classifier.name}"
        else ""
      i"a root capability$classifierStr$originStr"

  object LocalCap:
    def apply(owner: Symbol, prefix: Type, origin: Origin, atInvariantPos: Boolean)(using Context): LocalCap =
      new LocalCap(prefix)(owner, origin, null, atInvariantPos)
    def apply(owner: Symbol, prefix: Type, origin: Origin)(using Context): LocalCap =
      apply(owner, prefix, origin, atInvariantPos = false)
    def apply(owner: Symbol, origin: Origin)(using Context): LocalCap =
      apply(owner, owner.skipStrictValDef.thisType, origin)
    def apply(origin: Origin)(using Context): LocalCap =
      apply(ctx.owner, origin)
    def apply(origin: Origin, atInvariantPos: Boolean)(using Context): LocalCap =
      apply(ctx.owner, ctx.owner.skipStrictValDef.thisType, origin, atInvariantPos)

  /** A root capability associated with a function type. These are conceptually
   *  existentially quantified over the function's result type.
   *  @param  binder  The function type with which the capability is associated.
   *                  It is a MethodicType since we also have ResultCaps that are
   *                  associated with the ExprTypes of parameterless functions.
   *                  Currently we never create results over PolyTypes since a PolyType
   *                  used as a type (not a method info) is always followed by a MethodType.
   * Setup:
   *
   *  In the setup phase, `fresh` instances in the result of a dependent function type
   *  or method type such as `(x: T): C^{fresh}` are converted to `ResultCap(binder)` instances,
   *  where `binder` refers to the immediately enclosing method type.
   *
   *  If one needs to refer to an outer method type as the binder instead, one can achieve that
   *  by using a type alias. For instance:
   *
   *      type F[X^] = (x: A) => C^{X}
   *      () => F[{fresh}]
   *
   *  With explicit quantification, this would be equivalent to
   *
   *      () => \exists fresh. (x: A) => C^{fresh}
   *
   *  The trick is that the argument `fresh` is bound before the `F` alias is expanded.
   */
  case class ResultCap(binder: MethodicType) extends RootCapability:

    private var myOrigin: RootCapability = GlobalAny
    private val variants: MutableIdentitySet[ResultCap] = new MutableIdentitySet

    /** Every ResultCap capability has an origin. This is
     *   - A LocalCap capability `f`, if the current capability was created as a mirror
     *     of `f` in the ToResult map.
     *   - Another ResultCap capability `r`, if the current capability was created
     *     via a chain of `derivedResult` calls from an original ResultCap `r`
     *     (which was not created using `derivedResult`).
     *   - GlobalAny otherwise
     */
    def origin: RootCapability = myOrigin

    /** Initialize origin of this capability to a LocalCap instance (or to GlobalCap
     *  if separation checks are turned off).
     *  @pre The capability's origin was not yet set.
     */
    def setOrigin(localCapOrigin: LocalCap | GlobalCap): this.type =
      assert(myOrigin.isInstanceOf[GlobalCap])
      myOrigin = localCapOrigin
      this

    /** If the current capability was created via a chain of `derivedResult` calls
     *  from an original ResultCap `r`, that `r`. Otherwise `this`.
     */
    def primaryResultCap: ResultCap = origin match
      case origin: ResultCap => origin
      case _ => this

    def originalBinder: MethodicType = primaryResultCap.binder

    /** A ResultCap with given `binder1` derived from this capability.
     *  This is typically done as a result of a SubstBinding map.
     *  ResultCaps so created are cached, so that for every pair
     *  of a ResultCap `r` and a binder `b`, there exists at most one ResultCap
     *  instance that is derived transitively from `r` and has binder `b`.
     */
    def derivedResult(binder1: MethodicType): ResultCap =
      if binder1 eq binder then this
      else
        val primary = primaryResultCap
        primary.variants.iterator.find(_.binder eq binder1) match
          case Some(rcap) => rcap
          case None =>
            val rcap = ResultCap(binder1)
            rcap.myOrigin = primary
            primary.variants += rcap
            rcap

    def descr(using Context) =
      i"a root capability associated with the result type of $binder"
  end ResultCap

  /** A trait for references in CaptureSets. These can be NamedTypes, ThisTypes or ParamRefs,
   *  as well as three kinds of derived capabilities: `Classified` (an `.only`/`.except`
   *  projection), `ReadOnly` (`.rd`), and `Maybe` (`?`).
   *  If a reference combines several of these they come with an order:
   *  `.only` first, `.except` next, `.rd` next, `?` last.
   */
  trait Capability extends Showable:

    private var myCaches: CapabilityCaches | Null = null

    private def caches: CapabilityCaches =
      if myCaches == null then myCaches = CapabilityCaches()
      myCaches.nn

    private[Capabilities] def cached[C <: DerivedCapability](newRef: C): C =
      def recur(refs: List[DerivedCapability]): C = refs match
        case ref :: refs1 =>
          val exists = ref match
            case Classified(_, only, except) =>
              newRef match
                case Classified(_, newOnly, newExcept) => only == newOnly && except == newExcept
                case _ => false
            case _ =>
              ref.getClass == newRef.getClass
          if exists then ref.asInstanceOf[C]
          else recur(refs1)
        case Nil =>
          caches.myDerived = newRef :: caches.myDerived
          newRef
      recur(caches.myDerived)

    def maybe: Maybe = this match
      case self: Maybe => self
      case _ => cached(Maybe(this))

    def readOnly: ReadOnly | Maybe = this match
      case Maybe(ref1) => Maybe(ref1.readOnly)
      case self: ReadOnly => self
      case self: (CoreCapability | RootCapability | Classified) => cached(ReadOnly(self))

    /** The restricted version `this.only[cls]` of this capability, which stands
     *  for the parts of this capability that are classified as `cls` or a subclass.
     *  `cls == AnyClass` is the identity.
     */
    def restrict(cls: ClassSymbol)(using Context): Capability =
      if cls.isTopClassifier then this
      else this match
        case Maybe(ref1) => Maybe(ref1.restrict(cls))
        case ReadOnly(ref1) => ReadOnly(ref1.restrict(cls).asInstanceOf[CoreCapability | RootCapability | Classified])
        case Classified(ref1, only, except) => mkClassified(ref1, leastClassifier(only, cls), except)
        case self: (CoreCapability | RootCapability) => mkClassified(self, cls, Nil)

    /** The excluded version `this.except[cls]` of this capability, which stands
     *  for the parts of this capability that are not classified as `cls` or a
     *  subclass of `cls`.
     */
    def exclude(cls: ClassSymbol)(using Context): Capability = this match
      case Maybe(ref1) => Maybe(ref1.exclude(cls))
      case ReadOnly(ref1) => ReadOnly(ref1.exclude(cls).asInstanceOf[CoreCapability | RootCapability | Classified])
      case Classified(ref1, only, except) => mkClassified(ref1, only, except :+ cls)
      case self: (CoreCapability | RootCapability) => mkClassified(self, defn.AnyClass, cls :: Nil)

    /** The parts of this capability that are covered by `that`, a projection
     *  `b.only[O].except[E1, ..., En]`: `this.only[O].except[E1, ..., En]`.
     */
    final def partUnder(that: Classified)(using Context): Capability =
      that.except.foldLeft(restrict(that.only))(_.exclude(_))

    /** The parts of this capability that are not covered by `that`, a projection
     *  `b.only[O].except[E1, ..., En]`. Since
     *
     *      A \ (O \ (E1 | ... | En))  =  (A \ O) | (A & E1) | ... | (A & En)
     *
     *  these are `this.except[O]` and each `this.only[Ei]`, minus the empty ones.
     *  Classifiers form a tree, so the pieces are disjoint.
     */
    final def remainderAfter(that: Classified)(using Context): List[Capability] =
      (exclude(that.only) :: that.except.map(restrict(_))).filterNot(_.isEmptyProjection)

    /** Is this a projection that normalized to empty, possibly under `.rd` or `?`? */
    final def isEmptyProjection(using Context): Boolean = stripMaybe.stripReadOnly match
      case Classified(_, only, _) => only == defn.NothingClass
      case _ => false

    /** Does the projection of this capability, possibly under `.rd` or `?`, by itself
     *  remove every part classified as `cls`? The same as `restrict(cls).isEmptyProjection`,
     *  without building the restricted capability. Like `isEmptyProjection`, this does not
     *  look at the classifiers of the underlying capability.
     */
    final def isProjectionDisjointFrom(cls: ClassSymbol)(using Context): Boolean =
      stripMaybe.stripReadOnly match
        case Classified(_, only, except) =>
          val least = leastClassifier(only, cls)
          least == defn.NothingClass || except.exists(e => least.isSubClass(e))
        case _ => cls == defn.NothingClass

    /** Is this a maybe reference of the form `x?`? */
    final def isMaybe(using Context): Boolean = this ne stripMaybe

    /** Is this a read-only reference of the form `x.rd` or `x.rd?` or a
     *  capture set variable with only read-ony references in its upper bound?
     */
    final def isReadOnly(using Context): Boolean = this match
      case tp: SetCapability => tp.captureSetOfInfo.isReadOnly
      case _ => this ne stripReadOnly

    /** The classifier, either given in an explicit `.only` or assumed for a
     *  LocalCap. AnyRef for unclassified LocalCaps. Otherwise NoSymbol if no
     *  classifier is given.
     */
    final def classifier(using Context): Symbol = this match
      case Classified(ref1, only, _) => if only.isTopClassifier then ref1.classifier else only
      case ReadOnly(ref1) => ref1.classifier
      case Maybe(ref1) => ref1.classifier
      case self: LocalCap => self.hiddenSet.classifier
      case self: ResultCap => self.origin.classifier
      case _ => NoSymbol

    final def stripMaybe(using Context): Capability = this match
      case Maybe(ref1) => ref1
      case _ => this

    final def stripReadOnly(using Context): Capability = this match
      case ReadOnly(ref1) => ref1
      case Maybe(ref1) => ref1.stripReadOnly.maybe
      case _ => this

    /** Drop restrictions with class `cls` or a superclass of `cls`,
     *  keeping exclusions in place.
     */
    final def stripRestricted(cls: ClassSymbol)(using Context): Capability = this match
      case Classified(ref1, only, except) =>
        if !only.isTopClassifier && cls.isSubClass(only) then mkClassified(ref1, defn.AnyClass, except)
        else this
      case ReadOnly(ref1) => ref1.stripRestricted(cls).readOnly
      case Maybe(ref1) => ref1.stripRestricted(cls).maybe
      case _ => this

    final def stripRestricted(using Context): Capability =
      stripRestricted(defn.NothingClass)

    /** Drop exclusions with classes that are subclasses of `cls`,
     *  keeping restrictions in place.
     */
    final def stripExcluded(cls: ClassSymbol)(using Context): Capability = this match
      case Classified(ref1, only, except) =>
        val kept = except.filterNot(e => e.isSubClass(cls))
        if kept.length == except.length then this else mkClassified(ref1, only, kept)
      case ReadOnly(ref1) => ref1.stripExcluded(cls).readOnly
      case Maybe(ref1) => ref1.stripExcluded(cls).maybe
      case _ => this

    final def stripExcluded(using Context): Capability =
      stripExcluded(defn.AnyClass)

    /** Is this reference a root capability or a derived version of one?
     *  These capabilities have themselves as their captureSetOfInfo.
     */
    final def isTerminalCapability(using Context): Boolean =
      core.isInstanceOf[RootCapability]

    /** Is the reference tracked? This is true if it can be tracked and the capture
     *  set of the underlying type is not always empty. Also excluded are references
     *  that come from source files that were not capture checked and that have
     *  `Fluid` capture sets.
     */
    final def isTracked(using Context): Boolean = this.core match
      case _: RootCapability => true
      case tp: CoreCapability =>
        tp.isTrackableRef
        && {
          val cs = captureSetOfInfo
          !cs.isAlwaysEmpty && cs != CaptureSet.Fluid
        }

    /** An exclusive capability is a capability that derives
     *  indirectly from a maximal capability without going through
     *  a read-only capability or a capability classified as SharedCapability first.
     *  @param required  if true, exclusivity can be obtained by setting the mutability
     *                   status of some capture set variable from Ignored to Writer.
     */
    final def isExclusive(required: Boolean = false)(using Context): Boolean =
      !isReadOnly
      && !classifier.derivesFrom(defn.Caps_SharedCapability)
      && (isTerminalCapability || captureSetOfInfo.isExclusive(required))

    /** Similar to isExlusive, but also includes capabilties with capture
     *  set variables in their info whose status is still open.
     */
    final def maybeExclusive(using Context): Boolean =
      !isReadOnly && (isTerminalCapability || captureSetOfInfo.maybeExclusive)

    final def isWellformed(using Context): Boolean = this match
      case self: CoreCapability => self.isTrackableRef
      case _ => true

    /** Under separation checking: Is this a mutable var owned by a term that is
     *  not annotated with @untrackedCaptures? Such mutable variables need to be
     *  tracked as capabilities. Since mutable variables are not trackable, we do
     *  this by adding a varMirror symbol to such variables which represents the capability.
     */
    final def isLocalMutable(using Context): Boolean = this match
      case tp @ TermRef(NoPrefix, _) =>
        ccConfig.strictMutability
        && tp.symbol.isMutableVar
        && !tp.symbol.hasAnnotation(defn.UntrackedCapturesAnnot)
      case _ => false

    /** The non-derived capability underlying this capability */
    final def core: CoreCapability | RootCapability = this match
      case self: (CoreCapability | RootCapability) => self
      case self: DerivedCapability => self.underlying.core

    /** The type underlying this capability, NoType for root capabilities */
    final def coreType: CoreCapability | NoType.type = core match
      case c: CoreCapability => c
      case _ => NoType

    /** The first element of this path type, skipping selections
     *  and qualifiers. Note that class parameter references are of
     *  the form this.C but their pathroot is still this.C, not this.
     */
    final def pathRoot(using Context): Capability = this match
      case LocalCap(pre: Capability) => pre.pathRoot
      case _: RootCapability => this
      case self: DerivedCapability => self.underlying.pathRoot
      case self: CoreCapability => self.dealias match
        case tp1: (TermRef | TypeRef) => // can't use NamedType here since it is not a capability
          if tp1.symbol.maybeOwner.isClass && !tp1.symbol.is(TypeParam) then
            tp1.prefix match
              case pre: ObjectCapability if pre.refersToPackage => tp1
              case pre: Capability => pre.pathRoot
              case _ => tp1
          else tp1
        case tp1: CoreCapability => tp1
        case _ => self

    /** The logical owner of the root of this class:
    *   - If this path starts with `C.this`, the class `C`.
    *   - If it starts with a reference `r`, `r`'s owner.
    *   - If it starts with caps.any, the `scala.caps` package class.
    *   - If it starts with a LocalCap instance, its owner.
    *   - If it starts with a ParamRef or a ResultCap, NoSymbol.
    */
    final def pathOwner(using Context): Symbol = pathRoot match
      case tp1: ThisType => tp1.cls
      case tp1: TermRef if tp1.symbol.is(Module) => tp1.symbol.moduleClass
      case tp1: NamedType => tp1.symbol.owner
      case _: GlobalCap => defn.CapsModule.moduleClass
      case tp1: LocalCap => tp1.ccOwner
      case _ => NoSymbol

    final def paramPathRoot(using Context): Type = core match
      case tp1: NamedType =>
        tp1.prefix match
          case _: ThisType | NoPrefix =>
            if tp1.symbol.is(Param) || tp1.symbol.is(ParamAccessor) then tp1
            else NoType
          case prefix: CoreCapability => prefix.paramPathRoot
          case _ => NoType
      case tp1: ParamRef => tp1
      case _ => NoType

    final def isParamPath(using Context): Boolean = paramPathRoot.exists

    /** Compute ccOwner or (part of level owner).
     *  @param mapUnscoped  if true, return the enclosing toplevel class for LocalCaps
     *                      classified as Unscoped that don't have a prefix
     */
    private def computeOwner(mapUnscoped: Boolean)(using Context): Symbol = this match
      case self: ThisType => self.cls
      case TermRef(prefix: Capability, _) => prefix.computeOwner(mapUnscoped)
      case self: NamedType => self.symbol
      case self: DerivedCapability => self.underlying.computeOwner(mapUnscoped)
      case self: LocalCap =>
        val setOwner = self.hiddenSet.owner
        self.prefix match
          case prefix: ThisType if setOwner.isTerm && setOwner.owner == prefix.cls =>
            setOwner
          case prefix: Capability => prefix.computeOwner(mapUnscoped)
          case NoPrefix if mapUnscoped && classifier.derivesFrom(defn.Caps_Unscoped) =>
            ctx.owner.topLevelClass
              .orElse: // fallback needed if ctx.owner is a toplevel module val
                assert(ctx.owner.is(ModuleVal))
                ctx.owner
          case _ => setOwner
      case _ /* : GlobalCap | ResultCap | ParamRef */ => NoSymbol

    final def ccOwner(using Context): Symbol = computeOwner(mapUnscoped = false)

    /** The symbol that represents the level closest-enclosing ccOwner.
     *  Symbols representing levels are
     *   - class symbols
     *   - method symbols, but not accessors or constructors
     *  For Unscoped LocalCaps the level owner is the top-level class.
     */
    final def levelOwner(using Context): Symbol =
      computeOwner(mapUnscoped = true).widenOwner(skipModules = false)

    final def visibility(using Context): Symbol =
      val vis = computeOwner(mapUnscoped = true)
      this match
        case self: LocalCap => vis.widenOwner(skipModules = false)
        case _ => if vis.is(Param) then vis.owner else vis

    /** Tests whether the capability derives from capability class `cls`. */
    def derivesFromCapTrait(cls: ClassSymbol)(using Context): Boolean = this match
      case self: DerivedCapability => self.underlying.derivesFromCapTrait(cls)
      case self: CoreCapability => self.superType.derivesFromCapTrait(cls)
      case _ => false

    /** The capture set consisting of exactly this reference */
    def singletonCaptureSet(using Context): CaptureSet.Const =
      initialize(caches.mySingletonCaptureSet, caches.mySingletonCaptureSet = _, CaptureSet(this))

    /** The capture set of the type underlying this reference */
    def captureSetOfInfo(using Context): CaptureSet =
      if caches.captureSetValid == currentId then caches.myCaptureSet.nn
      else if caches.computingInfo then CaptureSet.empty
      else
        caches.computingInfo = true
        val computed =
          try CaptureSet.ofInfo(this)
          finally caches.computingInfo = false
        def isProvisional = this.core match
          case core: TypeProxy => !core.underlying.exists || core.underlying.isProvisional
          case _ => false
        if !ccConfig.cacheCaptureSetOfInfo
            || !isCaptureChecking
            || ctx.mode.is(Mode.IgnoreCaptures)
            || isProvisional
        then
          caches.myCaptureSet = null
        else
          caches.myCaptureSet = computed
          caches.captureSetValid = currentId
        computed

    /** The elements hidden by this capability, if this is a LocalCap
     *  or a derived version of one. Read-only status and restrictions
     *  are transferred from the capability to its hidden set.
     */
    def hiddenSet(using Context): Refs = computeHiddenSet(identity)

    /** Compute result based on hidden set of this capability.
     *  Restrictions and read-only status transfer from the capability to its
     *  hidden set.
     *  @param  f   a function that gets applied to all detected hidden sets
     */
    def computeHiddenSet(f: Refs => Refs)(using Context): Refs = this match
      case self: LocalCap => f(self.hiddenSet.elems)
      case self @ Classified(elem1, _, _) =>
        elem1.computeHiddenSet(f).map(_.partUnder(self))
      case ReadOnly(elem1) => elem1.computeHiddenSet(f).map(_.readOnly)
      case _ => emptyRefs

    /** A sound upper bound of the classifier classes all parts of this capability
     *  derive from (following `captureSetOfInfo`). One of, per the `Classifiers` enum:
     *  `ClassifiedAs(cs)` (each part derives from some class in `cs`), `Unclassified`
     *  (a part has no known classifier), `UnknownClassifier` (an unsolved capture-set var).
     *  A projection `x.only[O].except[E..]` meets `O` with the classifiers of `x`.
     *  Exclusions count only where they remove a whole classifier of `x`.
     */
    def transClassifiers(using Context): Classifiers =
      def toClassifiers(cls: ClassSymbol): Classifiers =
        if cls.isTopClassifier then Unclassified
        else ClassifiedAs(cls :: Nil)
      this match
        case self: LocalCap =>
          toClassifiers(self.hiddenSet.classifier) // not cached: narrowed until classified
        case self: RootCapability =>
          Unclassified
        case Classified(_, only, _) if only == defn.NothingClass =>
          ClassifiedAs(Nil)
        case Classified(ref1, only, _) =>
          ref1.transClassifiers match
            case ClassifiedAs(cs) =>
              ClassifiedAs(cs.filterNot(isProjectionDisjointFrom(_)).map(leastClassifier(only, _)))
            case refClassifiers if only.isTopClassifier => refClassifiers
            case _ => ClassifiedAs(only :: Nil)
        case ReadOnly(ref1) =>
          ref1.transClassifiers
        case Maybe(ref1) =>
          ref1.transClassifiers
        case self: CoreCapability =>
          if caches.classifiersValid != currentId then
            caches.myClassifiers =
              if self.derivesFromCapability then toClassifiers(self.inheritedClassifier)
              else if caches.computingInfo || isCaptureSetup then
                // We are inside the computation of `captureSetOfInfo`, which reports the
                // empty set in that case, or in Setup, where infos are not transformed yet.
                // An empty set must not be taken as having no parts then.
                UnknownClassifier
              else captureSetOfInfo.transClassifiers
            // Setup sees infos before they are transformed, so cache only after it
            if caches.myClassifiers != UnknownClassifier && isCaptureChecking then
              caches.classifiersValid = currentId
          caches.myClassifiers
    end transClassifiers

    /** May this capability be admitted into a capture set classified as `cls`? The
     *  classifier gate for adding an element to a classified variable. Permissive:
     *  roots fit anywhere, a `.only[O]` fits if `O <: cls` or if its known classifiers do.
     */
    def tryClassifyAs(cls: ClassSymbol)(using Context): Boolean =
      cls.isTopClassifier
      || this.match
        case self: LocalCap =>
          if self.isClassified then self.hiddenSet.classifier.derivesFrom(cls)
          else self.hiddenSet.tryClassifyAs(cls)
        case self: RootCapability =>
          true
        case Classified(ref1, only, _) =>
          // Unlike `ref1.tryClassifyAs`, `isKnownClassifiedAs` does not narrow classifiers of
          // variables, which would constrain parts of `ref1` that the projection removes.
          only.isSubClass(cls) || isKnownClassifiedAs(cls)
          || only.isTopClassifier && ref1.tryClassifyAs(cls)
        case ReadOnly(ref1) =>
          ref1.tryClassifyAs(cls)
        case Maybe(ref1) =>
          ref1.tryClassifyAs(cls)
        case self: CoreCapability =>
          if self.derivesFromCapability then self.derivesFrom(cls)
          else captureSetOfInfo.tryClassifyAs(cls)

    /** Is every part of this capability provably classified as `cls` or a subclass? */
    // Ignores exclusions that remove only part of a classifier: sound but loose.
    // `CaptureSet.accountsFor` handles these by splitting across projections.
    def isKnownClassifiedAs(cls: ClassSymbol)(using Context): Boolean =
      transClassifiers match
        case ClassifiedAs(cs) => cs.forall(_.isSubClass(cls))
        case _ => false

    /** Is this capability provably free of any parts classified under `cls`?
     *  True if all its classifiers are on branches unrelated to `cls`, or an exclusion
     *  already removed the `cls` subtree. Unlike `transClassifiers`, this looks at
     *  exclusions everywhere along `captureSetOfInfo`.
     */
    def isKnownDisjointFrom(cls: ClassSymbol)(using Context): Boolean =
      this match
        case self: LocalCap =>
          if self.isClassified then leastClassifier(self.hiddenSet.classifier, cls) == defn.NothingClass
          else self.hiddenSet.isKnownDisjointFrom(cls)
        case self: RootCapability =>
          false
        case Classified(ref1, _, _) =>
          isProjectionDisjointFrom(cls) || ref1.isKnownDisjointFrom(cls)
        case ReadOnly(ref1) =>
          ref1.isKnownDisjointFrom(cls)
        case Maybe(ref1) =>
          ref1.isKnownDisjointFrom(cls)
        case self: CoreCapability =>
          leastClassifier(self.inheritedClassifier, cls) == defn.NothingClass
          || captureSetOfInfo.isKnownDisjointFrom(cls)

    /** Is this capability provably the empty capture set? */
    def isKnownEmpty(using Context): Boolean = this match
      case Classified(ref1, _, _) =>
        // empty if the projection removes every classifier of the underlying capability
        transClassifiers == ClassifiedAs(Nil) || ref1.isKnownEmpty
      case ReadOnly(ref1) => ref1.isKnownEmpty
      case Maybe(ref1) => ref1.isKnownEmpty
      case _: RootCapability => false
      case _: ObjectCapability if ccState.isSepCheck =>
        captureSetOfInfo.dropEmpties().elems.isEmpty
      case _ => false

    def invalidateCaches() =
      caches.captureSetValid = invalid
      caches.classifiersValid = invalid

    /**  x subsumes x
     *   x =:= y       ==>  x subsumes y
     *   x subsumes y  ==>  x subsumes y.f
     *   x subsumes y  ==>  x subsumes y?
     *   x subsumes y  ==>  x? subsumes y?
     *   x subsumes y  ==>  x subsumes y.rd
     *   x subsumes y, y classified as O, y disjoint from each Ei  ==>  x.only[O].except[Ei..] subsumes y
     *   x subsumes y  ==>  x subsumes y.only[O].except[Ei..]
     *   x: x1.type /\ x1 subsumes y  ==>  x subsumes y
     *   X = CapSet^cx, exists rx in cx, rx subsumes y     ==>  X subsumes y
     *   Y = CapSet^cy, forall ry in cy, x subsumes ry     ==>  x subsumes Y
     *   X: CapSet^c1...CapSet^c2, (CapSet^c1) subsumes y  ==>  X subsumes y
     *   Y: CapSet^c1...CapSet^c2, x subsumes (CapSet^c2)  ==>  x subsumes Y
     *   Contains[X, y]  ==>  X subsumes y
     */
    final def subsumes(y: Capability)(using ctx: Context)(using vs: VarState = VarState.Separate): Boolean =

      /** Are `x` and `y` capabilities such that x subsumes y? */
      def subsumingRefs(x: Type | Capability, y: Type | Capability): Boolean = x match
        case x: Capability => y match
          case y: Capability => x.subsumes(y)
          case _ => false
        case _ => false

      /** Perform `test` on all object capabilities in `info` */
      def viaInfo(info: Type)(test: Type => Boolean): Boolean = info.dealias match
        case info: ObjectCapability => test(info)
        case CapturingType(parent, _) => viaInfo(parent)(test)
        case info: AndType => viaInfo(info.tp1)(test) || viaInfo(info.tp2)(test)
        case info: OrType => viaInfo(info.tp1)(test) && viaInfo(info.tp2)(test)
        case _ => false

      printOnAssertionError(i"error while subsumes $this >> $y"):
        (this eq y)
      || maxSubsumes(y, canAddHidden = !vs.isOpen)
          // if vs is open, we should add new elements to the set containing `this`
          // instead of adding them to the hidden set of of `this`.
      || y.match
        case y: TermRef =>
            y.prefix.match
              case ypre: Capability =>
                this.subsumes(ypre)
                || this.match
                    case x @ TermRef(xpre: Capability, _) if x.symbol == y.symbol =>
                      // To show `{x.f} <:< {y.f}`, it is important to prove `x` and `y`
                      // are equvalent, which means `x =:= y` in terms of subtyping,
                      // not just `{x} =:= {y}` in terms of subcapturing.
                      // It is possible to construct two singleton types `x` and `y`,
                      // which subsume each other, but are not equal references.
                      // See `tests/neg-custom-args/captures/path-prefix.scala` for example.
                      withMode(Mode.IgnoreCaptures):
                        TypeComparer.isSameRef(xpre, ypre)
                    case _ =>
                      false
              case _ => false
          || viaInfo(y.info)(subsumingRefs(this, _))
        case Maybe(y1) => this.stripMaybe.subsumes(y1)
        case ReadOnly(y1) => this.stripReadOnly.subsumes(y1)
        case Classified(y1, only, except) =>
          except.foldLeft(this)((c, e) => c.stripExcluded(e)).stripRestricted(only).subsumes(y1)
        case y: TypeRef if y.derivesFromCapSet =>
          // The upper and lower bounds don't have to be in the form of `CapSet^{...}`.
          // They can be other capture set variables, which are bounded by `CapSet`,
          // like `def test[X^, Y^, Z >: X <: Y]`.
          y.info match
            case TypeBounds(_, hi @ CapturingType(parent, refs)) =>
              refs.elems.forall(this.subsumes)
            case TypeBounds(_, hi: Capability) =>
              this.subsumes(hi)
            case _ =>
              y.captureSetOfInfo.elems.forall(this.subsumes)
        case y: ThisType if y.cls.is(Module) =>
          this.subsumes(y.cls.sourceModule.termRef)
        case _ => false
      || this.match
          case Classified(x1, only, except) =>
            (only.isTopClassifier || y.isKnownClassifiedAs(only))
            && except.forall(e => y.isKnownDisjointFrom(e))
            && x1.subsumes(y)
          case x: TermRef => viaInfo(x.info)(subsumingRefs(_, y))
          case x: TypeRef if assumedContainsOf(x).contains(y) => true
          case x: TypeRef if x.derivesFromCapSet =>
            x.info match
              case TypeBounds(CapturingType(_, lorefs), _) =>
                lorefs.elems.exists(_.subsumes(y))
              case TypeBounds(lo: Capability, _) =>
                lo.subsumes(y)
              case _ =>
                x.captureSetOfInfo.elems.exists(_.subsumes(y))
          case x: ThisType if x.cls.is(Module) =>
            x.cls.sourceModule.termRef.subsumes(y)
          case _ => false
    end subsumes

    /** This is a maximal capability that subsumes `y` in given context and VarState.
     *  @param canAddHidden  If true we allow maximal capabilities to subsume all other capabilities.
     *                       We add those capabilities to the hidden set if this is a LocalCap instance.
     *                       If false we only accept `y` elements that are already in the
     *                       hidden set of this LocalCap instance. The idea is that in a VarState that
     *                       accepts additions we first run `maxSubsumes` with `canAddHidden = false`
     *                       so that new variables get added to the sets. If that fails, we run
     *                       the test again with canAddHidden = true as a last effort before we
     *                       fail a comparison.
     */
    def maxSubsumes(y: Capability, canAddHidden: Boolean)(using ctx: Context)(using vs: VarState = VarState.Separate): Boolean =
      (this eq y)
      || this.match
        case x: LocalCap =>
          def classifierOK =
            if y.tryClassifyAs(x.hiddenSet.classifier) then true
            else
              capt.println(i"$y cannot be classified as $x")
              false

          def prefixAllowsAddHidden: Boolean =
            CCState.collapseLocalCaps || x.prefix.match
              case NoPrefix => true
              case pre: ThisType => x.ccOwner.isContainedIn(pre.cls)
              case pre =>
                capt.println(i"LocalCap not open $x, ${x.rootId}, $pre, ${x.ccOwner.skipStrictValDef.thisType}")
                false

          vs.ifNotSeen(this)(x.hiddenSet.elems.exists(_.subsumes(y)))
          || x.coversLocalCap(y)
          || x.acceptsLevelOf(y)
              && classifierOK
              && canAddHidden
              && prefixAllowsAddHidden
              && vs.addHidden(x.hiddenSet, y)
        case x: ResultCap =>
          y match
            case y: ResultCap => vs.unify(x, y)
            case _ => y.derivesFromCapTrait(defn.Caps_SharedCapability)
        case _: GlobalCap =>
          def globalCapSubsumes =
            canAddHidden && vs != VarState.HardSeparate && CCState.globalCapIsRoot
          y.core match
            case _: GlobalCap => this eq y
            case _: ResultCap => false
            case _: LocalCap if CCState.collapseLocalCaps || globalCapSubsumes => true
            case _ => globalCapSubsumes
              // also had: || y.derivesFromCapTrait(defn.Caps_SharedCapability)
              // but this fails i25863a.scala, i.e compiles without errors where there should be
        case Classified(x1, only, except) =>
          (only.isTopClassifier || y.isKnownClassifiedAs(only))
          && except.forall(e => y.isKnownDisjointFrom(e))
          && x1.maxSubsumes(y, canAddHidden)
        case _ =>
          y match
            case ReadOnly(y1) => this.stripReadOnly.maxSubsumes(y1, canAddHidden)
            case Classified(y1, only, except) =>
              except.foldLeft(this)((c, e) => c.stripExcluded(e)).stripRestricted(only).maxSubsumes(y1, canAddHidden)
            case _ => false

    /** `x covers y` if we should retain `y` when computing the overlap of
     *  two footprints which have `x` respectively `y` as elements.
     *  We assume that .rd have already been stripped on both sides.
     *  We have:
     *
     *   x covers x
     *   x covers y  ==>  x covers y.f
     *   x covers y  ==>  x* covers y*, x? covers y?
     *   x covers y  ==>  <any hiding x> covers y
     *   x covers y  ==>  x.only[C] covers y, x covers y.only[C]
     *   x covers y  ==>  x.except[C] covers y, x covers y.except[C]
     *
     *   TODO what other clauses from subsumes do we need to port here?
     *   The last two clauses are a conservative over-approximation: basically, we can't achieve
     *   separation by having different classifiers for now. It would be good to
     *   have a test that would expect such separation, then we can try to refine
     *   the clause to make the test pass.
     */
    final def covers(y: Capability)(using Context): Boolean =
      val seen: util.EqHashSet[LocalCap] = new util.EqHashSet

      def recur(x: Capability, y: Capability): Boolean =
        (x eq y)
        || y.match
            case y @ TermRef(ypre: Capability, _) =>
              recur(x, ypre)
            case Maybe(y1) =>
              x match
                case Maybe(x1) => recur(x1, y1)
                case _ => false
            case Classified(y1, _, _) =>
              recur(x, y1)
            case _ =>
              false
        || x.match
            case x: LocalCap =>
              if x.coversLocalCap(y) then true
              else if !seen.contains(x) then
                seen.add(x)
                x.hiddenSet.exists(recur(_, y))
              else false
            case Classified(x1, _, _) => recur(x1, y)
            case _ => false

      recur(this, y)
    end covers

    /** `x eq y` or `x` is a LocalCap, `y` is a LocalCap with prefix
     *  `p`, and there is a prefix of `p` that contains `x` in its
     *  capture set.
     */
    final def coversLocalCap(y: Capability)(using Context): Boolean =
      (this eq y) || this.match
        case x: LocalCap => y match
          case y: LocalCap =>
            x.origin match
              case Origin.InDecl(sym, _) =>
                def occursInPrefix(pre: Type): Boolean = pre match
                  case pre @ TermRef(pre1, _) =>
                    pre.symbol == sym
                    && pre.info.captureSet.elems.contains(x)
                    || occursInPrefix(pre1)
                  case _ => false
                occursInPrefix(y.prefix)
              case _ => false
          case _ => false
        case _ => false

    def assumedContainsOf(x: TypeRef)(using Context): SimpleIdentitySet[Capability] =
      CaptureSet.assumedContains.getOrElse(x, SimpleIdentitySet.empty)

    /** The type representing this capability.
     *  Note this method does not distinguish different `RootCapability` instances,
     *  and should only be used for printing or phases not related to CC.
     */
    def toType(using Context): Type = this match
      case GlobalFresh => defn.Caps_fresh.termRef
      case c: RootCapability => defn.Caps_any.termRef
      case c: CoreCapability => c
      case c: DerivedCapability =>
        val c1 = c.underlying.toType
        c match
          case _: ReadOnly => ReadOnlyCapability(c1)
          case Classified(_, only, except) =>
            val t0 = if only.isTopClassifier then c1 else OnlyCapability(c1, only)
            except.foldLeft(t0)((t, e) => ExceptCapability(t, e))
          case _: Maybe => MaybeCapability(c1)
          case _ => c1

    def showAsCapability(using Context) =
      i"${ctx.printer.toTextCapability(this).show}"

    def toText(printer: Printer): Text = printer.toTextCapability(this)
  end Capability

  /** Result type of `transClassifiers`. Interprete as follows:
   *    UnknownClassifier: No list could be computed since some capture sets
   *                       are still unsolved variables
   *    Unclassified     : No set exists since some parts of tcs are not classified
   *    ClassifiedAs(clss: All parts of tcss are classified with classes in clss
   */
  enum Classifiers derives CanEqual:
    case UnknownClassifier
    case Unclassified
    case ClassifiedAs(clss: List[ClassSymbol])

  export Classifiers.{UnknownClassifier, Unclassified, ClassifiedAs}

  /** The least classifier between `cls1` and `cls2`, which are either
   *  AnyClass, NothingClass, or a class directly extending caps.Classifier.
   *  @return if one of cls1, cls2 is a subclass of the other, the subclass
   *          otherwise NothingClass (which is a subclass of all classes)
   */
  def leastClassifier(cls1: ClassSymbol, cls2: ClassSymbol)(using Context): ClassSymbol =
    if cls1.isSubClass(cls2) then cls1
    else if cls2.isSubClass(cls1) then cls2
    else defn.NothingClass

  /** The least of the classifiers `clss` inherited by a class or type, or `AnyClass` if
   *  there is none or two of them are unrelated, as in `Control & IO` or in a class not
   *  checked by Setup.checkClassifiedInheritance. `leastClassifier` would give
   *  `NothingClass`, which would make such instances count as empty.
   */
  def leastInheritedClassifier(clss: List[ClassSymbol])(using Context): ClassSymbol =
    val least = clss.foldLeft(defn.AnyClass)(leastClassifier)
    if least == defn.NothingClass then defn.AnyClass else least

  /** The least classifier that both `cls1` and `cls2` extend, or `AnyClass`,
   *  if `cls1` and `cls2` don't have a common ancestor classifier. It is
   *  assumed that each of `cls1` and `cls2` is either a classifier class or
   *  is equal to AnyClass.
   */
  def greatestClassifier(cls1: ClassSymbol, cls2: ClassSymbol)(using Context): ClassSymbol =
    if cls1.isSubClass(cls2) then cls2
    else if cls2.isSubClass(cls1) then cls1
    else
      cls1.classDenot.baseClasses
        .find: bc1 =>
          bc1.isClassifiedCapabilityClass && cls2.isSubClass(bc1)
        .getOrElse(defn.AnyClass)

  /** The smallest list D of class symbols in cs1 and cs2 such that
   *  every class symbol in cs1 and cs2 is a subclass of a class symbol in D
   */
  def dominators(cs1: List[ClassSymbol], cs2: List[ClassSymbol])(using Context): List[ClassSymbol] =
    // Drop classes that subclass classes of the other set
    // @param proper  If true, only drop proper subclasses of a class of the other set
    def filterSub(cs1: List[ClassSymbol], cs2: List[ClassSymbol], proper: Boolean) =
      cs1.filter: cls1 =>
        !cs2.exists: cls2 =>
          cls1.isSubClass(cls2) && (!proper || cls1 != cls2)
    filterSub(cs1, cs2, proper = true) ++ filterSub(cs2, cs1, proper = false)

  def joinClassifiers(cs1: Classifiers, cs2: Classifiers)(using Context): Classifiers =
    (cs1, cs2) match
      case (Unclassified, _) | (_, Unclassified) =>
        Unclassified
      case (UnknownClassifier, _) | (_, UnknownClassifier) =>
        UnknownClassifier
      case (ClassifiedAs(cs1), ClassifiedAs(cs2)) =>
        ClassifiedAs(dominators(cs1, cs2))

  /** The place of - and cause for - creating a LocalCap capability. Used for
   *  error diagnostics
   */
  enum Origin derives CanEqual:
    case InDecl(sym: Symbol, fields: List[Symbol] = Nil)
    case TypeArg(tp: Type)
    case UnsafeAssumePure
    case Formal(pref: ParamRef, meth: Symbol)
    case ResultInstance(result: ResultCap, methType: Type, tree: Tree = EmptyTree)
    case UnapplyInstance(info: MethodType)
    case LocalInstance(restpe: Type)
    case NewInstance(tp: Type, fields: List[Symbol])
    case LambdaExpected(respt: Type)
    case LambdaActual(restp: Type)
    case OverriddenType(member: Symbol)
    case DeepCS(ref: TypeRef)
    case Parameter(param: Symbol)
    case Unknown

    def contributingFields: List[Symbol] = this match
      case InDecl(sym, fields) => fields
      case NewInstance(tp, fields) => fields
      case _ => Nil

    private def contributingStr(using Context): String =
      contributingFields match
        case Nil => ""
        case field :: Nil => s" with contributing field $field"
        case fields => s" with contributing fields ${fields.map(_.show).mkString(", ")}"

    def explanation(using Context): String = this match
      case InDecl(sym, fields) =>
        if sym.is(Method) then i" in the result type of $sym$contributingStr"
        else if sym.isAbstractOrParamType then i" in the bound of $sym"
        else if sym.exists then i" in the type of $sym$contributingStr"
        else ""
      case TypeArg(tp: Type) =>
        i" of type argument $tp"
      case UnsafeAssumePure =>
        " when instantiating argument of unsafeAssumePure"
      case Formal(pref, meth) =>
        if meth.exists
        then i" when checking argument to parameter ${pref.paramName} of $meth"
        else ""
      case ResultInstance(rc, mt, tree) =>
        def methDescr(tree: Tree): String = tree match
          case app: GenericApply =>
            methDescr(app.fun)
          case Select(qual, nme.apply) if defn.isFunctionType(qual.tpe.widen.stripCapturing) =>
            i"function ${methDescr(qual)}"
          case _ if tree.symbol.exists =>
            i"${tree.symbol}'s type "
          case _ =>
            ""
        i" when instantiating ${methDescr(tree)}$mt"
      case UnapplyInstance(info) =>
        i" when instantiating argument of unapply with type $info"
      case LocalInstance(restpe) =>
        i" when instantiating expected result type $restpe of function literal"
      case NewInstance(tp, fields) =>
        if tp.typeSymbol.is(Module) then contributingStr
        else i" when constructing instance $tp$contributingStr"
      case LambdaExpected(respt) =>
        i" when instantiating expected result type $respt of lambda"
      case LambdaActual(restp: Type) =>
        i" when instantiating result type $restp of lambda"
      case OverriddenType(member: Symbol) =>
        i" when instantiating upper bound of member overridden by $member"
      case DeepCS(ref: TypeRef) =>
        i" when computing deep capture set of $ref"
      case Parameter(param) =>
        i" of parameter $param of ${param.owner}"
      case Unknown =>
        ""
  end Origin

  // ---------- Maps between different kinds of root capabilities -----------------

  /** Map each occurrence of `caps.any` to a different LocalCap instance
   *  Exception: Capture set references like an `X` with `type X^ = {caps.any}`
   *  are kept as they are. The `caps.any` in the alias is freshened once when
   *  the alias definition itself is set up, so all uses of `X` refer to that
   *  same instance. Following the alias in `mapCapability` instead would map
   *  `X` to a capture set, which cannot be an element of a mapped set (i26180).
   */
  class GlobalCapToLocal(origin: Origin)(using Context) extends BiTypeMap, FollowAliasesMap:
    thisMap =>

    /** Should the inverse map `c` back to `caps.any`? Overridden in `localCapToGlobal`. */
    protected def globalizes(c: LocalCap): Boolean = true

    override def apply(t: Type) =
      if variance < 0 then t
      else t match
        case t @ CapturingType(_, _) =>
          mapOver(t)
        case t @ AnnotatedType(parent, ann: RetainingAnnotation)
        if ann.isStrict && ann.toCaptureSet.elems.exists(_.core.isInstanceOf[GlobalCap]) =>
          // Applying `this` can cause infinite recursion in some cases during printing.
          // scalac -Vprint:all tests/pos/i23885/S_1.scala tests/pos/i23885/S_2.scala
          mapOver(CapturingType(this(parent), ann.toCaptureSet))
        case t @ AnnotatedType(parent, ann) =>
          t.derivedAnnotatedType(this(parent), ann)
        case t @ defn.RefinedFunctionOf(mt) =>
          t.derivedRefinedType(refinedInfo = mapOver(mt))
        case _ =>
          mapFollowingAliases(t)

    /** Bounds of type parameters are kept as they are: `any` in a bound means that the
     *  parameter can be instantiated with any capture set.
     */
    override protected def mapOverLambda(tp: LambdaType) = tp match
      case tp: PolyType => derivedLambdaType(tp)(tp.paramInfos, this(tp.resultType))
      case _ if variance == 0 => derivedLambdaType(tp)(tp.paramInfos, this(tp.resultType))
      case _ => super.mapOverLambda(tp)

    /** Arguments of contravariant type parameters are kept as they are, like other
     *  types at contravariant positions. This matters if the applied type is itself
     *  at an invariant position: The variance of the argument is then `0`, but an `any`
     *  in, say, a function parameter type still means that the function accepts
     *  arguments with arbitrary capture sets.
     */
    override protected def mapArg(arg: Type, tparam: ParamInfo): Type =
      if variance == 0 && tparam.paramVarianceSign < 0 then arg
      else super.mapArg(arg, tparam)

    override def mapCapability(c: Capability): Capability = c match
      case GlobalAny =>
        // Roots at invariant positions are not adopted into closure parameter
        // types, see `localCapToGlobal`. This revives the reach capability era
        // rule that `withReachCaptures` narrowed only covariant occurrences of
        // `cap` to reach capabilities, so invariant occurrences were never
        // connected to their environment.
        LocalCap(origin, atInvariantPos = variance == 0)
      case c: TypeRef if c.derivesFromCapSet => c
      case _ => super.mapCapability(c)

    override def fuse(next: BiTypeMap)(using Context) = next match
      case next: Inverse => assert(false); Some(IdentityTypeMap)
      case _ => None

    override def toString = "GlobalToLocalCap"

    class Inverse extends BiTypeMap, FollowAliasesMap:
      def apply(t: Type): Type = t match
        case t @ CapturingType(_, refs) => mapOver(t)
        case _ => mapFollowingAliases(t)

      override def mapCapability(c: Capability): Capability = c match
        case c: LocalCap if globalizes(c) => GlobalAny
        case c: TypeRef if c.derivesFromCapSet => c
        case _ => super.mapCapability(c)

      def inverse = thisMap
      override def toString = thisMap.toString + ".inverse"

    lazy val inverse = Inverse()

  end GlobalCapToLocal

  /** Maps caps.any to LocalCap instances. GlobalCapToLocal is a BiTypeMap since we don't want to
   *  freeze a set when it is mapped. On the other hand, we do not want LocalCap
   *  values to flow back to caps.any since that would fail disallowRootCapability
   *  tests elsewhere. We therefore use `withNoVarsMapped` to prevent
   *  the map being installed for future use.
   */
  def globalCapToLocal(tp: Type, origin: Origin)(using Context): Type =
    ccState.withNoVarsMapped:
      GlobalCapToLocal(origin)(tp)

  /** Maps LocalCap instances created within `param`'s method to `caps.any`.
   *  LocalCaps adopted from the environment are kept, so that inferred
   *  parameter types of closures stay connected to the expected type (i26347).
   *  Exception: environment roots created at invariant positions are also
   *  mapped to `caps.any`; like reach capabilities, adoption is covariant-only.
   */
  def localCapToGlobal(param: Symbol, tp: Type)(using Context): Type =
    val meth = param.owner
    val map = new GlobalCapToLocal(Origin.Parameter(param)):
      override def globalizes(c: LocalCap): Boolean =
        c.owner.isContainedIn(meth) || c.atInvariantPos
    map.inverse(tp)

  /** The local dual of a result type of a closure type.
   *  @param binder  the method type of the anonymous function whose result is mapped
   *  @pre           the context's owner is the anonymous function
   */
  class Internalize(binder: MethodType)(using Context) extends BiTypeMap:
    thisMap =>

    val sym = ctx.owner
    assert(sym.isAnonymousFunction)
    val paramSyms = atPhase(ctx.phase.prev):
      // We need to ask one phase before since `sym` should not be completed as a side effect.
      // The result of Internalize is used to se the result type of an anonymous function, and
      // the new info of that function is built with the result.
      sym.paramSymss.head
    val resultToAny = EqHashMap[ResultCap, LocalCap]()
    val anyToResult = EqHashMap[LocalCap, ResultCap]()

    override def apply(t: Type) =
      if variance < 0 then t
      else t match
        case t: ParamRef =>
          if t.binder == this.binder then paramSyms(t.paramNum).termRef else t
        case _ => mapOver(t)

    override def mapCapability(c: Capability): Capability = c match
      case r: ResultCap if r.binder == this.binder =>
        resultToAny.get(r) match
          case Some(f) => f
          case None =>
            val f = LocalCap(Origin.LocalInstance(binder.resType))
            resultToAny(r) = f
            anyToResult(f) = r
            f
      case _ =>
        super.mapCapability(c)

    class Inverse extends BiTypeMap:
      def apply(t: Type): Type =
        if variance < 0 then t
        else t match
          case t: TermRef if paramSyms.contains(t) =>
            binder.paramRefs(paramSyms.indexOf(t.symbol))
          case _ => mapOver(t)

      override def mapCapability(c: Capability): Capability = c match
        case f: LocalCap if f.owner == sym =>
          anyToResult.get(f) match
            case Some(r) => r
            case None =>
              val r = ResultCap(binder)
              resultToAny(r) = f
              anyToResult(f) = r
              r
        case _ => super.mapCapability(c)

      def inverse = thisMap
      override def toString = thisMap.toString + ".inverse"
    end Inverse

    override def toString = "InternalizeClosureResult"
    def inverse = Inverse()
  end Internalize

  /** Map top-level free ResultCaps one-to-one to LocalCap instances */
  def resultToAny(tp: Type, mkOrigin: ResultCap => Origin)(using Context): Type =
    val subst = new TypeMap:
      val seen = EqHashMap[ResultCap, LocalCap | GlobalCap]()
      var localBinders: SimpleIdentitySet[MethodType] = SimpleIdentitySet.empty

      def apply(t: Type): Type = t match
        case t: MethodType =>
          // skip parameters
          val saved = localBinders
          if t.marksExistentialScope then localBinders = localBinders + t
          try t.derivedLambdaType(resType = this(t.resType))
          finally localBinders = saved
        case t: PolyType =>
          // skip parameters
          t.derivedLambdaType(resType = this(t.resType))
        case _ =>
          mapOver(t)

      override def mapCapability(c: Capability) = c match
        case c @ ResultCap(binder) =>
          if localBinders.contains(binder) then c // keep bound references
          else
            // Create a LocalCap skolem that does not subsume anything
            def localCapSkolem =
              val lc = LocalCap(mkOrigin(c))
              lc.hiddenSet.markSolved(provisional = false)
              lc
            seen.getOrElseUpdate(c, localCapSkolem) // map free references to LocalCap
        case _ => super.mapCapability(c)
    end subst

    subst(tp)
  end resultToAny

  abstract class CapMap(using Context) extends BiTypeMap:
    override def mapOver(t: Type): Type = t match
      case t @ FunctionOrMethod(_, _) if variance > 0 && !t.isAliasFun =>
        t // `t` should be mapped in this case by a different call to `toResult`. See [[toResultInResults]].
      case t: TypeVar =>
        mapConserveSuper(t)
      case _ =>
        super.mapOver(t)

  class ToResult(mt: MethodicType, sym: Symbol)(using Context) extends CapMap:

    def apply(t: Type) = mapOver(t)

    override def mapCapability(c: Capability) = c match
      case c: LocalCap =>
        if variance >= 0 then
          if sym.exists && !c.ccOwner.isContainedIn(sym) then
            //println(i"not mapping $c with ${c.ccOwner} in $sym")
            c
          else
            ResultCap(mt).setOrigin(c)
        else
          // we accept variance < 0, and leave the `any` as it is          c
          c
      case GlobalFresh =>
        ResultCap(mt) // if variance <= 0 we leave the fresh to be flagged later
      case _ =>
        super.mapCapability(c)

      //.showing(i"mapcap $t = $result")
    override def toString = "toVar"

    object inverse extends BiTypeMap:
      def apply(t: Type) = mapOver(t)

      override def mapCapability(c: Capability) = c match
        case c @ ResultCap(`mt`) =>
          val primary = c.primaryResultCap
          primary.origin match
            case _: GlobalCap =>
              val localCap = LocalCap(Origin.LocalInstance(mt.resType))
              primary.setOrigin(localCap)
              localCap
            case origin: LocalCap =>
              origin
        case _ =>
          super.mapCapability(c)

      def inverse = ToResult.this
      override def toString = "toVar.inverse"
    end inverse
  end ToResult

  /** Map all ResultCaps that have the same primaryResultCap as one of the elements
   *  of `rcs` to their LocalCap origins.
   */
  class RetractResult(rcs: SimpleIdentitySet[ResultCap])(using Context) extends TypeMap:
    def apply(t: Type) = mapOver(t)
    override def mapCapability(c: Capability) = c match
      case c: ResultCap if rcs.exists(_.primaryResultCap == c.primaryResultCap) =>
        c.primaryResultCap.origin match
          case origin: LocalCap => origin
          case _ => c
      case _ => super.mapCapability(c)

  /** Replace all occurrences of `caps.any` or LocalCap in parts of this type by an existentially bound
   *  variable bound by `mt`. Stop at function or method types since these have been mapped before.
   */
  def toResult(tp: Type, mt: MethodicType, sym: Symbol)(using Context): Type =
    ToResult(mt, sym)(tp)
end Capabilities
