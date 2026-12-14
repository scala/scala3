package dotty.tools
package dotc
package cc

import core.*
import Phases.*, DenotTransformers.*, SymDenotations.*
import Contexts.*, Names.*, Flags.*, Symbols.*, Decorators.*
import Types.*, StdNames.*, Denotations.*
import config.Printers.{capt, recheckr, noPrinter}
import config.{Config, Feature}
import ast.{tpd, untpd, Trees}
import Trees.*
import typer.Inferencing.ForceDegree
import typer.Inferencing.isFullyDefined
import typer.RefChecks.{checkAllOverrides, checkSelfAgainstParents, OverridingPairsChecker}
import typer.Checking.{checkBounds, checkAppliedTypesIn}
import typer.ErrorReporting.err
import typer.ProtoTypes.{LhsProto, WildcardSelectionProto, SelectionProto}
import util.{SimpleIdentitySet, EqHashMap, EqHashSet, SrcPos, Property}
import util.chaining.tap
import transform.{Recheck, PreRecheck, CapturedVars}
import Recheck.*
import scala.collection.mutable
import CaptureSet.{withCaptureSetsExplained, IncludeFailure, MutAdaptFailure, VarState}
import CCState.*
import StdNames.nme
import NameKinds.{DefaultGetterName, WildcardParamName, UniqueNameKind, PatMatStdBinderName}
import NameOps.isReplWrapperName
import reporting.*
import reporting.Message.Note
import Annotations.Annotation
import Constants.Constant
import Capabilities.*
import Mutability.*
import util.common.alwaysTrue
import scala.annotation.constructorOnly
import dotty.tools.dotc.cc.CaptureSet.VarInTypeTree

/** The capture checker */
object CheckCaptures:
  import ast.tpd.*

  val name: String = "cc"
  val description: String = "capture checking"

  /** An attachment to prevent widening of arguments to tracked parameters */
  val NoWiden: Property.Key[Unit] = Property.Key()

  enum EnvKind derives CanEqual:
    case Regular        // normal case
    case NestedInOwner  // environment is a temporary one nested in the owner's environment,
                        // and does not have a different actual owner symbol
                        // (this happens when doing box adaptation).
    case Boxed          // environment is inside a box (in which case references are not counted)

  /** A class describing environments.
   *  @param owner         the current owner
   *  @param kind          the environment's kind
   *  @param captured      the capture set containing all references to tracked free variables outside of boxes
   *  @param outer0        the next enclosing environment
   */
  class Env(
    val owner: Symbol,
    val kind: EnvKind,
    val captured: CaptureSet,
    val outer0: Env | Null)(using @constructorOnly ictx: Context) {

    assert(definesEnv(owner))
    captured match
      case captured: CaptureSet.Var => assert(captured.owner == owner,
        i"owner discrepancy env owner = $owner but its captureset $captured has owner ${captured.owner}")
      case _ =>

    def outer = outer0.nn

    def isRoot(using Context) = owner.is(Package)

    def outersIterator(using Context): Iterator[Env] = new:
      private var cur = Env.this
      def hasNext = !cur.isRoot
      def next(): Env =
        val res = cur
        cur = cur.outer
        res
  }

  def definesEnv(sym: Symbol)(using Context): Boolean =
    sym.isOneOf(MethodOrLazy) || sym.isClass

  /** Similar normal substParams, but this is an approximating type map that
   *  maps parameters in contravariant capture sets to the empty set.
   */
  final class SubstParamsMap(from: BindingType, to: List[Type])(using Context)
  extends ApproximatingTypeMap {
    def apply(tp: Type): Type =
      tp match
        case tp: ParamRef =>
          if tp.binder == from then to(tp.paramNum) else tp
        case tp: NamedType =>
          if tp.prefix `eq` NoPrefix then tp
          else tp.derivedSelect(apply(tp.prefix))
        case _: ThisType =>
          tp
        case _ =>
          mapOver(tp)
    override def toString = "SubstParamsMap"
  }

  /** Check that a @retains annotation only mentions references that can be tracked.
   *  Also reject a postfix `^` on a capture-set variable (`CS^`, where `CS` is a
   *  capture-set parameter or member): `^` adds the root capability `caps.any`,
   *  which is most likely unintended -- `CS` already stands for a capture set.
   *  See issue #24088. This check is performed at Typer.
   */
  def checkWellformedRetains(parent: Tree, ann: Tree)(using Context): Unit =
    if ann.symbol.maybeOwner == defn.RetainsCapAnnot
        && parent.tpe.derivesFromCapSet
        && parent.tpe.dealias.typeSymbol != defn.Caps_CapSet
    then
      report.error(
        em"""Postfix `^` is not allowed on the capture-set variable ${parent.tpe};
            |it adds the root capability `caps.any`. Write `${parent.tpe}` or `{${parent.tpe}}` to refer to its capture set.""",
        parent.srcPos)
    def check(elem: Type): Unit = elem match
      case ref: TypeRef =>
        val refSym = ref.symbol
        if refSym.isType && !refSym.info.derivesFromCapSet then
          report.error(em"$elem is not a legal element of a capture set", ann.srcPos)
      case ref: CoreCapability =>
        if !ref.isTrackableRef && !ref.isLocalMutable then
          report.error(em"$elem cannot be tracked since it is not a parameter or local value", ann.srcPos)
      case ReadOnlyCapability(ref) =>
        check(ref)
      case OnlyCapability(ref, cls) =>
        if !cls.isClassifiedCapabilityClass && !cls.isTopClassifier then
          report.error(
            em"""${ref.showRef}.only[${cls.name}] is not well-formed since $cls is not a classifier class.
                |A classifier class is a class extending `caps.Capability` and directly extending `caps.Classifier`.""",
            ann.srcPos)
        check(ref)
      case ExceptCapability(ref, cls) =>
        if !cls.isClassifiedCapabilityClass && !cls.isTopClassifier then
          // `ref` can itself carry an `.only` qualifier; show it as a capability
          // if possible instead of in its raw annotated form.
          val refStr =
            try ref.toCapability.showAsCapability
            catch case _: IllegalCaptureRef => ref.showRef
          report.error(
            em"""$refStr.except[${cls.name}] is not well-formed since $cls is not a classifier class.
                |A classifier class is a class extending `caps.Capability` and directly extending `caps.Classifier`.""",
            ann.srcPos)
        check(ref)
      case elem =>
        report.error(em"$elem is not a legal element of a capture set", ann.srcPos)
    ann.retainedSet.retainedElementsRaw.foreach(check)

  /** Disallow bad roots anywhere in type `tp``.
   *  @param  upto  controls up to which owner local LocalCap capabilities should be disallowed.
   *                See disallowBadRoots for details.
   */
  private def disallowBadRootsIn(tp: Type, upto: Symbol, what: => String, have: => String, addendum: => String, pos: SrcPos)(using Context) = {
    val check = new TypeTraverser:

      private val seen = new EqHashSet[TypeRef]

      // We keep track of open existential scopes here so that we can set these scopes
      // in ccState when printing a part of the offending type.
      var openExistentialScopes: List[MethodType] = Nil

      def traverse(t: Type) =
        t.dealiasKeepAnnots match
          case t: TypeRef =>
            if !seen.contains(t) then
              seen += t
              traverseChildren(t)

              // Check the lower bound of path dependent types.
              // See issue #19330.
              val isMember = t.prefix ne NoPrefix
              t.info match
                case TypeBounds(lo, _) if isMember => traverse(lo)
                case _ =>
          case AnnotatedType(_, ann) if ann.symbol == defn.UncheckedCapturesAnnot =>
            ()
          case CapturingType(parent, refs) =>
            if variance >= 0 then
              val openScopes = openExistentialScopes
              refs.disallowBadRoots(upto): () =>
                def part =
                  if t eq tp then ""
                  else
                    // Show in context of all enclosing traversed existential scopes.
                    def showInOpenedResultBinders(mts: List[MethodType]): String = mts match
                      case Nil => i"the part $t of "
                      case mt :: mts1 =>
                        inNewExistentialScope(mt):
                          showInOpenedResultBinders(mts1)
                    showInOpenedResultBinders(openScopes.reverse)
                report.error(
                  em"""$what cannot $have $tp since
                      |${part}that type captures the root capability `any`.$addendum""",
                  pos)
            traverse(parent)
          case defn.RefinedFunctionOf(mt) =>
            traverse(mt)
          case t: PolyType =>
            // The capture set of an upper bound only says what the type parameter can be
            // instantiated with, as `{any}` in `[C^]`, so it is not checked. Method parameter
            // types do not need this: where they are not contravariant, as in
            // `Box[(f: File^) -> Unit]`, Setup maps their `any` to a local root, but it keeps
            // `any` in bounds. Roots nested in a bound are still checked: with
            // `[R, X <: Boxed[IO^] -> R]`, a function can pass a capability of its own to its
            // argument, see i21401.scala.
            for case TypeBounds(lo, hi) <- t.paramInfos do
              traverse(lo)
              atVariance(-variance)(traverse(hi.stripCapturing))
            traverse(t.resType)
          case t: MethodType if t.marksExistentialScope =>
            atVariance(-variance):
              t.paramInfos.foreach(traverse)
            val saved = openExistentialScopes
            openExistentialScopes = t :: openExistentialScopes
            try traverse(t.resType)
            finally openExistentialScopes = saved
          case t =>
            traverseChildren(t)
    check.traverse(tp)
  }

  private def contributesLocalCapToClass(sym: Symbol)(using Context): Boolean =
    sym.isField
    && !sym.isOneOf(DeferredOrTermParamOrAccessor)
    && !sym.hasAnnotation(defn.UntrackedCapturesAnnot)

  trait CheckerAPI:
    /** Complete symbol info of a val or a def */
    def completeDef(tree: ValOrDefDef, sym: Symbol, completer: LazyType)(using Context): Unit

    extension [T <: Tree](tree: T)

      /** Set new type of the tree if none was installed yet. */
      def setNuType(tpe: Type): Unit

      /** The new type of the tree, or if none was installed, the original type */
      def nuType(using Context): Type

      /** Was a new type installed for this tree? */
      def hasNuType: Boolean

      /** Is this tree passed to a parameter or assigned to a value with a type
       *  that contains `any` in no-flip covariant position, which will necessite
       *  a separation check?
       */
      def needsSepCheck: Boolean

      /** If a tree is an argument for which needsSepCheck is true,
       *  the type of the formal parameter corresponding to the argument.
       */
      def formalType: Type

      /** The "use set", i.e. the capture set marked as free at this node. */
      def markedFree: CaptureSet

      /** If the tree is a case or an extractor pattern, the variables that
       *  were created to hold the values matched in it.
       */
      def patternTemps: List[Symbol]

      /** If the tree is an extractor pattern whose call needs a separation check,
       *  the argument lists of the extractor call (leading, scrutinee, and trailing
       *  using clauses), otherwise Nil.
       */
      def unapplyArgss: List[List[Tree]]

  end CheckerAPI

class CheckCaptures extends Recheck, SymTransformer:
  thisPhase =>

  import ast.tpd.*
  import CheckCaptures.*

  override def phaseName: String = CheckCaptures.name

  override def description: String = CheckCaptures.description

  override def isRunnable(using Context) = super.isRunnable && Feature.ccEnabledSomewhere

  /** We normally need a recompute if the prefix is a SingletonType and the
   *  last denotation is not a SymDenotation. The SingletonType requirement is
   *  so that we don't widen TermRefs with non-path prefixes to their underlying
   *  type when recomputing their denotations with asSeenFrom. Such widened types
   *  would become illegal members of capture sets.
   *
   *  The SymDenotation requirement is so that we don't recompute termRefs of Symbols
   *  which should be handled by SymTransformers alone. However, if the underlying type
   *  of the prefix is a capturing type, we do need to recompute since in that case
   *  the prefix might carry a parameter refinement created in Setup, and we need to
   *  take these refinements into account.
   */
  override def needsRecompute(tp: NamedType, lastDenotation: SingleDenotation)(using Context): Boolean =
    tp.prefix match
      case prefix: TermRef =>
        !lastDenotation.isInstanceOf[SymDenotation]
        || !prefix.info.captureSet.isAlwaysEmpty
      case prefix: SingletonType =>
        !lastDenotation.isInstanceOf[SymDenotation]
      case _ =>
        false

  /** Reified post-CC infos of definitions whose inferred types or self types were
   *  materialized for pickling, installed in `transformSym` so downstream phases
   *  (including `Pickler`, `sbt.ExtractAPI`, `Inlining`, and `RefChecks`) see the
   *  same types as TASTy.
   */
  private val materializedInfos = EqHashMap[Symbol, Type]()

  override def transformSym(symd: SymDenotation)(using Context): SymDenotation =
    val base = super.transformSym(symd)
    val matInfo = materializedInfos.lookup(symd.symbol)
    if matInfo != null then
      if symd.symbol.isClass then
        symd.symbol.thisType.asInstanceOf[ThisType].invalidateCaches()
      base.copySymDenotation(info = matInfo)
    else
      base

  def newRechecker()(using Context) = CaptureChecker(ctx)

  override protected def run(using Context): Unit =
    if Feature.ccEnabled then
      super.run

  val ccState1 = new CCState // Dotty problem: Rename to ccState ==> Crash in ExplicitOuter

  class CaptureChecker(ictx: Context) extends Rechecker(ictx), CheckerAPI:

    // println(i"checking ${ictx.source}"(using ictx))

    /** The current environment */
    private val rootEnv: Env = inContext(ictx):
      Env(defn.RootClass, EnvKind.Regular, CaptureSet.empty, null)
    private var curEnv = rootEnv

    /** Currently checked closures and their expected types, used for error reporting */
    private var openClosures: List[(Symbol, Type)] = Nil

    /** A list of actions to perform at postCheck. The reason to defer these actions
     *  is that it is sometimes better for type inference to not constrain too early
     *  with a checkConformsExpr.
     */
    private val todoAtPostCheck = new mutable.ListBuffer[() => Unit]

    /** Maps trees that need a separation check because they are arguments to
     *  polymorphic parameters. The trees are mapped to the formal parameter type.
     */
    private val sepCheckFormals = util.EqHashMap[Tree, Type]()

    /** The references used at identifier or application trees, including the
     *  environment at the reference point.
     */
    private val useInfos = mutable.ArrayBuffer[(Tree, CaptureSet, Env)]()

    private val usedSet = util.EqHashMap[Tree, CaptureSet]()

    /** The set of symbols that were rechecked via a completer */
    private val completed = mutable.Set.empty[Symbol]

    private var needAnotherRun = false

    def resetIteration()(using Context): Unit =
      needAnotherRun = false
      resetNuTypes()
      patternTempsOf.clear(resetToInitial = false)
      unapplyArgssOf.clear(resetToInitial = false)
      todoAtPostCheck.clear()
      completed.clear()

    /** Maps cases and extractor patterns to the variables that were created for
     *  them by `stablePrefix`, in the order of their creation.
     */
    private val patternTempsOf = util.EqHashMap[Tree, List[Symbol]]()

    /** Maps extractor patterns to their extractor call argument lists, see `unapplyArgss` */
    private val unapplyArgssOf = util.EqHashMap[Tree, List[List[Tree]]]()

    extension [T <: Tree](tree: T)
      def needsSepCheck: Boolean = sepCheckFormals.contains(tree)
      def formalType: Type = sepCheckFormals.getOrElse(tree, NoType)
      def markedFree: CaptureSet = usedSet.getOrElse(tree, CaptureSet.empty)
      def patternTemps: List[Symbol] = patternTempsOf.getOrElse(tree, Nil)
      def unapplyArgss: List[List[Tree]] = unapplyArgssOf.getOrElse(tree, Nil)

    /** Instantiate capture set variables appearing contra-variantly to their
     *  upper approximation. This also applies to variables in upper bounds of type
     *  parameters that appear invariantly: such a bound is only constrained from above,
     *  by the bounds it is compared with, and its precise solution is the largest one.
     */
    private def interpolate(tp: Type, sym: Symbol, startingVariance: Int = 1)(using Context): Unit =

      object variances extends TypeTraverser:
        variance = startingVariance
        val varianceOfVar = EqHashMap[CaptureSet.Var, Int]()
        val boundVars = EqHashSet[CaptureSet.Var]() // variables in upper bounds of type parameters
        var inBounds = false
        override def traverse(t: Type) = t match
          case t @ CapturingType(parent, refs) =>
            refs match
              case refs: CaptureSet.Var if !refs.isConst =>
                varianceOfVar(refs) = varianceOfVar.get(refs) match
                  case Some(v0) => if v0 == 0 then 0 else (v0 + variance) / 2
                  case None => variance
                if inBounds then boundVars += refs
              case _ =>
            traverse(parent)
          case t @ defn.RefinedFunctionOf(rinfo) =>
            traverse(rinfo)
          case t: PolyType =>
            atVariance(-variance):
              for case TypeBounds(lo, hi) <- t.paramInfos do
                atVariance(-variance)(traverse(lo))
                val saved = inBounds
                inBounds = true
                try traverse(hi) finally inBounds = saved
            traverse(t.resType)
          case _ =>
            traverseChildren(t)

      val interpolator = new TypeTraverser:
        override def traverse(t: Type) = t match
          case t @ CapturingType(parent, refs) =>
            refs match
              case refs: CaptureSet.Var if !refs.isConst =>
                val v = variances.varianceOfVar(refs)
                if v < 0 || v == 0 && variances.boundVars.contains(refs) then refs.solve()
                else refs.markSolved(provisional = !sym.isMutableVar)
              case _ =>
            traverse(parent)
          case t @ defn.RefinedFunctionOf(rinfo) =>
            traverse(rinfo)
          case _ =>
            traverseChildren(t)

      variances.traverse(tp)
      interpolator.traverse(tp)
    end interpolate

    /*  Also set any previously unset owners of toplevel LocalCap instances to improve
     *  error diagnostics in separation checking.
     */
    private def anchorCaps(sym: Symbol)(using Context) = new TypeTraverser:
      override def traverse(t: Type) =
        if variance > 0 then
          t match
            case t @ CapturingType(parent, refs) =>
              refs match
                case refs: CaptureSet.VarInTypeTree if refs.owner == sym =>
                  refs.normalizeLocalCaps()
                case _ =>
              for ref <- refs.elems do
                ref match
                  case ref: LocalCap if !ref.hiddenSet.givenOwner.exists =>
                    ref.hiddenSet.givenOwner = sym
                  case _ =>
              traverse(parent)
            case t @ defn.RefinedFunctionOf(rinfo) =>
              traverse(rinfo)
            case _ =>
              traverseChildren(t)

    /** If `tpt` is an inferred type, interpolate capture set variables appearing contra-
     *  variantly in it. Also, drop skolem refinements and anchor LocalCap instances.
     *  Note: module vals don't have inferred types but still hold capture set variables.
     *  These capture set variables are interpolated after the associated module class
     *  has been rechecked.
     */
    private def interpolateIfInferred(tpt: Tree, sym: Symbol)(using Context): Unit =
      if tpt.isInstanceOf[InferredTypeTree] then
        interpolate(tpt.nuType, sym)
          .showing(i"solved vars for $sym in ${tpt.nuType}", capt)
        val stripped = dropSkolemRefinements(tpt.nuType)
        if stripped ne tpt.nuType then
          capt.println(i"dropped skolem refinements for $sym: ${tpt.nuType} --> $stripped")
          tpt.updNuType(stripped)
        anchorCaps(sym).traverse(tpt.nuType)
        for msg <- ccState.approxWarnings do
          report.warning(msg, tpt.srcPos)
        ccState.approxWarnings.clear()

    /** Drop all capture refinements (added by addCaptureRefinements) of `tp` whose
     *  refined info contains a capability with a skolem prefix unless the skolem's
     *  owner properly contains the current symbol's definition.
     *  Such refinements arise when a capture set variable in an inferred
     *  capture refinement is instantiated through a member selection on a non-path
     *  prefix. For instance, in
     *
     *      val a = classOf[A]
     *
     *  the inferred type `Class[A]` is expanded to `Class[A{val x: Object^'s}]`, and
     *  checking `classOf[A]: Class[A]` against it maps the `A.this`-prefixed root
     *  capability of `A.x` to `<skolem>.any`, which then becomes the solution of `'s`.
     *  The skolem is only meaningful inside the comparison that created it and cannot
     *  be related to anything outside. The refinement adds no information over the
     *  parent, so we drop it. See issue #26780.
     */
    private def dropSkolemRefinements(using Context) = new TypeMap:
      private def hasSkolemPrefix(tp: Type): Boolean = tp match
        case tp: TermRef =>
          tp.symbol.isSkolem && !ctx.owner.isProperlyContainedIn(tp.symbol.owner)
          || hasSkolemPrefix(tp.prefix)
        case _ => false
      def isSkolemRooted(c: Capability): Boolean = c.core match
        case c: LocalCap => hasSkolemPrefix(c.prefix)
        case c: TermRef => hasSkolemPrefix(c)
        case _ => false
      def apply(t: Type): Type = t match
        case t @ RefinedType(parent, _, CapturingType(_, refs: VarInTypeTree))
        if refs.isRefining && refs.elems.exists(isSkolemRooted) =>
          apply(parent)
        case t @ CapturingType(parent, refs) =>
          derivedCapturingType(t, apply(parent), refs)
        case _ =>
          mapOver(t)

    /** Assert subcapturing `cs1 <: cs2` (available for debugging, otherwise unused) */
    def assertSub(cs1: CaptureSet, cs2: CaptureSet)(using Context) =
      assert(cs1.subCaptures(cs2), i"$cs1 is not a subset of $cs2")

    /** A note that explains why a reference to a static owner is a capability */
    class WhyCapability(elem: Capability) extends Note {

      private def descr(elem: CoreCapability, cls: Symbol)(using Context): String =
        def wrap(why: String) =
          i"\n\nNote that `${elem.showAsCapability}` is a capability $why."
        if cls.isStaticOwner && !cls.derivesFromCapability then
          val uses = cls.useSet
          if !uses.elems.isEmpty then
            wrap(i"because it uses $uses")
          else
            val fields = cls.asClass.capturesImpliedByFields(elem).fields
            if fields.nonEmpty then
              val fieldsStr = fields.map(fld => i"${fld.name}: ${fld.info}").mkString(",")
              val fieldsPrefix = if fields.length == 1 then "a field" else "fields"
              wrap(s"because it contains $fieldsPrefix $fieldsStr")
            else ""
        else ""

      def render(using Context) = elem.core match
        case ref: TermRef => descr(ref, ref.symbol.moduleClass)
        case ref: ThisType => descr(ref, ref.cls)
        case _ => ""
    }

    /** If `res` is not CompareResult.OK, report an error */
    def checkOK(res: TypeComparer.CompareResult,
        added: Capability | CaptureSet,
        target: CaptureSet,
        targetOwner: Symbol,
        provenance: => String,
        pos: SrcPos)(using Context): Unit =
      res match
        case TypeComparer.CompareResult.Fail(notes) =>
          val (includeFailures, otherNotes) = notes.partition(_.isInstanceOf[IncludeFailure])
          val realTarget = includeFailures match
            case (fail: IncludeFailure) :: _
            if !fail.cs.isInstanceOf[CaptureSet.EmptyOfBoxed] => fail.cs
            case _ => target
          val whyNotes = added match
            case added: Capability => WhyCapability(added) :: Nil
            case added: CaptureSet => added.elems.toList.map(WhyCapability(_))
          def msg = CannotBeIncluded(
              added, target, realTarget, otherNotes ++ whyNotes, targetOwner, provenance)
          target match
            case target: CaptureSet.Var if realTarget.isProvisionallySolved =>
              report.warning(
                msg.prepend(i"Another capture checking run needs to be scheduled because\n"),
                pos)
              needAnotherRun = true
              added match
                case added: Capability => target.elems += added
                case added: CaptureSet => target.elems ++= added.elems
            case _ =>
              report.error(msg, pos)
        case _ =>

    /** Check subcapturing `{elem} <: cs`, report error on failure */
    def checkElem(elem: Capability, cs: CaptureSet, pos: SrcPos,
        owner: Symbol = NoSymbol, provenance: => String = "")(using Context) =
      checkOK(
          TypeComparer.compareResult(elem.singletonCaptureSet.subCaptures(cs)),
          elem, cs, owner, provenance, pos)

    /** Check subcapturing `cs1 <: cs2`, report error on failure */
    def checkSubset(cs1: CaptureSet, cs2: CaptureSet, pos: SrcPos,
        owner: Symbol = NoSymbol, provenance: => String = "")(using Context) =
      val cs1description = cs1.description
      checkOK(
          TypeComparer.compareResult(cs1.subCaptures(cs2)),
          cs1, cs2, owner, provenance, pos)

// ---- Record Uses with MarkFree ----------------------------------------------------

    /** The next environment enclosing `env` that needs to be charged
     *  with free references.
     */
    def nextEnvToCharge(env: Env)(using Context): Env | Null =
      if env.owner.isConstructor then env.outer.outer0
      else env.outer0

    /** A description where this environment comes from */
    private def provenance(env: Env)(using Context): String =
      var owner = env.owner
      if owner.isConstructor && owner.owner.isPackageObject then
        owner = owner.owner
      if owner.isAnonymousFunction then
        val expected = openClosures
          .find(_._1 == owner)
          .map(_._2)
          .getOrElse(owner.info.toFunctionType())
        i"\nof an enclosing function literal with expected type $expected"
      else if owner.isPackageObject then
        i"\nof the enclosing top-level definitions in ${owner.owner}"
      else
        i"\nof the enclosing ${owner.showLocated}"

    /** Include `sym` in the capture sets of all enclosing environments nested in the
     *  the environment in which `sym` is defined.
     */
    def markFree(sym: Symbol, tree: Tree)(using Context): Unit =
      markFree(sym, sym.termRef, tree)

    def markFree(sym: Symbol, ref: Capability, tree: Tree)(using Context): Unit =
      if sym.exists then markFree(ref, tree)

    def markFree(ref: Capability, tree: Tree)(using Context): Unit =
      if ref.isTracked then markFree(ref.singletonCaptureSet, tree)

    /** Report an error if `included` adds an exclusive capability to a read-only method `meth`. */
    private def checkReadOnlyMethod(included: CaptureSet, meth: Symbol, pos: SrcPos)(using Context): Unit =
      included.checkAddedElems: elem =>
        if elem.isExclusive() then
          report.error(
            em"""Read-only $meth accesses exclusive capability `${elem.showAsCapability}`;
                |$meth should be declared an update method to allow this.""",
            pos)

    /** Make sure the (projected) `cs` is a subset of the capture sets of all enclosing
     *  environments. At each stage, only include references from `cs` that are outside
     *  the environment's owner
     */
    def markFree(cs: CaptureSet, tree: Tree, addUseInfo: Boolean = true)(using Context): Unit =
      // A captured reference with the symbol `sym` is visible from the environment
      // if `sym` is not defined inside the owner of the environment.
      inline def isVisibleFromEnv(sym: Symbol, env: Env) =
        sym.exists && {
          val effectiveOwner =
            if env.owner.isConstructor then env.owner.owner
            else env.owner
          if env.kind == EnvKind.NestedInOwner then
            !sym.isProperlyContainedIn(effectiveOwner)
          else
            !sym.isContainedIn(effectiveOwner)
        }

      def recur(cs: CaptureSet, env: Env, lastEnv: Env | Null): Unit =
        if env.kind != EnvKind.Boxed && !cs.isAlwaysEmpty then
          // Only captured references that are visible from the environment
          // should be included.
          val included = cs.filter: c =>
            isVisibleFromEnv(c.pathOwner, env)
          checkSubset(included, env.captured, tree.srcPos, env.owner, provenance(env))
          capt.println(i"Include call or box capture $included from $cs in ${env.owner} --> ${env.captured}")
          if !env.isRoot then
            val nextEnv = nextEnvToCharge(env)
            if nextEnv != null && !nextEnv.isRoot then
              if nextEnv.owner != env.owner
                  && env.owner.isReadOnlyMember
                  && env.owner.owner.derivesFrom(defn.Caps_Stateful)
              then
                checkReadOnlyMethod(included, env.owner, tree.srcPos)
              recur(included, nextEnv, env)

      if !cs.isAlwaysEmpty && !CCState.discardUses then
        recur(cs, curEnv, null)
        if addUseInfo then useInfos += ((tree, cs, curEnv))
    end markFree

    /** Include references captured by the called method in the current environment stack */
    def includeCallCaptures(sym: Symbol, resType: Type, tree: Tree)(using Context): Unit = resType match
      case _: MethodOrPoly => // wait until method is fully applied
      case _ =>
        def isRetained(ref: Capability): Boolean = ref.pathRoot match
          case root: ThisType => ctx.owner.isContainedIn(root.cls)
          case _ => true
        if sym.exists && curEnv.kind != EnvKind.Boxed then
          var locals = sym.useSet
          if sym.isConstructor then
            locals = sym.owner.asClass.mapClassCaptures(resType, locals)
          markFree(locals.filter(isRetained), tree)

    /** Type arguments come either from a TypeApply node or from an AppliedType
     *  which represents a trait parent in a template.
     *   - Disallow GlobalCaps and ResultCaps in such arguments.
     *   - Charge the deep capture sets of arguments to capset parameters.
     *  @param  fn   the type application, a TypeApply or a type tree
     *  @param  sym  the constructor symbol (could be a method or a val or a class)
     *  @param  args the type arguments
     */
    def markFreeTypeArgs(fn: Tree, sym: Symbol, args: List[Tree])(using Context): Unit =
      def isExempt = sym.isTypeTestOrCast || defn.capsErasedValueMethods.contains(sym)
      if !isExempt then
        val paramNames = atPhase(thisPhase.prev):
          fn.tpe.widenDealias match
            case tl: TypeLambda => tl.paramNames
            case ref: AppliedType if ref.typeSymbol.isClass => ref.typeSymbol.typeParams.map(_.name)
            case t => args.map(_ => EmptyTypeName)

        for case (arg: TypeTree, pname) <- args.lazyZip(paramNames) do
          def where = if sym.exists then i" in an argument of $sym" else ""
          def addendum =
            if arg.isInferred
            then i"\nThis is often caused by a local capability$where\nleaking as part of its result."
            else ""
          def errTree = if !arg.isInferred && arg.span.exists then arg else fn
          disallowBadRootsIn(arg.nuType, NoSymbol,
            i"Type variable $pname of $sym", "be instantiated to", addendum, errTree.srcPos)

          val param = fn.symbol.paramNamed(pname)
          if param.isCapsetParam then markFree(arg.nuType.deepCaptureSet, errTree)
    end markFreeTypeArgs

// ---- Rechecking operations for different kinds of trees----------------------

    /** If `tp` (possibly after widening singletons) is an ExprType
     *  of a parameterless method, map ResultCap instances in it to LocalCap instances
     */
    def mapResultRoots(tp: Type, tree: Tree)(using Context): Type =
      tp.widenSingleton match
        case tp: ExprType if tree.symbol.is(Method) =>
          resultToAny(tp, Origin.ResultInstance(_, tp, tree))
        case _ =>
          tp

    /** Rechecking idents involves:
     *   - adding call captures for idents referring to methods
     *   - marking as free the identifier with any selections or .rd
     *     modifiers implied by the expected type
     */
    override def recheckIdent(tree: Ident, pt: Type)(using Context): Type = {
      val sym = tree.symbol
      if sym.isOneOf(MethodOrLazy) then
        // If ident refers to a parameterless method or lazy val, charge its cv to the environment.
        // Lazy vals are like parameterless methods: accessing them may trigger initialization
        // that uses captured references.
        includeCallCaptures(sym, sym.info, tree)

      if sym.exists && !sym.is(Package)
          && !(sym.is(Method) && ctx.owner.isContainedIn(sym.owner.skipWeakOwner))
            // if it's a method in some enclosing scope the call captures already cover the use set
            // skipWeakOwner: Also exempt symbols in package objects of the source when referenced
            // from classes in the same source.
      then
        // Mark symbol as used
        //  - as a path if it is a member of some tracked object
        //  - by itself if it is not a method
        tree.tpe.stripped match
          case ref @ TermRef(prefix: (TermRef | ThisType), _) if prefix.isTracked =>
            if sym.is(Lazy) && ctx.owner.isContainedIn(sym.owner.skipWeakOwner) then
              // A lazy val or object in some enclosing scope. The call captures already
              // cover its initialization, so we charge the lazy val itself instead of
              // its prefix.
              markPathFree(ref, pt, tree)
            else
              markPathFree(prefix, PathSelectionProto(sym, pt, tree), tree)
          case _ =>
            if !sym.is(Method) then
              markPathFree(sym.termRef, pt, tree)

      if sym.isMutableVar && sym.owner.isTerm && pt != LhsProto then
        // When we have `var x: A^{c} = ...` where `x` is a local variable then
        // when dereferencing `x` we also need to charge `c`.
        // For fields it's not a problem since `c` would already have been
        // charged for the prefix `p` in `p.x`.
        markFree(sym.info.captureSet, tree)

      mapResultRoots(super.recheckIdent(tree, pt), tree)
    }

    override def recheckThis(tree: This, pt: Type)(using Context): Type =
      markPathFree(tree.tpe.asInstanceOf[ThisType], pt, tree)
      super.recheckThis(tree, pt)

    /** Add all selections and also any `.rd modifier implied by the expected
     *  type `pt` to `ref`. Expand the marked tree accordingly to take account of
     *  the added path. Example:
     *  If we have `x` and the expected type says we select that with `.a.b`
     *  where `b` is a read-only method, we charge `x.a.rd` for tree `x.a.b`
     *  instead of just charging `x`.
     */
    private def markPathFree(ref: TermRef | ThisType, pt: Type, tree: Tree)(using Context): Unit = pt match
      case pt: PathSelectionProto
      if ref.isTracked
          && pt.selector.exists // selector is NoSymbol for `apply` of a PolyFunction refinement
          && !pt.selector.isOneOf(MethodOrLazyOrMutable) =>
        // if `ref` is not tracked then the selection could not give anything new
        // class SerializationProxy in stdlib-cc/../LazyListIterable.scala has an example where this matters.
        val sel = ref.select(pt.selector).asInstanceOf[TermRef]
        markPathFree(sel, pt.pt, pt.tree)
      case _ =>
        markFree(ref.mapLocalMutable.adjustReadOnly(pt), tree)

    /** The expected type for the qualifier of a selection. If the selection
     *  could be part of a capability path or is a a read-only method, we return
     *  a PathSelectionProto.
     */
    override def selectionProto(tree: Select, pt: Type)(using Context): Type =
      if tree.symbol.is(Package) then super.selectionProto(tree, pt)
      else PathSelectionProto(tree.symbol, pt, tree)

    /** Before rechecking a select, map case class selectors `c._i` to the
     *  corresponding parameter accessors.
     */
    override def recheckSelect(tree: Select, pt: Type)(using Context): Type =
      val accessor = tree.symbol.mapCaseAccessor
      val normTree =
        if accessor eq tree.symbol then tree
        else tree.qualifier.select(accessor).withSpan(tree.span)
      super.recheckSelect(normTree, pt)

    /** A specialized implementation of the selection rule.
     *
     *  E |- f: T{ m: R^Cr }^{f}
     *  ------------------------
     *  E |- f.m: R^C
     *
     *  The implementation picks as `C` one of `{f}` or `Cr`, depending on the
     *  outcome of a `mightSubcapture` test. It picks `{f}` if it might subcapture Cr
     *  and picks Cr otherwise.
     */
    override def recheckSelection(tree: Select, qualType: Type, name: Name, pt: Type)(using Context) = {
      def disambiguate(denot: Denotation): Denotation = denot match
        case MultiDenotation(denot1, denot2) =>
          // This case can arise when we try to merge multiple types that have different
          // capture sets on some part. For instance an asSeenFrom might produce
          // a bi-mapped capture set arising from a substition. Applying the same substitution
          // to the same type twice will nevertheless produce different capture sets which can
          // lead to a failure in disambiguation since neither alternative is better than the
          // other in a frozen constraint. An example test case is disambiguate-select.scala.
          // We address the problem by disambiguating while ignoring all capture sets as a fallback.
          withMode(Mode.IgnoreCaptures) {
            disambiguate(denot1).meet(disambiguate(denot2), qualType)
          }
        case _ => denot

      // Don't allow update methods to be called unless the qualifier captures
      // an exclusive reference, or it is an array stored in an @untrackedCaptures field.
      if tree.symbol.isUpdateMethod then
        if !isUntrackedArrayUpdate(tree) then
          checkUpdate(qualType, tree.srcPos):
            i"Cannot call update ${tree.symbol} of ${qualType.showRef}"
      else if tree.symbol.isConstructor && tree.symbol.owner.isUpdateClass then
        // Creating an instance of an update class requires exclusive access
        // to the enclosing object. 
        val prefix = qualType.normalizedPrefix
        checkUpdate(prefix, tree.srcPos):
          i"Cannot create an instance of update ${tree.symbol.owner} of ${prefix.showRef}"

      val origSelType = recheckSelection(tree, qualType, name, disambiguate)
      val selType = mapResultRoots(origSelType, tree)
      val selWiden = selType.widen

      def capturesResult = origSelType.widenSingleton match
        case ExprType(resType) => resType.captureSet.containsResultCapability
        case _ => false

      // Don't apply the rule
      //   - on the LHS of assignments, or
      //   - if the qualifier or selection type is boxed, or
      //   - the selection is either a trackable capture reference or a pure type, or
      //   - if the selection is of a parameterless method capturing a ResultCap
      if noWiden(selType, pt)
          || tree.hasAttachment(NoWiden)
          || qualType.hasBoxedCapset
          || selType.hasBoxedCapset
          || selWiden.hasBoxedCapset
          || selType.isTrackableRef
          || selWiden.captureSet.isAlwaysEmpty
          || capturesResult
      then
        selType
      else
        val qualCs = qualType.captureSetInContext
        val selCs = selType.captureSet
        capt.println(i"pick one of $qualType, ${selType.widen}, $qualCs, $selCs ${selWiden.captureSet} in $tree")

        if qualCs.mightSubcapture(selCs)
            && !pt.stripCapturing.isInstanceOf[SingletonType]
        then
          selWiden.stripCapturing.capturing(qualCs)
            .showing(i"alternate type for select $tree: $selType --> $result, $qualCs / $selCs", capt)
        else
          selType
    }//.showing(i"recheck sel $tree, $qualType = $result")

    /** The type of a selection of the parameterless member `sym` from a qualifier
     *  of type `qualType` (used for extractor pattern components, where there is no
     *  `Select` tree). Maps case class selectors `_i` to parameter accessors.
     */
    override protected def memberType(qualType: Type, sym: Symbol, tree: Tree)(using Context): Type =
      val selType = super.memberType(qualType, sym.mapCaseAccessor, tree)
      if selType.isTrackableRef then selType else selType.widen

    // ---- Rechecking patterns -----------------------------------------------------

    /** The type `x.type` of a fresh variable `x` that stands for the value of type
     *  `tp` matched in `tree`. That way, the components of the value are paths
     *  `x.f`, and they can be told apart from each other. `tp` itself is returned
     *  if it is already a path or cannot capture anything.
     */
    override protected def stablePrefix(tp: Type, tree: Tree)(using Context): Type =
      if tp.isStable || tp.deepCaptureSet.isAlwaysEmpty then tp
      else
        val temp = newSymbol(ctx.owner, PatMatStdBinderName.fresh(), SyntheticCase, tp, coord = tree.span)
        patternTempsOf(tree) = tree.patternTemps :+ temp
        temp.termRef

    /** The type of a match is the type established for it at Setup, which is its
     *  original type with fresh capture set variables. The types of the cases have to
     *  conform to that type. This avoids having to compute the least upper bound
     *  of the types of the cases. The case bodies are still checked against the
     *  expected type `pt`, so that errors are reported where they arise.
     */
    override def recheckMatch(tree: Match, pt: Type)(using Context): Type =
      // Types of matches are sometimes singleton types whereas the types of
      // the cases are widened. We compensate by widening the expected type as well.
      def widened(tp: Type): Type = tp match
        case tp: SingletonType => tp.widen
        case tp: AndOrType => tp.derivedAndOrType(widened(tp.tp1), widened(tp.tp2))
        case tp @ AnnotatedType(tp1, ann) => tp.derivedAnnotatedType(widened(tp1), ann)
        case _ => tp
      val selType = recheck(tree.selector)
      val matchType = tree.nuType
      val expected = widened(matchType)
      for cdef <- tree.cases do
        checkConforms(recheckCase(cdef, selType, pt), expected, cdef.body)
      matchType

    /** The variables to avoid in the type of a case: pattern-bound variables and
     *  the temporary variables created by `stablePrefix` for matched values.
     */
    override protected def caseLocals(tree: CaseDef)(using Context): List[Symbol] =
      val unapplyTemps = tree.pat.collectSubTrees { case pat: UnApply => pat.patternTemps }
      super.caseLocals(tree) ++ tree.patternTemps ++ unapplyTemps.flatten

    /** If the match succeeds, the pattern-bound variable is an alias of the scrutinee:
     *  The type of the scrutinee has to conform to the type of the variable, which
     *  has fresh capture set variables added at Setup.
     */
    override def recheckBindPattern(pat: Bind, selType: Type)(using Context): Type =
      val matchedType = super.recheckBindPattern(pat, selType)
      val sym = pat.symbol
      if sym.isTerm then
        val declared = sym.info
        // If the scrutinee does not conform to the type of the variable, PatternMatcher
        // casts it to that type. Like other casts, this is not checked.
        if withMode(Mode.IgnoreCaptures)(isCompatible(matchedType, declared)) then
          checkConformsExpr(matchedType, declared, pat.body)
        interpolate(declared, sym)
        anchorCaps(sym).traverse(declared)
      matchedType

    /** A scrutinee that is cast to the type of a typed pattern keeps its capture set,
     *  restricted to the classifier of the pattern type. If the type test succeeds,
     *  the scrutinee is an instance of that type, so only those of its capabilities
     *  that are classified accordingly can be retained. E.g. matching `xs` against
     *  `case xs: ArrayBuffer[B]` gives `ArrayBuffer[B]^{xs.only[Unscoped]}`.
     */
    override protected def typedPatternType(tptType: Type, selType: Type)(using Context): Type =
      tptType.capturing(selType.captureSet.restrict(tptType.inheritedClassifier))

    /** Check the scrutinee like other arguments: Toplevel `any` occurrences in
     *  `formal` are replaced by LocalCap instances.
     */
    override protected def recheckUnapplyArg(tree: UnApply, selType: Type, formal: Type, funType: MethodType)(using Context): Type =
      lazy val instantiatedFormal = globalCapToLocal(formal, Origin.UnapplyInstance(funType))
      val argType =
        if withMode(Mode.IgnoreCaptures)(isCompatible(selType, formal)) then
          checkConformsExpr(selType, instantiatedFormal, tree)
        else
          // PatternMatcher casts the scrutinee to the declared parameter type.
          // Like other casts, this is not checked.
          val castType = tree.fun.tpe.widen.firstParamTypes.head
          globalCapToLocal(castType, Origin.TypeArg(castType))
      if formal.hasAnnotation(defn.ConsumeAnnot) then
        markFree(argType.deepCaptureSet, tree)
      if formal.containsGlobalAny || tree.implicits.nonEmpty || termArgss(tree.fun).nonEmpty then
        val arg = TypeTree(selType).withSpan(tree.span)
        if formal.containsGlobalAny then
          sepCheckFormals(arg) = instantiatedFormal
        unapplyArgssOf(tree) = List(arg) :: Nil
      // As with other arguments, instantiate the result type with the scrutinee itself
      // if it is a capability, so that the result can refer to it.
      if selType.isStable && selType.isTrackableRef && !argType.hasBoxedCapset
      then selType
      else argType

    /** The extractor call is typed like other applications. Its result is widened,
     *  as it would be if it were the right-hand side of a `val` with an inferred type.
     */
    override protected def unapplyResult(tree: UnApply, resultType: Type, qualType: Type, funType: MethodType, argType: Type, impArgss: List[List[Tree]])(using Context): Type =
      val unapp = tree.fun.symbol
      val res = applicationResult(resultType, qualType, funType, argType :: Nil, unapp, tree)
      includeCallCaptures(unapp, res, tree)
      val res1 = if res.isSingleton then improveCaptures(res.widen.dealiasKeepAnnots, res) else res
      unapplyArgssOf.lookup(tree) match
        case argList :: Nil =>
          val argss = termArgss(tree.fun) ::: argList :: impArgss
          if argss.nestedExists(_.needsSepCheck) then
            unapplyArgssOf(tree) = argss
            tree.setNuType(res1)
          else
            unapplyArgssOf.remove(tree)
        case _ =>
      res1

    /** Recheck `caps.unsafe.unsafeAssumePure(...)` */
    def applyAssumePure(tree: Apply, pt: Type)(using Context): Type =
      val arg :: Nil = tree.args: @unchecked
      val argType0 = recheck(arg, pt.stripCapturing.capturing(LocalCap(Origin.UnsafeAssumePure)))
      val argType =
        if argType0.captureSet.isAlwaysEmpty then argType0
        else argType0.widen.stripCapturing
      capt.println(i"rechecking unsafeAssumePure of $arg with $pt: $argType")
      super.recheckFinish(argType, tree, pt)

    /** Recheck applications, with special handling of unsafeAssumePure,
     *  unsafeDiscardUses, and freeze.
     *  More work is done in `recheckApplication`, `recheckArg` and `instantiate` below.
     */
    override def recheckApply(tree: Apply, pt: Type)(using Context): Type =
      val meth = tree.fun.symbol
      if meth == defn.Caps_unsafeAssumePure then
        applyAssumePure(tree, pt)
      else if meth == defn.Caps_unsafeDiscardUses then
        val arg :: Nil = tree.args: @unchecked
        withDiscardedUses(recheck(arg, pt))
      else if meth == defn.Caps_freeze then
        freeze(super.recheckApply(tree, pt), tree.srcPos)
      else
        val res = super.recheckApply(tree, pt)
        includeCallCaptures(meth, res, tree)
        res

    /** By-name parameters have function types, see `normalizeByName` */
    override protected def normalizeFormal(formal: Type)(using Context): Type =
      normalizeByName(formal)

    /** Recheck argument against an instantiated version of `formal` where toplevel `any`
     *  occurrences are replaced by LocalCap instances.
     */
    protected override def recheckArg(arg: Tree, formal: Type, pref: ParamRef, meth: Symbol)(using Context): Type =
      if meth.isPrimaryConstructor
          && meth.owner.asClass.refiningGetterNamed(pref.paramName).is(Tracked)
      then
        arg.putAttachment(NoWiden, ())
      val instantiatedFormal = globalCapToLocal(formal, Origin.Formal(pref, meth))
      // An argument of a parent constructor call that is passed to a parameter marked
      // @untrackedCaptures or @constructorOnly does not become a tracked capture of the
      // class instance. Like the argument of a `new` expression, it is evaluated when the
      // instance is created, so it is checked in the environment enclosing the class.
      // This also holds for constructor calls nested in parent arguments, as long as
      // they are evaluated directly in the class environment (i.e. not in a closure).
      val isUntrackedParentArg = ctx.property(ParentCallFrom) match
        case Some(fromCls) if fromCls == curEnv.owner && meth.isConstructor =>
          val param = meth.paramNamed(pref.paramName)
          param.hasAnnotation(defn.UntrackedCapturesAnnot)
          || param.hasAnnotation(defn.ConstructorOnlyAnnot)
        case _ => false
      val savedEnv = curEnv
      if isUntrackedParentArg then curEnv = curEnv.outer
      val argType =
        try
          recheck(arg, instantiatedFormal)
            .showing(i"recheck arg $arg vs $instantiatedFormal = $result", capt)
        finally
          curEnv = savedEnv
      if formal.hasAnnotation(defn.ConsumeAnnot) then
        // The @consume annotation is added to `formal` when creating methods types.
        // See [[MethodTypeCompanion.adaptParamInfo]].
        // We need to charge the deep capture set because to inform SepCheck which set
        // is consumed.
        capt.println(i"charging deep capture set of $arg: ${argType} = ${argType.deepCaptureSet}")
        markFree(argType.deepCaptureSet, arg)
      if formal.containsGlobalAny then
        sepCheckFormals(arg) = instantiatedFormal
      argType

    /** Map existential captures in result to a new local `any` and implement the
     *  following rule:
     *
     *  E |- q: Tq^Cq
     *  E |- q.f: Ta^Ca ->Cf Tr^Cr
     *  E |- a: Ta
     *  ---------------------
     *  E |- f(a): Tr^C
     *
     *  Any unboxing of function `f` would be charged to the environment of the function
     *  so they have to appear in Cq. Since any capabilities of the result of the
     *  application must already be present in the application, an upper
     *  approximation of the result capture set is Cq \union Ca, where `Ca`
     *  is the capture set of the argument.
     *  If the approximation might subcapture the declared result Cr, we pick it for C
     *  otherwise we pick Cr.
     */
    protected override
    def recheckApplication(tree: Apply, qualType: Type, funType: MethodType, argTypes: List[Type])(using Context): Type =
      val instArgs =
        // Improve the argument types with which the method type is instantiated.
        // If the rechecked argument type is an unboxed capturing type but the previous
        // argument type is a singleton type, use the previous argument type instead.
        // This makes sure path dependent types in the function result are still well-formed.
        // An example is i25613.scala. See i16114.scala for an example why we have to
        // exclude boxed capturing types because this might lose uses stemming from unboxing
        // a function result.
        if argTypes.hasSameLengthAs(tree.args) then
          val argTypes1 = argTypes.zipWithConserve(tree.args):
            case (nuType @ CapturingType(_, _), arg: Tree)
            if arg.tpe.isStable            // stable --> there might be path dependent types with arg as prefix
               && arg.tpe.isTrackableRef   // isTrackableRef --> we can get back original capture set by adaptation
               && !nuType.hasBoxedCapset // !isBoxed --> no risk of losing uses when unboxing in result
              => arg.tpe
            case (nuType, _) => nuType
          if argTypes1 ne argTypes then
            capt.println(i"improve $argTypes to $argTypes1 in $tree")
          argTypes1
        else argTypes
      val resultType = super.recheckApplication(tree, qualType, funType, instArgs)
      applicationResult(resultType, qualType, funType, argTypes, tree.fun.symbol, tree)

    /** The type of an application `tree` of method `meth`, given the instantiated
     *  result type `resultType` of its method type `funType`. See `recheckApplication`
     *  for the rule that is implemented.
     */
    private def applicationResult(resultType: Type, qualType: Type, funType: MethodType,
        argTypes: List[Type], meth: Symbol, tree: Tree)(using Context): Type =
      val appType = resultToAny(resultType, Origin.ResultInstance(_, funType, tree))
      val qualCaptures = qualType.captureSet
      val argCaptures = argTypes.map(_.captureSet)
      appType match
        case appType @ CapturingType(appType1, refs)
        if qualType.exists
            && !qualType.hasBoxedCapset
            && !resultType.hasBoxedCapset
            && !meth.isConstructor
            && !resultType.captureSet.containsResultCapability

            && qualCaptures.mightSubcapture(refs)
            && argCaptures.forall(_.mightSubcapture(refs))
            // No longer needed since we now ensure monotonicity of closure types
            // && !resultType.captureSet.elems.exists(_.derivesFromCapTrait(defn.Caps_Unscoped))
        =>
          val callCaptures = argCaptures.foldLeft(qualCaptures)(_ ++ _)
          appType.derivedCapturingType(appType1, callCaptures)
            .showing(i"narrow $tree: $appType, refs = $refs, qual-cs = ${qualType.captureSet} = $result", capt)
        case appType =>
          appType

    private def isDistinct(xs: List[Type]): Boolean = xs match
      case x :: xs1 => xs1.isEmpty || !xs1.contains(x) && isDistinct(xs1)
      case Nil => true

    /** Handle an application of method `sym` with type `mt` to arguments of types `argTypes`.
     *  This means
     *   - Instantiate result type with actual arguments
     *   - if `sym` is a constructor, refine its type with `refineConstructorInstance`
     */
    override def instantiate(mt: MethodType, argTypes: List[Type], sym: Symbol)(using Context): Type =
      val ownType =
        if !mt.isResultDependent then mt.resType
        else SubstParamsMap(mt, argTypes)(mt.resType)
      def instCls = ownType.finalResultType.classSymbol.asClass
      if sym.needsResultRefinement then
        refineConstructorInstance(ownType, mt, argTypes, instCls)
      else if sym.isSecondaryConstructor then
        // Refine primary constructor instance with a list of arguments of matching
        // length that is constructed as follows:
        //   - If the argument is for a primary constructor parameter named `x`
        //     and there is a secondary constructor parameter carrying an
        //     annotation `@caps.internal.paramAlias("x")`, pick the actual argument
        //     in `argTypes` that corresponds to this secondary constructor parameter.
        //     We assume there can be at most one such secondary constructor parameter.
        //   - Otherwise the argument is NoType.
        instCls.primaryConstructor.info.stripPoly match
          case primaryMt: MethodType =>
            var aliasMap = Map.empty[Name, Type]
            for (param, argType) <- sym.paramSymss.flatten.filter(_.isTerm).lazyZip(argTypes) do
              for
                ann <- param.annotations.filter(_.matches(defn.ParamAliasAnnot))
                name <- ann.argumentConstantString(0)
              do
                aliasMap = aliasMap.updated(name.toTermName, argType)
            val aliasedArgs = instCls.paramGetters.map: param =>
              aliasMap.getOrElse(param.name, NoType)
            refineConstructorInstance(ownType, primaryMt, aliasedArgs, instCls)
          case _ => ownType
      else ownType

    /** Refine the type returned from a constructor as follows:
     *   - remember types of arguments corresponding to tracked parameters in refinements.
     *   - add capture set of instantiated class and capture set of constructor to capture set of result type.
     *  Note: This scheme does not distinguish whether a capture is made by the constructor
     *  only or by a method in the class. Both captures go into the result type. We
     *  could be more precise by distinguishing the two capture sets.
     */
    private def refineConstructorInstance(resType: Type, mt: MethodType, argTypes: List[Type], cls: ClassSymbol)(using Context): Type =

      /** First half of result pair:
       *  Refine the type of a constructor call `new C(t_1, ..., t_n)`
       *  to C{val x_1: T_1, ..., x_m: T_m}
       *  where x_1, ..., x_m are the tracked parameters of C and
       *  T_1, ..., T_m are the types of the corresponding arguments.
       *
       *  Second half: union of initial capture set, all capture sets of arguments
       *  to tracked parameters, and the capture set implied by the fields of the class.
       */
      def addParamArgRefinements(core: Type, initCs: CaptureSet): (Type, CaptureSet) =
        var refined: Type = core
        val implied = cls.creationCapset(core)
        var allCaptures: CaptureSet = initCs ++ implied
        for (getterName, argType) <- mt.paramNames.lazyZip(argTypes) do
          val getter = cls.refiningGetterNamed(getterName)
          if !getter.is(Private) && getter.hasTrackedParts then
            if argType.exists then
              if !getter.is(Tracked) then
                refined = refined.refinedOverride(getterName, argType.unboxed)
                // We can assume unboxed since the use set contributed by field selection is also the capture set
                // So unboxing will not add anything to the use sets.
                // This trick is also the principal reason why we can't make refineConstructorInstance
                // an operation to work on the declared constructor types. We would miss the necessary unboxed that way.
              if getter.hasAnnotation(defn.ConsumeAnnot) then
                () // We make sure in checkClassDef, point (6), that consume parameters don't
                    // contribute to the class capture set ???
              else allCaptures ++= argType.captureSet
            else
              allCaptures ++= cls.mapClassCaptures(core, getter.info.captureSet)
          else
            // consume parameers are not refining, since we do not want to keep the
            // argument reference in the class instance type. But we still need to
            // account for them in the capture set. Therefore we add the non-terminal
            // parts of the capset of their infos to the class instance capset. Terminal
            // parts are already accounted for in capturesImpliedByFields since
            // contributesLocalCapsToClass is true for consume parameters.
            val consumeGetter = cls.consumeGetterNamed(getterName)
            if consumeGetter.exists then
              allCaptures ++= cls.mapClassCaptures(core,
                consumeGetter.info.captureSet.filter(!_.isTerminalCapability))
        (refined, allCaptures)

      /** Augment result type of constructor with refinements and captures.
       *  @param  core   The result type of the constructor
       *  @param  initCs The initial capture set to add, not yet counting capture sets from arguments
       */
      def augmentConstructorType(core: Type, initCs: CaptureSet): Type = core match
        case core: MethodType =>
          // more parameters to follow; augment result type
          core.derivedLambdaType(resType = augmentConstructorType(core.resType, initCs))
        case CapturingType(parent, refs) =>
          // can happen for curried constructors if instantiate of a previous step
          // added capture set to result.
          augmentConstructorType(parent, initCs ++ refs)
        case _ =>
          val (refined, cs) = addParamArgRefinements(core, initCs)
          refined.capturing(cs)

      augmentConstructorType(resType, cls.mapClassCaptures(resType, cls.useSet))
        .showing(i"constr type $mt with $argTypes%, % in $cls = $result", capt)
    end refineConstructorInstance

    /** Recheck type applications:
     *   - Map existential captures in result to new local `any`s
     *   - include captures of called methods in environment
     *   - don't allow `any` to appear covariantly in type arguments
     *   - special handling of `contains[A, B]` calls
     */
    override def recheckTypeApply(tree: TypeApply, pt: Type)(using Context): Type = {
      val meth = tree.fun match
        case fun @ Select(qual, nme.apply) => qual.symbol.orElse(fun.symbol)
        case fun => fun.symbol
      def methDescr = if meth.exists then i"$meth's type " else ""

      markFreeTypeArgs(tree.fun, meth, tree.args)

      val funType = super.recheckTypeApply(tree, pt)
      val res = resultToAny(funType, Origin.ResultInstance(_, funType, tree))
      includeCallCaptures(tree.symbol, res, tree)
      checkContains(tree)
      res
    }

    /** Check that capture set of type argument subcaptures capture set of bounds.
     *  We don't check if
     *   - the bound is exactly any since that is capture polymorphic top, or
     *   - the bound is FromJavaObject (the `Object` bound of Java type parameters),
     *     which is the capture polymorphic top for Java interop, or
     *   - the bound is singleton, since that's not a "real" bound, or
     *   - the bound capture set has terminal capabilities, since we don't
     *     want to upper-bound capsets by GlobalAny, or
     *   - the bound refers to parameters in the same clause, since we can't
     *     properly check F-bounded occurrences.
     */
    override def recheckTypeArg(arg: Tree, formal: Type, binder: PolyType)(using Context): Type =
      val argType = super.recheckTypeArg(arg, formal, binder)
      val argRefs = argType.captureSet
      val hiBound = formal.bounds.hi
      val boundRefs = hiBound.captureSet
      // Is `hiBound` exactly `Any`, or `FromJavaObject` (Java's `Object` bound)?
      // These are capture polymorphic top types, so they do not constrain arguments.
      val isPolymorphicTop = hiBound.isExactlyAny || hiBound.isFromJavaObject
      val canCheck =
        !isPolymorphicTop && !hiBound.isRef(defn.SingletonClass)
        && !boundRefs.elems.exists:
          case ref: TypeParamRef => ref.binder == binder // F-bounded
          case ref => ref.isTerminalCapability // GlobalCaps cannot constrain arguments
      if canCheck then
        capt.println(i"constrain $arg: ${argType} with $hiBound: $boundRefs")
        val capSetParam =
          if hiBound.derivesFromCapSet then binder.paramInfos.indexWhere(_ eq formal) else -1
        checkSubset(argRefs, boundRefs, arg.srcPos,
          provenance =
            if capSetParam >= 0 then i"\nof capture set parameter ${binder.paramNames(capSetParam)}"
            else i"\nof the type parameter bound ${formal.bounds.hi}")
      argType

    /** Faced with a tree of form `caps.contansImpl[CS, r.type]`, check that `R` is a tracked
     *  capability and assert that `{r} <: CS`.
     */
    def checkContains(tree: TypeApply)(using Context): Unit = tree match
      case ContainsImpl(csArg, refArg) =>
        val cs = csArg.nuType.captureSet
        val ref = refArg.nuType
        capt.println(i"check contains $cs , $ref")
        ref.stripCapturing match
          case ref: Capability if ref.isTracked =>
            checkElem(ref, cs, tree.srcPos)
          case _ =>
            report.error(em"$refArg is not a tracked capability", refArg.srcPos)
      case _ =>

    override def recheckAssign(tree: Assign)(using Context): Type =
      val lhsType = recheck(tree.lhs, LhsProto)
      recheck(tree.rhs, lhsType.widen)
      lhsType match
        case lhsType @ TermRef(qualType, _)
        if !lhsType.symbol.hasAnnotation(defn.UntrackedCapturesAnnot) =>
          checkUpdate(qualType, tree.srcPos)(i"Cannot assign to field ${lhsType.name} of ${qualType.showRef}")
        case _ =>
      defn.UnitType

    /** Recheck Closure node: add the captured vars of the anonymous function
     *  to the result type. See also `recheckClosureBlock` which rechecks the
     *  block containing the anonymous function and the Closure node.
     */
    override def recheckClosure(tree: Closure, pt: Type, forceDependent: Boolean)(using Context): Type =
      val cs = tree.meth.symbol.useSet
      capt.println(i"typing closure $tree with cvs $cs")
      checkSAMClosure(tree)
      super.recheckClosure(tree, pt, forceDependent).capturing(cs)
        .showing(i"rechecked closure $tree / $pt = $result", capt)

    /** If `tree` is a closure that implements a SAM type which is not a function type,
     *  check that the type of its anonymous function is compatible with the type of
     *  the method it implements. The anonymous function will be turned into an
     *  implementation of that method, so it has to meet the conditions for an
     *  overriding method.
     */
    private def checkSAMClosure(tree: Closure)(using Context): Unit =
      if !tree.tpt.isEmpty && !defn.isFunctionType(tree.tpt.tpe) then
        tree.tpt.nuType match
          case SAMType(samType, parent) =>
            val cs = tree.meth.symbol.useSet
            parent.classSymbol match
              case cls: ClassSymbol =>
                for pureBase <- cls.pureBaseClass do
                  checkSubset(cs,
                    CaptureSet.empty.withDescription(i"of pure base class $pureBase"),
                    tree.srcPos)
                if cls.derivesFrom(defn.Caps_Stateful) then
                  parent.possibleSamMethods match
                    case Seq(sam) if !sam.symbol.isUpdateMethod =>
                      checkReadOnlyMethod(cs, sam.symbol, tree.srcPos)
                    case _ =>
              case _ =>
            // The two method types are compared as function types, so that boxes
            // are adapted in the same way as for closures of function types.
            def asFunction(tp: Type) = tp match
              case tp: MethodType => tp.toFunctionType(alwaysDependent = true)
              case _ => tp
            // What is used by unboxing a parameter is charged to the closure.
            checkConformsExpr(
              asFunction(tree.meth.tpe.widen),
              asFunction(samType).capturing(cs),
              tree)
          case _ =>

    /** Recheck a lambda of the form
     *  ```
     *      { def $anonfun(...) = ...; closure($anonfun, ...)}
     *  ```
     */
    override def recheckClosureBlock(mdef: DefDef, expr: Closure, pt: Type)(using Context): Type =
      val anonfun = mdef.symbol

      /** Does `tp` contain capturing types with unsolved capture set variables? */
      def hasCapsetVars(tp: Type) =
        def isVarCapturing(tp: Type) = tp match
          case CapturingType(_, refs) => !refs.isConst
          case _ => false
        tp.existsPart(isVarCapturing, stopAt = StopAt.Package)

      /** Use the capture sets of `tp2` in matching capture set variables in `tp1`.
       *  This is done by copying the elements from `tp2` sets to `tp1` sets
       *  and marking the `tp1` sets as solved.
       */
      def adoptCaptures(tp1: Type, tp2: Type)(using Context): Unit = (tp1.dealias, tp2.dealias) match
        case (CapturingType(parent1, refs1), CapturingType(parent2, refs2)) =>
          if !refs1.isConst && refs2.isConst && refs1.elems.forall(refs2.elems.contains) then
            refs1.asVar.elems = refs2.elems
            refs1.asVar.markSolved(provisional = false)
          adoptCaptures(parent1, parent2)
        case (CapturingType(parent1, refs1), tp2) =>
          if !refs1.isConst && refs1.elems.isEmpty then
            refs1.asVar.markIgnored()
          adoptCaptures(parent1, tp2)
        case (tp1, CapturingType(parent2, _)) =>
          adoptCaptures(tp1, parent2)
        case (FunctionOrMethod(args1, res1), FunctionOrMethod(args2, res2)) =>
          args1.lazyZip(args2).foreach(adoptCaptures)
          adoptCaptures(res1, res2)
        case (AppliedType(fn1, args1), AppliedType(fn2, args2)) =>
          adoptCaptures(fn1, fn2)
          args1.lazyZip(args2).foreach(adoptCaptures)
        case (RefinedType(parent1, _, rinfo1), RefinedType(parent2, _, rinfo2)) =>
          adoptCaptures(parent1, parent2)
          adoptCaptures(rinfo1, rinfo2)
        case _ =>

      def updateResult(tp: Type) = mdef.tpt.updNuType(tp)

      /** Propagate what we know of parameters and results into the closure.
       *  This improves error messages and avoids shortcomings of inference
       *  which cannot infer new quantifiers (i24901.scala is an example).
       */
      def matchParamsAndResult(paramss: List[ParamClause], pt: Type): Unit = paramss match
        case params :: paramss1 => pt.dealias match
          case CapturingType(parent, _) =>
            matchParamsAndResult(paramss, parent)
          case defn.PolyFunctionOf(poly: PolyType) =>
            assert(params.hasSameLengthAs(poly.paramInfos))
            val resType = poly.instantiate(params.map(_.symbol.typeRef))
            if paramss1.isEmpty then
              // Polymorphic function without term parameters: `[T] => R`
              if resType.isValueType && !hasCapsetVars(resType) then updateResult(resType)
            else
              matchParamsAndResult(paramss1, resType)
          case FunctionOrMethod(argTypes, resType) =>
            assert(params.hasSameLengthAs(argTypes), i"$mdef vs $pt, ${params}")
            inContext(ctx.withOwner(anonfun)) {
              // Propagate argument types to parameter types with inferred types
              for case (argType, param: ValDef) <- argTypes.lazyZip(params) do
                param.tpt match
                  case paramTpt: InferredTypeTree =>
                    val localArgType = globalCapToLocal(argType, Origin.Parameter(param.symbol))
                    adoptCaptures(param.symbol.info, localArgType)
                  case _ =>

              // Propagate fully defined result types
              if resType.isValueType && !hasCapsetVars(resType) then
                // Try to update the declared result type of the closure `mdef.tpt` with the expected
                // result type, in order to propagate constraints into the closure.
                // Note: We could use adoptCaptures instead, but this seems to give somewhat worse
                // error messages.
                pt match
                  case RefinedType(_, _, mt: MethodType) =>
                    if !mt.isResultDependent then
                      // If mt is result dependent we could compensate this by
                      // internalizing `resType.substParams(mt, params.tpes)`.
                      // But this tends to give worse error messages, so we refrain
                      // from doing that and don't update the local result type instead.
                      updateResult(Internalize(mt)(resType))
                  case _ =>
                    updateResult(resType)
            }
          case SAMType(mt1, _) =>
            matchParamsAndResult(paramss, mt1.derivedLambdaType(resType = WildcardType))
              // We get failures in stdlib's JavaCollectionWrappers.scala when we
              // match result types against results of SAM methods. Not clear where
              // they come from. We work around this by not passing down the result
              // type of a SAM method.
          case _ =>
        case Nil =>

      openClosures = (anonfun, pt) :: openClosures
        // openClosures is needed for errors but currently makes no difference
        // TODO follow up on this
      try
        capt.println(i"recheck closure block $mdef: ${anonfun.infoOrCompleter}")
        if !anonfun.isCompleted then
          // anonfun is already completed if its parameter and result types do not change in cc.
          matchParamsAndResult(mdef.paramss, pt)
          anonfun.ensureCompleted() // this will recheck def
        else
          recheckDef(mdef, anonfun)
        recheckClosure(expr, pt, forceDependent = true)
      finally
        openClosures = openClosures.tail
    end recheckClosureBlock

    private def canConstrainClosureBody(refs: CaptureSet)(using Context): Boolean =
      refs.isConst && refs != CaptureSet.Fluid && !refs.isProvisionallySolved

    /** If `sym` is an anonymous function with an expected capturing type
     *  that is precise enough to use during rechecking of a closure body,
     *  constrain the use set of the function body to conform to the capture set of
     *  the expected type.
     *
     *  We ignore imprecise expected captures, notably `Fluid` and provisional sets.
     *  We also ignore capsets in by-name wrappers: their captures describe evaluating the
     *  by-name argument, whereas a closure value produced by that evaluation is
     *  checked separately against the by-name result type.
     */
    private def constrainClosureCaptures(sym: Symbol, localSet: CaptureSet)(using Context): Unit =
      openClosures match
        case (`sym`, CapturingType(parent, refs)) :: _ if canConstrainClosureBody(refs) =>
          parent.dealias match
            case defn.ByNameFunction(_) =>
            case FunctionOrMethod(_, _) | SAMType(_, _) =>
              if !localSet.subCaptures(refs) then
                capt.println(i"failure to constrain closure set $localSet against $refs")
            case _ =>
        case _ =>

    /** Add var mirrors to the list of block-local symbols to avoid */
    override def avoidLocals(tp: Type, symsToAvoid: => List[Symbol])(using Context): Type =
      val locals = symsToAvoid
      val varMirrors = locals.collect:
        case local if local.termRef.isLocalMutable => local.varMirror
      super.avoidLocals(tp, varMirrors ++ locals)

    /** An array that is passed as a sequence argument is only read: it is either
     *  wrapped in an immutable sequence or passed to a Java method. So under
     *  strict mutability the expected array type has a read-only capability.
     */
    override protected def seqArgType(formal: Type, toArray: Boolean)(using Context): Type =
      val tp = super.seqArgType(formal, toArray)
      if toArray && tp.isArrayUnderStrictMut then
        globalCapToLocal(CapturingType(tp, CaptureSet(GlobalAny.readOnly)), Origin.Unknown)
      else tp

    /** Elements of a SeqLiteral instantiate a Seq or Array parameter, so they
     *  should be boxed.
     */
    override def seqLiteralElemProto(tree: SeqLiteral, pt: Type, declared: Type)(using Context) =
      super.seqLiteralElemProto(tree, pt, declared).boxed

    /** Recheck val and var definitions:
     *   - disallow `any` in the type of mutable vars.
     *   - for externally visible definitions: check that their inferred type
     *     does not refine what was known before capture checking.
     *   - Interpolate contravariant capture set variables in result type.
     *   - for lazy vals: create a nested environment to track captures (similar to methods)
     */
    override def recheckValDef(tree: ValDef, sym: Symbol)(using Context): Type = {
      val savedEnv = curEnv
      val runInConstructor = !sym.isOneOf(Param | ParamAccessor | Lazy | NonMember)
      try
        if sym.is(Mutable) then
          if !sym.hasAnnotation(defn.UncheckedCapturesAnnot) then
            val addendum = setup.capturedBy.get(sym) match
              case Some(encl) =>
                val enclStr =
                  if encl.isAnonymousFunction then
                    val location = setup.anonFunCallee.get(encl) match
                      case Some(meth) if meth.exists => i" argument in a call to $meth"
                      case _ => ""
                    s"an anonymous function$location"
                  else encl.show
                i"\n\nNote that $sym does not count as local since it is captured by $enclStr"
              case _ =>
                ""
            disallowBadRootsIn(
              tree.tpt.nuType, NoSymbol, i"Mutable $sym", "have type", addendum, sym.srcPos)
          if ccConfig.strictMutability
              && sym.owner.isClass
              && !sym.owner.derivesFrom(defn.Caps_Stateful)
              && !sym.hasAnnotation(defn.UntrackedCapturesAnnot) then
            report.error(
              em"""Mutable $sym is defined in a class that does not extend `Stateful` or `Mutable`.
                  |The variable needs to be annotated with `untrackedCaptures` to allow this.""",
              tree.namePos)

        // Lazy vals need their own environment to track captures from their RHS,
        // similar to how methods work
        if sym.is(Lazy) then
          val localSet = sym.useSet
          if localSet ne CaptureSet.empty then
            curEnv = Env(sym, EnvKind.Regular, localSet, curEnv)
        else if runInConstructor then
          pushConstructorEnv()

        checkInferredResult(super.recheckValDef(tree, sym), tree)
      finally
        if !sym.is(Param) then
          // Parameters with inferred types belong to anonymous methods. We need to wait
          // for more info from the context, so we cannot interpolate. Note that we cannot
          // expect to have all necessary info available at the point where the anonymous
          // function is compiled since we do not propagate expected types into blocks.
          interpolateIfInferred(tree.tpt, sym)

        def declaredCaptures = tree.tpt.nuType.captureSet
        curEnv = savedEnv

        if runInConstructor && savedEnv.owner.isClass then
          // External capabilities in field types are counted as capabilities of the class
          // This is different from captureSetImpliedByFields since the latter produces
          // LocalCaps from inside the class.
          markFree(declaredCaptures, tree, addUseInfo = false)

        sym.owner match
          case cls: ClassSymbol if cls.derivesFrom(defn.Caps_Classifier) =>
            todoAtPostCheck += { () =>
              checkFieldOfClassifiedClass(sym, declaredCaptures, cls, tree.namePos)
            }
          case _ =>
    }

    /** Recheck method definitions:
     *   - check body in a nested environment that tracks uses, in  a nested level,
     *     and in a nested context that knows abaout Contains parameters so that we
     *     can assume they are true.
     *   - for externally visible definitions: check that their inferred type
     *     does not refine what was known before capture checking.
     *   - Interpolate contravariant capture set variables in result type unless
     *     def is anonymous.
     */
    /** The definitions of the methods that are currently rechecked */
    private val enclosingDefs = util.EqHashMap[Symbol, DefDef]()

    /** The expected type of a returned expression is the type of the result type tree of
     *  the method, like for the last expression of the method's body. We cannot use the
     *  result type in the method's info, since there a root capability of the result type
     *  is mapped to a bound `fresh`, which does not subsume any capabilities.
     *  Context function types are excluded since they need to be instantiated.
     */
    override protected def returnProto(meth: Symbol)(using Context): Type =
      enclosingDefs.lookup(meth) match
        case tree: DefDef if tree.tpt.hasNuType && !defn.isContextFunctionType(tree.tpt.nuType) => tree.tpt.nuType
        case _ => super.returnProto(meth)

    override def recheckDefDef(tree: DefDef, sym: Symbol)(using Context): Type =
      if Synthetics.isExcluded(sym) then sym.info
      else {
        val saved = curEnv
        enclosingDefs(sym) = tree
        val localSet = sym.useSet
        if sym.isAnonymousFunction && !localSet.isConst then
          constrainClosureCaptures(sym, localSet)
        if localSet ne CaptureSet.empty then
          curEnv = Env(sym, EnvKind.Regular, localSet, curEnv)

        // ctx with AssumedContains entries for each Contains parameter
        val bodyCtx =
          var ac = CaptureSet.assumedContains
          for paramSyms <- sym.paramSymss do
            for case ContainsParam(cs, ref) <- paramSyms do
              ac = ac.updated(cs, ac.getOrElse(cs, SimpleIdentitySet.empty) + ref)
          if ac.isEmpty then ctx
          else ctx.withProperty(CaptureSet.AssumedContains, Some(ac))

        try checkInferredResult(super.recheckDefDef(tree, sym)(using bodyCtx), tree)
        finally
          if !sym.isAnonymousFunction then
            // Anonymous functions propagate their type to the enclosing environment
            // so it is not in general sound to interpolate their types.
            interpolateIfInferred(tree.tpt, sym)
          else if sym.info.hasCapInResult then
            // If the info has an `any` in its result, this would be propagated
            // into the function type tp ensure monotonicity. We should do this
            // only if the _body_ of the lambda has an `any` in its type, not
            // if the `any` just came from the expected type. So if there is an `any`
            // in the expected type we sharpen the declared type to be the body's type.
            // Why not sharpen unconditionally? This would also overwrite `fresh`
            // with the body's type, and thereby make it impossible to define lambdas
            // that return fresh results.
            tree.tpt.updNuType(tree.rhs.nuType)
          enclosingDefs.remove(sym)
          curEnv = saved
      }

    /** Check for member definitions with inferred types:
     *
     *  If a val has an inferred type with a terminal capability in its capture set,
     *  check that this capability is subsumed by the capset that was inferred
     *  for the class from its other fields via `captureSetImpliedByFields`.
     *  That capset is defined to take into account all fields but is computed
     *  only from fields with explicitly given types in order to avoid cycles.
     *  See comment on Setup.fieldsWithExplicitTypes. So we have to make sure
     *  that fields with inferred types would not change that capset.
     *  REPL wrapper objects are exempt since they are invisible to the user
     *  and should not impose explicit type requirements on REPL definitions.
     */
    def checkInferredResult(tp: Type, tree: ValOrDefDef)(using Context): Type = {
      val sym = tree.symbol

      def covers(classCapset: CaptureSet, fieldClassifiers: List[ClassSymbol]): Boolean =
        fieldClassifiers.forall: cls =>
          classCapset.elems.exists:
            case localCap: LocalCap => cls.isSubClass(localCap.hiddenSet.classifier)
            case _ => false

      tree.tpt match
        case tpt: InferredTypeTree =>
          def isToplevelDefsInEmptyPackage(cls: Symbol) =
            cls.isPackageObject && cls.enclosingPackageClass.isEmptyPackage
          if sym.owner.isClass
              && !isToplevelDefsInEmptyPackage(sym.owner)
              && !sym.owner.name.isReplWrapperName // REPL wrappers are invisible to the user
              && contributesLocalCapToClass(sym)
              && !CaptureSet.isAssumedPure(sym)
          then
            todoAtPostCheck += { () =>
              val cls = sym.owner.asClass
              val fieldClassifiers = sym.classifiersOfLocalCapsInInfo
              val classCapset = cls.creationCapset()
              if !covers(classCapset, fieldClassifiers) then
                report.error(
                  em"""$sym needs an explicit type because it captures a root capability in its type ${tree.tpt.nuType}.
                      |Fields capturing a root capability need to be given an explicit type unless the capability is already
                      |subsumed by the computed capability of the enclosing class.""",
                tpt.srcPos)
            }
        case _ =>
      tp
    }

    /** Check that field `fld` with type `cs` only captures capabilities that conform to
     *  the classifier of `cls`.
     */
    def checkFieldOfClassifiedClass(fld: Symbol, cs: CaptureSet, cls: ClassSymbol, pos: SrcPos)(using Context): Unit =
      if !fld.name.is(WildcardParamName) && !cs.elems.isEmpty then
        val clsClassifier = cls.classifier
        if !clsClassifier.isTopClassifier then
          for ref <- cs.elems do
            //println(i"checking $fld: $ref, ${ref.transClassifiers}, ${cs.transClassifiers} / ${cs.isConst}")
            def fail(classified: String) =
              val captures =
                if ref.isTerminalCapability then ""
                else i" captures ${ref.showAsCapability} which"
              report.error(
                em"""$fld's type ${fld.info}$captures is $classified,
                    |but it is a field of $cls which is classied as ${clsClassifier.typeRef}.
                    |Field classifiers have to conform to the classifier of the containing class.""",
                pos)
            ref.transClassifiers match
              case Classifiers.Unclassified =>
                fail("unclassified")
              case Classifiers.ClassifiedAs(cs) =>
                for c <- cs do
                  if !c.derivesFrom(clsClassifier) then
                    fail(i"classified as ${c.typeRef}")
              case _ =>

    /** Check: If `cls` is externally visible and has fields with `any` types, it must
     *  extend Capability.
     */
    def checkFieldCaptures(cls: ClassSymbol)(using Context): Unit =
      val capFields = cls.capturesImpliedByFields(cls.appliedRef).fields
      if !cls.isExemptFromExplicitChecks
          && !cls.derivesFromCapability
          && capFields.nonEmpty
      then
        val fields =
          if capFields.length == 1
          then i"a field `${capFields.head.name}` with `any` in its type"
          else i"fields `${capFields.map(_.name).mkString("`, `")}` with `any` in their types"
        if cls.isPackageObject then
          report.error(em"$fields need to be put in an object that extends Capability", capFields.head.srcPos)
        else
          report.error(em"$cls needs to extend Capability since it has $fields.", cls.srcPos)

    /** The normal rechecking if `sym` was already completed before */
    override def skipRecheck(sym: Symbol)(using Context): Boolean =
      completed.contains(sym)

    /** Check a ValDef or DefDef as an action performed in a completer. Since
     *  these checks can appear out of order, we need to first create the correct
     *  environment for checking the definition.
     */
    def completeDef(tree: ValOrDefDef, sym: Symbol, completer: LazyType)(using Context): Unit =
      val saved = curEnv
      try
        // Setup environment to reflect the new owner.
        val envForOwner: Map[Symbol, Env] = curEnv.outersIterator
          .map(e => (e.owner, e))
          .toMap
        def restoreEnvFor(sym: Symbol): Env =
          if definesEnv(sym) then
            val localSet = sym.useSet
            if localSet eq CaptureSet.empty then rootEnv
            else envForOwner.get(sym) match
              case Some(e) => e
              case None => Env(sym, EnvKind.Regular, localSet, restoreEnvFor(sym.owner))
          else restoreEnvFor(sym.owner)
        curEnv = restoreEnvFor(sym.owner)
        capt.println(i"Complete $sym in ${curEnv.outersIterator.toList.map(_.owner)}")
        try recheckDef(tree, sym)
        finally completed += sym
      finally
        curEnv = saved

    override def recheckTypeDef(tree: TypeDef, sym: Symbol)(using Context): Type =
      try super.recheckTypeDef(tree, sym)
      finally completed += sym

    /** Recheck classDef by enforcing the following class-specific capture set relations:
     *   1. The capture set of a class includes the capture sets of its parents.
     *   2. The capture set of the self type of a class includes the capture set of the class.
     *   3. The capture set of the self type of a class includes the capture set of every class
     *      parameter, unless the parameter is marked @constructorOnly or @untrackedCaptures.
     *   4. If the class extends a pure base class, the capture set of the self type must be empty.
     *   5. Check that trait parents represented as applied types don't have `any` in their
     *      type arguments. Charge deep capture sets of type arguments to non-reserved typevars
     *      to the environment. Other generic parents are represented as TypeApplys, where the
     *      same check is already done in the TypeApply.
     *   6. Check that capture sets of fields are compatibe with declared extensions of
     *      the class.
     */
    override def recheckClassDef(tree: TypeDef, impl: Template, cls: ClassSymbol)(using Context): Type =
      val localSet = cls.useSet

      // (1) Capture set of a class includes the capture sets of its parents
      for parent <- impl.parents do // (1)
        checkSubset(parent.tpe.classSymbol.useSet, localSet, parent.srcPos,
          provenance = i"\nof the references allowed to be captured by $cls")

      val saved = curEnv
      curEnv = Env(cls, EnvKind.Regular, localSet, curEnv)
      try
        // (2) Capture set of self type includes capture set of class
        val thisSet = cls.classInfo.selfType.captureSet.withDescription(i"of the self type of $cls")
        withGlobalCapAsRoot: // OK? We need this here since self types use GlobalAny instead of a LocalCap
          checkSubset(localSet, thisSet, tree.srcPos)

        // (3) Capture set of self type includes capture sets of tracked parameters
        for param <- cls.paramGetters do
          if param.isTrackedParamAccessor then
            withGlobalCapAsRoot: // OK? We need this here since self types use GlobalAny instead of a LocalCap
              checkSubset(param.termRef.captureSet, thisSet, param.srcPos)

        // (3b) Capture set of self type covers creation capture set (including fresh)
        withGlobalCapAsRoot:
          checkSubset(cls.creationCapset(), thisSet, tree.srcPos)

        // (4) If class extends Pure, capture set of self type is empty
        for pureBase <- cls.pureBaseClass do // (4)
          def selfTypeTree = impl.self.tpt.orElse(tree) // Use class tree if self type tree is missing
          checkSubset(thisSet,
            CaptureSet.empty.withDescription(i"of pure base class $pureBase"),
            selfTypeTree.srcPos)

        // (5) Check AppliedType parents
        for case tpt: TypeTree <- impl.parents do
          tpt.tpe match
            case AppliedType(fn, args) =>
              markFreeTypeArgs(tpt, fn.typeSymbol, args.map(TypeTree(_)))
            case _ =>

        checkFieldCaptures(cls)

        super.recheckClassDef(tree, impl, cls)
      finally
        if cls.is(ModuleClass) then
          interpolate(cls.sourceModule.info, cls.sourceModule)
        else
          capt.println(i"Use set of $cls = ${cls.useSet}, self type: ${cls.classInfo.selfType}")
        completed += cls
        curEnv = saved
    end recheckClassDef

    /** If type is of the form `T @requiresCapability(x)`,
     *  mark `x` as free in the current environment. This is used to require the
     *  correct `CanThrow` capability when encountering a `throw`.
     */
    override def recheckTyped(tree: Typed)(using Context): Type =
      tree.tpt.tpe match
        case AnnotatedType(_, annot) if annot.symbol == defn.RequiresCapabilityAnnot =>
          annot.tree match
            case Apply(_, cap :: Nil) =>
              markFree(cap.symbol, tree)
            case _ =>
        case _ =>
      super.recheckTyped(tree)

    /** Under the sealed policy and with saferExceptions, disallow `any` in the
     *  result type of a try
     */
    override def recheckTry(tree: Try, pt: Type)(using Context): Type =
      val tryOwner = Setup.firstCanThrowEvidence(tree.expr) match
        case Some(vd) => vd.symbol.owner
        case None => ctx.owner
      val bodyType = inContext(ctx.withOwner(tryOwner)):
        recheck(tree.expr, pt)
      val tp = recheckTryRest(bodyType, tree.cases, tree.finalizer, pt)
      if Feature.enabled(Feature.saferExceptions) then
        disallowBadRootsIn(tp, ctx.owner,
          "The result of `try`", "have type",
          "\nThis is often caused by a locally generated exception capability leaking as part of its result.",
          tree.srcPos)
      tp

    /** If environment is owned by a class, run in a new environment owned by
     *  its primary constructor instead.
     */
    def pushConstructorEnv()(using Context): Unit =
      if curEnv.owner.isClass then
        val constr = curEnv.owner.primaryConstructor
        if constr.exists then
          curEnv = Env(constr, EnvKind.Regular, constr.useSet, curEnv)

    override def recheckStat(stat: Tree)(using Context): Unit =
      val saved = curEnv
      if !stat.isInstanceOf[MemberDef] then
        pushConstructorEnv()
      try recheck(stat)
      finally curEnv = saved

    /** The main recheck method does some box adapation for all nodes:
     *   - If expected type `pt` is boxed and the tree is a lambda or a reference,
     *     don't propagate free variables.
     *   - If the expected type is not boxed but the result type is boxed,
     *     simulate an unboxing by adding all references in the boxed capture set
     *     of the result type to the current environment.
     */
    override def recheck(tree: Tree, pt: Type = WildcardType)(using Context): Type =
      val saved = curEnv
      tree match
        case _: RefTree | closureDef(_) if pt.isBoxed =>
          curEnv = Env(curEnv.owner, EnvKind.Boxed,
            CaptureSet.Var(curEnv.owner), curEnv)
        case _ =>
      val res =
        printOnAssertionError(i"error while rechecking $tree against $pt"):
          try
            if capt eq noPrinter then
              super.recheck(tree, pt)
            else
              trace.force(i"rechecking $tree with pt = $pt", recheckr, show = true):
                super.recheck(tree, pt)
          finally curEnv = saved
      if tree.isTerm && !pt.isBoxed && pt != LhsProto then
        markFree(res.boxedCaptureSet, tree)
      res
    end recheck

    // ------------------ Adaptation -------------------------------------
    //
    // Adaptations before checking conformance of actual vs expected:
    //
    //   - Convert function to dependent function if expected type is a dependent function type
    //     (c.f. alignDependentFunction).
    //   - Relax expected capture set containing `this.type`s by adding references only
    //     accessible through those types (c.f. addOuterRefs, also #14930 for a discussion).
    //   - Adapt box status and environment capture sets by simulating box/unbox operations.

    private inline val debugSuccesses = false

    type BoxErrors = mutable.ListBuffer[Message] | Null

    /** Addendas for error messages that show where we have under-approximated by
     *  mapping of a capability in contravariant position to the empty set because
     *  the original result type of the map was not itself a capability.
     */
    private def addApproxAddenda(using Context): TypeAccumulator[List[Note]] =
      new TypeAccumulator:
        def apply(notes: List[Note], t: Type) = t match
          case CapturingType(t, CaptureSet.EmptyWithProvenance(ref, mapped)) =>
            /* val (origCore, kind) = original match
              case tp @ AnnotatedType(parent, ann) if ann.hasSymbol(defn.ReachCapabilityAnnot) =>
                (parent, " deep")
              case _ =>
                (original, "")*/
            Note:
                i"""
                   |
                   |Note that a capability $ref in a capture set appearing in contravariant position
                   |was mapped to $mapped which is not a capability. Therefore, it was under-approximated to the empty set."""
            :: notes
          case _ =>
            foldOver(notes, t)

    /** Massage `actual` and `expected` types before checking conformance.
     *  Massaging is done by the methods following this one:
     *   - align dependent function types and add outer references in the expected type
     *   - adapt boxing in the actual type
     *  If the resulting types are not compatible, try again with an actual type
     *  where local capture roots are instantiated to root variables.
     */
    override def checkConformsExpr(actual: Type, expected: Type, tree: Tree, notes: List[Note])(using Context): Type =
      printOnAssertionError(i"error while checking $tree: $actual against $expected"):
        testAdapted(actual, expected, tree, notes)(err.typeMismatch)

    private def findImpureUpperBound(tp: Type)(using Context): Type = tp match
      case _: SingletonType => findImpureUpperBound(tp.widen)
      case tp: TypeRef if tp.symbol.isAbstractOrParamType =>
        tp.info match
          case TypeBounds(_, hi) if hi.isBoxed => hi
          case TypeBounds(_, hi) => findImpureUpperBound(hi)
          case _ => NoType
      case AndType(tp1, tp2) =>
        // Widen each operand that has an impure upper bound to that bound
        val hi1 = findImpureUpperBound(tp1)
        val hi2 = findImpureUpperBound(tp2)
        if hi1.exists || hi2.exists then hi1.orElse(tp1) & hi2.orElse(tp2)
        else NoType
      case _ => NoType

    inline def testAdapted(actual: Type, expected: Type, tree: Tree, notes: List[Note])
        (fail: (Tree, Type, List[Note]) => Unit)(using Context): Type = {

      var expected1 = alignDependentFunction(expected, actual.stripCapturing)
      val falseDeps = expected1 ne expected
      val actual1 =
        if expected.stripCapturing.isInstanceOf[SelectionProto] then
          // If the expected type is a `SelectionProto`, we should be careful about cases when
          // the actual type is a type parameter (for instance, `X <: box IO^`).
          // If `X` were not widen to reveal the boxed type, both sides are unboxed and thus
          // no box adaptation happens. But it is unsound: selecting a member from `X` implicitly
          // unboxes the value.
          //
          // Therefore, when the expected type is a selection proto, we conservatively widen
          // the actual type to strip type parameters.
          val hi = findImpureUpperBound(actual)
          if !hi.exists then actual else hi
        else actual
      val actualBoxed = adapt(actual1, expected1, tree)
      //println(i"check conforms $actualBoxed <<< $expected1")

      if actualBoxed eq actual then
        // Only `addOuterRefs` when there is no box adaptation
        expected1 = addOuterRefs(expected1, actual, tree.srcPos)

      def nestedLambdas(mdef: DefDef): List[Symbol] =
        mdef.symbol :: mdef.rhs.match
          case closureDef(mdef1) => nestedLambdas(mdef1)
          case _ => Nil

      /** Try to convert ResultCaps that are classified as Unscoped
       *  back to local caps, if they were generated as parts of the types
       *  of closures. I.e. a closure such as
       *
       *      () => Ref()
       *
       *  is initially given type `() -> Ref^{fresh}`. This means it could not
       *  be passed to a method `withFile` declared as `withFile[T](op: File^ => T)`.
       *  By adapting its type to `() => Ref^` we make it fit. Test cases are in
       *  ref-with-file.scala and lambda-fresh.scala.
       */
      def existentialWiden(notes: List[Note]): Type =
        tree match
        case closureDef(mdef) =>
          val mappable =
            for
              case IncludeFailure(cs, rc: ResultCap, _) <- notes
              if rc.classifier.derivesFrom(defn.Caps_Unscoped)
                && nestedLambdas(mdef).contains(rc.primaryResultCap.origin.ccOwner.enclosingMethod)
            yield rc
          if mappable.isEmpty then NoType
          else
            val core = RetractResult(SimpleIdentitySet(mappable*))(actual)
            core.capturing(core.impliedLambdaCaptures)
              .showing(i"try existential widen $actual to $result", capt)
        case _ => NoType

      def tryType(actualBoxed: Type)(alt: List[Note] => Type): Type = {
        TypeComparer.compareResult(isCompatible(actualBoxed, expected1)) match
          case TypeComparer.CompareResult.Fail(cmpNotes) => alt(cmpNotes)
          case _ =>
            if debugSuccesses then tree match
              case Ident(_) =>
                println(i"SUCCESS $tree for $actual <:< $expected:\n${TypeComparer.explained(_.isSubType(actualBoxed, expected1))}")
              case _ =>
            actualBoxed
      }

      def tryAltType(altActual: Type)(alt: => Type): Type =
        if altActual.exists && (altActual ne actual)
        then
          val altActualBoxed = adapt(altActual, expected1, tree)
          tryType(altActualBoxed)(_ => alt)
        else alt

      tryType(actualBoxed): cmpNotes =>
        // When the actual type is a named type, and the previous attempt failed, try to widen the named type
        // and try another time. This is useful for cases like:
        //
        //    def id[X <: box IO^{a}](x: X): IO^{a} = x
        //
        // When typechecking the body, we need to show that `(x: X)` can be typed at `IO^{a}`.
        // In the first attempt, since `X` is simply a parameter reference, we treat it as non-boxed and perform
        // no box adptation. But its upper bound is in fact boxed, and adaptation is needed for typechecking the body.
        // In those cases, we widen such types and try box adaptation another time.
        tryAltType(findImpureUpperBound(actual)):
          tryAltType(existentialWiden(cmpNotes)):
            capt.println(i"conforms failed for ${tree}: $actual vs $expected")
            if falseDeps then expected1 = unalignFunction(expected1)
            val toAdd0 = notes ++ cmpNotes
            val toAdd1 = addApproxAddenda(toAdd0, expected1)
            val failTree =
              if definedSym(tree).exists then tree
              else tree.withType(actualBoxed)
            fail(failTree, expected1, toAdd1)
            actual
    }

    /** Turn `expected` into a dependent function when `actual` is dependent. */
    private def alignDependentFunction(expected: Type, actual: Type)(using Context): Type =
      def recur(expected: Type): Type = expected.dealias match
        case expected @ CapturingType(eparent, refs) =>
          expected.derivedCapturingType(recur(eparent), refs)
        case expected @ defn.FunctionOf(args, resultType, isContextual)
        if defn.isNonRefinedFunction(expected) =>
          actual match
            case defn.RefinedFunctionOf(rinfo: MethodType) =>
              depFun(args, resultType, isContextual, rinfo.paramNames)
            case _ => expected
        case expected @ defn.RefinedFunctionOf(einfo: MethodType)
        if einfo.allParamNamesSynthetic =>
          actual match
            case defn.RefinedFunctionOf(ainfo: MethodType)
            if !ainfo.allParamNamesSynthetic && ainfo.paramNames.hasSameLengthAs(einfo.paramNames) =>
              einfo.derivedLambdaType(paramNames = ainfo.paramNames)
                .toFunctionType(alwaysDependent = true)
            case _ => expected
        case _ => expected
      recur(expected)

    private def unalignFunction(tp: Type)(using Context): Type = tp match
      case tp @ CapturingType(parent, refs) =>
        tp.derivedCapturingType(unalignFunction(parent), refs)
      case defn.RefinedFunctionOf(mt) =>
        mt.toFunctionType(alwaysDependent = false)
      case _ =>
        tp

    /** For the expected type, implement the rule outlined in #14390:
     *   - when checking an expression `a: Ta^Ca` against an expected type `Te^Ce`,
     *   - where the capture set `Ce` contains Cls.this,
     *   - and where all method definitions enclosing `a` inside class `Cls`
     *     have only pure parameters,
     *   - add to `Ce` all references to variables or this-references in `Ca`
     *     that are outside `Cls`. These are all accessed through `Cls.this`,
     *     so we can assume they are already accounted for by `Ce` and adding
     *     them explicitly to `Ce` changes nothing.
     *   - To make up for this, we also add these variables to the capture set of `Cls`,
     *     so that all instances of `Cls` will capture these outer references.
     *  So in a sense we use `{Cls.this}` as a placeholder for certain outer captures.
     *  that we needed to be subsumed by `Cls.this`.
     */
    private def addOuterRefs(expected: Type, actual: Type, pos: SrcPos)(using Context): Type =

      def isPure(info: Type): Boolean = info match
        case info: PolyType => isPure(info.resType)
        case info: MethodType => info.paramInfos.forall(_.captureSet.isAlwaysEmpty) && isPure(info.resType)
        case _ => true

      def isPureContext(owner: Symbol, limit: Symbol): Boolean =
        if owner == limit then true
        else if !owner.exists then false
        else isPure(owner.info) && isPureContext(owner.owner, limit)

      // Augment expected capture set `erefs` by all references in actual capture
      // set `arefs` that are outside some `C.this.type` reference in `erefs` for an enclosing
      // class `C`. If an added reference is not a ThisType itself, add it to the capture set
      // (i.e. use set) of the `C`. This makes sure that any outer reference implicitly subsumed
      // by `C.this` becomes a capability of every instance of `C`.
      def augment(erefs: CaptureSet, arefs: CaptureSet): CaptureSet =
        (erefs /: erefs.elems): (erefs, eref) =>
          eref match
            case eref: ThisType if isPureContext(ctx.owner, eref.cls) =>
              val outerRefs = arefs.filter: aref =>
                eref.cls.isProperlyContainedIn(aref.pathOwner)
              // Include implicitly added outer references in the capture set of the class of `eref`.
              for outerRef <- outerRefs.elems do
                if !erefs.elems.contains(outerRef)
                    && !outerRef.pathRoot.isInstanceOf[ThisType]
                    // we don't need to add outer ThisTypes as these are anyway added as path
                    // prefixes at the use site. And this exemption is required since capture sets
                    // of non-local classes are always empty, so we can't add an outer this to them.
                then
                  checkElem(outerRef, eref.cls.useSet, pos,
                    provenance =
                      i""" of the enclosing class ${eref.cls}.
                         |The reference was included since we tried to establish that $arefs <: $erefs""")
              erefs ++ outerRefs
            case _ =>
              erefs

      expected match
        case CapturingType(ecore, erefs) =>
          val erefs1 = augment(erefs, actual.captureSet)
          if erefs1 ne erefs then
            capt.println(i"augmented $expected from ${actual.captureSet} --> $erefs1")
          expected.derivedCapturingType(ecore, erefs1)
        case _ =>
          expected
    end addOuterRefs

    /** A debugging method for showing the envrionments during capture checking. */
    private def debugShowEnvs()(using Context): Unit =
      def showEnv(env: Env): String = i"Env(${env.owner}, ${env.kind}, ${env.captured})"
      val sb = StringBuilder()
      @annotation.tailrec def walk(env: Env): Unit =
        if !env.isRoot then
          sb ++= showEnv(env)
          sb ++= "\n"
          walk(env.outer)
      sb ++= "===== Current Envs ======\n"
      walk(curEnv)
      sb ++= "===== End          ======\n"
      println(sb.result())

    /** Adapt `actual` type to `expected` type by inserting boxing and unboxing conversions
     *
     *  @param alwaysConst  always make capture set variables constant after adaptation
     */
    def adaptBoxed(actual: Type, expected: Type, tree: Tree, covariant: Boolean, alwaysConst: Boolean)(using Context): Type =

      def recur(actual: Type, expected: Type, covariant: Boolean): Type =

        /** Adapt the inner shape type: get the adapted shape type, and the capture set leaked during adaptation
         *  @param boxed   if true we adapt to a boxed expected type
         */
        def adaptShape(actualShape: Type, boxed: Boolean): (Type, CaptureSet) = actualShape match
          case FunctionOrMethod(aargs, ares) =>
            val saved = curEnv
            curEnv = Env(
              curEnv.owner,
              if boxed then EnvKind.Boxed else EnvKind.NestedInOwner,
              CaptureSet.Var(curEnv.owner),
              if boxed then null else curEnv)
            try
              val (eargs, eres) = expected.dealias.stripCapturing match
                case FunctionOrMethod(eargs, eres) => (eargs, eres)
                case _ => (aargs.map(_ => WildcardType), WildcardType)
              val aargs1 = aargs.zipWithConserve(eargs):
                recur(_, _, !covariant)
              val ares1 = recur(ares, eres, covariant)
              val resTp =
                if (aargs1 eq aargs) && (ares1 eq ares) then actualShape // optimize to avoid redundant matches
                else actualShape.derivedFunctionOrMethod(aargs1, ares1)
              curEnv.captured match
                case cs: CaptureSet.Var => cs.markSolved(provisional = true)
                case _ =>
              (resTp, curEnv.captured)
            finally curEnv = saved
          case _ =>
            (actualShape, CaptureSet())
        end adaptShape

        //val adaptStr = i"adapting $actual ${if covariant then "~~>" else "<~~"} $expected"
        //println(adaptStr)

        // Get wildcards out of the way
        expected match
          case _: WildcardType => return actual
          case _ =>

        actual match
          case actual @ FlexibleType(hi) =>
            return actual.derivedFlexibleType(recur(hi, expected, covariant))
          case actual: (AppliedType | MatchType) =>
            // Adapt a reducible match type according to its reduct, since the reduct
            // can be boxed. E.g. `Fst[(box C^{c}, Int)]` reduces to `box C^{c}`.
            val reduced = actual.tryNormalize
            if reduced.exists then
              val adapted = recur(reduced, expected, covariant)
              return if adapted eq reduced then actual else adapted
          case AndType(tp1 @ CapturingType(parent1, refs1), tp2 @ CapturingType(parent2, refs2))
          if tp1.isBoxed == tp2.isBoxed =>
            // Pull out capture sets of intersections, so that they can be unboxed.
            // E.g. `box () ->{x} Unit & box () ->{y} Unit` arises from instantiating `T & U`.
            return recur(
              CapturingType(AndType(parent1, parent2), refs1 ** refs2, tp1.isBoxed),
              expected, covariant)
          case actual @ OrType(tp1 @ CapturingType(parent1, refs1), tp2 @ CapturingType(parent2, refs2))
          if tp1.isBoxed == tp2.isBoxed =>
            return recur(
              CapturingType(OrType(parent1, parent2, actual.isSoft), refs1 ++ refs2, tp1.isBoxed),
              expected, covariant)
          case _ =>

        /** The shape of a boxed intersection type: Strip the capture sets of its
         *  operands, so that their boxes do not stay in place when the intersection
         *  is unboxed. An example of such a type is the result type `x.type & T` of
         *  `nn` where `T` is instantiated to a boxed type.
         */
        def intersectionShape(tp: Type): Type = tp match
          case tp: AndType => tp.derivedAndType(intersectionShape(tp.tp1), intersectionShape(tp.tp2))
          case _ => tp.stripCapturing

        // Decompose the actual type into the inner shape type, the capture set and the box status
        val actualShape =
          if actual.isFromJavaObject then actual
          else actual match
            case actual: AndType if actual.hasBoxedCapset => intersectionShape(actual)
            case _ => actual.stripCapturing
        val actualIsBoxed = actual.hasBoxedCapset
          // We also need to do adapation if acual has nested boxed capture sets
          // See neg-custom-args/captures/box-adapt-cov.scala for a test case where
          // there would be a spurious 3rd error if we only adapt if the toplevel capset of
          // actual is boxed.

        // A box/unbox should be inserted, if the actual box status mismatches with the expectation
        val needsAdaptation = actualIsBoxed != expected.isBoxed
        // Whether to insert a box or an unbox?
        val insertBox = needsAdaptation && covariant != actualIsBoxed

        // Adapt the inner shape type: get the adapted shape type, and the capture set leaked during adaptation
        val (adaptedShape, leaked) = adaptShape(actualShape, insertBox)

        // Capture set of the term after adaptation
        val captures =
          val cs = actual.captureSet
          if covariant then cs ++ leaked
          else
            if !leaked.subCaptures(cs) then
              report.error(
                em"""$expected cannot be box-converted to ${actual.capturing(leaked)}
                    |since the additional capture set $leaked resulting from box conversion is not allowed in $actual""", tree.srcPos)
            cs

        def adaptedType(resultBoxed: Boolean) =
          if (adaptedShape eq actualShape) && leaked.isAlwaysEmpty && actualIsBoxed == resultBoxed
          then actual
          else adaptedShape
            .capturing(if alwaysConst then CaptureSet(captures.elems) else captures)
            .forceBoxStatus(resultBoxed)

        if needsAdaptation && !insertBox then // we are unboxing
          val criticalSet =          // the set with which we unbox
            if covariant then
              if expected.expectsReadOnly && actual.derivesFromStateful
              then captures.readOnly
              else captures
            else expected.captureSet     // contravarant: we unbox with captures of epected type
            //debugShowEnvs()
          markFree(criticalSet, tree)

        // Compute the adapted type.
        // The result is boxed if actual is boxed and we don't need to adapt,
        // or if actual is unboxed and we do need to adapt.
        val resultIsBoxed = actualIsBoxed != needsAdaptation
        if (adaptedShape eq actualShape) && leaked.isAlwaysEmpty && actualIsBoxed == resultIsBoxed
          then actual
          else adaptedShape
            .capturing(if alwaysConst then CaptureSet(captures.elems) else captures)
            .forceBoxStatus(resultIsBoxed)
      end recur

      recur(actual, expected, covariant)
    end adaptBoxed

    /** If actual is a tracked Capability `a` and widened is a capturing type T^C,
     *  improve `T^C` to `T^{a}`, following the VAR rule of CC.
     *  TODO: We probably should do this also for other top-level occurrences of captures
     *  E.g.
     *    class Foo { def a: C^{io}; val def: C^{async} }
     *    val foo: Foo^{io, async}
     *  Then
     *    foo: Foo { def a: C^{foo}; def b: C^{foo} }^{foo}
     */
    private def improveCaptures(widened: Type, prefix: Type)(using Context): Type = prefix match
      case ref: Capability if ref.isTracked =>
        widened match
          case widened @ CapturingType(p, refs)
          if ref.singletonCaptureSet.mightSubcapture(refs) && !widened.isBoxed =>
            widened.derivedCapturingType(p, ref.singletonCaptureSet)
              .showing(i"improve $widened to $result", capt)
          case _ => widened
      case _ => widened

    /** An actual singleton type, possibly with a capture set, should not be widened
     *  if the expected type is a LhsProto, or a singleton type, or a path selection
     *  with a stable value
     */
    private def noWiden(actual: Type, expected: Type)(using Context): Boolean =
      actual.stripCapturing.isSingleton
      && expected.match
          case expected: PathSelectionProto => !expected.selector.isOneOf(UnstableValueFlags)
          case _ => expected.stripCapturing.isSingleton || expected == LhsProto

    /** Adapt `actual` type to `expected` type. This involves:
     *   - narrow toplevel captures of `x`'s underlying type to `{x}` according to CC's VAR rule
     *   - narrow nested captures of `x`'s underlying type to `{x*}`
     *   - do box adaptation
     */
    def adapt(actual: Type, expected: Type, tree: Tree)(using Context): Type =
      if noWiden(actual, expected) || tree.removeAttachment(NoWiden).isDefined then
        expected match
          case expected @ CapturingType(_, _) if expected.isBoxed =>
            // actual is a singleton type and expected is of the form box x.type^cs.
            // Convert actual to the same form.
            actual.boxDeeply
              .showing(i"adapt single $actual / $result vs $expected", capt)
          case _ =>
            actual
      else
        // Compute the widened type. Drop `@consume` annotations from the type,
        // since they obscure the capturing type.
        val widened = actual.widen.dealiasKeepAnnots.dropAnnot(defn.ConsumeAnnot)
        val improvedVAR = improveCaptures(widened, actual)
        val adaptedReadOnly = adaptReadOnly(improvedVAR, actual, expected, tree)
        val adapted = adaptBoxed(adaptedReadOnly, expected, tree,
            covariant = true, alwaysConst = false)
        if adapted eq improvedVAR // no read-only-adaptation, no reaches added, no box-adaptation
        then actual               // might as well use actual instead of improved widened
        else adapted.showing(i"adapt $actual vs $expected = $adapted", capt)
    end adapt

// ---- Unit-level rechecking -------------------------------------------

    /** Check overrides, taking capture sets into account. RefChecks checks them
    *  again later, without capture sets.
    *  TODO: Can we avoid doing overrides checks twice?
    *  We need to do them here since only at this phase CaptureTypes are relevant
    *  But maybe we can then elide the check during the RefChecks phase under captureChecking?
    */
    def checkOverrides = new TreeTraverser:
      class OverridingPairsCheckerCC(clazz: ClassSymbol, self: Type, tree: Tree)(using Context) extends OverridingPairsChecker(clazz, self):

        /** Omit the check if one of {overriding,overridden} was nnot capture checked */
        override def needsCheck(overriding: Symbol, overridden: Symbol)(using Context): Boolean =
          !setup.isPreCC(overriding) && !setup.isPreCC(overridden)

        /** Perform box adaptation for override checking */
        override def adaptOverridePair(member: Symbol, memberTp: Type, otherTp: Type)(using Context): Option[(Type, Type)] =
          if member.isType then
            memberTp match
              case TypeAlias(_) =>
                otherTp match
                  case otherTp: RealTypeBounds =>
                    if otherTp.hi.isBoxed || otherTp.lo.isBoxed then
                      Some((memberTp, otherTp.unboxed))
                    else otherTp.hi match
                      case hi @ CapturingType(parent: TypeRef, refs)
                      if parent.symbol == defn.Caps_CapSet && refs.isUniversal =>
                        Some((
                          memberTp,
                          otherTp.derivedTypeBounds(
                            otherTp.lo,
                            hi.derivedCapturingType(parent,
                                LocalCap(Origin.OverriddenType(member)).singletonCaptureSet))))
                      case _ => None
                  case _ => None
              case _ => None
          else memberTp match
            case memberTp @ ExprType(memberRes) =>
              adaptOverridePair(member, memberRes, otherTp) match
                case Some((mres, otp)) => Some((memberTp.derivedExprType(mres), otp))
                case None => None
            case _ => otherTp match
              case otherTp @ ExprType(otherRes) =>
                adaptOverridePair(member, memberTp, otherRes) match
                  case Some((mtp, ores)) => Some((mtp, otherTp.derivedExprType(ores)))
                  case None => None
              case _ =>
                val expected1 = alignDependentFunction(addOuterRefs(otherTp, memberTp, tree.srcPos), memberTp.stripCapturing)
                val actual1 =
                  val saved = curEnv
                  try
                    curEnv = Env(clazz, EnvKind.NestedInOwner, clazz.useSet, outer0 = curEnv)
                    val adapted =
                      adaptBoxed(memberTp, expected1, tree, covariant = true, alwaysConst = true)
                    memberTp match
                      case _: MethodType =>
                        // We remove the capture set resulted from box adaptation for method types,
                        // since class methods are always treated as pure, and their captured variables
                        // are charged to the capture set of the class (which is already done during
                        // box adaptation).
                        adapted.stripCapturing
                      case _ => adapted
                  finally curEnv = saved
                if (actual1 eq memberTp) && (expected1 eq otherTp) then None
                else Some((actual1, expected1))
        end adaptOverridePair

        override def checkInheritedTraitParameters: Boolean = false

        /** Check that overrides don't override a normal parameter or method with a
         *  consume parameter or method
         */
        override def additionalChecks(member: Symbol, other: Symbol)(using Context): Unit =
          def checkConsume(mbr: Symbol, oth: Symbol) =
            if mbr.isConsume && !oth.isConsume then
              val msg =
                if mbr.is(Param)
                then i"has a consume parameter ${mbr.name} but the corresponding parameter in the overridden definition is not marked consume"
                else i"is a consume method, but the overridden definition is not marked consume"
              report.error(
                OverrideError(msg, self, member, other, self.memberInfo(member), self.memberInfo(other)),
                if member.owner == clazz then member.srcPos else clazz.srcPos)

          checkConsume(member, other)
          for
            (params1, params2) <- member.rawParamss.lazyZip(other.rawParamss)
            (param1, param2) <- params1.lazyZip(params2)
          do
            checkConsume(param1, param2)
      end OverridingPairsCheckerCC

      def traverse(t: Tree)(using Context) =
        t match
          case t: Template =>
            withCollapsedLocalCaps:
              inContext(ctx.addMode(Mode.CCConstrainCaptureVars)):
                checkAllOverrides(ctx.owner.asClass, OverridingPairsCheckerCC(_, _, t))
          case _ =>
        traverseChildren(t)
    end checkOverrides

    private val setup: SetupAPI = thisPhase.prev.asInstanceOf[Setup]

    /** Non-universal inferred self types of non-effectively-sealed classes to be pickled. */
    private val inferredSelfTypes = EqHashMap[ClassSymbol, Type]()

    override def checkUnit(unit: CompilationUnit)(using Context): Unit =
      capt.println(i"cc check ${unit.source}")
      ccState.start()
      inferredSelfTypes.clear()
      var ccTree = setup.setupUnit(unit.tpdTree, this)

      if ctx.settings.YccPrintSetup.value then
        val echoHeader = "[[syntax tree at end of cc setup]]"
        val treeString = show(ccTree)
        report.echo(s"$echoHeader\n$treeString\n")

      withCaptureSetsExplained:
        def iterate(): Unit =
          checkTree(ccTree)
          if !ctx.reporter.errorsReported
              && (needAnotherRun
                  || ccConfig.alwaysRepeatRun && ccState.iterationId == 1)
          then
            resetIteration()
            ccState.nextIteration:
              ccTree = setup.setupUnit(unit.tpdTree, this)
              capt.println(s"**** capture checking run ${ccState.iterationId} started on ${ctx.source}")
              iterate()

        iterate()
        checkOverrides.traverse(ccTree)
        postCheck(ccTree)
        checkSelfTypes(ccTree)
        postCheckWF(ccTree)
        setup.freezeInfos()
        if !ctx.reporter.errorsReported then
          materializeInferredTypes(unit, ccTree)
        if ctx.settings.YccDebug.value then
          show(ccTree) // this does not print tree, but makes its variables visible for dependency printing
    end checkUnit

// ----- Materializing inferred capture types for pickling --------------------

    /** Convert a CC-inferred type `ccType` into a picklable Scala 3 type with
     *  `RetainingAnnotation`s that conforms to `origType` outside capture checking.
     */
    private def reifyCapturingType(ccType: Type, origType: Type, defSym: Symbol, initialVariance: Int = 1)(using Context): Type =
      var enclMethodType: MethodType | Null = null
      var boundBinders: SimpleIdentitySet[LambdaType] = SimpleIdentitySet.empty
      var variance: Int = initialVariance
      var seenExpanded: SimpleIdentitySet[Symbol] = SimpleIdentitySet.empty
      val leakedPrivates = mutable.ListBuffer.empty[Symbol]

      inline def atVariance[T](v: Int)(op: => T): T =
        val saved = variance
        variance = v
        try op finally variance = saved

      def accessBoundary(sym: Symbol): Symbol =
        if sym.is(Private) || !sym.owner.isClass then sym.owner
        else if sym.privateWithin.exists then sym.privateWithin
        else if sym.is(Package) then sym
        else accessBoundary(sym.owner)

      val defBoundary: Symbol = accessBoundary(defSym)

      /** Would referring to `other` in `defSym`'s signature be flagged by `Checking.checkNoPrivateLeaks`? */
      def leaksPrivate(other: Symbol): Boolean =
        other.is(Private, butNot = TypeParam)
        && !other.isAllOf(LocalParamAccessor)
        && {
          val otherBoundary = other.owner
          val otherLinkedBoundary = otherBoundary.linkedClass
          !(defBoundary.isContainedIn(otherBoundary) ||
            otherLinkedBoundary.exists && defBoundary.isContainedIn(otherLinkedBoundary))
        }

      /** The first symbol along `ref` (including its prefix chain) that leaks a private definition, or `NoSymbol`. */
      def leakedPrivateIn(ref: TermRef): Symbol =
        if leaksPrivate(ref.symbol) then ref.symbol
        else ref.prefix match
          case pre: TermRef => leakedPrivateIn(pre)
          case _ => NoSymbol

      def isPicklableThis(cls: ClassSymbol): Boolean =
        !cls.isContainedIn(defSym) || cls == defSym

      def isPicklableTermRef(ref: TermRef): Boolean =
        val sym = ref.symbol
        if !sym.exists || ref.name == nme.SKOLEM then false
        else ref.prefix match
          case NoPrefix =>
            !sym.owner.isContainedIn(defSym) || sym.is(Param) && sym.owner == defSym
          case pre: ThisType =>
            isPicklableThis(pre.cls)
          case pre: TermRef => isPicklableTermRef(pre)
          case pre: TermParamRef => boundBinders.contains(pre.binder)
          case _ => false

      def mapVarMirror(ref: TermRef): TermRef =
        ccState.varMirrorOrigins.lookup(ref.symbol) match
          case origVar: Symbol => origVar.termRef
          case null =>
            ref.prefix match
              case pre: TermRef =>
                val pre1 = mapVarMirror(pre)
                if pre1 eq pre then ref else TermRef(pre1, ref.symbol)
              case _ => ref

      def withClassifier(base: Type, cls: Symbol, parent: Type): Type = cls match
        case cls: ClassSymbol
        if !cls.isTopClassifier && cls != defn.NothingClass && cls != parent.inheritedClassifier =>
          OnlyCapability(base, cls)
        case _ => base

      def mentionsGlobalCap(t: Type): Boolean = t match
        case AnnotatedType(p, _) => mentionsGlobalCap(p)
        case _ => (t eq defn.Caps_any.termRef) || (t eq defn.Caps_fresh.termRef)

      /** Try expanding `ref` to the reification of its underlying `captureSetOfInfo`
       *  in covariant position, provided this does not degrade to a root/global cap.
       */
      def tryExpandCapSet(ref: TermRef, parent: Type): Option[List[Type]] =
        if seenExpanded.contains(ref.symbol) then None
        else
          val cs = ref.captureSetOfInfo
          if (cs eq CaptureSet.Fluid) || cs.elems.exists(_.core.isInstanceOf[RootCapability]) then None
          else
            val saved = seenExpanded
            seenExpanded = seenExpanded + ref.symbol
            try
              val expanded = cs.elems.toList.flatMap(reifyCap(_, parent))
              if expanded.exists(mentionsGlobalCap) then None
              else Some(expanded)
            finally seenExpanded = saved

      def widenPrefix(ref1: TermRef, parent: Type): List[Type] = ref1.prefix match
        case pre: ThisType
        if !pre.cls.isPureClass && !pre.cls.isPackageObject && isPicklableThis(pre.cls) =>
          List(if pre.cls.is(ModuleClass) then pre.cls.sourceModule.termRef else pre)
        case pre: TermRef =>
          reifyTermRef(pre, parent)
        case pre: TermParamRef if boundBinders.contains(pre.binder) =>
          List(pre)
        case _ =>
          List(defn.Caps_any.termRef)

      def reifyTermRef(ref: TermRef, parent: Type): List[Type] =
        val ref1 = mapVarMirror(ref)
        if !isPicklableTermRef(ref1) then
          if variance > 0 then
            tryExpandCapSet(ref, parent).getOrElse(List(defn.Caps_any.termRef))
          else
            List(defn.Caps_any.termRef)
        else
          val leaked = leakedPrivateIn(ref1)
          if leaked.exists then
            if variance > 0 then
              // In covariant position, first try expanding to the private member's own
              // capture set (e.g. a private alias of a public parameter); otherwise widen
              // to its enclosing prefix so the pickled signature does not leak private members.
              tryExpandCapSet(ref, parent).getOrElse(widenPrefix(ref1, parent))
            else
              if !leakedPrivates.contains(leaked) then leakedPrivates += leaked
              List(ref1)
          else List(ref1)

      def reifyCap(c: Capability, parent: Type): List[Type] = c match
        case GlobalAny =>
          List(defn.Caps_any.termRef)
        case GlobalFresh =>
          List(defn.Caps_fresh.termRef)
        case c: ResultCap =>
          val base =
            if enclMethodType != null && (c.binder eq enclMethodType) then defn.Caps_fresh.termRef
            else defn.Caps_any.termRef
          List(withClassifier(base, c.classifier, parent))
        case c: LocalCap =>
          val cls = c.hiddenSet.classifier
          c.prefix match
            case pre: TermRef if isPicklableTermRef(mapVarMirror(pre)) =>
              reifyTermRef(pre, parent).map(withClassifier(_, cls, parent))
            case pre: TermParamRef if boundBinders.contains(pre.binder) =>
              List(withClassifier(pre, cls, parent))
            case pre: ThisType
            if defSym.is(Method) && !c.ccOwner.isContainedIn(defSym)
                && !pre.cls.isPureClass && !pre.cls.isPackageObject && isPicklableThis(pre.cls) =>
              val base = if pre.cls.is(ModuleClass) then pre.cls.sourceModule.termRef else pre
              List(withClassifier(base, cls, parent))
            case _ =>
              List(withClassifier(defn.Caps_any.termRef, cls, parent))
        case ReadOnly(u) =>
          reifyCap(u, parent).map(ReadOnlyCapability(_))
        case Classified(u, only, except) =>
          if only == defn.NothingClass then Nil
          else reifyCap(u, parent).map: u1 =>
            val t0 =
              if only.isTopClassifier then u1
              else u1 match
                case OnlyCapability(_, prevCls) if prevCls.isSubClass(only) => u1
                case OnlyCapability(base, prevCls) if only.isSubClass(prevCls) => OnlyCapability(base, only)
                case _ => OnlyCapability(u1, only)
            except.foldLeft(t0)((t, e) => ExceptCapability(t, e))
        case Maybe(u) =>
          reifyCap(u, parent)
        case c: TermRef =>
          reifyTermRef(c, parent)
        case c: ThisType =>
          if isPicklableThis(c.cls) then List(c)
          else List(defn.Caps_any.termRef)
        case c: TermParamRef =>
          if boundBinders.contains(c.binder) then List(c)
          else List(defn.Caps_any.termRef)
        case c: TypeRef =>
          val sym = c.symbol
          if sym.exists && (!sym.owner.isContainedIn(defSym) || sym.is(TypeParam) && sym.owner == defSym) then
            List(c)
          else List(defn.Caps_any.termRef)
        case c: TypeParamRef =>
          if boundBinders.contains(c.binder) then List(c)
          else List(defn.Caps_any.termRef)

      def dedupTypes(ts: List[Type]): List[Type] =
        val buf = mutable.ListBuffer.empty[Type]
        for t <- ts do
          if !buf.exists(_ =:= t) then buf += t
        buf.toList

      def mkRetainingAnnot(annotCls: ClassSymbol, elems: List[Type]): RetainingAnnotation =
        if annotCls == defn.RetainsAnnot && elems.length == 1 && (elems.head eq defn.Caps_any.termRef) then
          RetainingAnnotation(defn.RetainsCapAnnot)
        else
          val union = elems.reduce((a, b) => OrType(a, b, soft = false))
          RetainingAnnotation(annotCls, union)

      def wrapWithRetains(parent1: Type, refs: CaptureSet): Type =
        if refs eq CaptureSet.Fluid then parent1
        else
          val elems = dedupTypes(refs.elems.toList.flatMap(reifyCap(_, parent1)))
          if elems.isEmpty then
            if parent1.derivesFromCapability then
              AnnotatedType(parent1, RetainingAnnotation(defn.RetainsAnnot, defn.NothingType))
            else parent1
          else parent1 match
            case AnnotatedType(p, prevAnn: RetainingAnnotation) if prevAnn.isStrict =>
              val prevElems = prevAnn.retainedType.retainedElementsRaw
              val all = dedupTypes(prevElems ++ elems)
              if all.isEmpty then parent1
              else AnnotatedType(p, mkRetainingAnnot(defn.RetainsAnnot, all))
            case _ =>
              AnnotatedType(parent1, mkRetainingAnnot(defn.RetainsAnnot, elems))

      def hasExplicitRefinement(orig: Type, rname: Name): Boolean = orig.stripAnnots match
        case RefinedType(p, n, _) => n == rname || hasExplicitRefinement(p, rname)
        case _ => false

      def mapMethodType(mt: MethodType, origParams: List[Type], origRes: Type): MethodType =
        val savedBinders = boundBinders
        boundBinders = boundBinders + mt
        try
          val ptypes1 = atVariance(-variance):
            if origParams.hasSameLengthAs(mt.paramInfos) then
              mt.paramInfos.zipWithConserve(origParams)(reify)
            else mt.paramInfos.mapConserve(reify(_, NoType))
          val savedEncl = enclMethodType
          if mt.marksExistentialScope then enclMethodType = mt
          val res1 =
            try reify(mt.resType, origRes)
            finally enclMethodType = savedEncl
          mt.derivedLambdaType(paramInfos = ptypes1, resType = res1)
        finally boundBinders = savedBinders

      def mapPolyType(pt: PolyType, origPt: Type): PolyType =
        val savedBinders = boundBinders
        boundBinders = boundBinders + pt
        try
          val (origBounds, origRes) = origPt.stripAnnots match
            case opt: PolyType if opt.paramInfos.hasSameLengthAs(pt.paramInfos) =>
              (opt.paramInfos, opt.resType)
            case _ => (Nil, NoType)
          val bounds1 = atVariance(0):
            if origBounds.nonEmpty then
              pt.paramInfos.zipWithConserve(origBounds)((b, ob) => reify(b, ob).bounds)
            else pt.paramInfos.mapConserve(reify(_, NoType).bounds)
          val res1 = reify(pt.resType, origRes)
          pt.derivedLambdaType(paramInfos = bounds1, resType = res1)
        finally boundBinders = savedBinders

      def reify(tp0: Type, orig: Type): Type =
        val tp = tp0.stripTypeVar
        val origUnwrapped = if orig.exists then orig.dealias.stripAnnots else NoType
        origUnwrapped match
          case ExprType(origRes) =>
            tp match
              case CapturingType(defn.ByNameFunction(ccRes), refs) =>
                val res1 = reify(ccRes, origRes)
                if refs eq CaptureSet.Fluid then ExprType(res1)
                else
                  val elems = dedupTypes(refs.elems.toList.flatMap(reifyCap(_, res1)))
                  if elems.isEmpty then ExprType(res1)
                  else ExprType(AnnotatedType(res1, mkRetainingAnnot(defn.RetainsByNameAnnot, elems)))
              case defn.ByNameFunction(ccRes) =>
                ExprType(reify(ccRes, origRes))
              case _ =>
                reifyNormal(tp, orig)
          case _ =>
            reifyNormal(tp, orig)

      def reifyNormal(tp: Type, orig: Type): Type = tp match
        case CapturingType(parent, refs) =>
          wrapWithRetains(reify(parent, orig), refs)
        case tp @ AnnotatedType(parent, ann) =>
          if ann.symbol == defn.DeclaredAnnot || ann.symbol == defn.InferredAnnot then
            reify(parent, orig)
          else
            tp.derivedAnnotatedType(reify(parent, orig), ann)
        case tp @ defn.RefinedFunctionOf(mt: MethodType) =>
          val (origParams, origRes) =
            if !orig.exists then (Nil, NoType)
            else orig.dealias.stripAnnots match
              case defn.RefinedFunctionOf(omt: MethodType) => (omt.paramInfos, omt.resType)
              case defn.FunctionOf(op, or, _) => (op, or)
              case _ => (Nil, NoType)
          val mt1 = mapMethodType(mt, origParams, origRes)
          val keepDependent =
            mt1.resType.existsPart(_ eq defn.Caps_fresh.termRef)
            && !mt1.resType.containsGlobalFreshDirectly
          mt1.toFunctionType(alwaysDependent = keepDependent)
        case tp @ RefinedType(parent, rname, pt: PolyType) =>
          val (origParent, origRinfo) =
            if !orig.exists then (NoType, NoType)
            else orig.dealias.stripAnnots match
              case RefinedType(op, `rname`, or) => (op, or)
              case _ => (NoType, NoType)
          val parent1 = reify(parent, origParent)
          val pt1 = mapPolyType(pt, origRinfo)
          tp.derivedRefinedType(parent1, rname, pt1)
        case tp @ RefinedType(parent, rname, rinfo) =>
          val cls = parent.stripCapturing.typeSymbol
          val origMbr =
            if cls.isClass && !defn.isFunctionClass(cls) then
              atPhase(thisPhase.prev)(cls.info.decl(rname).suchThat(_.is(ParamAccessor)).symbol)
            else NoSymbol
          if origMbr.exists && origMbr.is(ParamAccessor)
              && !hasExplicitRefinement(orig, rname)
          then
            if atPhase(thisPhase.prev)(origMbr.is(Private)) then
              reify(parent, orig)
            else
              val parent1 = reify(parent, orig)
              val mbrInfo = atPhase(thisPhase.prev)(parent1.memberInfo(origMbr))
              val widenedRinfo = rinfo match
                case ref: TermRef if !origMbr.info.isSingleton =>
                  val rawWiden = ref.widen.stripCapturing
                  val base =
                    if atPhase(thisPhase.prev)(!(mbrInfo <:< rawWiden)) then mbrInfo.stripAnnots
                    else rawWiden
                  CapturingType(base, ref.captureSet)
                case _ => rinfo
              val rinfo1 = reify(widenedRinfo, NoType)
              if rinfo1 =:= mbrInfo && !rinfo1.existsPart(_.isInstanceOf[AnnotatedType]) then
                parent1
              else
                tp.derivedRefinedType(parent1, rname, rinfo1)
          else
            val (origParent, origRinfo) =
              if !orig.exists then (NoType, NoType)
              else orig.dealias.stripAnnots match
                case RefinedType(op, `rname`, or) => (op, or)
                case _ => (NoType, NoType)
            tp.derivedRefinedType(reify(parent, origParent), rname, reify(rinfo, origRinfo))
        case tp @ AppliedType(tycon, args) =>
          val origArgs =
            if !orig.exists then Nil
            else orig.dealias.stripAnnots match
              case AppliedType(_, oargs) if oargs.hasSameLengthAs(args) => oargs
              case _ => Nil
          val tycon1 = reify(tycon, NoType)
          val tparams = tycon.typeParams
          val args1 =
            if origArgs.nonEmpty then
              if tparams.hasSameLengthAs(args) then
                args.lazyZip(origArgs).lazyZip(tparams).map: (a, oa, tp) =>
                  atVariance(variance * tp.paramVarianceSign)(reify(a, oa))
              else args.zipWithConserve(origArgs)(reify)
            else if tparams.hasSameLengthAs(args) then
              args.zipWithConserve(tparams): (a, tp) =>
                atVariance(variance * tp.paramVarianceSign)(reify(a, NoType))
            else args.mapConserve(reify(_, NoType))
          tp.derivedAppliedType(tycon1, args1)
        case tp: MethodType =>
          val (origParams, origRes) =
            if !orig.exists then (Nil, NoType)
            else orig.dealias.stripAnnots match
              case omt: MethodType => (omt.paramInfos, omt.resType)
              case _ => (Nil, NoType)
          mapMethodType(tp, origParams, origRes)
        case tp: PolyType =>
          mapPolyType(tp, orig)
        case tp: TypeBounds =>
          val (origLo, origHi) =
            if !orig.exists then (NoType, NoType)
            else orig.dealias.stripAnnots match
              case ob: TypeBounds => (ob.lo, ob.hi)
              case _ => (NoType, NoType)
          val lo1 = atVariance(-variance)(reify(tp.lo, origLo))
          val hi1 = reify(tp.hi, origHi)
          tp.derivedTypeBounds(lo1, hi1)
        case tp: AndType =>
          tp.derivedAndType(reify(tp.tp1, NoType), reify(tp.tp2, NoType))
        case tp: OrType =>
          tp.derivedOrType(reify(tp.tp1, NoType), reify(tp.tp2, NoType))
        case tp: RecType =>
          tp.derivedRecType(reify(tp.parent, NoType))
        case tp: MatchType =>
          tp.derivedMatchType(reify(tp.bound, NoType), reify(tp.scrutinee, NoType), tp.cases.mapConserve(reify(_, NoType)))
        case tp: HKTypeLambda =>
          val savedBinders = boundBinders
          boundBinders = boundBinders + tp
          try tp.derivedLambdaType(
            paramInfos = tp.paramInfos.mapConserve(reify(_, NoType).bounds),
            resType = reify(tp.resType, NoType))
          finally boundBinders = savedBinders
        case tp: ExprType =>
          tp.derivedExprType(reify(tp.resType, NoType))
        case tp: LazyRef =>
          reify(tp.ref, orig)
        case _ =>
          tp

      val result = reify(ccType, origType)
      for leaked <- leakedPrivates do
        report.error(
          em"non-private ${defSym.showLocated} refers to private $leaked\nin its inferred type signature $result",
          defSym.srcPos)
      if leakedPrivates.nonEmpty && origType.exists then origType else result
    end reifyCapturingType

    /** Strip `@caps.declared` annotations that were only needed between PostTyper and Setup. */
    private def stripDeclared(using Context) = new TypeMap:
      def apply(t: Type): Type = t match
        case AnnotatedType(parent, ann) if ann.symbol == defn.DeclaredAnnot => apply(parent)
        case tp @ AnnotatedType(parent, ann) => tp.derivedAnnotatedType(apply(parent), ann)
        case _ => mapOver(t)

    /** Write inferred capture types from `ccTree` back into `unit.tpdTree` before pickling
     *  and record the corresponding post-CC symbol infos for `CheckCaptures.transformSym`.
     */
    private def materializeInferredTypes(unit: CompilationUnit, ccTree: Tree)(using Context): Unit =
      val inferredTypes = EqHashMap[Symbol, Type]()
      ccTree.foreachSubTree:
        case vd: ValDef if vd.tpt.isInstanceOf[InferredTypeTree] && vd.symbol.exists =>
          inferredTypes(vd.symbol) = vd.tpt.nuType
        case dd: DefDef if dd.tpt.isInstanceOf[InferredTypeTree] && dd.symbol.exists =>
          inferredTypes(dd.symbol) = dd.tpt.nuType
        case _ =>

      def shouldMaterialize(sym: Symbol, inInline: Boolean): Boolean =
        sym.exists
        && !sym.isConstructor
        && !sym.is(Param)
        && !sym.is(ParamAccessor)
        && !sym.is(ModuleVal)
        && !sym.isAnonymousFunction
        && !Synthetics.isExcluded(sym)
        && (sym.owner.isClass && !sym.owner.isLocalToBlock || inInline)

      val stripDecl = stripDeclared
      val ccCtx = ctx

      def updateMethodResult(info: Type, paramss: List[ParamClause], newRes: Type)(using Context): Type =
        (info, paramss) match
          case (pt: PolyType, (tparams: List[TypeDef @unchecked]) :: rest)
          if tparams.nonEmpty && tparams.head.isInstanceOf[TypeDef] =>
            val pSyms = tparams.map(_.symbol)
            val res1 = updateMethodResult(pt.resType, rest, newRes)
            val params1 = pt.paramInfos.mapConserve(stripDecl(_).bounds)
            pt.derivedLambdaType(paramInfos = params1, resType = res1.subst(pSyms, pt.paramRefs))
          case (mt: MethodType, (vparams: List[ValDef @unchecked]) :: rest)
          if vparams.isEmpty || vparams.head.isInstanceOf[ValDef] =>
            val pSyms = vparams.map(_.symbol)
            val res1 = updateMethodResult(mt.resType, rest, newRes)
            val params1 = mt.paramInfos.mapConserve(stripDecl)
            mt.derivedLambdaType(paramInfos = params1, resType = res1.subst(pSyms, mt.paramRefs))
          case (et: ExprType, Nil) =>
            et.derivedExprType(newRes)
          case _ =>
            newRes

      val updater = new TreeMap:
        private var inInline = false

        private def updateTpt(tpt: Tree, sym: Symbol)(using Context): (Tree, Boolean) =
          tpt match
            case tpt: InferredTypeTree if shouldMaterialize(sym, inInline) =>
              val ccTpe = inferredTypes.lookup(sym)
              if ccTpe != null then
                val origCleaned = stripDecl(tpt.tpe)
                val reified = reifyCapturingType(ccTpe, origCleaned, sym)(using ccCtx)
                if reified ne tpt.tpe then
                  capt.println(i"materialize inferred type of $sym: ${tpt.tpe} --> $reified")
                  (TypeTree(reified, inferred = true).withSpan(tpt.span).withAttachmentsFrom(tpt), true)
                else (tpt, false)
              else (transform(tpt), false)
            case _ =>
              (transform(tpt), false)

        override def transform(tree: Tree)(using Context): Tree = tree match
          case tree: ValDef =>
            val sym = tree.symbol
            val (tpt1, materialized) = updateTpt(tree.tpt, sym)
            if sym.exists && !sym.is(Param) then
              if materialized then
                materializedInfos(sym) = tpt1.tpe
              else
                val cleaned = stripDecl(sym.info)
                if cleaned ne sym.info then materializedInfos(sym) = cleaned
            val rhs1 = transform(tree.rhs)
            cpy.ValDef(tree)(tpt = tpt1, rhs = rhs1)
          case tree: DefDef =>
            val sym = tree.symbol
            val savedInline = inInline
            if sym.is(Inline) then inInline = true
            try
              val paramss1 = transformParamss(tree.paramss)
              val (tpt1, materialized) = updateTpt(tree.tpt, sym)
              if sym.exists && !sym.isConstructor then
                if materialized then
                  val newInfo = updateMethodResult(sym.info, tree.paramss, tpt1.tpe)
                  if newInfo ne sym.info then materializedInfos(sym) = newInfo
                else
                  val cleaned = stripDecl(sym.info)
                  if cleaned ne sym.info then materializedInfos(sym) = cleaned
              val rhs1 = transform(tree.rhs)
              cpy.DefDef(tree)(paramss = paramss1, tpt = tpt1, rhs = rhs1)
            finally inInline = savedInline
          case tree @ TypeDef(_, impl: Template) if tree.symbol.isClass =>
            val cls = tree.symbol.asClass
            val selfType: Type | Null =
              val recorded = inferredSelfTypes.lookup(cls)
              if recorded != null then recorded
              else if !impl.self.isEmpty
                  && impl.self.tpt.isInstanceOf[InferredTypeTree]
                  && !cls.is(ModuleClass)
                  && !cls.isPureClass
              then
                inContext(ccCtx)(cls.classInfo.selfType) match
                  case ct @ CapturingType(_, _) => ct
                  case _ => null
              else null
            val impl1 = transform(impl).asInstanceOf[Template]
            val impl2 =
              if selfType != null then
                val reified = reifyCapturingType(selfType, NoType, cls, initialVariance = -1)(using ccCtx)
                val cinfo = cls.classInfo
                cinfo.selfInfo match
                  case selfSym: Symbol =>
                    materializedInfos(selfSym) = reified
                  case _ =>
                    materializedInfos(cls) = cinfo.derivedClassInfo(selfInfo = reified)
                val self1 =
                  if impl1.self.isEmpty then
                    untpd.ValDef(nme.WILDCARD, TypeTree(reified).withSpan(impl1.span.startPos), EmptyTree)
                      .withType(NoType)
                      .withSpan(impl1.span.startPos)
                  else
                    val tptSpan = if impl1.self.tpt.span.exists then impl1.self.tpt.span else impl1.self.span
                    cpy.ValDef(impl1.self)(
                      tpt = TypeTree(reified).withSpan(tptSpan).withAttachmentsFrom(impl1.self.tpt))
                cpy.Template(impl1)(self = self1)
              else impl1
            cpy.TypeDef(tree)(rhs = impl2)
          case tree @ Typed(expr, tpt: InferredTypeTree) if inInline =>
            val expr1 = transform(expr)
            val tpe1 = stripDecl(tpt.tpe)
            val tpt1 =
              if tpe1.hasAnnotation(defn.InferredAnnot) then
                if tpe1 ne tpt.tpe then tpt.withType(tpe1) else tpt
              else
                TypeTree(AnnotatedType(tpe1, Annotation(defn.InferredAnnot, tpt.span)))
                  .withSpan(tpt.span).withAttachmentsFrom(tpt)
            cpy.Typed(tree)(expr1, tpt1)
          case tree: TypeTree =>
            val tpe1 = stripDecl(tree.tpe)
            if tpe1 ne tree.tpe then tree.withType(tpe1) else tree
          case tree: New =>
            tree
          case _ =>
            super.transform(tree)

      // Transform `unit.tpdTree` at `thisPhase.prev` so tree rebuilds (e.g. `cpy.Select`)
      // see pre-CC denotations rather than Setup's transformed infos.
      unit.tpdTree = atPhase(thisPhase.prev)(updater.transform(unit.tpdTree))
    end materializeInferredTypes

// ----- Checks to do after the rechecking traversal --------------------------

    /** Check that self types of subclasses conform to self types of super classes.
     *  (See comment below how this is achieved). The check assumes that classes
     *  without an explicit self type have the universal capture set `{caps.any}` on the
     *  self type. If a class without explicit self type is not `effectivelySealed`
     *  and its inferred self type is non-universal, it is recorded so that it is
     *  pickled into TASTy for subclasses in other compilation units.
     */
    def checkSelfTypes(unit: tpd.Tree)(using Context): Unit =
      val parentTrees = mutable.Map.empty[Symbol, List[Tree]]
      unit.foreachSubTree {
        case cdef @ TypeDef(_, impl: Template) => parentTrees(cdef.symbol) = impl.parents
        case _ =>
      }
      // Perform self type checking. The problem here is that `checkParents` compares a
      // self type of a subclass with the result of an asSeenFrom of the self type of the
      // superclass. That's no good. We need to constrain the original superclass self type
      // capture set, not the set mapped by asSeenFrom.
      //
      // Instead, we proceed from parent classes to child classes. For every class
      // we first check its parents, and then interpolate the self type to an
      // upper approximation that satisfies all constraints on its capture set.
      // That means all capture sets of parent self types are constants, so mapping
      // them with asSeenFrom is OK.
      while parentTrees.nonEmpty do
        val roots = parentTrees.keysIterator.filter {
          cls => !parentTrees(cls).exists(ptree => parentTrees.contains(ptree.tpe.classSymbol))
        }
        assert(roots.nonEmpty)
        for case root: ClassSymbol <- roots do
          inContext(ctx.fresh.setOwner(root)):
            checkSelfAgainstParents(root, root.baseClasses)
            if !root.is(Module) then
              val selfType = root.asClass.classInfo.selfType
              interpolate(selfType, root, startingVariance = -1)
              selfType match
                case CapturingType(_, refs: CaptureSet.Var)
                if !root.isEffectivelySealed
                    && !refs.isUniversal
                    && !root.matchesExplicitRefsInBaseClass(refs)
                =>
                  inferredSelfTypes(root) = selfType
                case _ =>
              capt.println(i"checked $root with $selfType")
          parentTrees -= root
    end checkSelfTypes

    /** Check ill-formed capture sets in a type parameter. We used to be able to
     *  push parameter refs into a capture set in type parameters that this type
     *  parameter can't see. We used to heal this by replacing illegal refs by their
     *  underlying capture sets. But now these should no longer be necessary, so
     *  instead of errors we use assertions.
     */
    private def checkTypeParam(tree: Tree, paramName: TypeName, meth: Symbol)(using Context): Unit =
      val checker = new TypeTraverser:
        private var allowed: SimpleIdentitySet[TermParamRef] = SimpleIdentitySet.empty

        private def checkCaptureSet(cs: CaptureSet): Unit =
          for elem <- cs.elems do
            elem match
              case ref: TermParamRef => assert(allowed.contains(ref))
              case _ =>

        def traverse(tp: Type) =
          tp match
            case CapturingType(parent, refs) =>
              checkCaptureSet(refs)
              traverse(parent)
            case defn.RefinedFunctionOf(rinfo: MethodType) =>
              traverse(rinfo)
            case tp: TermLambda =>
              val saved = allowed
              try
                tp.paramRefs.foreach(allowed += _)
                traverseChildren(tp)
              finally allowed = saved
            case _ =>
              traverseChildren(tp)

      if tree.isInstanceOf[InferredTypeTree] then
        checker.traverse(tree.nuType)
    end checkTypeParam

    /** Check that no uses refer to Capset or terminal capabilities of parameters of enclosing
     *  methods or classes.
     */
    def checkEscapingUses()(using Context) = {
      for (tree, uses, env) <- useInfos do
        val seen = util.EqHashSet[Capability]()

        // The owner of the innermost environment of kind Boxed
        def boxedOwner(env: Env): Symbol =
          if env.kind == EnvKind.Boxed then env.owner
          else
            val nextEnv = nextEnvToCharge(env)
            if nextEnv != null && !nextEnv.isRoot then boxedOwner(nextEnv)
            else NoSymbol

        def badUseUnlessBoxed(c: Capability, owner: Symbol) =
          if !boxedOwner(env).isContainedIn(owner) then
            def mitigation = c match
              case c: TypeRef => ""
              case c: LocalCap => i"\nYou could try to abstract the capability in a capset variable."
              case _ => i"\nYou could try to abstract the capabilities referred to by $c in a capset variable."
            val what = c match
              case _: TypeRef => i"Capture set parameter $c"
              case c: LocalCap =>
                def where = c.origin match
                  case Origin.InDecl(sym, _) => c.origin.explanation
                  case _ => i" created in ${c.ccOwnerStr}${c.origin.explanation}"
                i"Local $c$where"
            report.error(
              em"$what leaks into capture scope${owner.qualString("of")}.$mitigation",
              tree.srcPos)

        def check(cs: CaptureSet): Unit = cs.elems.foreach(checkElem)

        def checkElem(c: Capability): Unit =
          if !seen.contains(c) then
            seen += c
            c match
              case c: TypeRef =>
                c.paramPathRoot match
                  case croot: NamedType if !c.symbol.isCapsetParam =>
                    badUseUnlessBoxed(c, croot.symbol.owner)
                  case _ =>
              case c: DerivedCapability =>
                checkElem(c.underlying)
              case c: LocalCap =>
                c.origin match
                  case Origin.Parameter(param) if !param.isCapsetParam =>
                    badUseUnlessBoxed(c, param.owner)
                  case Origin.InDecl(sym, _) if !sym.isCapsetParam
                      && (sym.is(Param)
                          || sym.is(ParamAccessor) && env.owner.isContainedIn(sym.owner)) =>
                     // Also covers class parameter fields, but only for uses inside the
                     // class itself. This replaces the reach-capability era check that
                     // `x*` of a field `x` may not leak into the class's capture scope.
                     // Local vals are excluded, their roots may be used within their
                     // scope (i26347).
                     badUseUnlessBoxed(c, sym.owner)
                  case _ =>
                    check(c.hiddenSet)
              case _ =>

        check(uses)
      end for
    }

    /** Check all parent class constructors of classes extending Stateful
     *  either also extend Stateful or are read-only.
     *
     *  A parent class constructor is _read-only_ if the following conditions are met
     *   1. The class does not retain any exclusive capabilities from its environment.
     *   2. The constructor does not take arguments that retain exclusive capabilities.
     *   3. The class does not does not have fields that retain exclusive universal capabilities.
     */
    def checkStatefulInheritance(cls: ClassSymbol, parents: List[Tree])(using Context): Unit =
      if cls.derivesFrom(defn.Caps_Stateful) then
        for parent <- parents do
          if !parent.tpe.derivesFromStateful then
            val pcls = parent.nuType.classSymbol
            val parentIsExclusive =
              if parent.isType then
                pcls.useSet.isExclusive()
                || pcls.asClass.capturesImpliedByFields(parent.nuType).refs.isExclusive()
              else parent.nuType.captureSet.isExclusive()
            if parentIsExclusive && pcls != defn.Caps_ExclusiveCapability then
              val parentExclusivity =
                if pcls.derivesFromCapability
                then "is an exclusive capability"
                else "retains exclusive capabilities"
              report.error(
                em"""illegal inheritance: $cls which extends `Stateful` is not allowed to also extend $pcls
                    |since $pcls $parentExclusivity but does not extend `Stateful`.""",
                parent.srcPos)

    /** Checks to run after the rechecking pass:
     *   - Check that no uses refer to Capset or terminal capabilities of parameters of enclosing
     *     methods or classes.
     *   - Run the separation checker under language.experimental.separationChecking
     *   - Check that classes extending Stateful do not extend other classes that do
     *     not extend Stateful yet retain exclusive capabilities
     *   - Check that arguments of TypeApplys and AppliedTypes conform to their bounds.
     * Run these tests only if preceding checks are error-free.
     */
    def postCheck(unit: tpd.Tree)(using Context): Unit =
      val checker = new TreeTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          val lctx = tree match
            case _: DefTree | _: TypeDef if tree.symbol.exists => ctx.withOwner(tree.symbol)
            case _ => ctx
          trace(i"post check $tree"):
            traverseChildren(tree)(using lctx)
            check(tree)

        def check(tree: Tree)(using Context) = tree match
          case TypeApply(fun, args) =>
            fun.nuType.widen match
              case tl: PolyType =>
                val normArgs = args.lazyZip(tl.paramInfos).map: (arg, bounds) =>
                  arg.withType(arg.nuType.forceBoxStatus(
                    bounds.hi.isBoxed | bounds.lo.isBoxed))
                withCollapsedLocalCaps: // OK? We need this since bounds use GlobalAny instead of LocalCap
                  // TODO Do bounds still contain GlobalAny?
                  checkBounds(normArgs, tl)
                if ccConfig.postCheckCapturesets then
                  args.lazyZip(tl.paramNames).foreach(checkTypeParam(_, _, fun.symbol))
              case _ =>
          case TypeDef(_, impl: Template) =>
            val cls = tree.symbol.asClass
            checkStatefulInheritance(cls, impl.parents)
          case _ =>
      end checker

      checker.traverse(unit)(using ctx.withOwner(defn.RootClass))
      if !ctx.reporter.errorsReported then
        checkEscapingUses()

        if Feature.sepChecksEnabled then
          for (tree, cs, env) <- useInfos do
            usedSet(tree) = tree.markedFree ++ cs
          ccState.inSepCheck:
            SepCheck(this).traverse(unit)

      if !ctx.reporter.errorsReported then
        // We dont report errors here if previous errors were reported, because other
        // errors often result in bad applied types, but flagging these bad types gives
        // often worse error messages than the original errors.
        val checkAppliedTypes = new TreeTraverser:
          def traverse(t: Tree)(using Context) = t match
            case tree: InferredTypeTree =>
            case tree: New =>
            case Typed(Ident(nme.WILDCARD), tpt) =>
              withMode(Mode.Pattern)(traverse(tpt))
            case TypeApply(fun, args) if fun.symbol == defn.Any_typeTest || fun.symbol == defn.Any_typeCast =>
              traverse(fun)
              withMode(Mode.Pattern)(args.foreach(traverse))
            case tree: TypeTree =>
              withCollapsedLocalCaps:
                checkAppliedTypesIn(tree.withType(tree.nuType))
            case _ => traverseChildren(t)
        checkAppliedTypes.traverse(unit)
    end postCheck

    /** Perform the following kinds of checks:
     *   - Check all explicitly written capturing types for well-formedness using `checkWellFormedPost`.
     *   - Check that publicly visible inferred types correspond to the type
     *     they have without capture checking.
     */
    def postCheckWF(unit: tpd.Tree)(using Context): Unit =
      for chk <- todoAtPostCheck do chk()
      setup.postCheck()
  end CaptureChecker
end CheckCaptures
