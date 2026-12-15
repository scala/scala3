package dotty.tools
package dotc
package cc

import core.*
import Phases.*, DenotTransformers.*, SymDenotations.*
import Contexts.*, Names.*, Flags.*, Symbols.*, Decorators.*
import Types.*, StdNames.*
import Annotations.Annotation
import config.Feature
import config.Printers.{capt, captDebug}
import ast.tpd, tpd.*
import transform.{PreRecheck, Recheck, ElimByName}, Recheck.*
import Synthetics.isExcluded
import util.SimpleIdentitySet
import util.chaining.*
import reporting.Message
import printing.{Printer, Texts}, Texts.{Text, Str}
import collection.mutable
import CCState.*
import CheckCaptures.CheckerAPI
import NamerOps.methodType
import NameOps.isSelectorName
import NameKinds.{CanThrowEvidenceName, TryOwnerName, DefaultGetterName}
import Constants.Constant
import Capabilities.*

/** Operations accessed from CheckCaptures */
trait SetupAPI:

  /** Setup procedure to run for each compilation unit.
   *  Returns a local normalized tree for capture checking, leaving the
   *  original unit tree untouched.
   *   @param tree       the typed tree of the unit to check
   *   @param checker    the capture checker which will run subsequently.
   */
  def setupUnit(tree: Tree, checker: CheckerAPI)(using Context): Tree

  /** Symbol is a term member of a class that was not capture checked
   *  The info of these symbols is made fluid.
   */
  def isPreCC(sym: Symbol)(using Context): Boolean

  /** Check to do after the capture checking traversal */
  def postCheck()(using Context): Unit

  /** Replace the capture set variables in the infos of members updated by Setup
   *  with constant capture sets, see `Setup.freezeInfos`.
   */
  def freezeInfos()(using Context): Unit

  /** Used for error reporting:
   *  Maps mutable variables to the symbols that capture them (in the
   *  CheckCaptures sense, i.e. symbol is referred to from a different method
   *  than the one it is defined in).
   */
  def capturedBy: collection.Map[Symbol, Symbol]

  /** Used for error reporting:
   *  Maps anonymous functions appearing as function arguments to
   *  the function that is called.
   */
  def anonFunCallee: collection.Map[Symbol, Symbol]

end SetupAPI

object Setup:

  val name: String = "setupCC"
  val description: String = "prepare compilation unit for capture checking"

  /** Recognizer for `res $throws exc`, returning `(res, exc)` in case of success */
  object throwsAlias:
    def unapply(tp: Type)(using Context): Option[(Type, Type)] = tp match
      case AppliedType(tycon, res :: exc :: Nil) if tycon.typeSymbol == defn.throwsAlias =>
        Some((res, exc))
      case _ =>
        None

  def firstCanThrowEvidence(body: Tree)(using Context): Option[Tree] = body match
    case Block(stats, expr) =>
      if stats.isEmpty then firstCanThrowEvidence(expr)
      else stats.find:
        case vd: ValDef => vd.symbol.name.is(CanThrowEvidenceName)
        case _ => false
    case _ => None

  /** Add `caps.internal.paramAlias annotation("x")` to secondary constructor
   *  parameters that get forwarded in the constructor's super call to a primary
   *  constructor parameter named "x". Example:
   *
   *     class A(x: B^, y: Int):
   *       def this(xx: B^) = this(xx, 0)
   *
   *  Here we add `@caps.internal.paramAlias("x")` s annotation to parameter `xx`.
   *  The forward could also be indirect, that is the argument gets forwarded
   *  to a secondary constructor parameter that itself has a @paramAlias annotation.
   *  In that case the @paramAlias annotation is copied to the argument.
   */
  def recordParamAliases(constr: Symbol, superCall: Apply)(using Context): Unit = {

    def addParamAlias(param: Symbol, name: String) =
      val ann = Annotation(defn.ParamAliasAnnot, Literal(Constant(name)), param.span)
      param.addAnnotation(ann)
      capt.println(i"added $ann to $param of $constr")

    val target = superCall.fun.symbol
    for case (param, arg: Ident) <- target.paramSymss.flatten.filter(_.isTerm).lazyZip(superCall.args) do
      if arg.symbol.is(Param) && arg.symbol.owner == constr then
        if target == constr.owner.primaryConstructor then
          addParamAlias(arg.symbol, param.name.toString)
        else
          for
            ann <- param.annotations.filter(_.matches(defn.ParamAliasAnnot))
            name <- ann.argumentConstantString(0)
          do
            addParamAlias(arg.symbol, name)
  }

end Setup
import Setup.*

/** Phase that sets up everything for capture checking.
 *
 *  A tree traverser that prepares a compilation unit to be capture checked.
 *  It does the following:
 *    - For every inferred type, drop any retains annotations,
 *      add capture sets to all its parts, add refinements to class types and function types.
 *      (c.f. mapInferred)
 *    - For explicit capturing types, expand throws aliases to the underlying (pure) function,
 *      and add some implied capture sets to curried functions (c.f. expandThrowsAlias, expandAbbreviations).
 *    - Add capture sets to self types of classes and objects, unless the self type was written explicitly.
 *    - Box the types of mutable variables and type arguments to methods (type arguments of types
 *      are boxed on access).
 *    - Link the external types of val and def symbols with the inferred types based on their parameter symbols.
 */
class Setup extends PreRecheck, SymTransformer, SetupAPI:
  thisPhase =>

  override def phaseName: String = Setup.name

  override def description: String = Setup.description

  override def isRunnable(using Context) =
    super.isRunnable && Feature.ccEnabledSomewhere

  /** A set containing symbols whose denotation is in train of being updated
   *  Used to suppress transforming the denotations of these symbols.
   */
  private val toBeUpdated = mutable.Set.empty[Symbol]

  /** Drops `private` from the flags of `symd` provided it is
   *  a parameter accessor that's not `constructorOnly` or `uncheckedCaptured`
   *  and that contains at least one @retains in co- or in-variant position.
   *  The @retains might be implicit for a type deriving from `Capability`.
   *  `@retainsByName` counts as well.
   */
  private def newFlagsFor(symd: SymDenotation)(using Context): FlagSet =

    object containsCovarRetains extends TypeAccumulator[Boolean]:
      val seen = mutable.Set.empty[Symbol]
      def apply(x: Boolean, tp: Type): Boolean =
        if x then true
        else if tp.derivesFromCapabilityKeepOpaques && variance >= 0 then true
        else tp.dealiasKeepAnnots match
          case AnnotatedType(_, ann) if ann.symbol.isRetainsLike && variance >= 0 => true
          case t: TypeRef if t.symbol.isAbstractOrParamType && !seen.contains(t.symbol) =>
            seen += t.symbol
            apply(x, t.info.bounds.hi)
          case tp1 =>
            foldOver(x, tp1)
      def apply(tp: Type): Boolean = apply(false, tp)

    if symd.symbol.isRefiningParamAccessor
        && symd.is(Private)
        && symd.owner.is(CaptureChecked)
        && containsCovarRetains(symd.symbol.originDenotation.info)
    then symd.flags &~ Private
    else symd.flags
  end newFlagsFor

  /** Symbol is a term member of a class that was not capture checked
   *  The info of these symbols is made fluid.
   */
  def isPreCC(sym: Symbol)(using Context): Boolean =
    sym.isTerm && sym.maybeOwner.isClass
    && !sym.is(Module)
    && !sym.owner.is(CaptureChecked)
    && !defn.isFunctionSymbol(sym.owner)

  /** The symbol transformer of this phase.
   *   - Resets `private` flags of parameter accessors so that we can refine them
   *     in Setup if they have non-empty capture sets.
   *   - Special handling of some symbols defined for case classes.
   *  Enabled only until recheck is finished, and provided some compilation unit
   *  is CC-enabled.
   */
  def transformSym(symd: SymDenotation)(using Context): SymDenotation =
    if !pastRecheck && Feature.ccEnabledSomewhere then
      val sym = symd.symbol
      def mappedInfo =
        if toBeUpdated.contains(sym) then
          symd.info // don't transform symbols that will anyway be updated
        else
          val symCtx = if sym.isOneOf(TermParamOrAccessor) then ctx else ctx.withOwner(sym)
          val oldInfo =
            if sym.is(ModuleVal) then
              sym.moduleClass.getAnnotation(defn.RetainsAnnot) match
                case Some(ann) =>
                  AnnotatedType(sym.info, RetainingAnnotation.fromAnnotation(ann))
                case None => sym.info
            else if isByNameParam(sym) then Recheck.mapExprType(sym.info)
            else sym.info
          val newInfo = toResultInReturnType(sym):
            transformExplicitType(oldInfo, sym)(using symCtx)
          if sym.hasAnnotation(defn.UncheckedCapturesAnnot) then makeUnchecked(newInfo)
          else newInfo
      if Synthetics.needsTransform(symd) then
        Synthetics.transform(symd, mappedInfo)
      else if sym.isClass && !sym.is(CaptureChecked) then
        val newInfo = fluidify(sym.info)
        if newInfo ne sym.info then symd.copySymDenotation(info = newInfo)
        else symd
      else if isPreCC(sym) then
        symd.copySymDenotation(info = fluidify(sym.info))
      else if symd.owner.isTerm
        || symd.is(CaptureChecked)
        || symd.owner.is(CaptureChecked)
        || symd.is(ModuleVal) && symd.moduleClass.is(CaptureChecked)
      then
        val newFlags = newFlagsFor(symd)
        val newInfo = mappedInfo
        if sym.isClass then
          sym.thisType.asInstanceOf[ThisType].invalidateCaches()
        if newFlags != symd.flags || (newInfo ne sym.info)
        then symd.copySymDenotation(initFlags = newFlags, info = newInfo)
        else symd
      else symd
    else symd
  end transformSym

  /** Apply toResult to the return types of def methods, so that local `any` capabilties
   *  are mapped to `fresh` in the return type of the resulting methodic types.
   */
  def toResultInReturnType(sym: Symbol)(tp: Type)(using Context): Type =
    val needsConversion =
      sym.is(Method, butNot = Accessor)
      && !sym.name.is(DefaultGetterName)
      && !sym.name.isSelectorName
    if needsConversion then
      tp match
      case tp: ExprType =>
        // Map the result of parameterless `def` methods.
        tp.derivedExprType(toResult(tp.resType, tp, sym))
      case tp: MethodOrPoly =>
        tp.derivedLambdaType(resType =
          if tp.marksExistentialScope
          then toResult(tp.resType, tp, sym)
          else toResultInReturnType(sym)(tp.resType))
      case _ => tp
    else tp

  private trait SetupTypeMap extends FollowAliasesMap:
    private var isTopLevel = true

    protected def innerApply(tp: Type): Type

    final def apply(tp: Type) =
      val saved = isTopLevel
      if variance < 0 then isTopLevel = false
      try tp match
        case defn.RefinedFunctionOf(rinfo: MethodType) => mapRefinedFunction(tp, rinfo)
        case _ => innerApply(tp)
      finally isTopLevel = saved

    def mapRefinedFunction(tp: Type, rinfo: MethodType): Type =
      val rinfo1 = apply(rinfo)
      if rinfo1 ne rinfo then rinfo1.toFunctionType(alwaysDependent = true)
      else tp

    override def mapArg(arg: Type, tparam: ParamInfo): Type =
      super.mapArg(Recheck.mapExprType(arg), tparam)

    /** Map parametric functions with results that have a capture set somewhere
     *  to dependent functions.
     */
    protected def normalizeFunctions(tp: Type, original: Type, expandAlways: Boolean = false)(using Context): Type =
      tp match
      case AppliedType(tycon, args)
      if defn.isNonRefinedFunction(tp) && isTopLevel =>
        // Expand if we have an applied type that underwent some addition of capture sets
        val expand = expandAlways || original.match
          case AppliedType(`tycon`, args0) => args0.last ne args.last
          case _ => false
        if expand then
          depFun(
              args.init, args.last,
              isContextual = defn.isContextFunctionClass(tycon.classSymbol)
            ).showing(i"add function refinement $tp ($tycon, ${args.init}, ${args.last}) --> $result", capt)
        else tp
      case _ => tp

    /** Pull out an embedded capture set from a part of `tp`
     *  Note: There is no simplification for intersection types. We can't reliably
     *  intersect capture sets during Setup because subCaptures needs captureSetOfInfo,
     *  which is not always known yet. Consequently, subCaptures can mispredict
     *  to false, which would create intersections that are too small. Unions don't
     *  have that problem since all a mispredicted subCaptures would lead to is
     *  add a redundant element to a capture set.
     */
    def normalizeCaptures(tp: Type)(using Context): Type = tp match
      case tp @ RefinedType(parent @ CapturingType(parent1, refs), rname, rinfo) =>
        CapturingType(tp.derivedRefinedType(parent1, rname, rinfo), refs, parent.isBoxed)
      case tp: RecType =>
        tp.parent match
          case parent @ CapturingType(parent1, refs) =>
            CapturingType(tp.derivedRecType(parent1), refs, parent.isBoxed)
          case _ =>
            tp // can return `tp` here since unlike RefinedTypes, RecTypes are never created
               // by `mapInferred`. Hence if the underlying type admits capture variables
               // a variable was already added, and the first case above would apply.
      case tp @ OrType(tp1 @ CapturingType(parent1, refs1), tp2 @ CapturingType(parent2, refs2)) =>
        assert(tp1.isBoxed == tp2.isBoxed)
        CapturingType(OrType(parent1, parent2, tp.isSoft), refs1 ++ refs2, tp1.isBoxed)
      case tp @ OrType(tp1 @ CapturingType(parent1, refs1), tp2) =>
        CapturingType(OrType(parent1, tp2, tp.isSoft), refs1, tp1.isBoxed)
      case tp @ OrType(tp1, tp2 @ CapturingType(parent2, refs2)) =>
        CapturingType(OrType(tp1, parent2, tp.isSoft), refs2, tp2.isBoxed)
      case tp @ AppliedType(tycon, args)
      if !defn.isFunctionClass(tp.dealias.typeSymbol) && (tp.dealias eq tp) =>
        tp.derivedAppliedType(tycon, args.mapConserve(_.boxDeeply))
      case tp: RealTypeBounds =>
        tp.derivedTypeBounds(tp.lo, tp.hi.boxDeeply)
      case _ =>
        tp

  end SetupTypeMap

  /** Transform the type of an InferredTypeTree by performing the following transformation
    * steps everywhere in the type:
    *  1. Drop retains annotations (except on formals/bounds of closures passed via
    *     `closureRhs` or `PolyType` bounds in `declaredBoundPolys`, which are transformed
    *     as explicit types)
    *  2. Turn plain function types into dependent function types, so that
    *     we can refer to their parameters in capture sets. Currently this is
    *     only done at the toplevel, i.e. for function types that are not
    *     themselves argument types of other function types. Without this restriction
    *     pos.../lists.scala and pos/...curried-shorthands.scala fail.
    *     Need to figure out why.
    *  3. Refine other class types C by adding capture set variables to their parameter getters
    *     (see addCaptureRefinements), provided `refine` is true.
    *  4. Add capture set variables to all types that can be tracked
    *  5. Perform normalizeCaptures
    *
    *  Polytype bounds are only cleaned using step 1, but not otherwise transformed.
    *  @param tp                 the type to transform
    *  @param sym                the definition to which this type belongs
    *  @param typeArgFormal      if `tp` is an inferred type argument, the formal parameter info,
    *                            otherwise NoType
    *  @param closureRhs         if non-empty, a closure RHS whose formal parameter types and
    *                            polymorphic bounds should be transformed as explicit types
    *  @param declaredBoundPolys `PolyType`s whose type parameter bounds came from closure
    *                            type arguments and should be transformed as explicit types
    *  @param onClosure          callback invoked for each closure symbol traversed along `closureRhs`
    */
  private def transformInferredType(
    tp: Type,
    sym: Symbol,
    typeArgFormal: Type = NoType,
    initialVariance: Int = 1,
    closureRhs: Tree = EmptyTree,
    declaredBoundPolys: SimpleIdentitySet[PolyType] = SimpleIdentitySet.empty,
    onClosure: Symbol => Unit = _ => ()
  )(using Context): Type = {

    def containsRetains(t: Type): Boolean = t.existsPart:
      case AnnotatedType(_, _: RetainingAnnotation) => true
      case _ => false

    def mapInferred(
      inCaptureRefinement: Boolean,
      initClosure: Tree = EmptyTree,
      boundPolys: SimpleIdentitySet[PolyType] = SimpleIdentitySet.empty
    ): TypeMap = new TypeMap with SetupTypeMap {
      override def toString = "map inferred"

      variance = initialVariance
      var refiningNames: Set[Name] = Set()
      private var curClosure: Tree = initClosure

      private inline def withClosure[T](next: Tree)(op: => T): T =
        val saved = curClosure
        curClosure = next
        try op finally curClosure = saved

      private inline def withoutClosure[T](op: => T): T =
        withClosure(EmptyTree)(op)

      private def mapDeclaredFormal(formal: Type, inBounds: Boolean = false): Type =
        if containsRetains(formal) then
          transformExplicitType(formal, sym, initialVariance = variance, inBounds = inBounds)
        else apply(formal)

      /** Refine a possibly applied class type C where the class has tracked parameters
       *  x_1: T_1, ..., x_n: T_n to C { val x_1: T_1^{CV_1}, ..., val x_n: T_n^{CV_n} }
       *  where CV_1, ..., CV_n are fresh capture set variables.
       */
      def addCaptureRefinements(tp: Type): Type = tp match
        case _: TypeRef | _: AppliedType if !inCaptureRefinement && tp.typeParams.isEmpty =>
          tp.typeSymbol match
            case cls: ClassSymbol
            if !defn.isFunctionClass(cls) && cls.is(CaptureChecked) =>
              cls.paramGetters.foldLeft(tp): (core, getter) =>
                if atPhase(thisPhase.next)(getter.hasTrackedParts)
                    && getter.isRefiningParamAccessor
                    && !refiningNames.contains(getter.name) // Don't add a refinement if we have already an explicit one for the same name
                then
                  val getterInfo =
                    val info = tp.memberInfo(getter)
                    if isByNameParam(getter) then Recheck.mapExprType(info) else info
                  val getterType =
                    mapInferred(inCaptureRefinement = true)(getterInfo).strippedDealias
                  RefinedType.precise(core, getter.name,
                      CapturingType(getterType,
                        CaptureSet.VarInTypeTree(ctx.owner, isRefining = true)))
                    .showing(i"add capture refinement $tp --> $result", capt)
                else
                  core
            case _ => tp
        case _ => tp

      /** Normalize `tp1` and add a capture set variable to it if necessary.
       *  No variable is added to a type argument `tp` whose formal `typeArgFormal` has
       *  a pure upper bound. This bound restricts only `tp` itself, not its parts,
       *  so these get variables as usual. For instance, in `id(s)` with
       *  `def id[T <: Src[File^]](t: T): T` and `s: Src[File^{x}]`, the type argument
       *  is `Src[File^{?}]`, not `Src[File]`.
       */
      def addVar(tp1: Type, orig: Type) =
        decorate(
          addCaptureRefinements(normalizeCaptures(normalizeFunctions(tp1, orig))),
          CaptureSet.VarInTypeTree(ctx.owner, _, nestedOK = !ctx.mode.is(Mode.CCPreciseOwner), isRefining = inCaptureRefinement),
          transformExplicitType(_, sym, initialVariance = variance),
          if orig eq tp then typeArgFormal else NoType)

      override def mapRefinedFunction(tp: Type, rinfo: MethodType): Type =
        addVar(super.mapRefinedFunction(tp, rinfo), tp)

      override protected def mapOverLambda(tp: LambdaType) = tp match
        case pt: PolyType if (curClosure match
            case closureDef(_) => true
            case _ => boundPolys.contains(pt)) =>
          val nextClosure = curClosure match
            case closureDef(mdef) =>
              onClosure(mdef.symbol)
              mdef.rhs
            case _ => EmptyTree
          val bounds1 = withoutClosure:
            atVariance(-variance):
              pt.paramInfos.mapConserve:
                case tb @ TypeBounds(lo, hi) =>
                  val lo1 = atVariance(-variance)(mapDeclaredFormal(lo, inBounds = true))
                  val hi1 = mapDeclaredFormal(hi, inBounds = true)
                  addVar(tb.derivedTypeBounds(lo1, hi1), tb).bounds
          val res1 = withClosure(nextClosure)(apply(pt.resType))
          derivedLambdaType(pt)(bounds1, res1)
        case mt: MethodType =>
          curClosure match
            case closureDef(mdef) =>
              onClosure(mdef.symbol)
              val formals1 = withoutClosure(atVariance(-variance)(mt.paramInfos.mapConserve(mapDeclaredFormal(_))))
              val res1 = withClosure(mdef.rhs)(apply(mt.resType))
              derivedLambdaType(mt)(formals1, res1)
            case _ =>
              withoutClosure(super.mapOverLambda(mt))
        case _ =>
          withoutClosure(super.mapOverLambda(tp))

      def innerApply(tp: Type) =
        tp match
          case AnnotatedType(parent, annot)
          if annot.symbol.isRetains || annot.symbol == defn.InferredAnnot =>
            // Drop explicit retains and @inferred annotations
            addVar(apply(parent), tp)
          case tp @ RefinedType(parent, rname, rinfo) =>
            val saved = refiningNames
            refiningNames += rname
            val parent1 = try withoutClosure(this(parent)) finally refiningNames = saved
            val rinfo1 =
              if rname == nme.apply && rinfo.isInstanceOf[PolyType] then this(rinfo)
              else withoutClosure(this(rinfo))
            addVar(tp.derivedRefinedType(parent1, rname, rinfo1), tp)
          case tp @ AppliedType(tycon, args)
          if defn.isNonRefinedFunction(tp) && !curClosure.isEmpty =>
            curClosure match
              case closureDef(mdef) =>
                onClosure(mdef.symbol)
                val formals1 = withoutClosure:
                  atVariance(-variance):
                    args.init.mapConserve(arg => mapDeclaredFormal(Recheck.mapExprType(arg)))
                val res1 = withClosure(mdef.rhs)(apply(Recheck.mapExprType(args.last)))
                addVar(tp.derivedAppliedType(tycon, formals1 :+ res1), tp)
              case _ =>
                addVar(withoutClosure(mapFollowingAliases(tp)), tp)
          case tp: LambdaType =>
            addVar(mapOverLambda(tp), tp)
          case _ =>
            addVar(withoutClosure(mapFollowingAliases(tp)), tp)
    }

    printOnAssertionError(i"error while mapping inferred $tp"):
      ccState.withNoVarsMapped:
        mapInferred(inCaptureRefinement = false, initClosure = closureRhs, boundPolys = declaredBoundPolys)(tp)
      .tap: tp1 =>
        if tp1 ne tp then capt.println(i"expanded inferred in ${ctx.owner}: $tp  -->  $tp1")
  }

  /** Transform an explicitly given type by performing the following transformation
   *  steps everywhere in the type:
   *   1. Expand throws aliases to contextual function type with CanThrow parameters
   *   2. Map types with retains annotations to CapturingTypes
   *   3. Add universal capture sets to types deriving from Capability
   *   4. Map `any` in function result types to existentially bound variables.
   *   5. Schedule deferred well-formed tests for types with retains annotations.
   *   6. Perform normalizeCaptures
   *  If `inBounds` is true, `tp` is a bound of a type parameter, where `any` stays as it is,
   *  see `GlobalCapToLocal.mapOverLambda`.
   */
  private def transformExplicitType(tp: Type, sym: Symbol, tptToCheck: Tree = EmptyTree, initialVariance: Int = 1, inBounds: Boolean = false)(using Context): Type =

    def fail(msg: Message) =
      if !tptToCheck.isEmpty then report.error(msg, tptToCheck.srcPos)

    /** If C derives from Capability and we have a C^cs in source, we leave it as is
     *  instead of expanding it to C^{any}^cs. We do this by stripping capability-generated
     *  universal capture sets from the parent of a CapturingType.
     */
    def stripImpliedCaptureSet(tp: Type): Type = tp match
      case tp @ CapturingType(parent, refs)
      if refs.isInstanceOf[CaptureSet.CSImpliedByCapability] && !tp.isBoxed =>
        parent
      case tp: AliasingBounds =>
        tp.derivedAlias(stripImpliedCaptureSet(tp.alias))
      case tp: RealTypeBounds =>
        tp.derivedTypeBounds(stripImpliedCaptureSet(tp.lo), stripImpliedCaptureSet(tp.hi))
      case _ => tp

    object toCapturing extends DeepTypeMap, SetupTypeMap {
      override def toString = "transformExplicitType"
      variance = initialVariance

      private var enclMethodType: MethodType | Null =  null

      /** Expand $throws aliases. This is hard-coded here since $throws aliases in stdlib
        * are defined with `?=>` rather than `?->`.
        * We also have to add a capture set to the last expanded throws alias. I.e.
        *       T $throws E1 $throws E2
        * expands to
        *       (erased x$0: CanThrow[E1]) ?-> (erased x$1: CanThrow[E1]) ?->{x$0} T
        */
      private def expandThrowsAlias(res: Type, exc: Type, encl: List[MethodType]): Type =
        val paramType = AnnotatedType(
            defn.CanThrowClass.typeRef.appliedTo(exc),
            Annotation(defn.ErasedParamAnnot, defn.CanThrowClass.span))
        val resDecomposed = throwsAlias.unapply(res)
        val paramName = nme.syntheticParamName(encl.length)
        val mt = ContextualMethodType(paramName :: Nil)(
            _ => paramType :: Nil,
            mt => resDecomposed match
              case Some((res1, exc1)) => expandThrowsAlias(res1, exc1, mt :: encl)
              case _ => res
          )
        val fntpe = defn.PolyFunctionOf(mt)
        if !encl.isEmpty then
          val cs = CaptureSet(encl.map(_.paramRefs.head)*)
          CapturingType(fntpe, cs, boxed = false)
        else fntpe

      /** 1. Check that parents of capturing types are not pure.
       *  2. Map GlobalFresh to ResultCap in capturing types
       */
      def finalizeCapturing(tp: Type): Type = tp match
        case CapturingType(parent, refs) =>
          if parent.isAlwaysPure && !tptToCheck.span.isZeroExtent then
            // If tptToCheck is zero-extent it could be copied from an overridden
            // method's result type. In that case, there's no point issuing an
            // error, the inherited capture set will be ignored anyway.
            fail(em"$parent is a pure type, it makes no sense to add a capture set to it")

          def mapElem(c: Capability): Capability = c match
            case GlobalFresh if enclMethodType != null => ResultCap(enclMethodType.nn)
            case c: DerivedCapability => c.derivedCapability(mapElem(c.underlying))
            case c => c

          val elems1 = refs.elems.map(mapElem)
          val refs1 = if elems1 == refs.elems then refs else CaptureSet(elems1.toList*)
          tp.derivedCapturingType(parent, refs1)
        case tp => tp

      /** Follow aliases also under newly created capturing types.
       */
      override def mapFollowingAliases(t: Type) = t match
        case t1 @ CapturingType(parent, refs) =>
          t1.derivedCapturingType(stripImpliedCaptureSet(mapFollowingAliases(parent)), refs)
        case t1 =>
          super.mapFollowingAliases(t1)

      /** Map references to capability classes C to C^{any}, or (if Mutable)
       *  tp C^{any.rd}. Normalize captures and map to dependent functions.
       */
      def innerApply(t: Type) =
        t match
          case t @ CapturingType(parent, refs) =>
            finalizeCapturing:
              t.derivedCapturingType(stripImpliedCaptureSet(this(parent)), refs)
          case t @ AnnotatedType(parent, ann: RetainingAnnotation) if ann.isStrict =>
            val parent1 = stripImpliedCaptureSet(this(parent))
            if !tptToCheck.isEmpty then
              checkWellformedLater(parent1, ann, tptToCheck)
            try
              finalizeCapturing:
                CapturingType(parent1, ann.toCaptureSet)
            catch case ex: IllegalCaptureRef =>
              if !tptToCheck.isEmpty then
                report.error(em"Illegal capture reference: ${ex.getMessage}", tptToCheck.srcPos)
              parent1
          case t @ AnnotatedType(parent, ann) =>
            if ann.symbol == defn.UncheckedCapturesAnnot then
              makeUnchecked(this(parent))
            else if ann.symbol == defn.InferredAnnot then
              transformInferredType(parent, sym, initialVariance = variance)
                // typeArgFormal is NoType here since we are inferring inside an argument, not at the toplevel
            else
              t.derivedAnnotatedType(this(parent), ann)
          case throwsAlias(res, exc) =>
            this(expandThrowsAlias(res, exc, Nil))
          case mt: MethodType if mt.marksExistentialScope =>
            variance = -variance
            val ptypes1 = mt.paramInfos.mapConserve(this)
            variance = -variance
            val saved = enclMethodType
            enclMethodType = mt
            try derivedLambdaType(mt)(ptypes1, this(mt.resType))
            finally enclMethodType = saved
          case t @ AppliedType(tycon, args)
          if defn.isNonRefinedFunction(t) && args.last.containsGlobalFreshDirectly =>
            // Convert to dependent function so that we have a binder for `fresh` in result type.
            // Copy all annotations and capturing sets of the original type to the new one.
            def copyAnnots(t: Type, from: Type): Type = from match
              case from @ AnnotatedType(from1, ann) => from.derivedAnnotatedType(copyAnnots(t, from1), ann)
              case _ => t
            apply(
              copyAnnots(
                depFun(args.init, args.last,
                  isContextual = defn.isContextFunctionClass(tycon.classSymbol)),
                t.dealiasKeepAnnots))
              .showing(i"convert dep $t to $result", capt)
          case t: LazyRef =>
            mapOver(t)
          case t: TypeVar =>
            mapConserveSuper(t)
          case t =>
            val t1 = normalizeCaptures(mapFollowingAliases(t))
            if t.derivesFromCapabilityKeepOpaques
                && t.typeParams.isEmpty
                && !t.isSingleton
                && (!sym.isConstructor || (t ne tp.finalResultType))
              // Don't add ^ to result types of class constructors deriving from Capability
            then t1 match
              case t1 @ CapturingType(_, _) => t1
              case t1 => CapturingType(t1, CaptureSet.CSImpliedByCapability(t1, sym, variance), boxed = false)
            else t1
    }

    val tp1 = ccState.withNoVarsMapped(toCapturing(tp))
    if tp1 ne tp then capt.println(i"expanded explicit in ${ctx.owner}: $tp  -->  $tp1")
    val tp2 = if sym.isType then stripImpliedCaptureSet(tp1) else tp1
    if tp2.containsGlobalFreshDirectly then
      fail(
        em"""`fresh` occurs outside function result in $tp2.
            |
            |The `fresh` capability may only be used in the result of a function type,
            |following a function arrow such as `=>` or `->`.""")

    if initialVariance < 0 || inBounds then tp2
    else globalCapToLocal(tp2, Origin.InDecl(sym))
  end transformExplicitType

  /** Update info of `sym` for CheckCaptures phase only */
  private def updateInfo(sym: Symbol, info: Type, owner: Symbol)(using Context) =
    toBeUpdated += sym
    sym.updateInfo(thisPhase, info, newFlagsFor(sym), owner)
    toBeUpdated -= sym
    if owner.isClass then updatedMembers += sym

  /** The class members whose infos were updated in the current compilation unit */
  private val updatedMembers = mutable.LinkedHashSet[Symbol]()

  /** Once a compilation unit is checked, replace the capture set variables in the
   *  infos of its members updated by Setup with constant capture sets of their
   *  elements. These infos are seen when checking later compilation units, and in
   *  later runs of the REPL, which bring forward the denotations of earlier lines.
   *  These checks must not add elements to the variables, nor see variables of
   *  an earlier run.
   */
  def freezeInfos()(using Context): Unit =
    val freeze = new TypeMap:
      def apply(t: Type) = t match
        case t @ CapturingType(parent, refs) =>
          val refs1 = refs match
            case refs: CaptureSet.Const => refs
            case _ => CaptureSet(refs.elems).withDescription(refs.description)
          t.derivedCapturingType(this(parent), refs1)
        case _ =>
          mapOver(t)
    for sym <- updatedMembers do
      val denot = atPhase(thisPhase.next)(sym.denot)
      if denot.isCompleted then denot.info = freeze(denot.info)
    updatedMembers.clear()

  /** The info of `sym` at the CheckCaptures phase */
  extension (sym: Symbol) def nextInfo(using Context): Type =
    atPhase(thisPhase.next)(sym.info)

  val capturedBy: mutable.Map[Symbol, Symbol] = mutable.Map.empty

  val anonFunCallee: mutable.Map[Symbol, Symbol] = mutable.Map.empty

  /** Is `sym` a by-name parameter or the parameter accessor of one? */
  private def isByNameParam(sym: Symbol)(using Context): Boolean =
    ElimByName.exprBecomesFunction(sym)
    && sym.originDenotation.info.isInstanceOf[ExprType]

  /** Symbols of synthetic closures created by Setup for by-name arguments */
  private val byNameOwnerSyms = util.EqHashSet[Symbol]()

  /** Is `sym` an owner that Setup created for a `try` body or a by-name argument?
   *  During capture checking, such a symbol owns the definitions it encloses.
   */
  private def isSetupOwner(sym: Symbol)(using Context): Boolean =
    sym.name.is(TryOwnerName) || byNameOwnerSyms.contains(sym)

  /** Symbols currently having their CC info completed (cycle guard). */
  private var completingDefs: SimpleIdentitySet[Symbol] = SimpleIdentitySet.empty

  /** Dual of `boxDeeply`: unbox top-level capturing types and function result
   *  capturing types produced when instantiating a generic parent's type parameter
   *  via `asSeenFrom`, and lift capture sets out of unions/refinements (matching
   *  `SetupTypeMap.normalizeCaptures`), while keeping capturing types nested in
   *  non-function type arguments (e.g. `Box[File^]`) boxed.
   */
  private def unboxDeeply(t: Type)(using Context): Type = t.dealiasKeepAnnotsAndOpaques match
    case t @ CapturingType(parent, refs) =>
      val parent1 = unboxDeeply(parent)
      if t.isBoxed && !refs.isAlwaysEmpty then CapturingType(parent1, refs, boxed = false)
      else t.derivedCapturingType(parent1, refs)
    case t @ AnnotatedType(parent, ann) =>
      t.derivedAnnotatedType(unboxDeeply(parent), ann)
    case t1 @ OrType(tp1, tp2) =>
      val u1 = unboxDeeply(tp1)
      val u2 = unboxDeeply(tp2)
      (u1, u2) match
        case (CapturingType(p1, r1), CapturingType(p2, r2)) =>
          CapturingType(OrType(p1, p2, t1.isSoft), r1 ++ r2, boxed = false)
        case (CapturingType(p1, r1), _) =>
          CapturingType(OrType(p1, u2, t1.isSoft), r1, boxed = false)
        case (_, CapturingType(p2, r2)) =>
          CapturingType(OrType(u1, p2, t1.isSoft), r2, boxed = false)
        case _ =>
          if (u1 eq tp1) && (u2 eq tp2) then t
          else t1.derivedOrType(u1, u2)
    case t1 @ AndType(tp1, tp2) =>
      val u1 = unboxDeeply(tp1)
      val u2 = unboxDeeply(tp2)
      if (u1 eq tp1) && (u2 eq tp2) then t
      else t1.derivedAndType(u1, u2)
    case t1 @ AppliedType(tycon, args) if defn.isNonRefinedFunction(t1) =>
      val res = args.last
      val unboxedRes = unboxDeeply(res)
      if unboxedRes eq res then t
      else t1.derivedAppliedType(tycon, args.init :+ unboxedRes)
    case t1 @ defn.RefinedFunctionOf(rinfo: MethodType) =>
      val unboxedRinfo = unboxDeeply(rinfo)
      if unboxedRinfo eq rinfo then t
      else unboxedRinfo.toFunctionType(alwaysDependent = true)
    case t1 @ defn.RefinedFunctionOf(rinfo: PolyType) =>
      val unboxedRinfo = unboxDeeply(rinfo)
      if unboxedRinfo eq rinfo then t
      else t1.derivedRefinedType(refinedInfo = unboxedRinfo)
    case t1 @ RefinedType(parent, rname, rinfo) =>
      unboxDeeply(parent) match
        case CapturingType(parent1, refs) =>
          CapturingType(t1.derivedRefinedType(parent1, rname, rinfo), refs, boxed = false)
        case parent1 =>
          if parent1 eq parent then t
          else t1.derivedRefinedType(parent1, rname, rinfo)
    case t1: RecType =>
      unboxDeeply(t1.parent) match
        case CapturingType(parent1, refs) =>
          CapturingType(t1.derivedRecType(parent1), refs, boxed = false)
        case parent1 =>
          if parent1 eq t1.parent then t
          else t1.derivedRecType(parent1)
    case t1: MethodOrPoly =>
      val res = t1.resType
      val unboxedRes = unboxDeeply(res)
      if unboxedRes eq res then t
      else t1.derivedLambdaType(resType = unboxedRes)
    case _ => t

  /** Compute the inherited CC result type of an overriding member `sym` whose
   *  result type is inferred (`InferredTypeTree`).
   *  Mirrors `Namer.inferredResultType` by intersecting all overridden members'
   *  instantiated CC result types as seen from `sym.owner.thisType`, snapshotting
   *  any unfrozen capture set variables to constants and rebinding `ov`'s own
   *  `ResultCap`/`LocalCap` roots to fresh `LocalCap`s for `sym`.
   */
  private def inheritedOverrideResultType(sym: Symbol, paramSymss: List[List[Symbol]])(using Context): Type =
    if completingDefs.contains(sym) then NoType
    else
      val saved = completingDefs
      completingDefs += sym
      try
        val site = sym.owner.thisType
        val overridden = atPhase(thisPhase.prev)(sym.allOverriddenSymbols.toList)
        // If any overridden member is currently mid-completion (holding a provisional
        // pre-CC info), fall back to inferring `sym` from its own RHS.
        if overridden.exists(completingDefs.contains) then NoType
        else
          val inherited = overridden.foldLeft(NoType: Type): (acc, ov) =>
            var ovBinders: SimpleIdentitySet[MethodicType] = SimpleIdentitySet.empty
            @scala.annotation.tailrec
            def instantiatedResType(info: Type, pss: List[List[Symbol]]): Type = info match
              case info: PolyType =>
                pss match
                  case tparams :: rest if info.paramNames.length == tparams.length =>
                    instantiatedResType(info.instantiate(tparams.map(_.typeRef)), rest)
                  case _ => NoType
              case info: MethodType =>
                pss match
                  case vparams :: rest if info.paramNames.length == vparams.length =>
                    if info.marksExistentialScope then ovBinders += info
                    instantiatedResType(info.instantiate(vparams.map(_.termRef)), rest)
                  case _ => NoType
              case info: ExprType if pss.isEmpty =>
                ovBinders += info
                info.resType
              case _ =>
                if pss.isEmpty then info else NoType

            val rawRes = instantiatedResType(ov.info, paramSymss)
            if !rawRes.exists || rawRes.isError then acc
            else
              def restrictGlobal(cls: Symbol, defaultCls: Symbol): Capability = cls match
                case cls: ClassSymbol if !cls.isTopClassifier && cls != defaultCls =>
                  GlobalAny.restrict(cls)
                case _ => GlobalAny

              val snapshot = new TypeMap:
                private var inNestedFun = false
                private def mapCap(c: Capability, defaultCls: Symbol): Capability = c match
                  case c: ResultCap if ovBinders.contains(c.binder) || !inNestedFun =>
                    restrictGlobal(c.classifier, defaultCls)
                  case c: LocalCap if c.ccOwner.isContainedIn(ov) || (c.origin match
                      case Origin.InDecl(s, _) => s == ov
                      case _ => false) =>
                    restrictGlobal(c.hiddenSet.classifier, defaultCls)
                  case c: DerivedCapability =>
                    c.derivedCapability(mapCap(c.underlying, defaultCls))
                  case c => c

                private inline def withinNestedBinder(t: Type): Type =
                  val saved = inNestedFun
                  inNestedFun = true
                  try mapOver(t) finally inNestedFun = saved

                def apply(t: Type): Type = t match
                  case t @ CapturingType(parent, refs) =>
                    val defaultCls = parent.inheritedClassifier
                    val elems1 = refs.elems.map(mapCap(_, defaultCls))
                    val refs1 =
                      if refs.isConst && elems1 == refs.elems then refs
                      else CaptureSet(elems1.toList*)
                    t.derivedCapturingType(this(parent), refs1)
                  case t: ExprType =>
                    withinNestedBinder(t)
                  case t @ FunctionOrMethod(_, _) if !t.isAliasFun =>
                    withinNestedBinder(t)
                  case _ => mapOver(t)

              val ovRes = unboxDeeply(snapshot(rawRes).asSeenFrom(site, ov.owner))
              acc & ovRes
          if inherited.exists then
            inContext(ctx.withOwner(sym)):
              globalCapToLocal(inherited, Origin.InDecl(sym))
          else NoType
      finally completingDefs = saved

  /** Does `sym` inherit its result type from overridden members (matching `Namer.inferredResultType`)? */
  private def isInheritedOverride(sym: Symbol)(using Context): Boolean =
    sym.owner.isClass
    && !sym.isInlineVal
    && !sym.is(Tracked)
    && atPhase(thisPhase.prev) {
      val ovs = sym.allOverriddenSymbols.toList
      ovs.nonEmpty && !ovs.exists(_.is(Tracked))
    }

  /** A transformer that builds a local normalized tree for capture checking,
   *  records `nuType`s on type trees, and updates symbol infos.
   *  The local normalizations are:
   *   - collapse all type trees to fresh `TypeTree`s (avoiding shared type trees),
   *   - turn by-name arguments into local closures and by-name references into `.apply()` calls,
   *   - strip `NamedArg` wrappers on expressions and collapse `Quote`s to their splices.
   */
  def setupTransformer(checker: CheckerAPI) = new TreeMapWithPreciseStatContexts:
    import checker.*

    /** Anonymous function symbols that are curried inner closures of a definition
     *  whose closure formals are transformed as explicit types.
     */
    private val closuresNeedingDeclaredFormals = util.EqHashSet[Symbol]()

    /** Inferred type argument trees determined by a single closure argument, mapped
     *  to `(closure.tpe.widen, closure)` so `TypeApply` transforms them with declared
     *  closure formals and bounds.
     */
    private val closureTypeArgs = util.EqHashMap[Tree, (Type, Tree)]()

    private def isInferredTpt(tree: Tree)(using Context): Boolean =
      tree.isInstanceOf[InferredTypeTree] || tree.tpe.hasAnnotation(defn.InferredAnnot)

    private def stripInferred(tp: Type)(using Context): Type = tp match
      case AnnotatedType(parent, ann) if ann.symbol == defn.InferredAnnot => stripInferred(parent)
      case _ => tp

    /** For a definition like `val b = Box([C^] => (f: File^{C}) => f)`, where a closure
     *  argument `e` determines an inferred type argument `T`, record `targ -> (e.tpe.widen, e)`
     *  in `closureTypeArgs` so `TypeApply` transforms `T` with declared formals and bounds.
     *  Otherwise capture checking infers them as capture set variables, which stay empty when
     *  `T` is used invariantly. Returns `Some((tptType, declaredBoundPolys))` for `tree.tpt`,
     *  so the bounds of polymorphic function types from `e` are also transformed as explicit
     *  types (preserving boxing in bounds such as `T <: () -> File^{a}`).
     */
    private def recordClosureTypeArgs(tree: ValOrDefDef)(using Context): Option[(Type, SimpleIdentitySet[PolyType])] =
      val sym = tree.symbol
      if !isInferredTpt(tree.tpt) then None
      else atPhase(thisPhase.prev):
        // Is the right hand side typed against an expected type, so that `T` could come
        // from it instead of from `e`? See `Namer.inferredResultType`.
        def rhsHasExpectedType =
          sym.is(Synthetic)                   // anonymous functions, lifted arguments
          || sym.allOverriddenSymbols.hasNext // the type of the overridden member
          || sym.name.is(DefaultGetterName)   // the type of the parameter
        tree.rhs match
          case app @ Apply(fn @ TypeApply(fn0, targs), args)
          if !rhsHasExpectedType && app.tpe.widen =:= stripInferred(tree.tpt.tpe) =>
            fn0.tpe.widen match
              case poly @ PolyType(_, mt: MethodType) if args.hasSameLengthAs(mt.paramInfos) =>
                def mentions(tp: Type, prefs: List[TypeParamRef]) = tp.existsPart(prefs.contains)

                def hasExplicitParams(tree: Tree): Boolean = tree match
                  case closureDef(mdef) =>
                    mdef.termParamss.forall(_.forall(p => !isInferredTpt(p.tpt)))
                    && hasExplicitParams(mdef.rhs)
                  case _ => true

                /** The closure argument whose formal parameter type is `pref`, `pref | Null` or
                 *  `pref*` with a single argument, provided that no other formal parameter type
                 *  mentions `pref`, that the result type mentions `pref`, and that no bound relates
                 *  `pref` to a type parameter. EmptyTree otherwise. If the result type does not
                 *  mention `pref`, as in `def indexOf[B >: A](elem: B): Int`, the type of the
                 *  definition does not keep the formals of `T`.
                 */
                def closureArgFor(pref: TypeParamRef): Tree =
                  val i = mt.paramInfos.indexWhere(mentions(_, pref :: Nil))
                  if i < 0
                      || mt.paramInfos.drop(i + 1).exists(mentions(_, pref :: Nil))
                      || !mentions(mt.resultType, pref :: Nil)
                      || poly.paramInfos.exists(mentions(_, pref :: Nil))
                      || mentions(poly.paramInfos(pref.paramNum), poly.paramRefs)
                  then EmptyTree
                  else (mt.paramInfos(i), args(i)) match
                    case (`pref` | SimpleOrNull(`pref`), arg @ closureDef(_)) => arg
                    case (formal, Typed(SeqLiteral((arg @ closureDef(_)) :: Nil, _), _))
                    if formal.isRepeatedParam && formal.argTypes == pref :: Nil => arg
                    case _ => EmptyTree

                var boundPolys: SimpleIdentitySet[PolyType] = SimpleIdentitySet.empty
                def collectClosurePolys(tp: Type, rhs: Tree): Unit = rhs match
                  case closureDef(mdef) =>
                    tp match
                      case pt: PolyType =>
                        boundPolys += pt
                        collectClosurePolys(pt.resType, mdef.rhs)
                      case defn.RefinedFunctionOf(rinfo) =>
                        collectClosurePolys(rinfo, rhs)
                      case FunctionOrMethod(_, res) =>
                        collectClosurePolys(res, mdef.rhs)
                      case _ =>
                  case _ =>

                val targs1 = targs.zipWithConserve(poly.paramRefs): (targ, pref) =>
                  val closure = closureArgFor(pref)
                  // `T` is the type of the closure, whose parameter types are not inferred either
                  if isInferredTpt(targ) && !closure.isEmpty
                      && closure.tpe.widen =:= stripInferred(targ.tpe) && hasExplicitParams(closure)
                  then
                    val ctpe = closure.tpe.widen
                    closureTypeArgs(targ) = (ctpe, closure)
                    collectClosurePolys(ctpe, closure)
                    TypeTree(ctpe, inferred = true).withSpan(targ.span).withAttachmentsFrom(targ)
                  else targ

                if targs1 eq targs then None
                else
                  val tptType = cpy.Apply(app)(cpy.TypeApply(fn)(fn0, targs1), args).tpe.widen
                  Some((tptType, boundPolys))
              case _ => None
          case _ => None

    /** Collapse a type tree to a fresh `TypeTree`, preserving inferred status and span. */
    private def toTypeTree(tree: Tree)(using Context): TypeTree =
      TypeTree(tree.tpe, inferred = isInferredTpt(tree))
        .withSpan(tree.span)
        .withAttachmentsFrom(tree)

    /** Collapse a type-test or cast type tree to a fresh `TypeTree` with local capture roots. */
    private def toCastTypeTree(tree: Tree)(using Context): TypeTree =
      val tpt = toTypeTree(tree)
      tpt.setNuType(globalCapToLocal(tpt.tpe, Origin.TypeArg(tpt.tpe)))
      tpt

    /** Collapse `tree` to a fresh `TypeTree`, transform its type, and record it as its `nuType`.
     *  @pre !(boxed && sym.exists)
     */
    private def transformTT(
      tree: Tree,
      sym: Symbol = NoSymbol,
      boxed: Boolean = false,
      typeArgFormal: Type = NoType,
      overrideTpe: Type = NoType,
      closureRhs: Tree = EmptyTree,
      declaredBoundPolys: SimpleIdentitySet[PolyType] = SimpleIdentitySet.empty
    )(using Context): TypeTree =
      val tpt = toTypeTree(tree)
      val rawTpe = if overrideTpe.exists then overrideTpe else tpt.tpe
      val tpe = if isByNameParam(sym) then Recheck.mapExprType(rawTpe) else rawTpe
      var transformed =
        if tpt.isInferred || sym.is(ModuleVal)
        then transformInferredType(tpe, sym, typeArgFormal,
          closureRhs = closureRhs,
          declaredBoundPolys = declaredBoundPolys,
          onClosure = closuresNeedingDeclaredFormals += _)
        else transformExplicitType(tpe, sym, tptToCheck = tpt)
      if boxed then transformed = transformed.boxDeeply
      tpt.setNuType(
        if sym.hasAnnotation(defn.UncheckedCapturesAnnot) then makeUnchecked(transformed)
        else transformed)
      tpt

    /** Transform the type of a val or var or the result type of a def */
    def transformResultType(
      tpt: Tree,
      sym: Symbol,
      overrideTpe: Type = NoType,
      closureRhs: Tree = EmptyTree,
      declaredBoundPolys: SimpleIdentitySet[PolyType] = SimpleIdentitySet.empty
    )(using Context): TypeTree =
      // First step: Transform the type and record it as knownType of tpt.
      val tpt1 =
        try
          inContext(ctx.addMode(Mode.CCPreciseOwner)):
            transformTT(tpt, sym, overrideTpe = overrideTpe, closureRhs = closureRhs, declaredBoundPolys = declaredBoundPolys)
        catch case ex: IllegalCaptureRef =>
          capt.println(i"fail while transforming result type $tpt of $sym")
          throw ex

      // Second step: Add descriptions for all capture set variables created in
      // step one stating that they belong to `sym`.
      val addDescription = new TypeTraverser:
        def traverse(tp: Type) = tp match
          case tp @ CapturingType(parent, refs) =>
            if !refs.isConst && refs.description.isEmpty then
              refs.withDescription(i"of $sym")
            traverse(parent)
          case _ =>
            traverseChildren(tp)
      addDescription.traverse(tpt1.nuType)
      tpt1
    end transformResultType

    /** Transform the result type of a `ValDef` or `DefDef`, accounting for closure
     *  RHS formals and closure-determined inferred type arguments.
     */
    private def transformDefResultType(tree: ValOrDefDef, sym: Symbol)(using Context): TypeTree =
      recordClosureTypeArgs(tree) match
        case Some((tptType, boundPolys)) =>
          transformResultType(tree.tpt, sym, overrideTpe = tptType, declaredBoundPolys = boundPolys)
        case None =>
          val closureRhs =
            if isInferredTpt(tree.tpt) then
              tree.rhs match
                case closureDef(_)
                if !sym.isAnonymousFunction || closuresNeedingDeclaredFormals.remove(sym) =>
                  tree.rhs
                case _ => EmptyTree
            else EmptyTree
          transformResultType(tree.tpt, sym, closureRhs = closureRhs)

    /** Transform the qualifier of a `Select`, refreshing the selection type if the qualifier type changed. */
    private def transformSelect(tree: Select)(using Context): Select =
      val qual1 = transform(tree.qualifier)
      if (qual1.tpe ne tree.qualifier.tpe) && tree.symbol.exists then
        qual1.select(tree.symbol).withSpan(tree.span)
      else cpy.Select(tree)(qual1, tree.name)

    override def transform(tree: Tree)(using Context): Tree =
      val tree1 = tree match
        case _ if tree.isType =>
          transformTT(tree)

        case tree: Ident =>
          val sym = tree.symbol
          if sym.isMutableVar && sym.owner.isTerm then
            val enclMeth = ctx.owner.enclosingMethod
            if sym.enclosingMethod != enclMeth then
              capturedBy(sym) = enclMeth
          if isByNameParam(sym) then ElimByName.applyByName(tree) else tree

        case tree: Select =>
          val sel = transformSelect(tree)
          if isByNameParam(sel.symbol) then ElimByName.applyByName(sel) else sel

        case NamedArg(_, arg) =>
          transform(arg)

        case tree @ Apply(fn, args) =>
          val fn1 = transform(fn)
          val formals = fn.tpe.widen match
            case mt: MethodType if mt.paramInfos.hasSameLengthAs(args) => mt.paramInfos
            case _ => args.map(_ => NoType)
          val args1 = args.zipWithConserve(formals): (arg, formal) =>
            val arg1 = formal match
              case formal: ExprType => transformByNameArg(arg, formal)
              case _ => transform(arg)
            arg1 match
              case closureDef(mdef) => anonFunCallee(mdef.symbol) = fn.symbol
              case _ =>
            arg1
          cpy.Apply(tree)(fn1, args1)

        case tree @ DefDef(name, paramss, tpt, _) =>
          val meth = tree.symbol
          if isExcluded(meth) then
            return tree
          inContext(ctx.withOwner(meth)):
            cpy.DefDef(tree)(name, transformParamss(paramss), transformDefResultType(tree, meth), transform(tree.rhs))

        case EmptyValDef =>
          tree

        case tree @ ValDef(name, tpt, _) =>
          val sym = tree.symbol
          val defCtx = if sym.isOneOf(TermParamOrAccessor) then ctx else ctx.withOwner(sym)
          inContext(defCtx):
            cpy.ValDef(tree)(name, transformDefResultType(tree, sym), transform(tree.rhs))

        case tree @ TypeApply(fn, args) =>
          val fn1 = transform(fn)
          val formals = fn.tpe.widen match
            case tl: TypeLambda => tl.paramInfos
            case _ => args.map(_ => NoType)
          val args1 = args.zipWithConserve(formals): (arg, formal) =>
            if defn.isTypeTestOrCast(fn.symbol) then toCastTypeTree(arg)
            else
              closureTypeArgs.remove(arg) match
                case (ctpe: Type, closure: Tree) =>
                  transformTT(arg, boxed = true, typeArgFormal = formal, overrideTpe = ctpe, closureRhs = closure)
                case null =>
                  transformTT(arg, boxed = true, typeArgFormal = formal) // type arguments in type applications are boxed
          val app1 = cpy.TypeApply(tree)(fn1, args1)
          if app1.symbol == defn.Any_asInstanceOf && app1.tpe.widen.isInstanceOf[ExprType] then
            ElimByName.applyByName(app1)
          else app1

        case tree: TypeDef if tree.symbol.isClass =>
          inContext(ctx.withOwner(tree.symbol))(super.transform(tree))

        case tree: Template =>
          val constr1 = transformSub(tree.constr)
          val parents1 = transform(tree.parents)
          // The self type tree is transformed only so that it can be checked for
          // well-formedness. The self type in the class info is established
          // in `postProcess` and `transformSym`.
          val self1 =
            if tree.self.isEmpty then tree.self
            else cpy.ValDef(tree.self)(tpt = transformTT(tree.self.tpt, ctx.owner))
          val body1 = transformStats(tree.body, ctx.owner)
          cpy.Template(tree)(constr1, parents1, Nil, self1, body1)

        case tree @ TypeDef(name, rhs) =>
          cpy.TypeDef(tree)(name, transformTT(rhs, tree.symbol))

        case tree @ SeqLiteral(elems, elemtpt) =>
          val tpt1 = toTypeTree(elemtpt)
          tpt1.setNuType(transformInferredType(tpt1.tpe, ctx.owner).boxDeeply)
          cpy.SeqLiteral(tree)(transform(elems), tpt1)

        case tree @ CaseDef(pat, guard, body) =>
          cpy.CaseDef(tree)(transformPattern(pat), transform(guard), transform(body))

        case tree @ Quote(body, _) =>
          // Quoted code is not capture checked, but the splices in it are
          val splices = splicesIn(body).map(s => transform(s.expr))
          Block(splices, Literal(Constant(())).withType(tree.tpe).withSpan(tree.span))
            .withType(tree.tpe).withSpan(tree.span)

        case tree @ Try(body, catches, finalizer) =>
          val tryOwner = firstCanThrowEvidence(body) match
            case Some(vd) =>
              newSymbol(ctx.owner, TryOwnerName.fresh(),
                Method | Synthetic, ExprType(defn.NothingType), coord = tree.span)
            case _ =>
              ctx.owner
          cpy.Try(tree)(
            inContext(ctx.withOwner(tryOwner))(transform(body)),
            transformSub(catches),
            transform(finalizer))

        case tree: New =>
          tree

        case _ =>
          super.transform(tree)

      postProcess(tree1)
      checkProperConsume(tree1)
      tree1
    end transform

    /** Transform the argument `arg` of a by-name parameter of type `formal` into a
     *  local nullary context function closure, or pass through a pure by-name reference
     *  directly (mirroring `ElimByName`).
     */
    def transformByNameArg(arg: Tree, formal: ExprType)(using Context): Tree =
      stripNamedArg(arg) match
        case arg0: Ident if isByNameParam(arg0.symbol) =>
          arg0
        case arg0: Select if isByNameParam(arg0.symbol) && isPureExpr(arg0) =>
          transformSelect(arg0)
        case arg0 =>
          val defn.ByNameFunction(resType) = Recheck.mapExprType(formal): @unchecked
          val blk @ Block((ddef: DefDef) :: Nil, closure: Closure) =
            ElimByName.byNameClosure(arg0, resType)(_ => arg0): @unchecked
          byNameOwnerSyms += ddef.symbol
          cpy.Block(blk)(transform(ddef) :: Nil, closure)

    /** Transform pattern `pat`. Parts of patterns that are not themselves patterns
     *  are transformed like other trees. The exception is the types of typed patterns.
     *  A matching scrutinee is cast to such a type, so the type is treated like the
     *  type argument of a cast.
     */
    def transformPattern(pat: Tree)(using Context): Tree = pat match
      case tree @ Bind(name, body) =>
        val tree1 = cpy.Bind(tree)(name, transformPattern(body))
        postProcess(tree1) // updates the info of the bound variable
        tree1
      case tree @ Typed(pat1, tpt) =>
        // In a pattern `p*` there is no cast, and `tpt` is not used for checking
        val tpt1 = if tpt.tpe.isRepeatedParam then toTypeTree(tpt) else toCastTypeTree(tpt)
        cpy.Typed(tree)(transformPattern(pat1), tpt1)
      case tree @ UnApply(fun, implicits, pats) =>
        cpy.UnApply(tree)(transform(fun), transform(implicits), pats.mapConserve(transformPattern))
      case tree @ Alternative(pats) =>
        cpy.Alternative(tree)(pats.mapConserve(transformPattern))
      case tree @ NamedArg(name, arg) =>
        cpy.NamedArg(tree)(name, transformPattern(arg))
      case _ =>
        transform(pat)

    /** The owner of definition `sym` during capture checking */
    def ccOwnerOf(sym: Symbol)(using Context): Symbol =
      if isSetupOwner(ctx.owner) then ctx.owner else sym.owner

    /** Processing done on node `tree` after its children are transformed */
    def postProcess(tree: Tree)(using Context): Unit = tree match
      case tree: ValOrDefDef =>
        // Make sure denotation of tree's symbol is correct
        val sym = tree.symbol

        // The return type of a constructor instantiated with local type and value
        // parameters. Constructor defs have `Unit` as result type tree, that's why
        // we can't get this type by reading the result type tree, and have to construct
        // it explicitly.
        def constrReturnType(info: Type, psymss: List[List[Symbol]]): Type = info match
          case info: MethodOrPoly =>
            constrReturnType(info.instantiate(psymss.head.map(_.namedType)), psymss.tail)
          case _ =>
            info

        // The local result type, which is the known type of the result type tree,
        // with special treatment for constructors.
        def localReturnType =
          if sym.isConstructor then constrReturnType(sym.info, sym.paramSymss)
          else tree.tpt.nuType

        // A test whether parameter signature might change. This returns true if one of
        // the parameters has a new type installed. The idea here is that we store a new
        // type only if the transformed type is different from the original.
        def paramSignatureChanges = tree.match
          case tree: DefDef =>
            tree.paramss.nestedExists:
              case param: ValDef =>  param.tpt.hasNuType
              case param: TypeDef => param.rhs.hasNuType
          case _ => false

        // A symbol's signature changes if some of its parameter types or its result type
        // have a new type installed here (meaning hasRememberedType is true)
        def signatureChanges =
          tree.tpt.hasNuType || paramSignatureChanges
        def ownerChanges = isSetupOwner(ctx.owner)

        def paramsToCap(psymss: List[List[Symbol]], mt: Type)(using Context): Type = mt match
          case mt: MethodType =>
            printOnAssertionError(i"error while mapping params ${mt.paramInfos} of $sym"):
              mt.derivedLambdaType(
                paramInfos =
                  psymss.head.lazyZip(mt.paramInfos).map(localCapToGlobal),
                resType = paramsToCap(psymss.tail, mt.resType))
          case mt: PolyType =>
            mt.derivedLambdaType(
              paramInfos = psymss.head.lazyZip(mt.paramInfos).map(localCapToGlobal(_, _).bounds),
              resType = paramsToCap(psymss.tail, mt.resType))
          case _ => mt

        // If there's a change in the signature or owner, update the info of `sym`
        if sym.exists && (signatureChanges || ownerChanges) then
          val updatedInfo =
            if signatureChanges then
              val paramSymss = sym.paramSymss
              def newInfo(using Context) = // will be run in this or next phase
                if sym.is(Method) then
                  toResultInReturnType(sym):
                    inContext(ctx.withOwner(sym)):
                      paramsToCap(paramSymss, methodType(paramSymss, localReturnType))
                else tree.tpt.nuType
              if tree.tpt.isInstanceOf[InferredTypeTree]
                  && !sym.is(Param) && !sym.is(ParamAccessor)
              then
                val prevInfo = sym.info
                val inheritedOverride = isInheritedOverride(sym)
                new LazyType:
                  def complete(denot: SymDenotation)(using Context) =
                    assert(ctx.phase == thisPhase.next, i"$sym")
                    sym.info = prevInfo // set info provisionally so cycles don't throw CyclicReference
                    val inherited = if inheritedOverride then inheritedOverrideResultType(sym, paramSymss) else NoType
                    if inherited.exists then
                      tree.tpt.updNuType(inherited)
                    else
                      val saved = completingDefs
                      completingDefs += sym
                      try completeDef(tree, sym, this)
                      finally completingDefs = saved
                    sym.info = newInfo
                      .showing(i"new info of $sym = $result", capt)
              else if sym.is(Method) then
                new LazyType:
                  def complete(denot: SymDenotation)(using Context) =
                    sym.info = newInfo
                      .showing(i"new info of $sym = $result", capt)
              else newInfo
            else sym.info
          updateInfo(sym, updatedInfo, ccOwnerOf(sym))

      case tree: Bind =>
        val sym = tree.symbol
        updateInfo(sym, transformInferredType(sym.info, sym), ccOwnerOf(sym))
      case tree: Match =>
        // The type of a match is its original type with fresh capture set variables,
        // see `recheckMatch` in CheckCaptures.
        val matchType = tree.tpe.widenSingleton match
          case ExprType(rt) => rt
          case _ => tree.tpe
        tree.setNuType(transformInferredType(matchType, NoSymbol))
      case tree @ TypeDef(_, impl: Template) =>
        val cls: ClassSymbol = tree.symbol.asClass

        ccState.fieldsWithExplicitTypes(cls) =
          for
            case vd @ ValDef(_, tpt: TypeTree, _) <- impl.body
            if vd.symbol.exists && !vd.symbol.is(NonMember)
                && (!tpt.isInferred || isInheritedOverride(vd.symbol))
          yield
            vd.symbol

        checkClassifiedInheritance(cls)
        val cinfo @ ClassInfo(prefix, _, ps, decls, selfInfo) = cls.classInfo

        // Is self info inferred, i.e. only the name is given but not the type?
        // Note: `toTypeTree` already marks `@caps.inferred` self types as `InferredTypeTree`.
        def selfInfoIsInferred = impl.self.tpt.isInstanceOf[InferredTypeTree]

        def stripInferred(tp: Type): Type = tp match
          case AnnotatedType(parent, ann) if ann.symbol == defn.InferredAnnot => stripInferred(parent)
          case tp @ AnnotatedType(parent, ann) => tp.derivedAnnotatedType(stripInferred(parent), ann)
          case tp @ RefinedType(parent, _, _) => tp.derivedRefinedType(parent = stripInferred(parent))
          case tp @ AndType(tp1, tp2) => AndType.make(stripInferred(tp1), stripInferred(tp2))
          case _ => tp

        // Compute new self type
        val selfInfo1 =
          if (selfInfo ne NoType) && !cls.is(ModuleClass) && !selfInfoIsInferred then
            // if selfInfo is explicitly given then use that one, except if
            // self info applies to a module class, these still need to be inferred
            selfInfo
          else if cls.isPureClass then
            // is cls is known to be pure, nothing needs to be added to self type
            selfInfo match
              case tp: Type => stripInferred(tp)
              case _ => selfInfo
          else if !cls.isEffectivelySealed && !cls.baseClassHasExplicitNonUniversalSelfType then
            // assume {caps.any} for completely unconstrained self types of publicly extensible classes
            CapturingType(stripInferred(cinfo.selfType), CaptureSet.universal)
          else {
            // Infer the self type for the rest, which is all classes without explicit
            // self types (to which we also add nested module classes), provided they are
            // neither pure, nor are publicily extensible with an unconstrained self type.
            val cs = CaptureSet.VarInTypeTree(cls, CaptureSet.emptyRefs, nestedOK = false, isRefining = false)

            if cls.derivesFromCapability then
              // If cls is a capability class, we need to add a LocalCap capability to ensure
              // we cannot treat the class as pure.
              LocalCap(cls, cls.thisType, Origin.InDecl(cls)).singletonCaptureSet.subCaptures(cs)

            // Add capture set variable `cs`, burying it under any refinements
            // that might contain infos of opaque type aliases
            def addCs(tp: Type): Type = tp match
              case tp @ RefinedType(parent, _, _) => tp.derivedRefinedType(parent = addCs(parent))
              case _ => CapturingType(tp, cs)
            addCs(stripInferred(cinfo.selfType))
          }

        // Compute new parent types
        val ps1 = inContext(ctx.withOwner(cls)):
          ps.mapConserve(transformExplicitType(_, NoSymbol))

        // Install new types and if it is a module class also update module object
        if (selfInfo1 ne selfInfo) || (ps1 ne ps) || isSetupOwner(ctx.owner) then
          val newInfo = ClassInfo(prefix, cls, ps1, decls, selfInfo1)
          updateInfo(cls, newInfo, ccOwnerOf(cls))
          capt.println(i"update class info of $cls with parents $ps selfinfo $selfInfo to $newInfo")
          cls.thisType.asInstanceOf[ThisType].invalidateCaches()
      case _ =>
    end postProcess

    /** Check that @consume annotations only appear on parameters and not on
     *  anonymous function parameters.
     */
    def checkProperConsume(tree: Tree)(using Context): Unit = tree match
      case tree: MemberDef =>
        val sym = tree.symbol
        def isMethodParam = (sym.is(Param) || sym.is(ParamAccessor))
            && !sym.owner.isAnonymousFunction
        for ann <- tree.symbol.annotations do
          val annotCls = ann.symbol
          if annotCls == defn.ConsumeAnnot then
            if !(isMethodParam && sym.isTerm)
              && !(sym.is(Method) && sym.owner.isClass)
            then
              report.error(
                em"""consume cannot be used here. Only member methods and their term parameters
                    |can have a consume modifier.""",
                tree.srcPos)
      case _ =>

  end setupTransformer

// --------------- Adding capture set variables ----------------------------------

  /** Checks whether an abstract type or its bound could be impure. If that's the case,
   *  the abstract type gets a capture set variable in `decorate`.
   *  See also: [[needsVariable]].
   */
  private def instanceCanBeImpure(tp: Type)(using Context): Boolean = {
    tp.dealiasKeepAnnots match
      case CapturingType.OrRetains(_, refs) =>
        !refs.isAlwaysEmpty
      case tp: (TypeRef | AppliedType) =>
        val sym = tp.typeSymbol
        if sym.isClass
        then !sym.isPureClass
        else !tp.derivesFromCapSet // CapSet arguments don't get other capture set variables added
          && instanceCanBeImpure(tp.superType)
      case tp: (RefinedOrRecType | MatchType) =>
        instanceCanBeImpure(tp.underlying)
      case tp: AndType =>
        instanceCanBeImpure(tp.tp1) || instanceCanBeImpure(tp.tp2)
      case tp: OrType =>
        instanceCanBeImpure(tp.tp1) && instanceCanBeImpure(tp.tp2)
      case _ =>
        false
  }.showing(i"instance can be impure $tp = $result", capt)

  /** Should a capture set variable be added on type `tp`?
   *  Notable exceptions are:
   *   - If type refers to a class which is Pure, or it is Any, it does not need a variable.
   *   - If type is an abstract or parameter type we decide according to `instanceCanBeImpure`
   *   - If type is a capturing type that has already a capture set variable or has
   *     the universal capture set, it does not need a variable.
   */
  def needsVariable(tp: Type)(using Context): Boolean =
    tp.typeParams.isEmpty && tp.match
      case tp: (TypeRef | AppliedType) =>
        val sym = tp.typeSymbol
        if sym.isClass then
          !sym.isPureClass && sym != defn.AnyClass
          && sym != defn.MatchCaseClass
        else
          val tp1 = tp.dealiasKeepAnnotsAndOpaques
          if tp1 ne tp then needsVariable(tp1)
          else instanceCanBeImpure(tp1)
      case tp: (RefinedOrRecType | MatchType) =>
        needsVariable(tp.underlying)
      case tp: AndType =>
        needsVariable(tp.tp1) && needsVariable(tp.tp2)
      case tp: OrType =>
        needsVariable(tp.tp1) || needsVariable(tp.tp2)
      case CapturingType.OrRetains(parent, refs) =>
        needsVariable(parent)
        && refs.isConst       // if refs is a variable, no need to add another
        && !refs.isUniversal  // if refs is {caps.any}, an added variable would not change anything
      case AnnotatedType(parent, _) =>
        needsVariable(parent)
      case _ =>
        false

  /** Add a capture set variable or <fluid> set to `tp` if necessary.
   *  Dealias `tp` (but keep annotations and opaque types) if doing
   *  so ends up adding a capture set.
   *  @param tp     the type to add a capture set to
   *  @param added  A function producing the added capture set from a set of initial elements.
   */
  def decorate(tp: Type, added: CaptureSet.Refs => CaptureSet, handleAlias: Type => Type, typeArgFormal: Type = NoType)(using Context): Type = {
    if tp.typeSymbol == defn.FromJavaObjectSymbol then
      // For capture checking, we assume Object from Java is the same as Any
      tp
    else
      def formalIsPure = typeArgFormal match
        case bounds: TypeBounds =>
          val ub = bounds.hi
          !ub.isAny && ub.captureSet.isAlwaysEmpty
        case _ => false
      def maybeAdd(target: Type, fallback: Type) =
        if needsVariable(target) && !formalIsPure then
          target match
            case CapturingType(_, CaptureSet.Fluid) =>
              target
            case CapturingType(target1, cs1) if cs1.isConst =>
              CapturingType(target1, added(cs1.elems))
            case _ =>
              CapturingType(target, added(SimpleIdentitySet.empty))
        else fallback
      val dealiased = tp.dealiasKeepAnnotsAndOpaques
      if dealiased ne tp then
        val transformed = handleAlias(dealiased)
        maybeAdd(transformed, if transformed ne dealiased then transformed else tp)
      else maybeAdd(tp, tp)
  }

  /** A map that adds <fluid> capture sets at all contra- and invariant positions
   *  in a type where a capture set would be needed. This is used to make types
   *  that were not capture checked compatible with types that are capture checked.
   *  We don't need to add <fluid> in covariant positions since pure types are
   *  anyway compatible with capturing types.
   */
  private def fluidify(using Context) = new TypeMap:
    def apply(t: Type): Type = t match
      case cinfo: ClassInfo =>
        val selfInfo1 =
          inContext(ctx.withOwner(cinfo.cls)):
            atVariance(0):
              this(cinfo.cls.givenSelfType)
        cinfo.derivedClassInfo(selfInfo = selfInfo1)
      case t: MethodType =>
        mapOver(t)
      case t: TypeLambda =>
        t.derivedLambdaType(resType = this(t.resType))
      case t: ExprType if variance <= 0 =>
        // A by-name parameter. It is treated like a function, so that it accepts
        // arguments that capture capabilities.
        this(Recheck.mapExprType(t))
      case CapturingType(_, _) =>
        t
      case _ =>
        val t1  = t match
          case t @ defn.RefinedFunctionOf(rinfo: MethodType) =>
            // Just refine the apply method, don't bother with the parent
            t.derivedRefinedType(t.parent, t.refinedName, this(rinfo))
          case _ =>
            mapOver(t)
        if variance > 0 then t1
        else decorate(t1, Function.const(CaptureSet.Fluid), this)

  /** Replace all universal capture sets in this type by <fluid> */
  private def makeUnchecked(using Context): TypeMap = new TypeMap with FollowAliasesMap:
    def apply(t: Type) = t match
      case t @ CapturingType(parent, refs) =>
        val parent1 = this(parent)
        if refs.containsTerminalCapability then t.derivedCapturingType(parent1, CaptureSet.Fluid)
        else t
      case _ => mapFollowingAliases(t)

  /** Run setup on a compilation unit with given `tree`, returning a local normalized
   *  tree for capture checking.
   *  @param checker   the checker, which records the new types of trees and
   *                   completes vals and defs
   */
  def setupUnit(tree: Tree, checker: CheckerAPI)(using Context): Tree =
    byNameOwnerSyms.clear()
    anonFunCallee.clear()
    setupTransformer(checker).transform(tree)(using ctx.withPhase(thisPhase))

  // ------ Checks to run at Setup ----------------------------------------

  private def checkClassifiedInheritance(cls: ClassSymbol)(using Context): Unit =
    if cls.derivesFrom(defn.Caps_Classifier) && cls.parentSyms.contains(defn.Caps_Classifier)
        && !cls.derivesFromCapability
    then
      report.error(
        em"""$cls extends `caps.Classifier` but not `caps.Capability`, so it cannot be a classifier.
            |A classifier class is a class extending `caps.Capability` and directly extending `caps.Classifier`.""",
        cls.srcPos)
    def recur(cs: List[ClassSymbol]): Unit = cs match
      case c :: cs1 =>
        for c1 <- cs1 do
          if !c.derivesFrom(c1) && !c1.derivesFrom(c) then
            report.error(em"$cls inherits two unrelated classifier traits: $c and $c1", cls.srcPos)
        recur(cs1)
      case Nil =>
    recur(cls.baseClasses.filter(_.isClassifiedCapabilityClass).distinct)

  // ------ Checks to run after main capture checking --------------------------

  /** A list of actions to perform at postCheck */
  private val todoAtPostCheck = new mutable.ListBuffer[Context => Unit]

  /** If `tp` is a capturing type, check that all references it mentions have non-empty
   *  capture sets.
   *  Also: warn about redundant capture annotations.
   *  This check is performed after capture sets are computed in phase cc.
   *  Note: We need to perform the check on the original annotation rather than its
   *  capture set since the conversion to a capture set already eliminates redundant elements.
   *  @param parent   the parent of the capturing type
   *  @param ann      the original retains annotation
   *  @param tpt      the tree for which an error or warning should be reported
   */
  private def checkWellformed(parent: Type, ann: RetainingAnnotation, tpt: Tree)(using Context): Unit =
    capt.println(i"checkWF post $parent ${ann.retainedType} in $tpt")
    try
      val retained = ann.retainedType.retainedElements.toArray

      for i <- 0 until retained.length do
        val ref = retained(i)
        def pos = tpt.srcPos

        def check(others: CaptureSet, dom: Type | CaptureSet): Unit =
          if others.accountsFor(ref) then
            report.warning(em"redundant capture: $dom already accounts for $ref", pos)

        if !ref.coreType.derivesFrom(defn.Caps_Capability)
            // Capability classes don't have their implied capture set yet, so
            // they would be seen as pure
            && !ref.coreType.derivesFromCapSet
        then
          if ref.captureSetOfInfo.elems.isEmpty then
            ref match
              case ref: DerivedCapability if ref.core.isTracked =>
                // an empty projection (`.only[C]`/`.except[C]`) of a tracked ref denotes {}
              case _ =>
                // a plain reference with an empty capture set, or a projection
                // of an untracked core, is vacuous
                report.error(em"$ref cannot be tracked since its capture set is empty", pos)
          else
            check(parent.captureSet, parent)

            val others =
              for
                j <- 0 until retained.length if j != i
                r = retained(j)
                if !r.isTerminalCapability
              yield r
            val remaining = CaptureSet(others*)
            if remaining.accountsFor(ref) then
              // Elements that `ref` subsumes but not vice versa, such as projections of `ref`,
              // are redundant themselves. They should not make `ref` redundant together, as in
              // `{x, x.only[C], x.except[C]}`, since dropping `ref` would keep the pieces
              // instead of the whole.
              val notBelow = others.filterNot(r => ref.subsumes(r) && !r.subsumes(ref))
              val dom = if notBelow.length == others.length then remaining else CaptureSet(notBelow*)
              if (dom eq remaining) || dom.accountsFor(ref) then
                report.warning(em"redundant capture: $dom already accounts for $ref", pos)
      end for
    catch case ex: IllegalCaptureRef =>
      report.error(em"Illegal capture reference: ${ex.getMessage}", tpt.srcPos)
  end checkWellformed

  /** Check well formed at post check time. We need to wait until after
   *  recheck because we find out only then whether capture sets are empty or
   *  capabilities are redundant.
   */
  private def checkWellformedLater(parent: Type, ann: RetainingAnnotation, tpt: Tree)(using Context): Unit =
    if !tpt.span.isZeroExtent && enclosingInlineds.isEmpty then
      todoAtPostCheck += (ctx1 =>
        checkWellformed(parent, ann, tpt)(using ctx1.withOwner(ctx.owner)))

  /** Run all well formedness tests that were deferred to post check */
  def postCheck()(using Context): Unit =
    for chk <- todoAtPostCheck do chk(ctx)
    todoAtPostCheck.clear()
end Setup
