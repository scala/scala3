package dotty.tools
package dotc
package cc

import core.*
import Types.*, Symbols.*, Contexts.*, Annotations.*, Flags.*, Names.*, Decorators.*
import Phases.Phase
import StdNames.nme
import ast.{tpd, untpd}
import config.Printers.capt
import util.{EqHashMap, SimpleIdentitySet}
import Capabilities.*
import collection.mutable
import tpd.*

/** Materializes CC-inferred capture types and self types back into `unit.tpdTree`
 *  (as picklable `RetainingAnnotation`s) and records the corresponding post-CC
 *  symbol infos in `CaptureRunInfo` for `CheckCaptures.transformSym`.
 */
class MaterializeCaptures(ccPhase: Phase, checker: CheckCaptures.CheckerAPI):
  import checker.nuType

  /** Convert a CC-inferred type `ccType` into a picklable Scala 3 type with
   *  `RetainingAnnotation`s that conforms to `origType` outside capture checking.
   */
  private def reifyCapturingType(
    ccType: Type,
    origType: Type,
    defSym: Symbol,
    initialVariance: Int = 1
  )(using Context): Type =
    var enclMethodType: MethodType | Null = null
    var boundBinders: SimpleIdentitySet[LambdaType] = SimpleIdentitySet.empty
    var boundRecTypes: SimpleIdentitySet[RecType] = SimpleIdentitySet.empty
    var variance: Int = initialVariance
    var seenExpanded: SimpleIdentitySet[Symbol] = SimpleIdentitySet.empty + defSym
    val leakedPrivates = mutable.ListBuffer.empty[Symbol]
    val unpicklableInvariants = mutable.ListBuffer.empty[Capability]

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
        case pre: ThisType if leaksPrivate(pre.cls) => pre.cls
        case _ => NoSymbol

    def isPicklableThis(cls: ClassSymbol): Boolean =
      !cls.isContainedIn(defSym) || cls == defSym

    def isPicklableTermRef(ref: TermRef): Boolean =
      val sym = ref.symbol
      if !sym.exists || sym == defSym || ref.name == nme.SKOLEM then false
      else ref.prefix match
        case NoPrefix =>
          !sym.owner.isContainedIn(defSym) || sym.is(Param) && sym.owner == defSym
        case pre: ThisType =>
          isPicklableThis(pre.cls)
        case pre: TermRef => isPicklableTermRef(pre)
        case pre: TermParamRef => boundBinders.contains(pre.binder)
        case pre: RecThis => boundRecTypes.contains(pre.binder)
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

    /** Sound fallback when a capability `c` cannot be directly represented in a
     *  pickled `@retains` annotation:
     *   - covariant (`variance > 0`): widen to `caps.any`
     *   - contravariant (`variance < 0`): narrow to `{}` (`Nil`)
     *   - invariant (`variance == 0`): neither widening nor narrowing is sound;
     *     record an error so the user provides an explicit type annotation.
     */
    def unpicklableFallback(c: Capability): List[Type] =
      if variance > 0 then List(defn.Caps_any.termRef)
      else if variance < 0 then Nil
      else
        if !unpicklableInvariants.contains(c) then unpicklableInvariants += c
        Nil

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
      if pre.cls.derivesFromCapability && !pre.cls.isPackageObject && isPicklableThis(pre.cls) =>
        List(if pre.cls.is(ModuleClass) then pre.cls.sourceModule.termRef else pre)
      case pre: TermRef =>
        reifyTermRef(pre, parent)
      case pre: TermParamRef if boundBinders.contains(pre.binder) =>
        List(pre)
      case _ =>
        unpicklableFallback(ref1)

    def isOwnResultCap(c: ResultCap): Boolean =
      defSym.is(Method, butNot = Accessor) && {
        def matchesInfo(tp: Type): Boolean = tp match
          case tp: MethodicType if tp eq c.binder => true
          case tp: MethodOrPoly => matchesInfo(tp.resType)
          case _ => false
        matchesInfo(defSym.info) || (c.origin match
          case lc: LocalCap => lc.ccOwner.isContainedIn(defSym)
          case _ => false)
      }

    def reifyTermRef(ref: TermRef, parent: Type): List[Type] =
      val ref1 = mapVarMirror(ref)
      if !isPicklableTermRef(ref1) then
        if variance > 0 then
          tryExpandCapSet(ref, parent).getOrElse(List(defn.Caps_any.termRef))
        else
          unpicklableFallback(ref)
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
        if enclMethodType != null && (c.binder eq enclMethodType) then
          List(withClassifier(defn.Caps_fresh.termRef, c.classifier, parent))
        else if enclMethodType == null && isOwnResultCap(c) && variance >= 0 then
          // ResultCap bound by `defSym`'s own method type is written as `caps.any` (`^`)
          // in the result type tree and mapped back to `ResultCap` by `Setup.toResultInReturnType`.
          List(withClassifier(defn.Caps_any.termRef, c.classifier, parent))
        else
          unpicklableFallback(c).map(withClassifier(_, c.classifier, parent))
      case c: LocalCap =>
        val cls = c.hiddenSet.classifier
        val isOwnLocalCap =
          c.ccOwner.isContainedIn(defSym)
          || c.hiddenSet.owner.isContainedIn(defSym)
          || (c.origin match
            case Origin.InDecl(sym, _) => sym == defSym
            case _ => false)
        if isOwnLocalCap then
          if variance >= 0 || defSym.isClass then
            List(withClassifier(defn.Caps_any.termRef, cls, parent))
          else
            Nil
        else if variance > 0 then
          // A foreign LocalCap is widened to its enclosing prefix in covariant position.
          c.prefix match
            case pre: TermRef if pre.symbol != defSym && isPicklableTermRef(mapVarMirror(pre)) =>
              reifyTermRef(pre, parent).map(withClassifier(_, cls, parent))
            case pre: TermParamRef if boundBinders.contains(pre.binder) =>
              List(withClassifier(pre, cls, parent))
            case pre: ThisType
            if pre.cls.derivesFromCapability && !pre.cls.isPackageObject && isPicklableThis(pre.cls) =>
              val base = if pre.cls.is(ModuleClass) then pre.cls.sourceModule.termRef else pre
              List(withClassifier(base, cls, parent))
            case _ =>
              List(withClassifier(defn.Caps_any.termRef, cls, parent))
        else
          unpicklableFallback(c).map(withClassifier(_, cls, parent))
      case ReadOnly(u) =>
        reifyCap(u, parent).map:
          case t @ ReadOnlyCapability(_) => t
          case t => ReadOnlyCapability(t)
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
        // `Maybe` capabilities are compiler-internal and cannot be represented in `@retains`.
        // Since `{}` <: `{u?}` <: `{u}`, widen in covariant position, narrow in contravariant
        // position, and reject in invariant position.
        if variance > 0 then reifyCap(u, parent)
        else unpicklableFallback(c)
      case c: TermRef =>
        reifyTermRef(c, parent)
      case c: ThisType =>
        if !isPicklableThis(c.cls) then
          unpicklableFallback(c)
        else if leaksPrivate(c.cls) then
          if variance > 0 then List(defn.Caps_any.termRef)
          else
            if !leakedPrivates.contains(c.cls) then leakedPrivates += c.cls
            List(c)
        else List(c)
      case c: TermParamRef =>
        if boundBinders.contains(c.binder) then List(c)
        else unpicklableFallback(c)
      case c: TypeRef =>
        val sym = c.symbol
        val picklablePrefix = c.prefix match
          case NoPrefix =>
            !sym.owner.isContainedIn(defSym) || sym.is(TypeParam) && sym.owner == defSym
          case pre: ThisType =>
            isPicklableThis(pre.cls)
          case pre: TermRef =>
            isPicklableTermRef(mapVarMirror(pre))
          case pre: TermParamRef =>
            boundBinders.contains(pre.binder)
          case pre: RecThis =>
            boundRecTypes.contains(pre.binder)
          case _ => false
        if !sym.exists || !picklablePrefix then
          unpicklableFallback(c)
        else
          val leaked =
            if leaksPrivate(sym) then sym
            else c.prefix match
              case pre: TermRef => leakedPrivateIn(mapVarMirror(pre))
              case pre: ThisType if leaksPrivate(pre.cls) => pre.cls
              case _ => NoSymbol
          if leaked.exists then
            if variance > 0 then List(defn.Caps_any.termRef)
            else
              if !leakedPrivates.contains(leaked) then leakedPrivates += leaked
              List(c)
          else List(c)
      case c: TypeParamRef =>
        if boundBinders.contains(c.binder) then List(c)
        else unpicklableFallback(c)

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
          parent1 match
            case AnnotatedType(_, _: RetainingAnnotation) => parent1
            case _ if parent1.derivesFromCapability =>
              AnnotatedType(parent1, RetainingAnnotation(defn.RetainsAnnot, defn.NothingType))
            case _ => parent1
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
            atPhase(ccPhase.prev)(cls.info.decl(rname).suchThat(_.is(ParamAccessor)).symbol)
          else NoSymbol
        if origMbr.exists && origMbr.is(ParamAccessor)
            && !hasExplicitRefinement(orig, rname)
        then
          if atPhase(ccPhase.prev)(origMbr.is(Private)) then
            reify(parent, orig)
          else
            val parent1 = reify(parent, orig)
            val mbrInfo = atPhase(ccPhase.prev)(parent1.memberInfo(origMbr))
            val widenedRinfo = rinfo match
              case ref: TermRef if !origMbr.info.isSingleton =>
                val rawWiden = ref.widen.stripCapturing
                val base =
                  if atPhase(ccPhase.prev)(!(mbrInfo <:< rawWiden)) then mbrInfo.stripAnnots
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
            else atVariance(0)(args.zipWithConserve(origArgs)(reify))
          else if tparams.hasSameLengthAs(args) then
            args.zipWithConserve(tparams): (a, tp) =>
              atVariance(variance * tp.paramVarianceSign)(reify(a, NoType))
          else atVariance(0)(args.mapConserve(reify(_, NoType)))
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
      case tp: AliasingBounds =>
        val origAlias =
          if !orig.exists then NoType
          else orig.dealias.stripAnnots match
            case oa: AliasingBounds => oa.alias
            case _ => NoType
        tp.derivedAlias(atVariance(0)(reify(tp.alias, origAlias)))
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
        val savedRecs = boundRecTypes
        boundRecTypes = boundRecTypes + tp
        try tp.rebind(reify(tp.parent, NoType))
        finally boundRecTypes = savedRecs
      case tp: MatchType =>
        tp.derivedMatchType(
          reify(tp.bound, NoType),
          atVariance(0)(reify(tp.scrutinee, NoType)),
          tp.cases.mapConserve(reify(_, NoType)))
      case tp: HKTypeLambda =>
        val savedBinders = boundBinders
        boundBinders = boundBinders + tp
        try tp.derivedLambdaType(
          paramInfos = atVariance(0)(tp.paramInfos.mapConserve(reify(_, NoType).bounds)),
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
    if unpicklableInvariants.nonEmpty then
      val capsStr = unpicklableInvariants.map(_.showAsCapability).mkString(", ")
      report.error(
        em"""${defSym.showLocated} needs an explicit type annotation because its inferred type $ccType
            |contains unpicklable capability $capsStr in an invariant position.""",
        defSym.srcPos)
    if (leakedPrivates.nonEmpty || unpicklableInvariants.nonEmpty) && origType.exists then origType
    else result
  end reifyCapturingType

  /** Strip `@caps.declared` annotations that were only needed between PostTyper and Setup. */
  private def stripDeclared(using Context) = new TypeMap:
    def apply(t: Type): Type = t match
      case AnnotatedType(parent, ann) if ann.symbol == defn.DeclaredAnnot => apply(parent)
      case tp @ AnnotatedType(parent, ann) => tp.derivedAnnotatedType(apply(parent), ann)
      case _ => mapOver(t)

  /** Write inferred capture types from `ccTree` back into `unit.tpdTree` before pickling
   *  and record the corresponding post-CC symbol infos in `CaptureRunInfo`.
   */
  def materialize(
    unit: CompilationUnit,
    ccTree: Tree,
    inferredSelfTypes: EqHashMap[ClassSymbol, Type]
  )(using Context): Unit =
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
    val run = ctx.run

    def recordInfo(sym: Symbol, info: Type): Unit =
      if run != null then run.recordMaterializedInfo(sym, info)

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
              recordInfo(sym, tpt1.tpe)
            else
              val cleaned = stripDecl(sym.info)
              if cleaned ne sym.info then recordInfo(sym, cleaned)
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
                if newInfo ne sym.info then recordInfo(sym, newInfo)
              else
                val cleaned = stripDecl(sym.info)
                if cleaned ne sym.info then recordInfo(sym, cleaned)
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
                  recordInfo(selfSym, reified)
                case _ =>
                  recordInfo(cls, cinfo.derivedClassInfo(selfInfo = reified))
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

    // Transform `unit.tpdTree` at `ccPhase.prev` so tree rebuilds (e.g. `cpy.Select`)
    // see pre-CC denotations rather than Setup's transformed infos.
    unit.tpdTree = atPhase(ccPhase.prev)(updater.transform(unit.tpdTree))
  end materialize
end MaterializeCaptures
