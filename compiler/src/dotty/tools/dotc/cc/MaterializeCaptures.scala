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
 *  symbol infos via `recordInfo` so downstream phases (`Pickler`, `sbt.ExtractAPI`,
 *  `Inlining`, `RefChecks`, and subsequent REPL runs) see the same types as TASTy.
 */
class MaterializeCaptures(
  ccPhase: Phase,
  checker: CheckCaptures.CheckerAPI,
  recordInfo: (Symbol, Type) => Unit
):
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
    var enclEmittedFresh: Boolean = false
    var boundBinders: SimpleIdentitySet[LambdaType] = SimpleIdentitySet.empty
    var boundRecTypes: SimpleIdentitySet[RecType] = SimpleIdentitySet.empty
    var variance: Int = initialVariance
    var seenExpanded: SimpleIdentitySet[Symbol] = SimpleIdentitySet.empty + defSym
    val leakedPrivates = mutable.ListBuffer.empty[Symbol]
    val unpicklableInvariants = mutable.ListBuffer.empty[Capability]
    val unpicklableRefinements = mutable.ListBuffer.empty[Symbol]

    inline def atVariance[T](v: Int)(op: => T): T =
      val saved = variance
      variance = v
      try op finally variance = saved

    def accessBoundary(sym: Symbol): Symbol =
      if sym.is(Private) || !sym.owner.isClass then sym.owner
      else if sym.privateWithin.exists then sym.privateWithin
      else if sym.is(Package) then sym
      else accessBoundary(sym.owner)

    // Evaluate privacy against pre-CC flags since Setup strips `Private` from
    // refining parameter accessors during CheckCaptures.
    val defBoundary: Symbol = atPhase(ccPhase.prev)(accessBoundary(defSym))

    /** Would referring to `other` in `defSym`'s signature be flagged by `Checking.checkNoPrivateLeaks`? */
    def leaksPrivate(other: Symbol): Boolean = atPhase(ccPhase.prev):
      other.is(Private, butNot = TypeParam)
      && !other.isAllOf(LocalParamAccessor)
      && {
        val otherBoundary = other.owner
        val otherLinkedBoundary = otherBoundary.linkedClass
        !(defBoundary.isContainedIn(otherBoundary) ||
          otherLinkedBoundary.exists && defBoundary.isContainedIn(otherLinkedBoundary))
      }

    /** The first symbol along `tp` (including its prefix chain) that leaks a private definition, or `NoSymbol`. */
    def leakedPrivateIn(tp: NamedType): Symbol =
      if leaksPrivate(tp.symbol) then tp.symbol
      else tp.prefix match
        case pre: NamedType => leakedPrivateIn(pre)
        case pre: ThisType => leakedPrivateIn(pre.tref)
        case _ => NoSymbol

    def isPicklableThis(cls: ClassSymbol): Boolean =
      !cls.isContainedIn(defSym) || cls == defSym

    def isPicklablePrefix(pre: Type, sym: Symbol): Boolean = pre match
      case NoPrefix =>
        !sym.owner.isContainedIn(defSym) || sym.is(Param) && sym.owner == defSym
      case pre: ThisType => isPicklableThis(pre.cls)
      case pre: TermRef => isPicklableTermRef(pre)
      case pre: TermParamRef => boundBinders.contains(pre.binder)
      case pre: RecThis => boundRecTypes.contains(pre.binder)
      case _ => false

    def isPicklableTermRef(ref: TermRef): Boolean =
      val sym = ref.symbol
      sym.exists && sym != defSym && ref.name != nme.SKOLEM && isPicklablePrefix(ref.prefix, sym)

    def mapVarMirror(ref: TermRef): TermRef =
      ccState.varMirrorOrigins.lookup(ref.symbol) match
        case origVar: Symbol => origVar.termRef
        case null =>
          ref.prefix match
            case pre: TermRef =>
              val pre1 = mapVarMirror(pre)
              if pre1 eq pre then ref else TermRef(pre1, ref.symbol)
            case _ => ref

    def withClassifier(bases: List[Type], cls: Symbol, parent: Type): List[Type] = cls match
      case cls: ClassSymbol if cls == defn.NothingClass => Nil
      case cls: ClassSymbol if !cls.isTopClassifier && cls != parent.inheritedClassifier =>
        bases.map(OnlyCapability(_, cls))
      case _ => bases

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
        if (cs eq CaptureSet.Fluid) || cs.elems.isEmpty || cs.elems.exists(_.core.isInstanceOf[RootCapability]) then None
        else
          val saved = seenExpanded
          seenExpanded = seenExpanded + ref.symbol
          try
            val expanded = cs.elems.toList.flatMap(reifyCap(_, parent))
            if expanded.exists(mentionsGlobalCap) then None
            else Some(expanded)
          finally seenExpanded = saved

    def reifyThisType(pre: ThisType, parent: Type): List[Type] =
      if !isPicklableThis(pre.cls) then
        unpicklableFallback(pre)
      else if pre.cls.is(ModuleClass) then
        reifyTermRef(pre.cls.sourceModule.termRef, parent)
      else
        val leaked = leakedPrivateIn(pre.tref)
        if leaked.exists then
          if variance > 0 then widenPrefix(pre.tref.prefix, pre, parent)
          else
            if !leakedPrivates.contains(leaked) then leakedPrivates += leaked
            List(pre)
        else List(pre)

    def widenPrefix(prefix: Type, fallbackCap: Capability, parent: Type): List[Type] = prefix match
      case pre: ThisType if pre.cls.derivesFromCapability && !pre.cls.isPackageObject =>
        reifyThisType(pre, parent)
      case pre: TermRef if pre.symbol != defSym =>
        reifyTermRef(pre, parent)
      case pre: TermParamRef if boundBinders.contains(pre.binder) =>
        List(pre)
      case _ =>
        unpicklableFallback(fallbackCap)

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
            tryExpandCapSet(ref, parent).getOrElse(widenPrefix(ref1.prefix, ref1, parent))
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
          enclEmittedFresh = true
          withClassifier(List(defn.Caps_fresh.termRef), c.classifier, parent)
        else if enclMethodType == null && isOwnResultCap(c) && variance >= 0 then
          // ResultCap bound by `defSym`'s own method type is written as `caps.any` (`^`)
          // in the result type tree and mapped back to `ResultCap` by `Setup.toResultInReturnType`.
          withClassifier(List(defn.Caps_any.termRef), c.classifier, parent)
        else
          withClassifier(unpicklableFallback(c), c.classifier, parent)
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
            withClassifier(List(defn.Caps_any.termRef), cls, parent)
          else
            Nil
        else if variance > 0 then
          // A foreign LocalCap is widened to its enclosing prefix in covariant position.
          withClassifier(widenPrefix(c.prefix, c, parent), cls, parent)
        else
          withClassifier(unpicklableFallback(c), cls, parent)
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
        reifyThisType(c, parent)
      case c: TermParamRef =>
        if boundBinders.contains(c.binder) then List(c)
        else unpicklableFallback(c)
      case c: TypeRef =>
        val sym = c.symbol
        val c1 = c.prefix match
          case pre: TermRef =>
            val pre1 = mapVarMirror(pre)
            if pre1 eq pre then c else TypeRef(pre1, sym)
          case _ => c
        if !sym.exists || !isPicklablePrefix(c1.prefix, sym) then
          unpicklableFallback(c)
        else
          val leaked = leakedPrivateIn(c1)
          if leaked.exists then
            if variance > 0 then List(defn.Caps_any.termRef)
            else
              if !leakedPrivates.contains(leaked) then leakedPrivates += leaked
              List(c1)
          else List(c1)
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
            case _ if parent1.derivesFromCapability && parent1.typeParams.isEmpty && !parent1.isSingleton =>
              AnnotatedType(parent1, RetainingAnnotation(defn.RetainsAnnot, defn.NothingType))
            case _ => parent1
        else parent1 match
          case AnnotatedType(p, prevAnn: RetainingAnnotation) if prevAnn.isStrict =>
            val prevElems = prevAnn.retainedType.retainedElementsRaw
            val all = dedupTypes(prevElems ++ elems)
            AnnotatedType(p, mkRetainingAnnot(defn.RetainsAnnot, all))
          case _ =>
            AnnotatedType(parent1, mkRetainingAnnot(defn.RetainsAnnot, elems))

    def hasExplicitRefinement(orig: Type, rname: Name): Boolean =
      orig.exists && (orig.dealias.stripAnnots match
        case RefinedType(p, n, _) => n == rname || hasExplicitRefinement(p, rname)
        case _ => false)

    def mapMethodType(mt: MethodType, origParams: List[Type], origRes: Type): (MethodType, Boolean) =
      val savedBinders = boundBinders
      boundBinders = boundBinders + mt
      try
        val ptypes1 = atVariance(-variance):
          if origParams.hasSameLengthAs(mt.paramInfos) then
            mt.paramInfos.zipWithConserve(origParams)(reify)
          else mt.paramInfos.mapConserve(reify(_, NoType))
        val savedEncl = enclMethodType
        val savedFresh = enclEmittedFresh
        if mt.marksExistentialScope then
          enclMethodType = mt
          enclEmittedFresh = false
        val (res1, emittedFresh) =
          try (reify(mt.resType, origRes), mt.marksExistentialScope && enclEmittedFresh)
          finally
            enclMethodType = savedEncl
            enclEmittedFresh = savedFresh
        (mt.derivedLambdaType(paramInfos = ptypes1, resType = res1), emittedFresh)
      finally boundBinders = savedBinders

    def mapTypeLambda(tl: TypeLambda, origTl: Type): Type =
      val savedBinders = boundBinders
      boundBinders = boundBinders + tl
      try
        val (origBounds, origRes) = origTl match
          case otl: TypeLambda if otl.paramInfos.hasSameLengthAs(tl.paramInfos) =>
            (otl.paramInfos, otl.resType)
          case _ => (Nil, NoType)
        val bounds1 = atVariance(0):
          if origBounds.nonEmpty then
            tl.paramInfos.zipWithConserve(origBounds)((b, ob) => reify(b, ob).bounds)
          else tl.paramInfos.mapConserve(reify(_, NoType).bounds)
        val res1 = reify(tl.resType, origRes)
        tl.derivedLambdaType(paramInfos = bounds1, resType = res1)
      finally boundBinders = savedBinders

    /** Invert `Recheck.mapExprType`: convert `ContextFunction0[T]` (and any enclosing
     *  `CapturingType`s or annotations such as `@consume`) back into `ExprType`.
     */
    def reifyByName(tp: Type, origRes: Type): Option[Type] =
      def decompose(
        t: Type,
        annots: List[Annotation],
        refs: List[CaptureSet]
      ): Option[(Type, List[Annotation], List[CaptureSet])] = t.stripTypeVar match
        case CapturingType(parent, cs) =>
          decompose(parent, annots, cs :: refs)
        case AnnotatedType(parent, ann) =>
          if ann.symbol == defn.DeclaredAnnot || ann.symbol == defn.InferredAnnot then
            decompose(parent, annots, refs)
          else
            decompose(parent, ann :: annots, refs)
        case AppliedType(tycon, ccRes :: Nil) if defn.isByNameFunctionClass(tycon.typeSymbol) =>
          Some((ccRes, annots, refs))
        case _ => None
      decompose(tp, Nil, Nil).map: (ccRes, annots, css) =>
        val res0 = reify(ccRes, origRes)
        val res1 = annots.foldLeft(res0)((t, ann) => AnnotatedType(t, ann))
        val nonFluid = css.filterNot(_ eq CaptureSet.Fluid)
        if nonFluid.isEmpty then ExprType(res1)
        else
          val elems = dedupTypes(nonFluid.flatMap(_.elems.toList.flatMap(reifyCap(_, res1))))
          if elems.isEmpty then ExprType(res1)
          else ExprType(AnnotatedType(res1, mkRetainingAnnot(defn.RetainsByNameAnnot, elems)))

    def reify(tp0: Type, orig: Type): Type =
      val tp = tp0.stripTypeVar
      val origU = if orig.exists then orig.dealias.stripAnnots else NoType
      val origRes = origU match
        case ExprType(r) => r
        case _ => NoType
      reifyByName(tp, origRes).getOrElse(reifyNormal(tp, orig, origU))

    def reifyNormal(tp: Type, orig: Type, origU: Type): Type = tp match
      case CapturingType(parent, refs) =>
        wrapWithRetains(reify(parent, orig), refs)
      case tp @ AnnotatedType(parent, ann) =>
        if ann.symbol == defn.DeclaredAnnot || ann.symbol == defn.InferredAnnot then
          reify(parent, orig)
        else
          tp.derivedAnnotatedType(reify(parent, orig), ann)
      case tp @ defn.RefinedFunctionOf(mt: MethodType) =>
        val (origParams, origRes) = origU match
          case defn.RefinedFunctionOf(omt: MethodType) => (omt.paramInfos, omt.resType)
          case defn.FunctionOf(op, or, _) => (op, or)
          case _ => (Nil, NoType)
        val (mt1, emittedFresh) = mapMethodType(mt, origParams, origRes)
        val keepDependent = emittedFresh && !mt1.resType.containsGlobalFreshDirectly
        mt1.toFunctionType(alwaysDependent = keepDependent)
      case tp @ RefinedType(parent, rname, rinfo) =>
        val cls = parent.stripCapturing.typeSymbol
        val origMbr =
          if cls.isClass && !defn.isFunctionClass(cls) then
            atPhase(ccPhase.prev)(cls.info.decl(rname).suchThat(_.is(ParamAccessor)).symbol)
          else NoSymbol
        if origMbr.exists && !hasExplicitRefinement(orig, rname) then
          if atPhase(ccPhase.prev)(origMbr.is(Private)) then
            if variance <= 0 && !(parent.memberInfo(origMbr) frozen_<:< rinfo) then
              if !unpicklableRefinements.contains(origMbr) then unpicklableRefinements += origMbr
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
          val (origParent, origRinfo) = origU match
            case RefinedType(op, `rname`, or) => (op, or)
            case _ => (NoType, NoType)
          tp.derivedRefinedType(reify(parent, origParent), rname, reify(rinfo, origRinfo))
      case tp @ FlexibleType(hi) =>
        val origHi = origU match
          case FlexibleType(ohi) => ohi
          case _ => NoType
        tp.derivedFlexibleType(reify(hi, origHi))
      case tp @ AppliedType(tycon, args) =>
        val origArgs = origU match
          case AppliedType(_, oargs) if oargs.hasSameLengthAs(args) => oargs
          case _ => Nil
        val tycon1 = reify(tycon, NoType)
        val tparams = tycon.typeParams
        val hasTparams = tparams.hasSameLengthAs(args)
        def reifyArg(a: Type, oa: Type, i: Int): Type = a match
          case _: TypeBounds => reify(a, oa)
          case _ =>
            val v = if hasTparams then variance * tparams(i).paramVarianceSign else 0
            atVariance(v)(reify(a, oa))
        var i = 0
        val args1 =
          if origArgs.nonEmpty then
            args.zipWithConserve(origArgs): (a, oa) =>
              val res = reifyArg(a, oa, i)
              i += 1
              res
          else
            args.mapConserve: a =>
              val res = reifyArg(a, NoType, i)
              i += 1
              res
        tp.derivedAppliedType(tycon1, args1)
      case tp: MethodType =>
        val (origParams, origRes) = origU match
          case omt: MethodType => (omt.paramInfos, omt.resType)
          case _ => (Nil, NoType)
        mapMethodType(tp, origParams, origRes)._1
      case tp: TypeLambda =>
        mapTypeLambda(tp, origU)
      case tp: AliasingBounds =>
        val origAlias = origU match
          case oa: AliasingBounds => oa.alias
          case _ => NoType
        tp.derivedAlias(atVariance(0)(reify(tp.alias, origAlias)))
      case tp: TypeBounds =>
        val (origLo, origHi) = origU match
          case ob: TypeBounds => (ob.lo, ob.hi)
          case _ => (NoType, NoType)
        val lo1 = atVariance(-variance)(reify(tp.lo, origLo))
        val hi1 = reify(tp.hi, origHi)
        tp.derivedTypeBounds(lo1, hi1)
      case tp: AndType =>
        val (o1, o2) = origU match
          case AndType(a, b) => (a, b)
          case _ => (NoType, NoType)
        tp.derivedAndType(reify(tp.tp1, o1), reify(tp.tp2, o2))
      case tp: OrType =>
        val (o1, o2) = origU match
          case OrType(a, b) => (a, b)
          case _ => (NoType, NoType)
        tp.derivedOrType(reify(tp.tp1, o1), reify(tp.tp2, o2))
      case tp: RecType =>
        val origParent = origU match
          case ort: RecType => ort.parent
          case _ => NoType
        val savedRecs = boundRecTypes
        boundRecTypes = boundRecTypes + tp
        try tp.rebind(reify(tp.parent, origParent))
        finally boundRecTypes = savedRecs
      case tp: MatchType =>
        tp.derivedMatchType(
          reify(tp.bound, NoType),
          atVariance(0)(reify(tp.scrutinee, NoType)),
          tp.cases.mapConserve(reify(_, NoType)))
      case tp: ExprType =>
        val origRes = origU match
          case ExprType(r) => r
          case _ => NoType
        tp.derivedExprType(reify(tp.resType, origRes))
      case tp: NamedType =>
        val pre = tp.prefix
        if (pre eq NoPrefix) || tp.symbol.is(Package) || tp.symbol.isStatic then tp
        else
          val origPre = origU match
            case ont: NamedType if ont.symbol == tp.symbol => ont.prefix
            case _ => NoType
          tp.derivedSelect(atVariance(variance max 0)(reify(pre, origPre)))
      case tp @ SuperType(thistp, supertp) =>
        tp.derivedSuperType(reify(thistp, NoType), reify(supertp, NoType))
      case tp: SkolemType =>
        tp.derivedSkolemType(reify(tp.info, NoType))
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
    if unpicklableRefinements.nonEmpty then
      val mbrsStr = unpicklableRefinements.reverse.map(_.name.show).mkString(", ")
      report.error(
        em"""${defSym.showLocated} needs an explicit type annotation because its inferred type $ccType
            |refines private parameter $mbrsStr in a non-covariant position.""",
        defSym.srcPos)
    if (leakedPrivates.nonEmpty || unpicklableInvariants.nonEmpty || unpicklableRefinements.nonEmpty)
        && origType.exists then origType
    else result
  end reifyCapturingType

  /** Strip `@caps.declared` annotations that were only needed between PostTyper and Setup. */
  private def stripDeclared(using Context) = new TypeMap:
    def apply(t: Type): Type = t match
      case AnnotatedType(parent, ann) if ann.symbol == defn.DeclaredAnnot => apply(parent)
      case tp @ AnnotatedType(parent, ann) => tp.derivedAnnotatedType(apply(parent), ann)
      case _ => mapOver(t)

  /** Write inferred capture types from `ccTree` back into `unit.tpdTree` before pickling
   *  and record the corresponding post-CC symbol infos via `recordInfo`.
   */
  def materialize(
    unit: CompilationUnit,
    ccTree: Tree,
    inferredSelfTypes: EqHashMap[ClassSymbol, CaptureSet]
  )(using Context): Unit =
    val inferredTypes = EqHashMap[Symbol, Type]()
    ccTree.foreachSubTree:
      case vd: ValOrDefDef if vd.tpt.isInstanceOf[InferredTypeTree] && vd.symbol.exists =>
        inferredTypes(vd.symbol) = vd.tpt.nuType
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
        case (pt: PolyType, tparams :: rest) if pt.paramNames.hasSameLengthAs(tparams) =>
          val pSyms = tparams.map(_.symbol)
          val res1 = updateMethodResult(pt.resType, rest, newRes)
          val params1 = pt.paramInfos.mapConserve(stripDecl(_).bounds)
          pt.derivedLambdaType(paramInfos = params1, resType = res1.subst(pSyms, pt.paramRefs))
        case (mt: MethodType, vparams :: rest) if mt.paramNames.hasSameLengthAs(vparams) =>
          val pSyms = vparams.map(_.symbol)
          val res1 = updateMethodResult(mt.resType, rest, newRes)
          val params1 = mt.paramInfos.mapConserve(stripDecl)
          mt.derivedLambdaType(paramInfos = params1, resType = res1.subst(pSyms, mt.paramRefs))
        case (et: ExprType, Nil) =>
          et.derivedExprType(newRes)
        case _ =>
          newRes

    def replaceRefinedBase(tp: Type, newBase: Type): Type = tp match
      case tp @ RefinedType(parent, rname, rinfo) =>
        tp.derivedRefinedType(replaceRefinedBase(parent, newBase), rname, rinfo)
      case _ => newBase

    val updater = new TreeMap:
      private var inInline = false

      private def updateTpt(tpt: Tree, sym: Symbol)(using Context): (Tree, Boolean) =
        tpt match
          case tpt: InferredTypeTree if shouldMaterialize(sym, inInline) =>
            val ccTpe = inferredTypes.lookup(sym)
            if ccTpe != null then
              val origCleaned = stripDecl(tpt.tpe)
              val initVar = if sym.is(Mutable) then 0 else 1
              val reified = reifyCapturingType(ccTpe, origCleaned, sym, initialVariance = initVar)(using ccCtx)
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
          // Record inferred self types for non-effectively-sealed classes, and also
          // materialize `self =>` with an inferred self type since TASTy's `SELFDEF`
          // otherwise drops the inferred capture set and looks like an explicit pure self type.
          val selfRefs: CaptureSet | Null =
            if cls.isLocalToBlock && !inInline then null
            else
              val recorded = inferredSelfTypes.lookup(cls)
              if recorded != null then recorded
              else if !impl.self.isEmpty
                  && impl.self.tpt.isInstanceOf[InferredTypeTree]
                  && !cls.is(ModuleClass)
                  && !cls.isPureClass
              then
                MaterializeCaptures.unwrapRefinements(inContext(ccCtx)(cls.classInfo.selfType)) match
                  case CapturingType(_, refs) => refs
                  case _ => null
              else null
          val impl1 = transform(impl).asInstanceOf[Template]
          val impl2 =
            if selfRefs != null then
              val selfBase =
                if !impl1.self.isEmpty && impl1.self.tpt.tpe.exists then impl1.self.tpt.tpe
                else cls.appliedRef
              val reified = reifyCapturingType(
                CapturingType(selfBase, selfRefs), selfBase, cls, initialVariance = -1)(using ccCtx)
              val cinfo = cls.classInfo
              cinfo.selfInfo match
                case selfSym: Symbol =>
                  recordInfo(selfSym, replaceRefinedBase(selfSym.info, reified))
                case existing: Type =>
                  recordInfo(cls, cinfo.derivedClassInfo(selfInfo = replaceRefinedBase(existing, reified)))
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
            if tpe1.isRepeatedParam || tpe1.hasAnnotation(defn.InferredAnnot) then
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

object MaterializeCaptures:
  def unwrapRefinements(tp: Type)(using Context): Type = tp match
    case RefinedType(parent, _, _) => unwrapRefinements(parent)
    case _ => tp
