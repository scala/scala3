package dotty.tools
package dotc
package cc

import core.*
import Types.*, Symbols.*, Contexts.*, Annotations.*, Flags.*, Names.*, Decorators.*
import Phases.Phase
import DenotTransformers.DenotTransformer
import StdNames.nme
import NameOps.isReplWrapperName
import ast.{tpd, untpd}
import typer.Checking
import config.Printers.capt
import util.{EqHashMap, SimpleIdentitySet}
import Capabilities.*
import collection.mutable
import tpd.*

/** Materializes CC-inferred capture types, self types, and exempt class use sets
 *  for interface definitions back into `unit.tpdTree` (as picklable `RetainingAnnotation`s)
 *  and records the corresponding post-CC symbol infos via `recordInfo` so `Pickler`,
 *  `sbt.ExtractAPI`, `Inlining`, `RefChecks`, and REPL runs see the same types as TASTy.
 */
class MaterializeCaptures(
  ccPhase: Phase,
  recordInfo: (Symbol, Type) => Unit
):

  /** Lower a CC-inferred type `ccType` into a picklable Scala 3 type with
   *  `RetainingAnnotation`s conforming to `origType` outside capture checking.
   */
  private def reifyCapturingType(
    ccType: Type,
    origType: Type,
    defSym: Symbol,
    initialVariance: Int = 1,
    ownBinders: SimpleIdentitySet[MethodicType] = SimpleIdentitySet.empty
  )(using Context): Type =
    var errorDetail: String | Null = null
    def fail(detail: String): Unit = if errorDetail == null then errorDetail = detail

    // Evaluate privacy against pre-CC flags since Setup strips `Private` from
    // refining parameter accessors during CheckCaptures.
    lazy val defBoundary: Symbol = atPhase(ccPhase.prev)(Checking.accessBoundary(defSym))

    def leakedPrivateIn(tp: NamedType, allowLocalParamAccessor: Boolean = true): Symbol =
      val sym = tp.symbol
      val leaked = atPhase(ccPhase.prev):
        Checking.isPrivateLeak(sym, defBoundary)
        && !(allowLocalParamAccessor && sym.isAllOf(LocalParamAccessor))
      if leaked then sym
      else tp.prefix match
        case pre: NamedType => leakedPrivateIn(pre, allowLocalParamAccessor)
        case pre: ThisType => leakedPrivateIn(pre.tref, allowLocalParamAccessor)
        case _ => NoSymbol

    object reifier extends TypeMap:
      variance = initialVariance

      private var enclMethodType: MethodType | Null = null
      private var enclEmittedFresh: Boolean = false
      private var boundBinders: SimpleIdentitySet[LambdaType] = SimpleIdentitySet.empty
      private var boundRecTypes: SimpleIdentitySet[RecType] = SimpleIdentitySet.empty

      private inline def withBinder[T](lt: LambdaType)(op: => T): T =
        val saved = boundBinders
        boundBinders += lt
        try op finally boundBinders = saved

      def isPicklableThis(cls: ClassSymbol): Boolean =
        !cls.isContainedIn(defSym) || cls == defSym

      def isPicklablePrefix(pre: Type, sym: Symbol): Boolean = pre match
        case NoPrefix => !sym.owner.isContainedIn(defSym) || sym.is(Param) && sym.owner == defSym
        case pre: ThisType => isPicklableThis(pre.cls)
        case pre: TermRef => isPicklableTermRef(pre)
        case pre: TermParamRef => boundBinders.contains(pre.binder)
        case pre: RecThis => boundRecTypes.contains(pre.binder)
        case _ => false

      def isPicklableTermRef(ref: TermRef): Boolean =
        val sym = ref.symbol
        sym.exists && sym != defSym && ref.name != nme.SKOLEM && isPicklablePrefix(ref.prefix, sym)

      def applyOnly(t: Type, cls: ClassSymbol): Type =
        if cls.isTopClassifier then t
        else t match
          case OnlyCapability(_, prevCls) if prevCls.isSubClass(cls) => t
          case OnlyCapability(base, prevCls) if cls.isSubClass(prevCls) => OnlyCapability(base, cls)
          case ReadOnlyCapability(u) => ReadOnlyCapability(applyOnly(u, cls))
          case _ => OnlyCapability(t, cls)

      def withClassifier(bases: List[Type], cls: Symbol, parent: Type): List[Type] = cls match
        case cls: ClassSymbol if cls == defn.NothingClass => Nil
        case cls: ClassSymbol if !cls.isTopClassifier && cls != parent.inheritedClassifier =>
          bases.map(applyOnly(_, cls))
        case _ => bases

      def isGlobalFresh(t: Type): Boolean = t match
        case AnnotatedType(p, _) => isGlobalFresh(p)
        case _ => t eq defn.Caps_fresh.termRef

      def fallback(c: Capability): List[Type] =
        if variance > 0 then List(defn.Caps_any.termRef)
        else if variance < 0 then Nil
        else
          fail(i"contains unpicklable capability ${c.showAsCapability} in an invariant position")
          Nil

      def checkPrivate(tp: NamedType, result: Type, parent: Type): List[Type] =
        val leaked = leakedPrivateIn(tp)
        if !leaked.exists then List(result)
        else if variance > 0 then tp.prefix match
          case pre: ThisType if pre.cls.derivesFromCapability && !pre.cls.isPackageObject =>
            reifyCap(pre, parent)
          case _ => List(defn.Caps_any.termRef)
        else
          fail(i"refers to private $leaked")
          List(result)

      def isOwnResultCap(c: ResultCap): Boolean =
        ownBinders.contains(c.binder) || (defSym.is(Method, butNot = Accessor) && (c.origin match
          case lc: LocalCap => lc.ccOwner.isContainedIn(defSym)
          case _ => false))

      def reifyCap(c: Capability, parent: Type): List[Type] = c match
        case GlobalAny =>
          List(defn.Caps_any.termRef)
        case GlobalFresh =>
          if enclMethodType != null then
            enclEmittedFresh = true
            List(defn.Caps_fresh.termRef)
          else fallback(c)
        case c: ResultCap =>
          if enclMethodType != null && (c.binder eq enclMethodType) then
            enclEmittedFresh = true
            withClassifier(List(defn.Caps_fresh.termRef), c.classifier, parent)
          else if isOwnResultCap(c) then
            if variance >= 0 then withClassifier(List(defn.Caps_any.termRef), c.classifier, parent)
            else Nil
          else
            withClassifier(fallback(c), c.classifier, parent)
        case c: LocalCap =>
          val cls = c.hiddenSet.classifier
          val isOwn =
            c.ccOwner.isContainedIn(defSym)
            || c.hiddenSet.owner.isContainedIn(defSym)
            || (c.origin match { case Origin.InDecl(sym, _) => sym == defSym; case _ => false })
          if isOwn then
            if variance >= 0 || defSym.isClass then withClassifier(List(defn.Caps_any.termRef), cls, parent)
            else Nil
          else
            withClassifier(fallback(c), cls, parent)
        case ReadOnly(u) =>
          reifyCap(u, parent).map:
            case t @ ReadOnlyCapability(_) => t
            case t => ReadOnlyCapability(t)
        case Classified(u, only, except) =>
          if only == defn.NothingClass then Nil
          else reifyCap(u, parent).map: u1 =>
            except.foldLeft(applyOnly(u1, only))((t, e) => ExceptCapability(t, e))
        case Maybe(u) =>
          if variance > 0 then reifyCap(u, parent) else fallback(c)
        case c: TermRef =>
          if !isPicklableTermRef(c) then fallback(c) else checkPrivate(c, c, parent)
        case c: ThisType =>
          if !isPicklableThis(c.cls) then fallback(c)
          else if c.cls.is(ModuleClass) then reifyCap(c.cls.sourceModule.termRef, parent)
          else checkPrivate(c.tref, c, parent)
        case c: ParamRef =>
          if boundBinders.contains(c.binder) then List(c) else fallback(c)
        case c: TypeRef =>
          if c.symbol.exists && isPicklablePrefix(c.prefix, c.symbol) then checkPrivate(c, c, parent)
          else fallback(c)

      def normalizeElems(ts: List[Type]): List[Type] =
        val filtered =
          if ts.exists(_ eq defn.Caps_any.termRef) then
            defn.Caps_any.termRef :: ts.filter(isGlobalFresh)
          else ts
        val buf = mutable.ListBuffer.empty[Type]
        for t <- filtered do if !buf.exists(_ =:= t) then buf += t
        buf.toList

      def mkRetainingAnnot(annotCls: ClassSymbol, elems: List[Type]): RetainingAnnotation =
        if annotCls == defn.RetainsAnnot && elems.length == 1 && (elems.head eq defn.Caps_any.termRef) then
          RetainingAnnotation(defn.RetainsCapAnnot)
        else
          RetainingAnnotation(annotCls, elems.reduce((a, b) => OrType(a, b, soft = false)))

      def reifyElems(css: List[CaptureSet], parent: Type): List[Type] =
        normalizeElems(css.flatMap(_.elems.toList.flatMap(reifyCap(_, parent))))

      def wrapWithRetains(parent1: Type, refs: CaptureSet): Type =
        if refs eq CaptureSet.Fluid then parent1
        else
          val elems = reifyElems(refs :: Nil, parent1)
          if elems.isEmpty then parent1 match
            case AnnotatedType(_, _: RetainingAnnotation) => parent1
            case _ if parent1.derivesFromCapabilityKeepOpaques && parent1.typeParams.isEmpty && !parent1.isSingleton =>
              AnnotatedType(parent1, RetainingAnnotation(defn.RetainsAnnot, defn.NothingType))
            case _ => parent1
          else parent1 match
            case AnnotatedType(p, prevAnn: RetainingAnnotation) if prevAnn.isStrict =>
              val all = normalizeElems(prevAnn.retainedType.retainedElementsRaw ++ elems)
              AnnotatedType(p, mkRetainingAnnot(defn.RetainsAnnot, all))
            case _ =>
              AnnotatedType(parent1, mkRetainingAnnot(defn.RetainsAnnot, elems))

      // Perform type substitutions at `ccPhase.prev` so `CapturingType.unapply` inside
      // `SubstBindingMap` does not convert `RetainingAnnotation` back to `CaptureAnnotation`.
      override protected def derivedAppliedType(tp: AppliedType, tycon: Type, args: List[Type]): Type =
        atPhase(ccPhase.prev)(super.derivedAppliedType(tp, tycon, args))

      def mapMethodType(mt: MethodType): (MethodType, Boolean) = withBinder(mt):
        val ptypes1 = atVariance(-variance)(mt.paramInfos.mapConserve(this))
        val savedEncl = enclMethodType
        val savedFresh = enclEmittedFresh
        if mt.marksExistentialScope then
          enclMethodType = mt
          enclEmittedFresh = false
        val (res1, emittedFresh) =
          try (this(mt.resType), mt.marksExistentialScope && enclEmittedFresh)
          finally
            enclMethodType = savedEncl
            enclEmittedFresh = savedFresh
        (atPhase(ccPhase.prev)(mt.derivedLambdaType(paramInfos = ptypes1, resType = res1)), emittedFresh)

      def mapTypeLambda(tl: TypeLambda): Type = withBinder(tl):
        val bounds1 = atVariance(0)(tl.paramInfos.mapConserve(this(_).bounds))
        val res1 = this(tl.resType)
        atPhase(ccPhase.prev)(tl.derivedLambdaType(paramInfos = bounds1, resType = res1))

      /** Invert `Recheck.mapExprType`: convert `ContextFunction0[T]` back into `ExprType`. */
      def reifyByName(tp: Type): Option[Type] =
        def decompose(t: Type, annots: List[Annotation], refs: List[CaptureSet]): Option[(Type, List[Annotation], List[CaptureSet])] =
          t.stripTypeVar match
            case CapturingType(parent, cs) => decompose(parent, annots, cs :: refs)
            case AnnotatedType(parent, ann) => decompose(parent, ann :: annots, refs)
            case AppliedType(tycon, ccRes :: Nil) if defn.isByNameFunctionClass(tycon.typeSymbol) =>
              Some((ccRes, annots, refs))
            case _ => None
        decompose(tp, Nil, Nil).map: (ccRes, annots, css) =>
          val res1 = annots.foldLeft(this(ccRes))((t, ann) => AnnotatedType(t, ann))
          val nonFluid = css.filterNot(_ eq CaptureSet.Fluid)
          val elems = if nonFluid.isEmpty then Nil else reifyElems(nonFluid, res1)
          if elems.isEmpty then ExprType(res1)
          else ExprType(AnnotatedType(res1, mkRetainingAnnot(defn.RetainsByNameAnnot, elems)))

      def reifyRefinedType(tp: RefinedType): Type =
        val RefinedType(parent, rname, rinfo) = tp
        val origMbr = atPhase(ccPhase.prev):
          val cls = parent.classSymbol
          if cls.isClass && !defn.isFunctionClass(cls) then
            cls.info.decl(rname).suchThat(_.is(ParamAccessor)).symbol
          else NoSymbol
        if !origMbr.exists then mapOver(tp)
        else if atPhase(ccPhase.prev)(origMbr.is(Private)) then
          if variance <= 0 && !(parent.memberInfo(origMbr) frozen_<:< rinfo) then
            fail(i"refines private parameter ${origMbr.name} in a non-covariant position")
          this(parent)
        else
          val parent1 = this(parent)
          val mbrInfo = atPhase(ccPhase.prev)(parent1.memberInfo(origMbr))
          val widenedRinfo = rinfo match
            case ref: TermRef =>
              if (atPhase(ccPhase.prev)(origMbr.is(Tracked)) || origMbr.info.isSingleton || mbrInfo.isSingleton)
                  && isPicklableTermRef(ref)
                  && !leakedPrivateIn(ref, allowLocalParamAccessor = false).exists
              then ref
              else
                val base = mbrInfo.stripCapturing
                if base.isSingleton then base else CapturingType(base, ref.captureSet)
            case _ => rinfo
          val rinfo1 = this(widenedRinfo)
          if rinfo1 =:= mbrInfo && !rinfo1.existsPart(_.isInstanceOf[AnnotatedType]) then parent1
          else tp.derivedRefinedType(parent1, rname, rinfo1)

      def apply(tp0: Type): Type =
        val tp = tp0.stripTypeVar
        reifyByName(tp).getOrElse:
          tp match
            case CapturingType(parent, refs) =>
              wrapWithRetains(this(parent), refs)
            case tp @ AnnotatedType(parent, ann) =>
              tp.derivedAnnotatedType(this(parent), ann)
            case tp @ defn.RefinedFunctionOf(mt: MethodType) =>
              val (mt1, emittedFresh) = mapMethodType(mt)
              if emittedFresh && !mt1.resType.containsGlobalFreshDirectly then
                fail("contains a nested existential capture capability")
                atPhase(ccPhase.prev)(mt1.toFunctionType(alwaysDependent = false))
              else
                atPhase(ccPhase.prev)(mt1.toFunctionType(alwaysDependent = false))
            case tp: RefinedType => reifyRefinedType(tp)
            case tp: MethodType => mapMethodType(tp)._1
            case tp: TypeLambda => mapTypeLambda(tp)
            case tp: RecType =>
              val savedRecs = boundRecTypes
              boundRecTypes += tp
              val parent1 = try this(tp.parent) finally boundRecTypes = savedRecs
              if parent1 eq tp.parent then tp
              else atPhase(ccPhase.prev):
                val rt = RecType(rt => parent1.substRecThis(tp, rt.recThis))
                val isReferenced = rt.isReferredToBy(rt.parent) || rt.parent.existsPart:
                  case AnnotatedType(_, ann: RetainingAnnotation) => rt.isReferredToBy(ann.tpe)
                  case _ => false
                if isReferenced then rt else rt.parent
            case tp: LazyRef => this(tp.ref)
            case _ => mapOver(tp)
    end reifier

    val result = reifier(ccType)
    if errorDetail == null then result
    else
      report.error(
        em"${defSym.showLocated} needs an explicit type annotation because its inferred type $ccType\n$errorDetail.",
        defSym.srcPos)
      if origType.exists then origType else result
  end reifyCapturingType

  /** Write CC-inferred interface capture types back into `unit.tpdTree` before pickling
   *  and record the corresponding post-CC symbol infos via `recordInfo`.
   */
  def materialize(unit: CompilationUnit)(using Context): Unit =
    def isInterfaceMember(sym: Symbol): Boolean =
      sym.exists
      && sym.owner.isClass
      && !sym.isLocal
      && !sym.isOneOf(Param | ParamAccessor | ModuleVal | SelfName)
      && !sym.isConstructor
      && !sym.isAnonymousFunction
      && !Synthetics.isExcluded(sym)

    val ccCtx = ctx
    // PostTyper defers CleanupRetains under captureChecking so Setup can see
    // original closure formal annotations; clean remaining inferred trees here.
    val cleanRetains = atPhase(ccPhase.prev)(CleanupRetains())

    def ccResultType(
      info: Type,
      paramss: List[ParamClause],
      isMethod: Boolean,
      ownBinders: SimpleIdentitySet[MethodicType] = SimpleIdentitySet.empty
    )(using Context): (Type, SimpleIdentitySet[MethodicType]) =
      (info, paramss) match
        case (pt: PolyType, tparams :: rest) if pt.paramNames.hasSameLengthAs(tparams) =>
          val binders1 = if pt.marksExistentialScope then ownBinders + pt else ownBinders
          ccResultType(pt.instantiate(tparams.map(_.symbol.typeRef)), rest, isMethod, binders1)
        case (mt: MethodType, vparams :: rest) if mt.paramNames.hasSameLengthAs(vparams) =>
          val binders1 = if mt.marksExistentialScope then ownBinders + mt else ownBinders
          ccResultType(mt.instantiate(vparams.map(_.symbol.termRef)), rest, isMethod, binders1)
        case (et: ExprType, Nil) if isMethod => (et.resType, ownBinders + et)
        case (_, Nil) => (info, ownBinders)
        case _ => (NoType, ownBinders)

    def updateMethodResult(info: Type, paramss: List[ParamClause], newRes: Type)(using Context): Type =
      (info, paramss) match
        case (pt: PolyType, tparams :: rest) if pt.paramNames.hasSameLengthAs(tparams) =>
          pt.derivedLambdaType(resType = updateMethodResult(pt.resType, rest, newRes).subst(tparams.map(_.symbol), pt.paramRefs))
        case (mt: MethodType, vparams :: rest) if mt.paramNames.hasSameLengthAs(vparams) =>
          mt.derivedLambdaType(resType = updateMethodResult(mt.resType, rest, newRes).subst(vparams.map(_.symbol), mt.paramRefs))
        case (et: ExprType, Nil) => et.derivedExprType(newRes)
        case _ => newRes

    def replaceRefinedBase(tp: Type, newBase: Type): Type = tp match
      case tp @ RefinedType(parent, rname, rinfo) => tp.derivedRefinedType(replaceRefinedBase(parent, newBase), rname, rinfo)
      case _ => newBase

    val updater = new TreeMap:
      private val materializedSetters = EqHashMap[Symbol, Type]()

      private def updateTpt(tpt: Tree, sym: Symbol, paramss: List[ParamClause] = Nil)(using Context): (Tree, Boolean) =
        tpt match
          case tpt: InferredTypeTree if isInterfaceMember(sym) =>
            val preDenot = sym.denot
            val ccDenot = inContext(ccCtx)(sym.denot)
            if (ccDenot ne preDenot) && ccDenot.isCompleted then
              val (ccTpe, ownBinders) = inContext(ccCtx)(ccResultType(ccDenot.info, paramss, sym.is(Method)))
              if ccTpe.exists then
                val origCleaned = cleanRetains(tpt.tpe)
                val initVar = if sym.is(Mutable) then 0 else 1
                val reified = reifyCapturingType(ccTpe, origCleaned, sym, initVar, ownBinders)(using ccCtx)
                if reified ne tpt.tpe then
                  capt.println(i"materialize inferred type of $sym: ${tpt.tpe} --> $reified")
                  return (TypeTree(reified, inferred = true).withSpan(tpt.span).withAttachmentsFrom(tpt), true)
                else
                  return (tpt, false)
            val cleaned = cleanRetains(tpt.tpe)
            (if cleaned ne tpt.tpe then tpt.withType(cleaned) else tpt, false)
          case _ => (transform(tpt), false)

      private def materializeSetter(sym: Symbol, matTpe: Type)(using Context): Unit =
        val setter = sym.setter
        if setter.exists then setter.info match
          case mt: MethodType if mt.paramInfos.lengthCompare(1) == 0 =>
            recordInfo(setter, mt.derivedLambdaType(paramInfos = matTpe :: Nil))
            materializedSetters(setter) = matTpe
            setter.rawParamss match
              case (p :: Nil) :: Nil => recordInfo(p, matTpe)
              case _ =>
            val d0 = setter.denot
            inContext(ccCtx):
              val d1 = setter.denot
              if d1.exists then d1.info match
                case cmt: MethodType if cmt.paramInfos.lengthCompare(1) == 0 =>
                  val newCcInfo = cmt.derivedLambdaType(paramInfos = sym.info :: Nil)
                  if d1 ne d0 then d1.info = newCcInfo
                  else setter.copySymDenotation(info = newCcInfo)
                    .installAfter(ccPhase.prev.asInstanceOf[DenotTransformer])
                case _ =>
          case _ =>

      private def materializeSelfType(cls: ClassSymbol, impl1: Template)(using Context): Template =
        val selfInferred =
          if impl1.self.isEmpty then cls.classInfo.selfInfo eq NoType
          else impl1.self.tpt.isInstanceOf[InferredTypeTree]
        val selfRefs: CaptureSet | Null =
          if cls.isLocal || cls.is(ModuleClass) || !selfInferred then null
          else inContext(ccCtx):
            if cls.isPureClass then null
            else cls.classInfo.selfType.stripRefinement match
              case CapturingType(_, refs)
              if !impl1.self.isEmpty
                  || (!cls.isEffectivelySealed && !refs.isUniversal && !cls.matchesExplicitRefsInBaseClass(refs)) =>
                refs
              case _ => null
        if selfRefs == null then impl1
        else
          val selfBase =
            if !impl1.self.isEmpty && impl1.self.tpt.tpe.exists then impl1.self.tpt.tpe
            else cls.appliedRef
          val reified = reifyCapturingType(CapturingType(selfBase, selfRefs), selfBase, cls, initialVariance = -1)(using ccCtx)
          val cinfo = cls.classInfo
          cinfo.selfInfo match
            case selfSym: Symbol => recordInfo(selfSym, replaceRefinedBase(selfSym.info, reified))
            case existing: Type =>
              recordInfo(cls, cinfo.derivedClassInfo(selfInfo = replaceRefinedBase(existing, reified)))
              if impl1.self.symbol.exists then recordInfo(impl1.self.symbol, reified)
          val self1 =
            if impl1.self.isEmpty then
              untpd.ValDef(nme.WILDCARD, TypeTree(reified).withSpan(impl1.span.startPos), EmptyTree)
                .withType(NoType).withSpan(impl1.span.startPos)
            else
              val span = if impl1.self.tpt.span.exists then impl1.self.tpt.span else impl1.self.span
              cpy.ValDef(impl1.self)(tpt = TypeTree(reified).withSpan(span).withAttachmentsFrom(impl1.self.tpt))
          cpy.Template(impl1)(self = self1)

      private def materializeUseSet(cls: ClassSymbol)(using Context): Unit =
        if !cls.isLocal && !cls.name.isReplWrapperName && !cls.hasAnnotation(defn.RetainsAnnot) then
          val elems = inContext(ccCtx.withOwner(cls)):
            if !cls.isExemptFromExplicitChecks then Nil
            else
              val fieldElems: SimpleIdentitySet[Capability] =
                if cls.is(ModuleClass) && !cls.derivesFromCapability then
                  val (fieldRefs, fields) = cls.capturesImpliedByFields(cls.appliedRef)
                  if fields.forall(_.is(Module)) then SimpleIdentitySet.empty else fieldRefs.elems
                else SimpleIdentitySet.empty
              (cls.useSet.elems ++ fieldElems).toList.filterNot: c =>
                c.core match
                  case t: ThisType => t.cls == cls
                  case t: TermRef => cls.is(ModuleClass) && t.symbol == cls.sourceModule
                  case _ => false
          if elems.nonEmpty then
            reifyCapturingType(CapturingType(cls.appliedRef, CaptureSet(elems*)), cls.appliedRef, cls)(using ccCtx.withOwner(cls)) match
              case AnnotatedType(_, ann: RetainingAnnotation) if !(ann.retainedType eq defn.NothingType) =>
                val retainsAnn =
                  if ann.symbol == defn.RetainsAnnot then ann
                  else RetainingAnnotation(defn.RetainsAnnot, ann.retainedType)
                capt.println(i"materialize useSet of $cls: $retainsAnn")
                cls.addAnnotation(retainsAnn)
              case _ =>

      override def transform(tree: Tree)(using Context): Tree = tree match
        case tree: ValDef =>
          val sym = tree.symbol
          val (tpt1, materialized) = updateTpt(tree.tpt, sym)
          if sym.exists && !sym.is(Param) && materialized then
            recordInfo(sym, tpt1.tpe)
            if sym.is(Mutable) then materializeSetter(sym, tpt1.tpe)
          cpy.ValDef(tree)(tpt = tpt1, rhs = transform(tree.rhs))
        case tree: DefDef =>
          val sym = tree.symbol
          val setterParamTpe = materializedSetters.lookup(sym)
          val paramss1 = (setterParamTpe, tree.paramss) match
            case (tpe: Type, ((p: ValDef) :: Nil) :: Nil) =>
              List(List(cpy.ValDef(p)(tpt = TypeTree(tpe).withSpan(p.tpt.span).withAttachmentsFrom(p.tpt))))
            case _ => transformParamss(tree.paramss)
          val (tpt1, materialized) = updateTpt(tree.tpt, sym, tree.paramss)
          if sym.exists && !sym.isConstructor && setterParamTpe == null && materialized then
            val newInfo = updateMethodResult(sym.info, tree.paramss, tpt1.tpe)
            if newInfo ne sym.info then recordInfo(sym, newInfo)
          cpy.DefDef(tree)(paramss = paramss1, tpt = tpt1, rhs = transform(tree.rhs))
        case tree @ TypeDef(_, impl: Template) if tree.symbol.isClass =>
          val cls = tree.symbol.asClass
          val impl1 = transform(impl).asInstanceOf[Template]
          materializeUseSet(cls)
          cpy.TypeDef(tree)(rhs = materializeSelfType(cls, impl1))
        case tree: InferredTypeTree =>
          val tpe1 = cleanRetains(tree.tpe)
          if tpe1 ne tree.tpe then tree.withType(tpe1) else tree
        case tree: New => tree
        case _ => super.transform(tree)

    // Transform `unit.tpdTree` at `ccPhase.prev` so tree rebuilds (e.g. `cpy.Select`)
    // see pre-CC denotations rather than Setup's transformed infos.
    unit.tpdTree = atPhase(ccPhase.prev)(updater.transform(unit.tpdTree))
  end materialize
end MaterializeCaptures
