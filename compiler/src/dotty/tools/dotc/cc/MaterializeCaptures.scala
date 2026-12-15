package dotty.tools
package dotc
package cc

import core.*
import Types.*, Symbols.*, Contexts.*, Annotations.*, Flags.*, Names.*, Decorators.*
import Phases.Phase
import DenotTransformers.DenotTransformer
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
   *  When `reportErrors` is false (for local definitions inside `inline` methods),
   *  returns `NoType` instead of reporting errors so the caller can fall back to
   *  `@caps.inferred`.
   */
  private def reifyCapturingType(
    ccType: Type,
    origType: Type,
    defSym: Symbol,
    initialVariance: Int = 1,
    reportErrors: Boolean = true
  )(using Context): Type =
    var leakedPrivates: List[Symbol] = Nil
    var unpicklableInvariants: List[Capability] = Nil
    var unpicklableRefinements: List[Symbol] = Nil

    def accessBoundary(sym: Symbol): Symbol =
      if sym.is(Private) || !sym.owner.isClass then sym.owner
      else if sym.privateWithin.exists then sym.privateWithin
      else if sym.is(Package) then sym
      else accessBoundary(sym.owner)

    // Evaluate privacy against pre-CC flags since Setup strips `Private` from
    // refining parameter accessors during CheckCaptures.
    lazy val defBoundary: Symbol = atPhase(ccPhase.prev)(accessBoundary(defSym))

    /** Would referring to `other` in `defSym`'s signature be flagged by `Checking.checkNoPrivateLeaks`? */
    def leaksPrivate(other: Symbol, allowLocalParamAccessor: Boolean = true): Boolean = atPhase(ccPhase.prev):
      other.is(Private, butNot = TypeParam)
      && !(allowLocalParamAccessor && other.isAllOf(LocalParamAccessor))
      && {
        val otherBoundary = other.owner
        val otherLinkedBoundary = otherBoundary.linkedClass
        !(defBoundary.isContainedIn(otherBoundary) ||
          otherLinkedBoundary.exists && defBoundary.isContainedIn(otherLinkedBoundary))
      }

    /** The first symbol along `tp` (including its prefix chain) that leaks a private definition, or `NoSymbol`. */
    def leakedPrivateIn(tp: NamedType, allowLocalParamAccessor: Boolean = true): Symbol =
      if leaksPrivate(tp.symbol, allowLocalParamAccessor) then tp.symbol
      else tp.prefix match
        case pre: NamedType => leakedPrivateIn(pre, allowLocalParamAccessor)
        case pre: ThisType => leakedPrivateIn(pre.tref, allowLocalParamAccessor)
        case _ => NoSymbol

    /** Underlying class symbol of a refined type parent, unwrapping stacked
     *  refinements, annotations/captures, and non-opaque type aliases.
     */
    def refinedClassSymbol(tp: Type): Symbol = tp match
      case RefinedType(parent, _, _) => refinedClassSymbol(parent)
      case AnnotatedType(parent, _) => refinedClassSymbol(parent)
      case _ =>
        val dealiased = tp.dealias
        if dealiased ne tp then refinedClassSymbol(dealiased)
        else tp.typeSymbol

    /** Parameter accessor of `parent`'s underlying class matching `rname`, or `NoSymbol`. */
    def paramAccessorOf(parent: Type, rname: Name): Symbol =
      val cls = refinedClassSymbol(parent)
      if cls.isClass && !defn.isFunctionClass(cls) then
        cls.info.decl(rname).suchThat(_.is(ParamAccessor)).symbol
      else NoSymbol

    /** Parameter accessors explicitly refined in `origType` before capture checking,
     *  mapped to the explicitly written refinement infos.
     */
    lazy val explicitRefinedMembers: mutable.HashMap[Symbol, List[Type]] =
      val acc = mutable.HashMap.empty[Symbol, List[Type]]
      if origType.exists then
        atPhase(ccPhase.prev):
          var seenAliases: SimpleIdentitySet[Symbol] = SimpleIdentitySet.empty
          def collect(tp: Type): Unit = tp.foreachPart:
            case RefinedType(parent, rname, rinfo) =>
              val mbr = paramAccessorOf(parent, rname)
              if mbr.exists then acc(mbr) = rinfo :: acc.getOrElse(mbr, Nil)
            case tr: TypeRef if !tr.symbol.isClass && !seenAliases.contains(tr.symbol) =>
              val dealiased = tr.dealias
              if dealiased ne tr then
                seenAliases += tr.symbol
                collect(dealiased)
            case _ =>
          collect(origType)
      acc

    object reifier extends TypeMap:
      variance = initialVariance

      private var enclMethodType: MethodType | Null = null
      private var enclEmittedFresh: Boolean = false
      private var boundBinders: SimpleIdentitySet[LambdaType] = SimpleIdentitySet.empty
      private var boundRecTypes: SimpleIdentitySet[RecType] = SimpleIdentitySet.empty
      private var seenExpanded: SimpleIdentitySet[Symbol] = SimpleIdentitySet.empty + defSym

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

      def isGlobalCap(t: Type, cap: TermRef): Boolean = t match
        case AnnotatedType(p, _) => isGlobalCap(p, cap)
        case _ => t eq cap

      def mentionsGlobalCap(t: Type): Boolean =
        isGlobalCap(t, defn.Caps_any.termRef) || isGlobalCap(t, defn.Caps_fresh.termRef)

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
          if !unpicklableInvariants.contains(c) then unpicklableInvariants = c :: unpicklableInvariants
          Nil

      def checkPrivateLeak(tp: NamedType, result: Type)(widen: => List[Type]): List[Type] =
        val leaked = leakedPrivateIn(tp)
        if !leaked.exists then List(result)
        else if variance > 0 then widen
        else
          if !leakedPrivates.contains(leaked) then leakedPrivates = leaked :: leakedPrivates
          List(result)

      /** Try expanding `ref` to the reification of its underlying `captureSetOfInfo`
       *  in covariant position. When `allowGlobalCap` is false, refuses expansions that
       *  degrade to a root/global cap so private members can prefer widening to their
       *  enclosing prefix.
       */
      def tryExpandCapSet(
        ref: TermRef | TypeRef,
        parent: Type,
        allowGlobalCap: Boolean = false
      ): Option[List[Type]] =
        if seenExpanded.contains(ref.symbol) then None
        else
          val cs = ref.captureSetOfInfo
          if (cs eq CaptureSet.Fluid)
              || (ref.isInstanceOf[TermRef] && cs.elems.isEmpty)
              || (!allowGlobalCap && cs.elems.exists(_.core.isInstanceOf[RootCapability]))
          then None
          else
            val saved = seenExpanded
            seenExpanded = seenExpanded + ref.symbol
            try
              val expanded = cs.elems.toList.flatMap(reifyCap(_, parent))
              if !allowGlobalCap && expanded.exists(mentionsGlobalCap) then None
              else Some(expanded)
            finally seenExpanded = saved

      def reifyThisType(pre: ThisType, parent: Type): List[Type] =
        if !isPicklableThis(pre.cls) then
          unpicklableFallback(pre)
        else if pre.cls.is(ModuleClass) then
          reifyTermRef(pre.cls.sourceModule.termRef, parent)
        else
          checkPrivateLeak(pre.tref, pre)(widenPrefix(pre.tref.prefix, pre, parent))

      def widenPrefix(prefix: Type, fallbackCap: Capability, parent: Type): List[Type] = prefix match
        case pre: ThisType if pre.cls.derivesFromCapability && !pre.cls.isPackageObject =>
          reifyThisType(pre, parent)
        case pre: TermRef
        if pre.symbol != defSym
            && !pre.symbol.is(Package)
            && !pre.symbol.isPackageObject
            && pre.isTrackableRef
            && !pre.captureSetOfInfo.isAlwaysEmpty =>
          reifyTermRef(pre, parent)
        case pre: TermParamRef
        if boundBinders.contains(pre.binder)
            && !pre.captureSetOfInfo.isAlwaysEmpty =>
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
            tryExpandCapSet(ref, parent, allowGlobalCap = true).getOrElse(List(defn.Caps_any.termRef))
          else
            unpicklableFallback(ref)
        else
          // In covariant position, first try expanding to a private member's own
          // capture set (e.g. a private alias of a public parameter); otherwise widen
          // to its enclosing prefix, falling back to expanding with global caps so
          // classifiers / `.rd` are preserved when the prefix itself is not a capability.
          checkPrivateLeak(ref1, ref1):
            tryExpandCapSet(ref, parent).getOrElse:
              val widened = widenPrefix(ref1.prefix, ref1, parent)
              if widened.exists(mentionsGlobalCap) then
                tryExpandCapSet(ref, parent, allowGlobalCap = true).getOrElse(widened)
              else widened

      def reifyCap(c: Capability, parent: Type): List[Type] = c match
        case GlobalAny =>
          List(defn.Caps_any.termRef)
        case GlobalFresh =>
          if enclMethodType != null then
            enclEmittedFresh = true
            List(defn.Caps_fresh.termRef)
          else
            unpicklableFallback(c)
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
            except.foldLeft(applyOnly(u1, only))((t, e) => ExceptCapability(t, e))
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
          val isAlias = sym.exists && c1.info.isTypeAlias && !sym.isOpaqueAlias
          def expandOrWiden(fallback: => List[Type]): List[Type] =
            if isAlias || variance > 0 then
              tryExpandCapSet(c, parent, allowGlobalCap = true).getOrElse:
                if variance > 0 then List(defn.Caps_any.termRef) else fallback
            else fallback
          if !sym.exists || !isPicklablePrefix(c1.prefix, sym) then
            expandOrWiden(unpicklableFallback(c))
          else if leakedPrivateIn(c1).exists then
            expandOrWiden(checkPrivateLeak(c1, c1)(List(defn.Caps_any.termRef)))
          else
            List(c1)
        case c: TypeParamRef =>
          if boundBinders.contains(c.binder) then List(c)
          else unpicklableFallback(c)

      def normalizeCapElems(ts: List[Type]): List[Type] =
        val filtered =
          if ts.exists(_ eq defn.Caps_any.termRef) then
            defn.Caps_any.termRef :: ts.filter(isGlobalCap(_, defn.Caps_fresh.termRef))
          else ts
        val buf = mutable.ListBuffer.empty[Type]
        for t <- filtered do
          if !buf.exists(_ =:= t) then buf += t
        buf.toList

      def mkRetainingAnnot(annotCls: ClassSymbol, elems: List[Type]): RetainingAnnotation =
        if annotCls == defn.RetainsAnnot && elems.length == 1 && (elems.head eq defn.Caps_any.termRef) then
          RetainingAnnotation(defn.RetainsCapAnnot)
        else
          val union = elems.reduce((a, b) => OrType(a, b, soft = false))
          RetainingAnnotation(annotCls, union)

      def reifyCapElems(css: List[CaptureSet], parent: Type): List[Type] =
        normalizeCapElems(css.flatMap(_.elems.toList.flatMap(reifyCap(_, parent))))

      def wrapWithRetains(parent1: Type, refs: CaptureSet): Type =
        if refs eq CaptureSet.Fluid then parent1
        else
          val elems = reifyCapElems(refs :: Nil, parent1)
          if elems.isEmpty then
            parent1 match
              case AnnotatedType(_, _: RetainingAnnotation) => parent1
              case _ if parent1.derivesFromCapability && parent1.typeParams.isEmpty && !parent1.isSingleton =>
                AnnotatedType(parent1, RetainingAnnotation(defn.RetainsAnnot, defn.NothingType))
              case _ => parent1
          else parent1 match
            case AnnotatedType(p, prevAnn: RetainingAnnotation) if prevAnn.isStrict =>
              val all = normalizeCapElems(prevAnn.retainedType.retainedElementsRaw ++ elems)
              AnnotatedType(p, mkRetainingAnnot(defn.RetainsAnnot, all))
            case _ =>
              AnnotatedType(parent1, mkRetainingAnnot(defn.RetainsAnnot, elems))

      /** Replace `caps.fresh` with `caps.any` in the non-dependent `FunctionN` parent of
       *  a refined function type, without touching `caps.fresh` bound by nested function types.
       */
      def replaceFreshWithAny(tp: Type): Type = atPhase(ccPhase.prev):
        def substCap(t: Type): Type = t match
          case t if t eq defn.Caps_fresh.termRef => defn.Caps_any.termRef
          case t @ AnnotatedType(p, ann) => t.derivedAnnotatedType(substCap(p), ann)
          case _ => t
        val tm = new TypeMap:
          def apply(t: Type): Type = t match
            case t @ AnnotatedType(parent, ann: RetainingAnnotation) =>
              val elems = ann.retainedType.retainedElementsRaw
              val elems1 = elems.mapConserve(substCap)
              val parent1 = this(parent)
              if elems1 ne elems then
                AnnotatedType(parent1, mkRetainingAnnot(ann.symbol.asClass, normalizeCapElems(elems1)))
              else
                t.derivedAnnotatedType(parent1, ann)
            case t @ AnnotatedType(parent, ann) =>
              t.derivedAnnotatedType(this(parent), ann)
            case mt: MethodType if mt.marksExistentialScope =>
              val ptypes1 = atVariance(-variance)(mt.paramInfos.mapConserve(this))
              mt.derivedLambdaType(paramInfos = ptypes1, resType = mt.resType)
            case t @ AppliedType(tycon, args)
            if defn.isNonRefinedFunction(t) && args.last.containsGlobalFreshDirectly =>
              val args1 = atVariance(-variance)(args.init.mapConserve(this)) :+ args.last
              t.derivedAppliedType(tycon, args1)
            case _ =>
              mapOver(t)
        tm(tp)

      // Construct derived types that perform type substitution (e.g. `derivedLambdaType`,
      // `rebind`, `derivedAppliedType`, `toFunctionType`) at `ccPhase.prev` so `TypeMap.mapOver`
      // inside `SubstBindingMap` / `ApproximatingTypeMap` does not match `RetainingAnnotation`
      // via `CapturingType.unapply` and convert it back into a `CaptureAnnotation`.
      override protected def derivedAppliedType(tp: AppliedType, tycon: Type, args: List[Type]): Type =
        atPhase(ccPhase.prev)(super.derivedAppliedType(tp, tycon, args))

      def mapMethodType(mt: MethodType): (MethodType, Boolean) =
        val savedBinders = boundBinders
        boundBinders = boundBinders + mt
        try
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
          val mt1 = atPhase(ccPhase.prev)(mt.derivedLambdaType(paramInfos = ptypes1, resType = res1))
          (mt1, emittedFresh)
        finally boundBinders = savedBinders

      def mapTypeLambda(tl: TypeLambda): Type =
        val savedBinders = boundBinders
        boundBinders = boundBinders + tl
        try
          val bounds1 = atVariance(0)(tl.paramInfos.mapConserve(this(_).bounds))
          val res1 = this(tl.resType)
          atPhase(ccPhase.prev)(tl.derivedLambdaType(paramInfos = bounds1, resType = res1))
        finally boundBinders = savedBinders

      /** Invert `Recheck.mapExprType`: convert `ContextFunction0[T]` (and any enclosing
       *  `CapturingType`s or annotations such as `@consume`) back into `ExprType`.
       */
      def reifyByName(tp: Type): Option[Type] =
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
          val res0 = this(ccRes)
          val res1 = annots.foldLeft(res0)((t, ann) => AnnotatedType(t, ann))
          val nonFluid = css.filterNot(_ eq CaptureSet.Fluid)
          val elems = if nonFluid.isEmpty then Nil else reifyCapElems(nonFluid, res1)
          if elems.isEmpty then ExprType(res1)
          else ExprType(AnnotatedType(res1, mkRetainingAnnot(defn.RetainsByNameAnnot, elems)))

      def apply(tp0: Type): Type =
        val tp = tp0.stripTypeVar
        reifyByName(tp).getOrElse:
          tp match
            case CapturingType(parent, refs) =>
              wrapWithRetains(this(parent), refs)
            case tp @ AnnotatedType(parent, ann) =>
              if ann.symbol == defn.DeclaredAnnot || ann.symbol == defn.InferredAnnot then
                this(parent)
              else
                tp.derivedAnnotatedType(this(parent), ann)
            case tp @ defn.RefinedFunctionOf(mt: MethodType) =>
              val (mt1, emittedFresh) = mapMethodType(mt)
              val keepDependent = emittedFresh && !mt1.resType.containsGlobalFreshDirectly
              atPhase(ccPhase.prev):
                mt1.toFunctionType(alwaysDependent = keepDependent) match
                  case rt @ RefinedType(parent @ AppliedType(tycon, args), nme.apply, _)
                  if emittedFresh && defn.isFunctionClass(tycon.typeSymbol) =>
                    val res1 = replaceFreshWithAny(args.last)
                    if res1 eq args.last then rt
                    else rt.derivedRefinedType(parent.derivedAppliedType(tycon, args.init :+ res1), nme.apply, mt1)
                  case res => res
            case tp @ RefinedType(parent, rname, rinfo) =>
              val origMbr = atPhase(ccPhase.prev)(paramAccessorOf(parent, rname))
              val isExplicit =
                origMbr.exists
                && explicitRefinedMembers.get(origMbr).exists: origInfos =>
                  rinfo match
                    case ref: TermRef =>
                      val ref1 = mapVarMirror(ref)
                      isPicklableTermRef(ref1) && origInfos.exists:
                        case origRef: TermRef => origRef.symbol == ref1.symbol
                        case _ => true
                    case _ => true
              if origMbr.exists && !isExplicit then
                if atPhase(ccPhase.prev)(origMbr.is(Private)) then
                  if variance <= 0 && !(parent.memberInfo(origMbr) frozen_<:< rinfo) then
                    if !unpicklableRefinements.contains(origMbr) then unpicklableRefinements = origMbr :: unpicklableRefinements
                  this(parent)
                else
                  val parent1 = this(parent)
                  val mbrInfo = atPhase(ccPhase.prev)(parent1.memberInfo(origMbr))
                  val widenedRinfo = rinfo match
                    case ref: TermRef =>
                      val ref1 = mapVarMirror(ref)
                      if (origMbr.info.isSingleton || mbrInfo.isSingleton)
                          && isPicklableTermRef(ref1)
                          && !leakedPrivateIn(ref1, allowLocalParamAccessor = false).exists
                      then ref1
                      else
                        val rawWiden = ref.widen.stripCapturing
                        val base =
                          if atPhase(ccPhase.prev)(!(rawWiden =:= mbrInfo)) then
                            val mbrSym = mbrInfo.dealias.typeSymbol
                            val bt = if mbrSym.isClass then rawWiden.baseType(mbrSym) else NoType
                            if bt.exists && atPhase(ccPhase.prev)(bt =:= mbrInfo) then bt
                            else mbrInfo.stripCapturing
                          else rawWiden
                        if base.isSingleton then base
                        else CapturingType(base, ref.captureSet)
                    case _ => rinfo
                  val rinfo1 = this(widenedRinfo)
                  if rinfo1 =:= mbrInfo && !rinfo1.existsPart(_.isInstanceOf[AnnotatedType]) then
                    parent1
                  else
                    tp.derivedRefinedType(parent1, rname, rinfo1)
              else
                mapOver(tp)
            case tp: MethodType =>
              mapMethodType(tp)._1
            case tp: TypeLambda =>
              mapTypeLambda(tp)
            case tp: RecType =>
              val savedRecs = boundRecTypes
              boundRecTypes = boundRecTypes + tp
              val parent1 =
                try this(tp.parent)
                finally boundRecTypes = savedRecs
              if parent1 eq tp.parent then tp
              else atPhase(ccPhase.prev):
                val rt = RecType(rt => parent1.substRecThis(tp, rt.recThis))
                val isReferenced = rt.isReferredToBy(rt.parent) || rt.parent.existsPart:
                  case AnnotatedType(_, ann: RetainingAnnotation) => rt.isReferredToBy(ann.tpe)
                  case _ => false
                if isReferenced then rt else rt.parent
            case tp: LazyRef =>
              this(tp.ref)
            case _ =>
              mapOver(tp)
    end reifier

    val result = reifier(ccType)
    val hasErrors = leakedPrivates.nonEmpty || unpicklableInvariants.nonEmpty || unpicklableRefinements.nonEmpty
    if !hasErrors then result
    else if !reportErrors then NoType
    else
      for leaked <- leakedPrivates.reverse do
        report.error(
          em"non-private ${defSym.showLocated} refers to private $leaked\nin its inferred type signature $result",
          defSym.srcPos)
      if unpicklableInvariants.nonEmpty then
        val capsStr = unpicklableInvariants.reverse.map(_.showAsCapability).mkString(", ")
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
      if origType.exists then origType else result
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

    def isNonLocalMember(sym: Symbol): Boolean =
      sym.owner.isClass && !sym.isLocal

    def shouldMaterialize(sym: Symbol, inInline: Boolean): Boolean =
      sym.exists
      && !sym.isConstructor
      && !sym.is(Param)
      && !sym.is(ParamAccessor)
      && !sym.is(ModuleVal)
      && !sym.isAnonymousFunction
      && !Synthetics.isExcluded(sym)
      && (isNonLocalMember(sym) || inInline)

    val ccCtx = ctx
    // Construct `stripDecl` at `ccPhase.prev` so `TypeMap.mapOver` / `SubstBindingMap`
    // does not match `RetainingAnnotation` via `CapturingType.unapply` when rebuilding
    // `MethodType` / `PolyType` after stripping `@caps.declared`.
    val stripDecl = atPhase(ccPhase.prev)(stripDeclared)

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
      private val materializedSetters = EqHashMap[Symbol, Type]()

      private def markInferredTpt(tpt: Tree, tpe: Type)(using Context): Tree =
        if tpe.isRepeatedParam || tpe.hasAnnotation(defn.InferredAnnot) then
          if tpe ne tpt.tpe then tpt.withType(tpe) else tpt
        else
          TypeTree(AnnotatedType(tpe, Annotation(defn.InferredAnnot, tpt.span)))
            .withSpan(tpt.span).withAttachmentsFrom(tpt)

      private def stripTopInferred(tp: Type)(using Context): Type = tp match
        case AnnotatedType(parent, ann) if ann.symbol == defn.InferredAnnot => stripTopInferred(parent)
        case _ => tp

      private def updateTpt(tpt: Tree, sym: Symbol)(using Context): (Tree, Boolean) =
        tpt match
          case tpt: TypeTree
          if (tpt.isInferred || tpt.tpe.hasAnnotation(defn.InferredAnnot)) && shouldMaterialize(sym, inInline) =>
            val ccTpe = inferredTypes.lookup(sym)
            if ccTpe != null then
              val origCleaned = stripDecl(stripTopInferred(tpt.tpe))
              val initVar = if sym.is(Mutable) then 0 else 1
              val isMember = isNonLocalMember(sym)
              val reified = reifyCapturingType(
                ccTpe, origCleaned, sym, initialVariance = initVar, reportErrors = isMember
              )(using ccCtx)
              if !reified.exists then
                // Local definition inside an `inline` method with an unpicklable type:
                // mark `@caps.inferred` so call sites of transparent inlines re-infer it.
                (markInferredTpt(tpt, origCleaned), false)
              else if reified ne tpt.tpe then
                capt.println(i"materialize inferred type of $sym: ${tpt.tpe} --> $reified")
                (TypeTree(reified, inferred = true).withSpan(tpt.span).withAttachmentsFrom(tpt), true)
              else (tpt, false)
            else (transform(tpt), false)
          case _ =>
            (transform(tpt), false)

      private def materializeSetter(sym: Symbol, matTpe: Type)(using Context): Unit =
        val setter = sym.setter
        if setter.exists then
          setter.info match
            case mt: MethodType if mt.paramInfos.lengthCompare(1) == 0 =>
              recordInfo(setter, mt.derivedLambdaType(paramInfos = matTpe :: Nil))
              materializedSetters(setter) = matTpe
              setter.rawParamss match
                case (p :: Nil) :: Nil => recordInfo(p, matTpe)
                case _ =>
              val d0 = setter.denot
              inContext(ccCtx):
                val frozenCcTpe = sym.info
                val d1 = setter.denot
                if d1.exists then
                  d1.info match
                    case cmt: MethodType if cmt.paramInfos.lengthCompare(1) == 0 =>
                      val newCcInfo = cmt.derivedLambdaType(paramInfos = frozenCcTpe :: Nil)
                      if d1 ne d0 then d1.info = newCcInfo
                      else
                        setter.copySymDenotation(info = newCcInfo)
                          .installAfter(ccPhase.prev.asInstanceOf[DenotTransformer])
                    case _ =>
            case _ =>

      private def recordStrippedDecl(sym: Symbol)(using Context): Unit =
        val cleaned = stripDecl(sym.info)
        if cleaned ne sym.info then recordInfo(sym, cleaned)

      override def transform(tree: Tree)(using Context): Tree = tree match
        case tree: ValDef =>
          val sym = tree.symbol
          val (tpt1, materialized) = updateTpt(tree.tpt, sym)
          if sym.exists && !sym.is(Param) then
            if materialized then
              recordInfo(sym, tpt1.tpe)
              if sym.is(Mutable) then materializeSetter(sym, tpt1.tpe)
            else recordStrippedDecl(sym)
          val rhs1 = transform(tree.rhs)
          cpy.ValDef(tree)(tpt = tpt1, rhs = rhs1)
        case tree: DefDef =>
          val sym = tree.symbol
          val savedInline = inInline
          if sym.is(Inline) then inInline = true
          try
            val setterParamTpe = materializedSetters.lookup(sym)
            val paramss1 =
              if setterParamTpe != null then
                tree.paramss match
                  case ((p: ValDef) :: Nil) :: Nil =>
                    val ptpt = TypeTree(setterParamTpe).withSpan(p.tpt.span).withAttachmentsFrom(p.tpt)
                    List(List(cpy.ValDef(p)(tpt = ptpt)))
                  case _ => transformParamss(tree.paramss)
              else transformParamss(tree.paramss)
            val (tpt1, materialized) = updateTpt(tree.tpt, sym)
            if sym.exists && !sym.isConstructor && setterParamTpe == null then
              if materialized then
                val newInfo = updateMethodResult(sym.info, tree.paramss, tpt1.tpe)
                if newInfo ne sym.info then recordInfo(sym, newInfo)
              else recordStrippedDecl(sym)
            val rhs1 = transform(tree.rhs)
            cpy.DefDef(tree)(paramss = paramss1, tpt = tpt1, rhs = rhs1)
          finally inInline = savedInline
        case tree @ TypeDef(_, impl: Template) if tree.symbol.isClass =>
          val cls = tree.symbol.asClass
          // Record inferred self types for non-effectively-sealed classes, and also
          // materialize `self =>` with an inferred self type since TASTy's `SELFDEF`
          // otherwise drops the inferred capture set and looks like an explicit pure self type.
          val selfRefs: CaptureSet | Null =
            if cls.isLocal && !inInline then null
            else
              val recorded = inferredSelfTypes.lookup(cls)
              if recorded != null then recorded
              else if !impl.self.isEmpty
                  && (impl.self.tpt.isInstanceOf[InferredTypeTree]
                      || impl.self.tpt.tpe.hasAnnotation(defn.InferredAnnot))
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
              def selfTptSpan =
                if impl1.self.tpt.span.exists then impl1.self.tpt.span else impl1.self.span
              val reified = reifyCapturingType(
                CapturingType(selfBase, selfRefs), selfBase, cls,
                initialVariance = -1, reportErrors = !cls.isLocal
              )(using ccCtx)
              if !reified.exists then
                if !impl1.self.isEmpty then
                  cpy.Template(impl1)(self = cpy.ValDef(impl1.self)(
                    tpt = markInferredTpt(impl1.self.tpt.withSpan(selfTptSpan), stripDecl(selfBase))))
                else impl1
              else
                val cinfo = cls.classInfo
                cinfo.selfInfo match
                  case selfSym: Symbol =>
                    recordInfo(selfSym, replaceRefinedBase(selfSym.info, reified))
                  case existing: Type =>
                    recordInfo(cls, cinfo.derivedClassInfo(selfInfo = replaceRefinedBase(existing, reified)))
                    if impl1.self.symbol.exists then
                      recordInfo(impl1.self.symbol, reified)
                val self1 =
                  if impl1.self.isEmpty then
                    untpd.ValDef(nme.WILDCARD, TypeTree(reified).withSpan(impl1.span.startPos), EmptyTree)
                      .withType(NoType)
                      .withSpan(impl1.span.startPos)
                  else
                    cpy.ValDef(impl1.self)(
                      tpt = TypeTree(reified).withSpan(selfTptSpan).withAttachmentsFrom(impl1.self.tpt))
                cpy.Template(impl1)(self = self1)
            else impl1
          cpy.TypeDef(tree)(rhs = impl2)
        case tree @ Typed(expr, tpt: InferredTypeTree) if inInline =>
          cpy.Typed(tree)(transform(expr), markInferredTpt(tpt, stripDecl(tpt.tpe)))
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
