package dotty.tools
package dotc
package inlines

import ast.*, core.*
import Flags.*, Symbols.*, Types.*, Decorators.*, Constants.*, Contexts.*
import StdNames.nme
import typer.*
import Names.Name
import NameKinds.{InlineBinderName, DefaultGetterName}
import ProtoTypes.shallowSelectionProto
import SymDenotations.SymDenotation
import Inferencing.{isFullyDefined, ForceDegree}
import config.Feature
import config.Printers.inlining
import ErrorReporting.errorTree
import util.{SimpleIdentitySet, SrcPos}
import Nullables.computeNullableDeeply

import collection.mutable
import reporting.trace
import util.Spans.Span
import dotty.tools.dotc.transform.Splicer
import dotty.tools.dotc.transform.BetaReduce
import quoted.QuoteUtils
import staging.StagingLevel.{level, spliceContext}
import scala.annotation.constructorOnly

/** General support for inlining */
object Inliner:
  import tpd.*

  private[inlines] type DefBuffer = mutable.ListBuffer[ValOrDefDef]

  /** Very similar to TreeInfo.isPureExpr, but with the following inliner-only exceptions:
   *  - synthetic case class apply methods, when the case class constructor is empty, are
   *    elideable but not pure. Elsewhere, accessing the apply method might cause the initialization
   *    of a containing object so they are merely idempotent.
   */
  object isElideableExpr:
    def isStatElideable(tree: Tree)(using Context): Boolean = unsplice(tree) match {
      case EmptyTree
         | TypeDef(_, _)
         | Import(_, _)
         | DefDef(_, _, _, _) =>
        true
      case vdef @ ValDef(_, _, _) =>
        if vdef.symbol.flags.is(Mutable) then false else apply(vdef.rhs)
      case _ =>
        false
    }

    def apply(tree: Tree)(using Context): Boolean = unsplice(tree) match {
      case EmptyTree
         | This(_)
         | Super(_, _)
         | Literal(_) =>
        true
      case Ident(_) =>
        isPureRef(tree) || tree.symbol.isAllOf(InlineParam)
      case Select(qual, _) =>
        if tree.symbol.isErased then true
        else isPureRef(tree) && apply(qual)
      case New(_) | Closure(_, _, _) =>
        true
      case TypeApply(fn, _) =>
        val sym = fn.symbol
        if sym.isErased || sym == defn.QuotedTypeModule_of then true else apply(fn)
      case Apply(fn, args) =>
        inline def isCaseClassApply: Boolean = {
          val cls = tree.tpe.classSymbol
          val meth = fn.symbol
             meth.name == nme.apply
          && meth.flags.is(Synthetic)
          && meth.owner.linkedClass.is(Case)
          && cls.isNoInitsRealClass
          && funPart(fn).match
            case Select(qual, _) => qual.symbol.is(Synthetic) // e.g: disallow `{ ..; Foo }.apply(..)`
            case meth @ Ident(_) => meth.symbol.is(Synthetic) // e.g: allow `import Foo.{ apply => foo }; foo(..)`
            case _               => false
        }
        if isPureApply(tree, fn) then
          apply(fn) && args.forall(apply)
        else if (isCaseClassApply)
          args.forall(apply)
        else if (fn.symbol.is(Erased)) true
        else false
      case Typed(expr, _) =>
        apply(expr)
      case Block(stats, expr) =>
        apply(expr) && stats.forall(isStatElideable)
      case Inlined(_, bindings, expr) =>
        apply(expr) && bindings.forall(isStatElideable)
      case NamedArg(_, expr) =>
        apply(expr)
      case _ =>
        false
    }
  end isElideableExpr

  /** InlineCopier is a more fault-tolerant copier that does not cause errors in two situations:
   *   - Function types in applications are undefined. This is necessary since we copy at
   *     the same time as establishing the proper context in which the copied tree should
   *     be evaluated. This matters for opaque types, see neg/i14653.scala.
   *   - The application is spurious (in the sense of isSpuriousApply). We leave
   *     the application around to be eliminated later by the inline typer.
   */
  private class InlineCopier() extends TypedTreeCopier:
    override def Apply(tree: Tree)(fun: Tree, args: List[Tree])(using Context): Apply =
      if fun.tpe.widen.exists && !isSpuriousApply(fun, args)
      then super.Apply(tree)(fun, args)
      else untpd.cpy.Apply(tree)(fun, args).withTypeUnchecked(tree.tpe)

  // InlinerMap is a TreeTypeMap with special treatment for inlined arguments:
  // They are generally left alone (not mapped further, and if they wrap a type
  // the type Inlined wrapper gets dropped.
  // As a side effect, register @nowarn annotations from annotated expressions.
  private class InlinerMap(
      typeMap: Type => Type,
      treeMap: Tree => Tree,
      oldOwners: List[Symbol],
      newOwners: List[Symbol],
      substFrom: List[Symbol],
      substTo: List[Symbol],
      val inlineCopier: TreeCopier)(using Context)
    extends TreeTypeMap(
      typeMap, treeMap, oldOwners, newOwners, substFrom, substTo, inlineCopier):

    override def transform(tree: Tree)(using Context): Tree =
      tree match
      case Typed(expr, tpt) =>
        def loop(tpe: Type): Unit =
          tpe match
          case AnnotatedType(parent, annot) =>
            if annot.hasSymbol(defn.NowarnAnnot) then
              val argPos = annot.argument(0).getOrElse(tree).sourcePos
              val conf = annot.argumentConstantString(0).getOrElse("")
              ctx.run.nn.suppressions.registerNowarn(tree.sourcePos, expr.span)(conf, argPos)
            else
              loop(parent)
          case _ =>
        loop(tpt.tpe)
      case _ =>
      super.transform(tree)

    override def copy(
        typeMap: Type => Type,
        treeMap: Tree => Tree,
        oldOwners: List[Symbol],
        newOwners: List[Symbol],
        substFrom: List[Symbol],
        substTo: List[Symbol])(using Context) =
      new InlinerMap(typeMap, treeMap, oldOwners, newOwners, substFrom, substTo, inlineCopier)

    override def transformInlined(tree: Inlined)(using Context) =
      if tree.inlinedFromOuterScope then
        tree.expansion match
          case expansion: TypeTree => expansion
          case _ => tree
      else super.transformInlined(tree)
  end InlinerMap

  object OpaqueProxy:

    def apply(ref: TermRef, cls: ClassSymbol, span: Span)(using Context): TermRef =
      def openOpaqueAliases(selfType: Type): List[(Name, Type)] = selfType match
        case RefinedType(parent, rname, TypeAlias(alias)) =>
          val opaq = cls.info.member(rname).symbol
          if opaq.isOpaqueAlias then
            (rname, alias.stripLazyRef.asSeenFrom(ref, cls))
            :: openOpaqueAliases(parent)
          else Nil
        case _ => Nil
      val refinements = openOpaqueAliases(cls.givenSelfType)
      val refinedType = refinements.foldLeft(ref: Type): (parent, refinement) =>
        RefinedType(parent, refinement._1, TypeAlias(refinement._2))
      val refiningSym = newSym(InlineBinderName.fresh(), Synthetic, refinedType, span)
      refiningSym.termRef

    def unapply(refiningRef: TermRef)(using Context): Option[TermRef] =
      val refiningSym = refiningRef.symbol
      if refiningSym.name.is(InlineBinderName) && refiningSym.is(Synthetic, butNot=InlineProxy) then
        refiningRef.info match
          case refinedType: RefinedType => refinedType.stripRefinement match
            case ref: TermRef => Some(ref)
            case _ => None
          case _ => None
      else
        None

  end OpaqueProxy

  /** A more powerful version of `constToLiteral` that also can "see through"
   *  `Block`, `Inlined` and `Typed` trees that are elidable (see
   *  `isElideableExpr`).
   */
  def inlinedConstToLiteral(rootTree: Tree)(using Context): Tree =
    trace(i"inlinedConstToLiteral($rootTree)", inlining):
      def rec(tree: Tree): Tree =
        inline def recChild(subTree: Tree): Tree =
          val res = rec(subTree)
          if res eq subTree then tree else res

        tree match
          case Typed(expr, _) if expr.tpe frozen_<:< tree.tpe => recChild(expr)
          case Inlined(_, _, expr) => recChild(expr)
          case Block(_, expr) => recChild(expr)
          case _ => constToLiteral(tree)

      if isElideableExpr(rootTree) then
        rec(rootTree)
      else
        constToLiteral(rootTree)

  private[inlines] def newSym(name: Name, flags: FlagSet, info: Type, span: Span)(using Context): Symbol =
    newSymbol(ctx.owner, name, flags, info, coord = span)
end Inliner

/** Produces an inlined version of `call` via its `inlined` method.
 *
 *  @param  call         the original call to an inlineable method
 *  @param  rhsToInline  the body of the inlineable method that replaces the call.
 */
class Inliner(val call: tpd.Tree)(using Context):
  import tpd.*
  import Inliner.*

  private val methPart = funPart(call)
  protected val callTypeArgs = typeArgss(call).flatten
  protected val callValueArgss = termArgss(call)
  protected val inlinedMethod = methPart.symbol
  private val inlineCallPrefix =
     qualifier(methPart).orElse(This(inlinedMethod.enclosingClass.asClass))

  /** Skolems created from typing this call tree.
   *
   *  ```
   *  trait Ctx[F[_]]
   *  trait Mon[F[_]]:
   *    type Context <: Ctx[F]
   *  inline def async[F[_]](using am: Mon[F]): Wrap[F, am.Context] = ???
   *  ```
   *
   *  When TypeAssigner types `async(...)`, it skolemizes unstable `am` in the
   *  dependent result type, and the call tree is typed as `Wrap[F, ?1.Context]`.
   *  Then the inliner expands the method body and replace `am` by a proxy `am$proxy`.
   *
   *  Later, when the Inlined node's type avoids that proxy,
   *  `TypeAssigner.InlineProxySkolem` on the binding recovers `?1` so the result
   *  matches the call type `Wrap[F, ?1.Context]`
   *  (instead of `Wrap[F, am$proxy.Context]` avoids to `Wrap[F, ?]`)
   *  See #26153, #26031, and #26810.
   */
  private val callValueSkolemss: List[List[Option[SkolemType]]] =
    def loop(tree: Tree, skolemss: List[List[Option[SkolemType]]]): List[List[Option[SkolemType]]] = tree match
      case app @ Apply(fn, args) =>
        val mapping = app.getAttachment(TypeAssigner.SkolemizedArgs).getOrElse(Map.empty)
        loop(fn, args.map(mapping.get) :: skolemss)
      case TypeApply(fn, _) =>
        loop(fn, skolemss)
      case _ =>
        skolemss
    loop(call, Nil)

  // Make sure all type arguments to the call are fully determined,
  // but continue if that's not achievable (or else i7459.scala would crash).
  for arg <- callTypeArgs do
    isFullyDefined(arg.tpe, ForceDegree.flipBottom)

  /** A map from parameter names of the inlineable method to references of the actual arguments.
   *  For a type argument this is the full argument type.
   *  For a value argument, it is a reference to either the argument value
   *  (if the argument is a pure expression of singleton type), or to `val` or `def` acting
   *  as a proxy (if the argument is something else).
   */
  private val paramBinding = mutable.Map.empty[Name, Type]

  /** A map from parameter names of the inlineable method to spans of the actual arguments */
  private val paramSpan = mutable.Map.empty[Name, Span]

  /** A map from references to (type and value) parameters of the inlineable method
   *  to their corresponding argument or proxy references, as given by `paramBinding`.
   */
  private[inlines] val paramProxy = mutable.Map.empty[Type, Type]

  /** A map from proxy symbols to a skolem their argument already *was*, from
   *  outside this call (see `callValueSkolemss` for the complementary case).
   */
  private val externalParamProxySkolem = mutable.Map.empty[Symbol, SkolemType]

  /** A map from the classes of (direct and outer) this references in `rhsToInline`
   *  to references of their proxies.
   *  Note that we can't index by the ThisType itself since there are several
   *  possible forms to express what is logically the same ThisType. E.g.
   *
   *     ThisType(TypeRef(ThisType(p), cls))
   *
   *  vs
   *
   *     ThisType(TypeRef(TermRef(ThisType(<root>), p), cls))
   *
   *  These are different (wrt ==) types but represent logically the same key
   */
  private val thisProxy = mutable.Map.empty[ClassSymbol, TermRef]

  /** A buffer for bindings that define proxies for actual arguments */
  private val bindingsBuf = new mutable.ListBuffer[ValOrDefDef]

  private[inlines] def newSym(name: Name, flags: FlagSet, info: Type)(using Context): Symbol =
    Inliner.newSym(name, flags, info, call.span)

  /** A binding for the parameter of an inline method. This is a `val` def for
   *  by-value parameters and a `def` def for by-name parameters. `val` defs inherit
   *  inline annotations from their parameters. The generated `def` is appended
   *  to `buf`.
   *  @param name        the name of the parameter
   *  @param formal      the type of the parameter
   *  @param arg0        the argument corresponding to the parameter
   *  @param buf         the buffer to which the definition should be appended
   *  @param skolem      optional skolem from the call's dependent result type.
   */
  private[inlines] def paramBindingDef(name: Name, formal: Type, arg0: Tree,
                              buf: DefBuffer, skolem: Option[SkolemType] = None)(using Context): ValOrDefDef = {
    val isByName = formal.dealias.isInstanceOf[ExprType]
    val arg =
      def dropNameArg(arg: Tree): Tree = arg match
        case NamedArg(_, arg1) => arg1
        case SeqLiteral(elems, tpt) =>
          cpy.SeqLiteral(arg)(elems.mapConserve(dropNameArg), tpt)
        case _ => arg
      arg0 match
        case Typed(seq, tpt) if tpt.tpe.isRepeatedParam =>
          if seq.tpe.derivesFrom(defn.ArrayClass) then wrapArray(dropNameArg(seq), arg0.tpe.elemType)
          else cpy.Typed(arg0)(dropNameArg(seq), tpt)
        case arg0 =>
          dropNameArg(arg0)
    val argtpe = arg.tpe.dealiasKeepAnnots.translateFromRepeated(toArray = false)
    val argIsBottom = argtpe.isBottomTypeAfterErasure
    val bindingType =
      if argIsBottom then formal
      else if isByName then ExprType(argtpe.widen)
      else argtpe.widen

    var bindingFlags: FlagSet = InlineProxy
    if formal.widenExpr.hasAnnotation(defn.InlineParamAnnot) then
      bindingFlags |= Inline
    if formal.widenExpr.hasAnnotation(defn.ErasedParamAnnot) then
      bindingFlags |= Erased
    if isByName then
      bindingFlags |= Method
    val boundSym = newSym(InlineBinderName.fresh(name.asTermName), bindingFlags, bindingType).asTerm
    val binding = {
      var newArg = arg.changeOwner(ctx.owner, boundSym)
      if bindingFlags.is(Inline) && argIsBottom then
        newArg = Typed(newArg, TypeTree(formal.widenExpr)) // type ascribe RHS to avoid type errors in expansion. See i8612.scala
      if isByName then DefDef(boundSym, newArg)
      else ValDef(boundSym, newArg)
    }.withSpan(boundSym.span)
    if !argIsBottom then // Record typer skolem on the proxy ValDef, so the `avoidingType` can avoid proxy to skolem.
      skolem.foreach(binding.putAttachment(TypeAssigner.InlineProxySkolem, _))
      // Or, if the argument's own type is already some other skolem (generated by some external call), record that separately.
      if skolem.isEmpty then
        argtpe match
          case sk: SkolemType => externalParamProxySkolem(binding.symbol) = sk
          case _ =>
    inlining.println(i"parameter binding: $binding, $argIsBottom")
    buf += binding
    binding
  }

  /** Can `singleton` reconstruct a tree from this type alone?
   *  A TermRef such as `C#field` does not retain its receiver, even if the
   *  original argument is an idempotent path or the field has a singleton type.
   */
  private def isReconstructible(tp: Type): Boolean = tp.dealias match
    case tp: TermRef => prefixIsElidable(tp) || isReconstructible(tp.prefix)
    case _: ThisType | _: ConstantType => true
    case SuperType(qual, _) => isReconstructible(qual)
    case _ => false

  /** Populate `paramBinding` and `buf` by matching parameters with
   *  corresponding arguments. `bindingbuf` will be further extended later by
   *  proxies to this-references. Issue an error if some arguments are missing.
   */
  private def computeParamBindings(
      tp: Type, targs: List[Tree],
      argss: List[List[Tree]], formalss: List[List[Type]],
      skolemss: List[List[Option[SkolemType]]],
      buf: DefBuffer): Boolean =
    tp match
      case tp: PolyType =>
        tp.paramNames.lazyZip(targs).foreach { (name, arg) =>
          paramSpan(name) = arg.span
          paramBinding(name) = arg.tpe.stripTypeVar
        }
        computeParamBindings(tp.resultType, targs.drop(tp.paramNames.length), argss, formalss, skolemss, buf)
      case tp: MethodType =>
        if argss.isEmpty then
          report.error(em"missing arguments for inline method $inlinedMethod", call.srcPos)
          false
        else
          val skolems = skolemss.headOption.getOrElse(List.fill(argss.head.length)(None))
          tp.paramNames.lazyZip(formalss.head).lazyZip(argss.head).lazyZip(skolems).foreach {
            (name, formal, arg, skolem) =>
            paramSpan(name) = arg.span
            paramBinding(name) = arg.tpe.dealias match
              case tp: SingletonType if isIdempotentPath(arg) && isReconstructible(tp) =>
                arg.tpe
              case _ =>
                paramBindingDef(name, formal, arg, buf, skolem).symbol.termRef
          }
          computeParamBindings(tp.resultType, targs, argss.tail, formalss.tail, skolemss.tail, buf)
      case _ =>
        assert(targs.isEmpty)
        assert(argss.isEmpty)
        assert(skolemss.isEmpty)
        true

  /** The number of enclosing classes of this class, plus one */
  private def classNestingLevel(cls: Symbol) = cls.ownersIterator.count(_.isClass)

  // Compute val-definitions for all this-proxies and append them to `bindingsBuf`
  protected def computeThisBindings() = {
    // All needed this-proxies, paired-with and sorted-by nesting depth of
    // the classes they represent (innermost first)
    val sortedProxies = thisProxy.toList
      .map((cls, proxy) => (classNestingLevel(cls), proxy.symbol, cls))
      .sortBy(-_._1)

    def outerSelect(prefix: Tree, prefixCls: Symbol, hops: Int, info: Type) =
      val tpt = TypeTree(adaptToPrefix(prefixCls.appliedRef))
      val qual = Typed(prefix, tpt)
      qual.outerSelect(hops, info)

    var lastSelf: Symbol = NoSymbol
    var lastCls: Symbol = NoSymbol
    var lastLevel: Int = 0
    for ((level, selfSym, cls) <- sortedProxies) {
      val rhs = selfSym.info.dealias match
        case info: TermRef
        if info.isStable && (lastSelf.exists || isPureExpr(inlineCallPrefix)) =>
          // If this is the first proxy, optimize to `ref(info)` only if call prefix is pure.
          // Otherwise we might forget side effects. See run/i12829.scala.
          ref(info)
        case info =>
          val rhsClsSym = info.widenDealias.classSymbol
          if rhsClsSym.is(Module) && rhsClsSym.isStatic then
            ref(rhsClsSym.sourceModule)
          else if lastSelf.exists then
            outerSelect(ref(lastSelf), lastCls, lastLevel - level, selfSym.info)
          else
            val pre = inlineCallPrefix match
              case Super(qual, _) => qual
              case pre => pre
            val preLevel = classNestingLevel(inlinedMethod.owner)
            if preLevel > level then outerSelect(pre, inlinedMethod.owner.enclosingClass, preLevel - level, selfSym.info)
            else pre

      val binding = accountForOpaques(
        ValDef(selfSym.asTerm, QuoteUtils.changeOwnerOfTree(rhs, selfSym), inferred = true).withSpan(selfSym.span))
      bindingsBuf += binding
      inlining.println(i"proxy at $level: $selfSym = ${bindingsBuf.last}")
      lastSelf = selfSym
      lastLevel = level
      lastCls = cls
    }
  }

  /** A list of pairs between TermRefs appearing in thisProxy bindings that
   *  refer to objects with opaque type aliases and local proxy symbols
   *  that contain refined versions of these TermRefs where the aliases
   *  are exposed.
   */
  private val opaqueProxies = new mutable.ListBuffer[(TermRef, TermRef)]

  protected def hasOpaqueProxies = opaqueProxies.nonEmpty

  /** Map first halves of opaqueProxies pairs to second halves, using =:= as equality */
  private def mapRef(ref: TermRef): Option[TermRef] =
    opaqueProxies.collectFirst {
      case (from, to) if from.symbol == ref.symbol && from =:= ref => to
    }

  private def mapRefBack(ref: TermRef): Option[TermRef] =
    opaqueProxies.collectFirst {
      case (from, to) if to.symbol == ref.symbol && to =:= ref => from
    }

  /** If `tp` contains TermRefs that refer to objects with opaque
   *  type aliases, add proxy definitions to `opaqueProxies` that expose these aliases.
   *
   *  When a refinement alias (e.g. `B = Opaque.A` in `Opaque2.type{type B = Opaque.A}`)
   *  itself references another object that contains opaque type aliases, we
   *  recursively create proxies for those objects and rewrite the refinement RHS
   *  to use the new proxies. Without this, inlining methods that route values
   *  across multiple objects with chained opaque aliases produces opaque-from-outside
   *  views that the typer cannot reconcile (cf. scala/scala3#17243, scala/scala3#26022).
   *  Only refinement RHS types are remapped — the parent (the term-ref being proxied)
   *  is left untouched, which avoids self-referential proxy types and the
   *  `find-member` recursion that motivated the revert in scala/scala3#23059
   *  (cf. scala/scala3#23137).
   */
  private def addOpaqueProxies(tp: Type, span: Span, forThisProxy: Boolean)(using Context): Unit =
    val foreachTpPart =
      (p: Type => Unit) =>
        if forThisProxy then
          // Performs operations on all parts of this type, outside of the applied type arguments
          new ForeachAccumulator(p, StopAt.None) {
            override def apply(x: Unit, tp: Type) = tp match
              case AppliedType(tycon, _) => super.apply(x, tycon)
              case other => super.apply(x, other)
          }.apply((), tp)
        else tp.foreachPart(p)
    foreachTpPart {
      case ref: TermRef =>
        for cls <- ref.widen.baseClasses do
          if cls.containsOpaques
             && (forThisProxy || inlinedMethod.isContainedIn(cls))
             && mapRef(ref).isEmpty
          then
            val refiningRef = OpaqueProxy(ref, cls, call.span)
            val refiningSym = refiningRef.symbol.asTerm
            val rawRefinedType = refiningRef.info
            // Pre-register so recursive walks of the refinement RHS see this proxy
            // via mapRef and don't try to re-add it.
            opaqueProxies += ((ref, refiningSym.termRef))
            // Recursively add proxies for any outer objects with opaque aliases
            // that are referenced from this proxy's refinement RHS types.
            // We always recurse with `forThisProxy = true`: a refinement RHS that
            // mentions another opaque-containing object means the inlined body
            // depends on that object's aliases too, regardless of whether the
            // inlined method is lexically contained in it.
            // Outer-referenced proxies are appended to `bindingsBuf` first so
            // this proxy's binding can refer to them.
            addOpaqueProxiesForRefinementAliases(rawRefinedType, span)
            // Substitute refinement-RHS TypeRefs that resolve to *opaque alias*
            // members of an already-proxied object with the corresponding proxy.
            // This reveals chained opaque aliases (e.g. `B = Opaque.A` in a
            // `Opaque2.type{type B = Opaque.A}` proxy becomes `B = $pOpaque.A`,
            // and similarly within a single object: `CVec = Lib.Mat` becomes
            // `CVec = $p1.Mat`). Refs to non-opaque members (regular classes,
            // objects, values) are left untouched, so refinement RHS shapes that
            // tests like tests/pos/i22974c.scala depend on are preserved.
            // We must skip aliases whose prefix is `ref` itself: rewriting them
            // to point at the just-pre-registered proxy would create a self-
            // referential refinement (e.g. `proxy.A = proxy.A`) that the typer
            // explodes on (cf. lepus regression).
            val finalRefinedType = mapRefinementOpaqueAliasesToProxies(rawRefinedType, ref)
            if finalRefinedType ne rawRefinedType then
              refiningSym.info = finalRefinedType
            val refiningDef = ValDef(refiningSym, tpd.ref(ref).cast(finalRefinedType), inferred = true).withSpan(span)
            inlining.println(i"add opaque alias proxy $refiningDef for $ref in $tp")
            bindingsBuf += refiningDef
      case _ =>
    }

  /** Walk the refinement aliases of `tp` and call `addOpaqueProxies` on each
   *  RHS so that term-refs to other opaque-containing objects also get proxies.
   *  The parent of the refinement chain (the term-ref being proxied) is not
   *  recursed into — it already has its own proxy.
   */
  private def addOpaqueProxiesForRefinementAliases(tp: Type, span: Span)(using Context): Unit =
    tp match
      case RefinedType(parent, _, TypeAlias(alias)) =>
        addOpaqueProxies(alias, span, forThisProxy = true)
        addOpaqueProxiesForRefinementAliases(parent, span)
      case _ =>

  /** Rebuild a refined type with each refinement RHS rewritten so that, when
   *  the alias body is a single TypeRef pointing to another opaque-alias
   *  member, its prefix becomes the inliner-local proxy. The parent of the
   *  refinement chain and any non-trivial alias bodies are left unchanged.
   *
   *  Only rewriting trivial alias chains keeps the proxy's refinement aligned
   *  with the original opaque-alias declaration shape for cases like
   *  `opaque type Maybe[+A] = Absent | Present[A]` (cf. tests/pos/i22974c.scala),
   *  while still revealing chained opaque aliases such as
   *  `opaque type CVec <: Mat = Mat` and `opaque type B = Opaque.A`
   *  (cf. scala/scala3#26022 and scala/scala3#17243).
   */
  private def mapRefinementOpaqueAliasesToProxies(tp: Type, currentRef: TermRef)(using Context): Type = tp match
    case RefinedType(parent, name, TypeAlias(alias)) =>
      val newAlias = remapOpaqueAliasChain(alias, currentRef)
      val newParent = mapRefinementOpaqueAliasesToProxies(parent, currentRef)
      if (newAlias eq alias) && (newParent eq parent) then tp
      else RefinedType(newParent, name, TypeAlias(newAlias))
    case _ => tp

  /** If `alias` is a TypeRef (possibly underneath an AppliedType) whose member
   *  is itself an opaque alias on a TermRef that has a proxy in `opaqueProxies`,
   *  return the same type with the prefix replaced by the proxy. Aliases whose
   *  prefix is `currentRef` (the term-ref whose proxy is currently being built)
   *  are dealiased one step inside the module and re-processed instead — pointing
   *  them at the in-progress proxy of `currentRef` would make the proxy's
   *  refinement self-referential, which the typer's avoid-local-references walk
   *  explodes on when several chained opaque aliases share the same module
   *  (cf. lepus regression).
   */
  private def remapOpaqueAliasChain(alias: Type, currentRef: TermRef)(using Context): Type = alias match
    case tp: TypeRef =>
      tp.prefix match
        case prefix: TermRef if tp.symbol.isOpaqueAlias && (prefix eq currentRef) =>
          val underlying = tp.symbol.opaqueAlias
          if underlying.exists then
            val seen = underlying.stripLazyRef.asSeenFrom(prefix, prefix.classSymbol)
            remapOpaqueAliasChain(seen, currentRef)
          else alias
        case prefix: TermRef if tp.symbol.isOpaqueAlias =>
          mapRef(prefix) match
            case Some(proxy) => TypeRef(proxy, tp.symbol)
            case None => alias
        case _ => alias
    case AppliedType(tycon, args) =>
      val newTycon = remapOpaqueAliasChain(tycon, currentRef)
      if newTycon eq tycon then alias
      else AppliedType(newTycon, args)
    case _ => alias

  /** Map all TermRefs that match left element in `opaqueProxies` to the
   *  corresponding right element.
   */
  private val mapOpaques = TreeTypeMap(
      typeMap = new TypeMap:
          override def stopAt = StopAt.Package
          def apply(t: Type) = mapOver {
            t match
              case ref: TermRef => mapRef(ref).getOrElse(ref)
              case _ => t
          }
    )

  /** Map back all TermRefs that match the right element in `opaqueProxies` to the
   *  corresponding left element.
   *  E.g. for a previously created
   *   `val proxy$1 = Time {type OpaqueInt = Int}` as part of the ongoing inlining
   *  a `List[proxy$1.OpaqueInt]` will be mapped back into a `List[Time.OpaqueInt]`.
   */
  protected val mapBackToOpaques = TreeTypeMap(
    typeMap = new TypeMap:
      override def stopAt = StopAt.Package
      def apply(t: Type) = mapOver {
        t match
          case ref: TermRef => mapRefBack(ref).getOrElse(ref)
          case _ => t
      }
  )

  /** If `binding` contains TermRefs that refer to objects with opaque
   *  type aliases, add proxy definitions that expose these aliases
   *  and substitute such TermRefs with theproxies. Example from pos/opaque-inline1.scala:
   *
   *  object refined:
   *    opaque type Positive = Int
   *    inline def Positive(value: Int): Positive = f(value)
   *    def f(x: Positive): Positive = x
   *  def run: Unit = { val x = 9; val nine = refined.Positive(x) }
   *
   *  This generates the following proxies:
   *
   *    val $proxy1: refined.type{type Positive = Int} =
   *      refined.$asInstanceOf$[refined.type{type Positive = Int}]
   *    val refined$_this: ($proxy1 : refined.type{Positive = Int}) =
   *      $proxy1
   *
   *  and every reference to `refined` in the inlined expression is replaced by
   *  `refined_$this`.
   */
  private def accountForOpaques(binding: ValDef)(using Context): ValDef =
    addOpaqueProxies(binding.symbol.info, binding.span, forThisProxy = true)
    if opaqueProxies.isEmpty then binding
    else
      binding.symbol.info = mapOpaques.typeMap(binding.symbol.info)
      mapOpaques.transform(binding).asInstanceOf[ValDef]
        .showing(i"transformed this binding exposing opaque aliases: $result", inlining)
  end accountForOpaques

  /** If value argument contains references to objects that contain opaque types,
   *  map them to their opaque proxies.
   */
  private def mapOpaquesInValueArg(arg: Tree)(using Context): Tree =
    val argType = arg.tpe.widenDealias
    addOpaqueProxies(argType, arg.span, forThisProxy = false)
    // Abstract type members hide opaque-containing prefixes inside their bounds:
    // e.g. an arg of type `QuantityType <: ConstrainedBigDecimal` has the
    // proxied module `Test17287` reachable only through `QuantityType`'s upper
    // bound. Walk those bounds too so proxies get created and the opaque alias
    // becomes visible to the inlined body (cf. scala/scala3#17287).
    addOpaqueProxiesInUpperBounds(argType, arg.span)
    if opaqueProxies.nonEmpty then
      val mappedType = mapOpaques.typeMap(argType)
      // Also include the mapped upper bound for abstract types in the cast,
      // so that members reachable only through the bound (e.g. `isWhole` on
      // a `QuantityType` whose upper bound is opaque `ConstrainedBigDecimal`)
      // resolve in the inlined body.
      val mappedHi = mappedUpperBoundFor(argType)
      val widened =
        if mappedHi.exists && (mappedHi ne mappedType) then AndType(mappedType, mappedHi)
        else mappedType
      if widened ne argType then arg.cast(AndType(arg.tpe, widened))
      else arg
    else arg

  /** True if `sym` is a "user-facing" abstract type member — abstract or a
   *  type parameter, but not an opaque alias (whose `info` from outside also
   *  looks like `TypeBounds`, but whose RHS is not a meaningful upper bound
   *  to walk through).
   */
  private def isUserAbstractType(sym: Symbol)(using Context): Boolean =
    sym.isAbstractOrParamType && !sym.isOpaqueAlias

  /** Walk `tp` looking for TypeRefs whose info is a TypeBounds, and call
   *  `addOpaqueProxies` on the upper bound to expose any opaque aliases routed
   *  through the bound (and not through the type's prefix).
   */
  private def addOpaqueProxiesInUpperBounds(tp: Type, span: Span)(using Context): Unit =
    val visited = new mutable.HashSet[Symbol]
    val walker = new TypeTraverser:
      override def stopAt = StopAt.Package
      def traverse(t: Type): Unit = t match
        case t: TypeRef =>
          val sym = t.symbol
          if isUserAbstractType(sym) && visited.add(sym) then
            t.info match
              case bounds: TypeBounds => addOpaqueProxies(bounds.hi, span, forThisProxy = false)
              case _ =>
          traverseChildren(t)
        case _ => traverseChildren(t)
    walker.traverse(tp)

  /** If `tp` is (or contains at the head) a TypeRef pointing to a user-facing
   *  abstract type member, return its upper bound mapped through `mapOpaques`;
   *  otherwise `NoType`. Used to widen the cast type so opaque-aliased members
   *  reachable only via an abstract upper bound resolve in the inlined body.
   *
   *  When `tp` is `AppliedType(tycon, args)` and `tycon`'s upper bound is a
   *  HKTypeLambda (a higher-kinded abstract type like `type T[+A] <: Base & Tag`),
   *  the lambda is applied to `args` so the result is a value type — otherwise
   *  the caller would build an `AndType(value, hkLambda)` and trip
   *  `expectValueTypeOrWildcard`.
   */
  private def mappedUpperBoundFor(tp: Type)(using Context): Type = tp match
    case tp: TypeRef if isUserAbstractType(tp.symbol) =>
      tp.info match
        case bounds: TypeBounds => mapOpaques.typeMap(bounds.hi)
        case _ => NoType
    case AppliedType(tycon, args) =>
      mappedUpperBoundFor(tycon) match
        case lambda: HKTypeLambda => lambda.appliedTo(args)
        case other => other
    case _ => NoType

  protected def canElideThis(tpe: ThisType): Boolean =
    inlineCallPrefix.tpe == tpe && ctx.owner.isContainedIn(tpe.cls)
    || tpe.cls.isContainedIn(inlinedMethod)
    || tpe.cls.is(Package)
    || tpe.cls.isStaticOwner && !(tpe.cls.seesOpaques && inlinedMethod.isContainedIn(tpe.cls))

  private def adaptToPrefix(tp: Type) = tp.asSeenFrom(inlineCallPrefix.tpe, inlinedMethod.owner)

  def thisTypeProxyExists = !thisProxy.isEmpty

  /** Maps a type that includes a thisProxy (e.g. `TermRef(NoPrefix,val Foo$_this)`)
   *  by reading the defTree belonging to that thisProxy (`val Foo$_this: Foo.type = AnotherProxy`)
   *  back into its original reference (`AnotherProxy`, which is directly or indirectly a refinement on `Foo`)
   *
   *  Usually when we end up with another proxy like this, we will be able to further unwrap it back
   *  into `Foo` with mapBackToOpaques, but, for nested transparent inline calls, `AnotherProxy` will be
   *  a proxy created by inlining the outer calls, that we might not be able to further unwrap this way
   *  (as those proxies will not be a part of opaqueProxies created during this inlining).
   *  We leave that as it is and treat this behavior as intended (see documentation with an example in
   *  `Opaque Types in Transparent Inline Methods` section in `opaques-details.md`),
   *  as we might need those opaques to have visible right hand sides for successful
   *  typechecking of the outer inline call.
   */
  val thisTypeUnpacker =
    TreeTypeMap(
      typeMap = new TypeMap:
        override def stopAt = StopAt.Package
        def apply(t: Type) = mapOver {
          t match
            case a: TermRef if thisProxy.values.exists(_ == a) =>
              a.termSymbol.defTree match
                case untpd.ValDef(a, tpt, _) => tpt.tpe
            case _ => t
        }
  )

  /** Returns the result type of the Inlined code block after removing thisProxy and opaqueProxy TermRefs.
   *  E.g. for an Inlined tree returning Block of type `Option[Foo$_this.OpaqueInt]`,
   *  and for proxies:
   *  ```
   *  val $proxy1: Foo.type{type OpaqueInt = Int} = = ...
   *  val Foo$_this: ($proxy1 : Foo.type{type OpaqueInt = Int}) = ...
   *  ```
   *  the method will return: `Foo.OpaqueInt`
   */
  def unpackProxiesFromResultType(inlined: Inlined): Type =
    if thisTypeProxyExists then
      val unpacked = mapBackToOpaques.typeMap(thisTypeUnpacker.typeMap(inlined.expansion.tpe))
      // base inlined.tpe always avoids bindings in it's type (behavior built-in to the
      // Inlined(...) constructor) so we do that here too
      TypeAssigner.avoidingType(unpacked, inlined.bindings)
    else inlined.tpe

  /** Populate `thisProxy` and `paramProxy` as follows:
   *
   *  1a. If given type refers to a static this, thisProxy binds it to corresponding global reference,
   *  1b. If given type refers to an instance this to a class that is not contained in the
   *      inline method, create a proxy symbol and bind the thistype to refer to the proxy.
   *      The proxy is not yet entered in `bindingsBuf`; that will come later.
   *  2.  If given type refers to a parameter, make `paramProxy` refer to the entry stored
   *      in `paramNames` under the parameter's name. This roundabout way to bind parameter
   *      references to proxies is done because  we don't know a priori what the parameter
   *      references of a method are (we only know the method's type, but that contains TypeParamRefs
   *      and MethodParams, not TypeRefs or TermRefs.
   */
  private def registerType(tpe: Type): Unit = tpe match {
    case tpe: ThisType if !canElideThis(tpe) && !thisProxy.contains(tpe.cls) =>
      val proxyName = s"${tpe.cls.name}_this".toTermName
      val proxyType = inlineCallPrefix.tpe.dealias.tryNormalize match {
        case typeMatchResult if typeMatchResult.exists => typeMatchResult
        case _ => adaptToPrefix(tpe).widenIfUnstable
      }
      thisProxy(tpe.cls) = newSym(proxyName, InlineProxy, proxyType).termRef
      for (param <- tpe.cls.typeParams)
        paramProxy(param.typeRef) = adaptToPrefix(param.typeRef)
    case tpe: NamedType
    if tpe.symbol.is(Param)
        && tpe.symbol.owner == inlinedMethod
        && (tpe.symbol.isTerm || inlinedMethod.paramSymss.exists(_.contains(tpe.symbol)))
          // this test is needed to rule out nested LambdaTypeTree parameters
          // with the same name as the method's parameters. Note that the nested
          // LambdaTypeTree parameters also have the inlineMethod as owner. C.f. i13460.scala.
        && !paramProxy.contains(tpe) =>
      paramBinding.get(tpe.name) match
        case Some(bound) => paramProxy(tpe) = bound
        case _ =>  // can happen for params bound by type-lambda trees.

      // The widened type may contain param types too (see tests/pos/i12379a.scala)
      if tpe.isTerm then registerType(tpe.widenTermRefExpr)
    case _ =>
  }

  private val registerTypes = new TypeTraverser:
    override def stopAt = StopAt.Package
    override def traverse(t: Type) =
      registerType(t)
      traverseChildren(t)

  /** Register type of leaf node */
  private def registerLeaf(tree: Tree): Unit = tree match
    case _: This | _: Ident | _: TypeTree => registerTypes.traverse(tree.typeOpt)
    case tree: Quote => registerTypes.traverse(tree.bodyType)
    case _ =>

  /** Make `tree` part of inlined expansion. This means its owner has to be changed
   *  from its `originalOwner`, and, if it comes from outside the inlined method
   *  itself, it has to be marked as an inlined argument.
   */
  protected def integrate(tree: Tree, originalOwner: Symbol)(using Context): Tree =
    // assertAllPositioned(tree)   // debug
    tree.changeOwner(originalOwner, ctx.owner)

  def tryConstValue(tpe: Type): Tree =
    TypeComparer.constValue(tpe) match {
      case Some(c) => Literal(c).withSpan(call.span)
      case _ => EmptyTree
    }

  val reducer = new InlineReducer(this)

  /** If `tp` selects a private term member of `C` on `C.this` that is not a member of the
   *  this-proxy for `C` (typed by a subclass of `C`), extract the same selection
   *  with (`C_this.type & C`) as the prefix instead.
   */
  private object PrivateMemberView:
    def unapply(tp: NamedType): Option[Type] = tp.prefix match
      case pre: ThisType if tp.symbol.is(Private, butNot = TypeParam) && tp.symbol.owner == pre.cls =>
        thisProxy.get(pre.cls).collect:
          case proxy if !proxy.member(tp.name).hasAltWith(_.symbol == tp.symbol) =>
            tp.derivedSelect(AndType(proxy, proxy.widen.baseType(pre.cls)))
      case _ => None

  protected class InlinerTypeMap extends DeepTypeMap {
    override def stopAt =
      if opaqueProxies.isEmpty then StopAt.Static else StopAt.Package
    def apply(t: Type) = t match {
      case PrivateMemberView(selection) => selection
      case t: ThisType => thisProxy.get(t.cls).getOrElse(t)
      case t: TypeRef => paramProxy.getOrElse(t, mapOver(t))
      case t: SingletonType =>
        if t.termSymbol.isAllOf(InlineParam) then apply(t.widenTermRefExpr)
        else paramProxy.getOrElse(t, mapOver(t))
      case t => mapOver(t)
    }
  }

  protected class InlinerTreeMap extends (Tree => Tree) {
    def apply(tree: Tree) = tree match {
      case tree: This =>
        tree.tpe match {
          case thistpe: ThisType =>
            thisProxy.get(thistpe.cls) match {
              case Some(t) =>
                val thisRef = ref(t).withSpan(call.span)
                inlinedFromOutside(thisRef)(tree.span)
              case None => tree
            }
          case _ => tree
        }
      case tree: Ident =>
        /* Span of the argument. Used when the argument is inlined directly without a binding */
        def argSpan =
          if (tree.name == nme.WILDCARD) tree.span // From type match
          else
            val sym = tree.symbol
            if sym.isTypeParam && sym.owner.isClass then tree.span // TODO is this the correct span
            else paramSpan(tree.name)
        val inlinedCtx = ctx.withSource(inlinedMethod.topLevelClass.source)
        paramProxy.get(tree.tpe) match {
          case Some(t) if tree.isTerm && t.isSingleton =>
            val inlinedSingleton = singleton(t).withSpan(argSpan)
            inlinedFromOutside(inlinedSingleton)(tree.span)
          case Some(t) if tree.isType =>
            inlinedFromOutside(new InferredTypeTree().withType(t).withSpan(argSpan))(tree.span)
          case _ => tree
        }
      case tree @ Select(qual: This, name) if tree.symbol.is(Private) && tree.symbol.isInlineMethod =>
        // This inline method refers to another (private) inline method (see tests/pos/i14042.scala).
        // We insert upcast to access the private inline method once inlined. This makes the selection
        // keep the symbol when re-typechecking in the InlineTyper. The method is inlined and hence no
        // reference to a private method is kept at runtime. The upcast is done with AndType which
        // keeps the path of the receiver, see `PrivateMemberView`.
        cpy.Select(tree)(qual.asInstance(AndType(qual.tpe, qual.tpe.widen)), name)

      case tree => tree
    }

    private def inlinedFromOutside(tree: Tree)(span: Span): Tree =
      Inlined(EmptyTree, Nil, tree)(using ctx.withSource(inlinedMethod.topLevelClass.source)).withSpan(span)
  }

  protected val inlinerTypeMap: InlinerTypeMap = InlinerTypeMap()
  protected val inlinerTreeMap: InlinerTreeMap = InlinerTreeMap()

  protected def substFrom: List[Symbol] = Nil
  protected def substTo: List[Symbol] = Nil
  protected def inlineCopier: TreeCopier = InlineCopier()

  protected def inlineCtx(inlineTyper: InlineTyper)(using Context): Context =
    inlineContext(Inlined(call, Nil, ref(defn.Predef_undefined))).fresh.setTyper(inlineTyper).setNewScope

  /** The Inlined node representing the inlined call */
  def inlined(rhsToInline: tpd.Tree)(using Context): (List[MemberDef], Tree) =
    inlining.println(i"-----------------------\nInlining $call\nWith RHS $rhsToInline")

    def paramTypess(call: Tree, acc: List[List[Type]]): List[List[Type]] = call match
      case Apply(fn, args) =>
        fn.tpe.widen.match
          case mt: MethodType => paramTypess(fn, mt.instantiateParamInfos(args.tpes) :: acc)
          case _ => Nil
      case TypeApply(fn, _) => paramTypess(fn, acc)
      case _ => acc

    val paramBindings =
      val mappedCallValueArgss = callValueArgss.nestedMapConserve(mapOpaquesInValueArg)
      if mappedCallValueArgss ne callValueArgss then
        inlining.println(i"mapped value args = ${mappedCallValueArgss.flatten}%, %")

      val paramBindingsBuf = new DefBuffer
      // Compute bindings for all parameters, appending them to bindingsBuf
      if !computeParamBindings(
          inlinedMethod.info, callTypeArgs,
          mappedCallValueArgss, paramTypess(call, Nil),
          callValueSkolemss,
          paramBindingsBuf)
      then
        return (Nil, EmptyTree)

      paramBindingsBuf.toList
    end paramBindings

    // make sure prefix is executed if it is impure
    if !isIdempotentExpr(inlineCallPrefix) then registerType(inlinedMethod.owner.thisType)

    // Register types of all leaves of inlined body so that the `paramProxy` and `thisProxy` maps are defined.
    rhsToInline.foreachSubTree(registerLeaf)

    // Compute bindings for all this-proxies, appending them to bindingsBuf
    computeThisBindings()

    // Parameter bindings come after this bindings, reflecting order of evaluation
    bindingsBuf ++= paramBindings

    val inlineTyper = new InlineTyper(ctx.reporter.errorCount)

    val inlineCtx = this.inlineCtx(inlineTyper)

    // A tree type map to prepare the inlined body for typechecked.
    // The translation maps references to `this` and parameters to
    // corresponding arguments or proxies on the type and term level. It also changes
    // the owner from the inlined method to the current owner.

    // This is reused through InlineTraitAncestors for inline traits, so inlinedMethod might not exist there
    val oldOwners = if (inlinedMethod.exists) then inlinedMethod :: Nil else Nil
    val newOwners = if (inlinedMethod.exists) then ctx.owner :: Nil else Nil

    val inliner = new InlinerMap(
      typeMap = inlinerTypeMap,
      treeMap = inlinerTreeMap,
      oldOwners = oldOwners,
      newOwners = newOwners,
      substFrom = substFrom,
      substTo = substTo,
      inlineCopier = inlineCopier
    )(using inlineCtx)

    inlining.println(
      i"""inliner transform with
         |thisProxy = ${thisProxy.toList.map(_._1)}%, % --> ${thisProxy.toList.map(_._2)}%, %
         |paramProxy = ${paramProxy.toList.map(_._1.typeSymbol.showLocated)}%, % --> ${paramProxy.toList.map(_._2)}%, %""")

    // Apply inliner to `rhsToInline`, split off any implicit bindings from result, and
    // make them part of `bindingsBuf`. The expansion is then the tree that remains.
    val expansion = inliner.transform(rhsToInline)

    def issueError() = callValueArgss match {
      case (msgArg :: Nil) :: Nil =>
        val message = msgArg.tpe match {
          case ConstantType(Constant(msg: String)) => msg.toMessage
          case _ => em"A literal string is expected as an argument to `compiletime.error`. Got $msgArg"
        }
        // Usually `error` is called from within a rewrite method. In this
        // case we need to report the error at the point of the outermost enclosing inline
        // call. This way, a defensively written rewrite method can always
        // report bad inputs at the point of call instead of revealing its internals.
        val callToReport = if (enclosingInlineds.nonEmpty) enclosingInlineds.last else call
        val ctxToReport = ctx.outersIterator.dropWhile(enclosingInlineds(using _).nonEmpty).next()
        // The context in which we report should still use the existing context reporter
        val ctxOrigReporter = ctxToReport.fresh.setReporter(ctx.reporter)
        inContext(ctxOrigReporter) {
          report.error(message, callToReport.srcPos)
        }
      case _ =>
    }

    /** The number of nodes in this tree, excluding code in nested inline
     *  calls and annotations of definitions.
     */
    def treeSize(x: Any): Int =
      var siz = 0
      x match
        case x: Trees.Inlined[?] =>
        case x: Positioned =>
          var i = 0
          while i < x.productArity do
            siz += treeSize(x.productElement(i))
            i += 1
        case x: List[?] =>
          var xs = x
          while xs.nonEmpty do
            siz += treeSize(xs.head)
            xs = xs.tail
        case _ =>
      siz

    trace(i"inlining $call", inlining, show = true) {

      // The normalized bindings collected in `bindingsBuf`
      bindingsBuf.mapInPlace { binding =>
        // Set trees to symbols allow macros to see the definition tree.
        // This is used by `underlyingArgument`.
        val binding1 = reducer.normalizeBinding(binding)(using inlineCtx).setDefTree
        binding1.foreachSubTree {
          case tree: MemberDef => tree.setDefTree
          case _ =>
        }
        binding1
      }

      // Run a typing pass over the inlined tree. See InlineTyper for details.
      val expansion1 = inlineTyper.typed(expansion)(using inlineCtx)

      if (ctx.settings.verbose.value) {
        inlining.println(i"to inline = $rhsToInline")
        inlining.println(i"original bindings = ${bindingsBuf.toList}%\n%")
        inlining.println(i"original expansion = $expansion1")
      }

      // Drop unused bindings
      val (finalBindings, finalExpansion) = dropUnusedDefs(bindingsBuf.toList, expansion1)

      if (inlinedMethod == defn.Compiletime_error) issueError()

      addInlinedTrees(treeSize(finalExpansion))
      (finalBindings, finalExpansion)
    }
  end inlined

  /** An extractor for references to inlineable arguments. These are :
    *   - by-value arguments marked with `inline`
    *   - all by-name arguments
    */
  private object InlineableArg {
    lazy val paramProxies = paramProxy.values.toSet
    def unapply(tree: Trees.Ident[?])(using Context): Option[Tree] = {
      def search(buf: DefBuffer) = buf.find(_.name == tree.name)
      if (paramProxies.contains(tree.typeOpt))
        search(bindingsBuf) match {
          case Some(bind: ValOrDefDef) if bind.symbol.is(Inline) =>
            Some(integrate(bind.rhs, bind.symbol))
          case _ => None
        }
      else None
    }
  }

  private[inlines] def tryInlineArg(tree: Tree)(using Context): Tree = tree match {
    case InlineableArg(rhs) =>
      inlining.println(i"inline arg $tree -> $rhs")
      rhs
    case _ =>
      EmptyTree
  }

  /** A typer for inlined bodies. Beyond standard typing, an inline typer performs
   *  the following functions:
   *
   *  1. Implement constant folding over inlined code
   *  2. Selectively expand ifs with constant conditions
   *  3. Inline arguments that are by-name closures
   *  4. Make sure inlined code is type-correct.
   *  5. Make sure that the tree's typing is idempotent (so that future -Ycheck passes succeed)
   */
  class InlineTyper(initialErrorCount: Int, @constructorOnly nestingLevel: Int = ctx.nestingLevel + 1)
  extends ReTyper(nestingLevel):
    import reducer.*

    override def ensureAccessible(tpe: Type, superAccess: Boolean, pos: SrcPos)(using Context): Type = {
      tpe match {
        case tpe: NamedType if tpe.symbol.exists && !tpe.symbol.isAccessibleFrom(tpe.prefix, superAccess) =>
          tpe.info match {
            case TypeAlias(alias) => return ensureAccessible(alias, superAccess, pos)
            case info: ConstantType if tpe.symbol.isStableMember => return info
            case _ =>
          }
        case _ =>
      }
      super.ensureAccessible(tpe, superAccess, pos)
    }

    /** Enter implicits in scope so that they can be found in implicit search.
     *  This is important for non-transparent inlines
     */
    override def index(trees: List[untpd.Tree])(using Context): Context =
      for case tree: untpd.MemberDef <- trees do
        if tree.symbol.isOneOf(Flags.GivenOrImplicit) then
          ctx.scope.openForMutations.enter(tree.symbol)
      ctx

    override def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree =
      val locked = ctx.typerState.ownedVars
      val tree0 = tryInlineArg(tree.asInstanceOf[tpd.Tree]) `orElse` super.typedIdent(tree, pt)
      val tree1 = inlineIfNeeded(tree0, pt, locked)
      tree1 match
        case id: Ident if tpd.needsSelect(id.tpe) =>
          inlining.println(i"expanding $id to selection")
          ref(id.tpe.asInstanceOf[TermRef]).withSpan(id.span)
        case _ =>
          tree1

    override def typedSelect(tree: untpd.Select, pt: Type)(using Context): Tree = {
      val locked = ctx.typerState.ownedVars
      val qual1 = typed(tree.qualifier, shallowSelectionProto(tree.name, pt, this, tree.nameSpan))

      // Make sure that the named type has the correct denotation.
      // For instance in tests/pos/i22070 when we type `Featureful[?]#toFeatures`,
      // `selectionType` will skolemize the prefix, find the denotation,
      // and then set that denotation for the `TermRef(Featureful[?], symbol toFeatures)`.
      val reselectedType = selectionType(tree, qual1)

      def isConcreteImplementationOf(reselected: Symbol, overridden: Symbol)(using Context): Boolean =
        reselected.isTerm
        && !reselected.is(Deferred)
        && overridden.owner.isClass
        && reselected.overrides(overridden)

      def concreteImplementation(tp: Type, overridden: Symbol)(using Context) =
        tp match
          case tp: NamedType =>
            val candidates = tp.denot.alternatives.filter(alt =>
              isConcreteImplementationOf(alt.symbol, overridden))
            candidates match
              case candidate :: Nil => Some(candidate)
              case _ => None
          case _ =>
            None

      val select = untpd.cpy.Select(tree)(qual1, tree.name)
      val resNoReduce =
        if tree.symbol.isAllOf(DeferredInline) && reselectedType.exists then
          concreteImplementation(reselectedType, tree.symbol) match
            case Some(implementation) =>
              val implementationType = reselectedType match
                case reselectedType: NamedType => reselectedType.prefix.select(tree.name, implementation)
                case _ => reselectedType
              select.withType(implementationType)
            case None =>
              select.withType(tree.typeOpt)
        else
          select.withType(tree.typeOpt)
      val reducedProjection = reducer.reduceProjection(resNoReduce)
      if reducedProjection.isType then
        //if the projection leads to a typed tree then we stop reduction
        resNoReduce
      else
        val res = inlinedConstToLiteral(reducedProjection)
        if resNoReduce ne res then
          typed(res, pt) // redo typecheck if reduction changed something
        else if res.symbol.isInlineMethod then
          inlineIfNeeded(res, pt, locked)
        else
          ensureAccessible(res.tpe, tree.qualifier.isInstanceOf[untpd.Super], tree.srcPos)
          res
    }

    override def typedIf(tree: untpd.If, pt: Type)(using Context): Tree =
      val condCtx = if tree.isInline then ctx.addMode(Mode.ForceInline) else ctx
      typed(tree.cond, defn.BooleanType)(using condCtx) match {
        case cond1 @ ConstantValue(b: Boolean) =>
          val selected0 = if (b) tree.thenp else tree.elsep
          val selected = if (selected0.isEmpty) tpd.unitLiteral else typed(selected0, pt)
          if (isIdempotentExpr(cond1)) selected
          else Block(cond1 :: Nil, selected)
        case cond1 =>
          if (tree.isInline)
            errorTree(tree,
              em"Cannot reduce `inline if` because its condition is not a constant value: $cond1")
          else
            cond1.computeNullableDeeply()
            val if1 = untpd.cpy.If(tree)(cond = untpd.TypedSplice(cond1))
            super.typedIf(if1, pt)
      }

    override def typedValDef(vdef: untpd.ValDef, sym: Symbol)(using Context): Tree =
      val vdef1 =
        if sym.is(Inline) then
          val rhs = inlinedConstToLiteral(typed(vdef.rhs))
          sym.info = rhs.tpe
          untpd.cpy.ValDef(vdef)(vdef.name, untpd.TypeTree(rhs.tpe), untpd.TypedSplice(rhs))
        else
          // If the declared type is a still-undisambiguated singleton reference over
          // an overloaded member, typing the RHS below would use it as the
          // expected type, and `typedSelect`'s raw member lookup can install an
          // ambiguous denotation onto it as a side effect, later failing the conformance
          // check. Settle it to the sole non-method alternative up front instead, inverting
          // the TreePickler pickling optimisation for NotAMethod TermRefs (where, like here,
          // they aren't assigned a Signature, and aren't tied to a Symbol, using Name
          // designator instead).
          vdef.tpt.typeOpt match
            case tp: TermRef if tp.designator.isInstanceOf[Name] =>
              tp.prefix.member(tp.name).altsWith(_.info.isParameterless) match
                case alt :: Nil =>
                  val fixed = TermRef(tp.prefix, tp.name, alt)
                  sym.info = fixed
                  untpd.cpy.ValDef(vdef)(vdef.name, untpd.TypeTree(fixed), vdef.rhs)
                case _ => vdef
            case _ => vdef
      super.typedValDef(vdef1, sym)

    override def typedApply(tree: untpd.Apply, pt: Type)(using Context): Tree =
      val locked = ctx.typerState.ownedVars
      specializeEq(inlineIfNeeded(inlinedConstToLiteral(BetaReduce(super.typedApply(tree, pt))), pt, locked))

    override def isAcceptedSpuriousApply(fun: Tree, args: List[untpd.Tree])(using Context): Boolean =
      tpd.isSpuriousApply(fun, args)

    override def typedTypeApply(tree: untpd.TypeApply, pt: Type)(using Context): Tree =
      val locked = ctx.typerState.ownedVars
      val tree1 = inlineIfNeeded(inlinedConstToLiteral(BetaReduce(super.typedTypeApply(tree, pt))), pt, locked)
      if tree1.symbol == defn.QuotedTypeModule_of then
        ctx.compilationUnit.needsStaging = true
      tree1

    override def typedQuote(tree: untpd.Quote, pt: Type)(using Context): Tree =
      super.typedQuote(tree, pt) match
        case Quote(Splice(inner), _) => inner
        case tree1 =>
          ctx.compilationUnit.needsStaging = true
          tree1

    override def typedSplice(tree: untpd.Splice, pt: Type)(using Context): Tree =
      super.typedSplice(tree, pt) match
        case tree1 @ Splice(expr) if level == 0 && !hasInliningErrors && !ctx.usedBestEffortTasty =>
          val expanded = expandMacro(expr, tree1.srcPos)
          if !expanded.tpe.isError then transform.TreeChecker.checkMacroGeneratedTree(tree1, expanded)
          val res = typedExpr(expanded) // Inline calls and constant fold code generated by the macro

          // We dealias opaque types because their aliases might not be visible
          // at the expansion site. See `tests/run-macros/opaque-inline`.
          val dealiasOpaques = new TypeMap:
            def apply(tp: Type): Type = tp match
              case tp: TypeRef if tp.typeSymbol.isOpaqueAlias =>
                val sym = tp.typeSymbol
                apply(sym.opaqueAlias.asSeenFrom(tp.prefix, sym.owner))
              case tp: TypeRef if tp.typeSymbol.isAliasType =>
                val tp1 = tp.dealias
                if tp1 eq tp then tp else apply(tp1)
              case _ =>
                mapOver(tp)

          val actualTp = dealiasOpaques(res.tpe)
          val expectedTp = dealiasOpaques(tree1.tpe)
          if actualTp frozen_<:< expectedTp then
            res
          else
            errorTree(tree1, em"""Macro expansion has type $actualTp, which does not conform to the expected type $expectedTp""")

        case tree1 => tree1

    override def typedMatch(tree: untpd.Match, pt: Type)(using Context): Tree =
      val tree1 =
        if tree.isInline then
          // TODO this might not be useful if we do not support #11291
          val sel1 = typedExpr(tree.selector)(using ctx.addMode(Mode.ForceInline))
          untpd.cpy.Match(tree)(sel1, tree.cases)
        else tree
      super.typedMatch(tree1, pt)

    override def typedMatchFinish(tree: untpd.Match, sel: Tree, wideSelType: Type, cases: List[untpd.CaseDef], pt: Type)(using Context) =
      if (!tree.isInline || ctx.owner.isInlineMethod) // don't reduce match of nested inline method yet
        super.typedMatchFinish(tree, sel, wideSelType, cases, pt)
      else {
        def selTyped(sel: Tree): Tree = sel match {
          case Typed(sel2, _) => selTyped(sel2)
          case block @ Block(Nil, sel2) => tpd.cpy.Block(block)(Nil, selTyped(sel2))
          case inlined @ Inlined(_, Nil, sel2) => tpd.cpy.Inlined(inlined)(inlined.call, inlined.bindings, selTyped(sel2))
          case _ => sel
        }
        val (retypedSel, selType) =
          if (sel.isEmpty) (sel, wideSelType)
          else
            val retypedSel = selTyped(sel)
            (retypedSel, retypedSel.tpe)

        /** Make an Inlined that has no bindings. */
        def flattenInlineBlock(tree: Tree): Tree = {
          def inlineBlock(call: Tree, stats: List[Tree], expr: Tree): Block =
            def inlinedTree(tree: Tree) = Inlined(call, Nil, tree).withSpan(tree.span)
            val stats1 = stats.map:
              case stat: ValDef => cpy.ValDef(stat)(rhs = inlinedTree(stat.rhs))
              case stat: DefDef => cpy.DefDef(stat)(rhs = inlinedTree(stat.rhs))
              case stat => inlinedTree(stat)
            cpy.Block(tree)(stats1, flattenInlineBlock(inlinedTree(expr)))

          tree match
            case tree @ Inlined(call, bindings, expr) if !bindings.isEmpty =>
              inlineBlock(call, bindings, expr)
            case tree @ Inlined(call, Nil, Block(stats, expr)) =>
              inlineBlock(call, stats, expr)
            case _ =>
              tree
        }

        def reduceInlineMatchExpr(sel: Tree): Tree = flattenInlineBlock(sel) match
          case Block(stats, expr) =>
            cpy.Block(sel)(stats, reduceInlineMatchExpr(expr))
          case _ =>
            reduceInlineMatch(sel, selType, cases.asInstanceOf[List[CaseDef]], this) match {
              case Some((caseBindings, rhs0)) =>
                // drop type ascriptions/casts hiding pattern-bound types (which are now aliases after reducing the match)
                // note that any actually necessary casts will be reinserted by the typing pass below
                val rhs1 = rhs0 match {
                  case Block(stats, t) if t.span.isSynthetic =>
                    t match {
                      case Typed(expr, _) =>
                        Block(stats, expr)
                      case TypeApply(sel@Select(expr, _), _) if sel.symbol.isTypeCast =>
                        Block(stats, expr)
                      case _ =>
                        rhs0
                    }
                  case _ => rhs0
                }
                val rhs2 = rhs1 match {
                  case Typed(expr, tpt) if rhs1.span.isSynthetic => inlinedConstToLiteral(expr)
                  case _ => inlinedConstToLiteral(rhs1)
                }
                val (usedBindings, rhs3) = dropUnusedDefs(caseBindings, rhs2)
                val rhs = seq(usedBindings, rhs3)
                inlining.println(i"""--- reduce:
                                    |$tree
                                    |--- to:
                                    |$rhs""")
                typedExpr(rhs, pt)
              case None =>
                def guardStr(guard: untpd.Tree) = if (guard.isEmpty) "" else i" if $guard"
                def patStr(cdef: untpd.CaseDef) = i"case ${cdef.pat}${guardStr(cdef.guard)}"
                val msg =
                  if (tree.selector.isEmpty)
                    em"""cannot reduce summonFrom with
                      | patterns :  ${tree.cases.map(patStr).mkString("\n             ")}"""
                  else
                    em"""cannot reduce inline match with
                        | scrutinee:  $sel : ${selType}
                        | patterns :  ${tree.cases.map(patStr).mkString("\n             ")}"""
                errorTree(tree, msg)
            }
        ctx.handleRecursive("reducing inline match expr", retypedSel, retypedSel):
          reduceInlineMatchExpr(retypedSel)
      }

    override def newLikeThis(nestingLevel: Int): Typer = new InlineTyper(initialErrorCount, nestingLevel)

    def isDefaultGetterOfInlinedMethod(sym: Symbol)(using Context): Boolean =
      sym.name match
        case DefaultGetterName(methName, _) =>
          methName == inlinedMethod.name && sym.owner == inlinedMethod.owner
        case _ => false

    /** True if this inline typer has already issued errors */
    override def hasInliningErrors(using Context) = ctx.reporter.errorCount > initialErrorCount

    private def inlineIfNeeded(tree: Tree, pt: Type, locked: TypeVars)(using Context): Tree = ctx.handleRecursive("inlining if needed", tree, tree):
      val meth = tree.symbol
      if meth.isAllOf(DeferredInline) then
        errorTree(tree, em"Deferred inline ${meth.showLocated} cannot be invoked")
      else if Inlines.needsInlining(tree) then inlinedConstToLiteral(Inlines.inlineCall(simplify(tree, pt, locked)))
      else tree

    override def typedUnadapted(initTree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
      super.typedUnadapted(initTree, pt, locked) match
        case member: MemberDef => member.setDefTree
        case tree => tree

    private def specializeEq(tree: Tree): Tree =
      tree match
        case Apply(sel @ Select(arg1, opName), arg2 :: Nil)
        if sel.symbol == defn.Any_== || sel.symbol == defn.Any_!= =>
          defn.ScalaValueClasses().find { cls =>
            arg1.tpe.derivesFrom(cls) && arg2.tpe.derivesFrom(cls)
          } match
            case Some(cls) =>
              val newOp = cls.requiredMethod(opName, List(cls.typeRef))
              arg1.select(newOp).withSpan(sel.span).appliedTo(arg2).withSpan(tree.span)
            case None => tree
        case _ =>
          tree

    override def healAdapt(tree: Tree, pt: Type)(using Context): Tree = (tree, pt) match
      /* Given `(x: T)` with expected type `x.type`, replace the tree with `x`. */
      case (Typed(tree1, _), pt: SingletonType) if tree1.tpe <:< pt => tree1
      /* Cast a skolem based proxy back into a skolem, but only if we need to.
       * E.g. We need to keep the skolem in tests/pos/i26885.scala but expect it widened in tests/pos/i26031.scala.
       */
      case (_, sk: SkolemType) if externalParamProxySkolem.get(tree.symbol).contains(sk) => tree.cast(sk)
      /* Same as above, but for nested types (see tests/pos/i26958.scala).
       */
      case _ if externalParamProxySkolem.nonEmpty =>
        val wtp = tree.tpe.widen
        val substed = new TypeMap:
          def apply(t: Type): Type = t match
            case t: SkolemType =>
              externalParamProxySkolem.collectFirst:
                case (sym, `t`) => sym.termRef
              .getOrElse(t)
            case _ => mapOver(t)
        .apply(wtp)
        if (substed ne wtp) && (substed <:< pt) then tree.cast(pt) else tree
      case _ => tree
  end InlineTyper

  /** Drop any side-effect-free bindings that are unused in expansion or other reachable bindings.
   *  Inline def bindings that are used only once.
   */
  private def dropUnusedDefs(bindings: List[MemberDef], tree: Tree)(using Context): (List[MemberDef], Tree) = {
    // inlining.println(i"drop unused $bindings%, % in $tree")
    val (termBindings, typeBindings) = bindings.partition(_.symbol.isTerm)
    if (typeBindings.nonEmpty) {
      val typeBindingsSet = SimpleIdentitySet(typeBindings.iterator.map(_.symbol))
      val inlineTypeBindings = new TreeTypeMap(
        typeMap = new TypeMap() {
          override def apply(tp: Type): Type = tp match {
            case tr: TypeRef if tr.prefix.eq(NoPrefix) && typeBindingsSet.contains(tr.symbol) =>
              val TypeAlias(res) = tr.info: @unchecked
              res
            case tp => mapOver(tp)
          }
        },
        treeMap = {
          case ident: Ident if ident.isType && typeBindingsSet.contains(ident.symbol) =>
            val TypeAlias(r) = ident.symbol.info: @unchecked
            TypeTree(r).withSpan(ident.span)
          case tree => tree
        }
      )
      val Block(termBindings1, tree1) = inlineTypeBindings(Block(termBindings, tree))
      dropUnusedDefs(termBindings1.asInstanceOf[List[ValOrDefDef]], tree1)
    }
    else {
      val refCount = MutableSymbolMap[Int]()
      val bindingOfSym = MutableSymbolMap[MemberDef]()

      def isInlineable(binding: MemberDef) = binding match {
        case ddef @ DefDef(_, Nil, _, _) => isElideableExpr(ddef.rhs)
        case vdef @ ValDef(_, _, _) => isElideableExpr(vdef.rhs)
        case _ => false
      }
      for (binding <- bindings if isInlineable(binding)) {
        refCount(binding.symbol) = 0
        bindingOfSym(binding.symbol) = binding
      }

      def updateRefCount(sym: Symbol, inc: Int) =
        for (x <- refCount.get(sym)) refCount(sym) = x + inc
      def updateTermRefCounts(tree: Tree) =
        tree.typeOpt.foreachPart {
          case ref: TermRef => updateRefCount(ref.symbol, 2) // can't be inlined, so make sure refCount is at least 2
          case _ =>
        }
      def countRefs(tree: Tree) =
        tree.foreachSubTree {
          case t: RefTree =>
            updateRefCount(t.symbol, 1)
            updateTermRefCounts(t)
          case t @ (_: New | _: TypeTree) =>
            updateTermRefCounts(t)
          case _ =>
        }
      countRefs(tree)
      for (binding <- bindings) countRefs(binding)

      def retain(boundSym: Symbol) = {
        refCount.get(boundSym) match {
          case Some(x) => x > 1 || x == 1 && !boundSym.is(Method)
          case none => true
        }
      } && !boundSym.is(Inline)

      val inlineBindings = new TreeMap {
        override def transform(t: Tree)(using Context) = t match {
          case t: RefTree =>
            val sym = t.symbol
            val t1 = refCount.get(sym) match {
              case Some(1) =>
                bindingOfSym(sym) match {
                  case binding: ValOrDefDef => integrate(binding.rhs, sym)
                }
              case none => t
            }
            super.transform(t1)
          case t: (Apply | TypeApply) =>
            val t1 = super.transform(t)
            if (t1 `eq` t) t else BetaReduce(t1)
          case Block(Nil, expr) =>
            super.transform(expr)
          case _ =>
            super.transform(t)
        }
      }

      val retained = bindings.filterConserve(binding => retain(binding.symbol))
      if (retained `eq` bindings)
        (bindings, tree)
      else {
        val expanded = inlineBindings.transform(tree)
        dropUnusedDefs(retained, expanded)
      }
    }
  }

  private def expandMacro(body: Tree, splicePos: SrcPos)(using Context): Tree = {
    assert(level == 0)
    val inlinedFrom = enclosingInlineds.last
    val dependencies = macroDependencies(body)(using spliceContext)
    val suspendable = ctx.compilationUnit.isSuspendable
    val printSuspensions = ctx.settings.XprintSuspension.value
    if dependencies.nonEmpty && !ctx.reporter.errorsReported then
      val hints: mutable.ListBuffer[String] | Null =
        if printSuspensions then mutable.ListBuffer.empty[String] else null
      for sym <- dependencies do
        if ctx.compilationUnit.source == sym.source then
          report.error(em"Cannot call macro $sym defined in the same source file", call.srcPos)
        else if ctx.settings.YnoSuspendedUnits.value then
          val addendum = ", suspension prevented by -Yno-suspended-units"
          report.error(em"Cannot call macro $sym defined in the same compilation run$addendum", call.srcPos)
        if suspendable && printSuspensions then
          hints.nn += i"suspension triggered by macro call to ${sym.showLocated} in ${sym.source.path}"
      if suspendable then
        if ctx.settings.YnoSuspendedUnits.value then
          return errorTree(ref(defn.Predef_undefined).withSpan(splicePos.span), em"could not expand macro, suspended units are disabled by -Yno-suspended-units", splicePos)
        else
          ctx.compilationUnit.suspend(hints.nn.toList.mkString(", ")) // this throws a SuspendException

    val evaluatedSplice =
      inContext(quoted.MacroExpansion.context(inlinedFrom)):
        Splicer.splice(body, splicePos, inlinedFrom.srcPos, MacroClassLoader.fromContext)
    val inlinedNormalizer = new TreeMap {
      override def transform(tree: tpd.Tree)(using Context): tpd.Tree = tree match {
        case tree @ Inlined(_, Nil, expr) if tree.inlinedFromOuterScope && enclosingInlineds.isEmpty => transform(expr)
        case _ => super.transform(tree)
      }
    }
    val normalizedSplice = inlinedNormalizer.transform(evaluatedSplice)
    if (normalizedSplice.isEmpty) normalizedSplice
    else normalizedSplice.withSpan(splicePos.span)
  }

  /** Return the set of symbols that are referred at level -1 by the tree and defined in the current run.
   *  This corresponds to the symbols that will need to be interpreted.
   */
  private def macroDependencies(tree: Tree)(using Context) =
    new TreeAccumulator[List[Symbol]] {
      override def apply(syms: List[Symbol], tree: tpd.Tree)(using Context): List[Symbol] =
        tree match {
          case Closure(env, meth, tpt) if meth.symbol.isAnonymousFunction =>
            this(syms, tpt :: env)
          case tree: RefTree if tree.isTerm && level == -1 && tree.symbol.isDefinedInCurrentRun && !tree.symbol.isLocal =>
            foldOver(tree.symbol :: syms, tree)
          case _: This if level == -1 && tree.symbol.isDefinedInCurrentRun =>
            tree.symbol :: syms
          case _: TypTree => syms
          case _ => foldOver(syms, tree)
        }
    }.apply(Nil, tree)
end Inliner
