package dotty.tools
package dotc
package inlines

import ast.*
import core.*
import Flags.*
import Symbols.* 
import Types.* 
import Decorators.* 
import Constants.*
import Contexts.*
import TypeOps.*
import Names.Name
import SymDenotations.SymDenotation
import config.Printers.inlining

import util.Spans.{Span, spanCoord}
import NameOps.expandedName

import dotty.tools.dotc
import dotc.transform.Specialization
import dotc.util.chaining.*
import dotc.reporting.OverrideError
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotc.typer
import typer.RefChecks.OverridingPairsChecker
import typer.ErrorReporting.err

import collection.mutable

/** Support for inlining inline traits into children types */
object TraitInlines:
  import tpd.*
  import Inlines.*

  def defsToInline(traitSym: SymDenotation)(using Context): List[Tree] =
    bodyToInline(traitSym) match
      case Block(defs, _) if traitSym.isInlineTrait => defs
      case _ => Nil

  def isInlineableFromInlineTrait(inlinedTraitSym: ClassSymbol, member: tpd.Tree)(using Context): Boolean =
    !(member.isInstanceOf[tpd.TypeDef] && inlinedTraitSym.typeParams.contains(member.symbol))
    && !member.symbol.isAllOf(Inline)

  // Inline trait ancestors in linearization order.
  private def inlineTraitAncestors(cls: TypeDef)(using Context): List[Tree] = cls match {
    case tpd.TypeDef(_, tmpl: Template) =>
      val parentTrees: Map[Symbol, Tree] = 
        tmpl.parents.map(par => symbolFromParent(par) -> par).toMap.filter(_._1.isInlineTrait)
      
      // TODO: We need to stop inlining if there is a non-inline trait or class that sits between the inline trait and the current class.
      // Because we also inline into other inline traits, it should be possible to do this by just 
      // looking at the direct parents of the class instead of also needing to look at the indirect parents (baseClasses).
      // See inline-trait-non-inline-blocks-inlining.scala
      val ancestors: List[ClassSymbol] =
        cls.tpe.baseClasses.filter(sym => sym != cls.symbol && 
          sym.isInlineTrait && 
          // We can skip anything that would be inlined into a class that lives somewhere inside an inline trait
          // because it must be on the RHS of a member definition in the inline trait and so pruned out later
          !(cls.symbol.asClass.ownersIterator.toList.tail.exists(p => p.isInlineTrait))                                                                                             
        )

      ancestors.flatMap(ancestor =>
        def baseTree =
          cls.tpe.baseType(ancestor) match
            case AppliedType(tycon, targs) =>
              Some(AppliedTypeTree(TypeTree(tycon), targs.map(TypeTree(_))))
            case tref: TypeRef =>
              Some(Ident(tref))
            case baseTpe =>
              report.error(s"unknown base type ${baseTpe.show} for ancestor ${ancestor.show} of ${cls.symbol.show}")
              None
        parentTrees.get(ancestor).orElse(baseTree.map(_.withSpan(cls.span)))
      ).flatMap { tree => 
        tree.tpe match {
          // these can only exist in cases where we don't want to inline because:
          //   1) they will be pruned out later anyway and if we inline them we will create a loop, see:
          //      tests/pos/specialized-trait-inlining-causes-implementation-required-loop-bad.scala
          //   2) they are covered by another specialized type parameter in inlining and 
          //      therefore we will specialize later when the inline function is called, see:
          //      tests/run/specialized-trait-inline-specialized-instance-with-specialization
          //   3) we already dealt with them in specializeInlineTraits
          case Specialization(spec) if spec.hasSpecializedParams && !spec.isFullySpecialized => None 
                                                                                                   
          case other => Some(tree)
        }
      }
    case _ =>
      Nil
  }

  private def updateFlagsFromInlinedParent(child: FlagSet, parent: FlagSet): FlagSet = 
    var updatedFlags = child
    // Parent needs to be initialised so child must also as initialisers have been inlined
    if (!parent.is(NoInits))
      updatedFlags &~= NoInits

    // Parent is impure; contaminates child as non-abstract methods have been inlined
    if (!parent.is(PureInterface))
      updatedFlags &~= PureInterface
    updatedFlags

  private def checkInnerClasses(tmpl: Template)(using Context) = 
    tmpl.body.foreach { 
      // If we want to add these back, some work was done on this in the original Master Thesis
      // (https://infoscience.epfl.ch/server/api/core/bitstreams/9413f583-46bc-4106-b994-0be32f20eeba/content)
      case innerClass: TypeDef if innerClass.symbol.isClass => 
        report.error("Inline traits may not define inner classes or traits.", innerClass.srcPos)
      case _ =>
    }

  def checkAndTransformInlineTrait(inlineTrait: TypeDef)(using Context): TypeDef =
    val tpd.TypeDef(_, tmpl: Template) = inlineTrait: @unchecked
    checkInnerClasses(tmpl)
    val body1 = tmpl.body.flatMap {
      case member: MemberDef =>
        List(member)
      case _ =>
        // Remove non-memberdefs, as they are normally placed into $init()
        Nil
    }
    val tmpl1 = cpy.Template(tmpl)(body = body1)
    cpy.TypeDef(inlineTrait)(rhs = tmpl1)
  end checkAndTransformInlineTrait


  private def checkInlineTraitOverrides(clsSym: ClassSymbol)(using Context) = 
    // We need to enforce `override` modifier constraints to ensure that the behaviour is the same as ordinary traits. 
    // The usual checks only apply in refChecks which is too late for us.
    def checkInlineTraitOverride(member: Symbol, other: Symbol) =
      if !member.is(Override) && !other.is(Deferred) && member.owner == clsSym then
        report.error(
          OverrideError("needs `override` modifier", 
                        other.info,
                        member,
                        other,
                        NoType,
                        NoType),
          member.srcPos
        )
      else if member.owner != clsSym && other.owner != clsSym
          && !other.owner.derivesFrom(member.owner)
          && !(member.isAnyOverride || member.hasAnnotation(defn.UncheckedOverrideAnnot)) 
          && (!other.is(Deferred) || other.isAllOf(Given | HasDefault)) 
          && !member.is(Deferred) 
          && !other.name.is(DefaultGetterName) then
        
        report.error(
          OverrideError(
            s"${clsSym} inherits conflicting members:\n  "
            + err.infoString(other, clsSym.asClass.thisType, showLocation = true) + "  and\n  "
            + err.infoString(member, clsSym.thisType, showLocation = true)
            + "\n(Note: this can be resolved by declaring an override in " + clsSym + ".)",
            other.info,
            member,
            other,
            NoType,
            NoType)
          ,
          clsSym.srcPos
        )
    OverridingPairsChecker(clsSym, clsSym.thisType).checkAll(checkInlineTraitOverride) 

  def inlineParentInlineTraits(cls: Tree)(using Context): Tree =
    cls match {
      case cls @ tpd.TypeDef(_, impl: Template) =>
        checkInlineTraitOverrides(cls.symbol.asClass)
        val clsOverriddenSyms = cls.symbol.info.decls.toList.flatMap(_.allOverriddenSymbols).toSet
        val ancestors = inlineTraitAncestors(cls)
        
        val isSimpleSpecializedAnon = 
          cls.symbol.isAnonymousClass &&
          ancestors.exists:
            tree => tree.tpe match
              case Specialization(spec) => 
                (spec.isSpecialized || spec.isFullySpecializedToTopClassesOrNothing) &&
                Specialization.isSimpleAnonymousClass(impl.parents, impl.body, spec)
              case _ => false
        
        if isSimpleSpecializedAnon then
          return cls
          
        val cycleFound = ancestors.exists { parent =>
          val parentSym = symbolFromParent(parent)
          val errorPos = 
            // Trying to inline into the tree which defines parentSym (need to catch this separately
            // as need to catch it before we inline the second time to avoid tripping an assertion) 
            if cls.symbol.ownersIterator.contains(parentSym) then
              Some(cls.srcPos)                                                                            
            else if ctx.inlineTraitState.inlineOrigins(cls.symbol).contains(parentSym) then 
              // Select the user code that caused this error 
              // so we get two errors if there are two problematic inlines and not one.
              val userPos = tpd.enclosingInlineds.last.srcPos 
              // Trying to inline into the inlined body of parentSym not in the defn tree
              Some(userPos) 
            else None // Fine
            
          errorPos.foreach(pos =>
            report.error(s"Inlining of inline traits looped. Tried to inline ${parentSym} into its own body.", pos)
          )
          
          errorPos.nonEmpty
        }

        if cycleFound then 
          return cls
        
        val newDefs = inContext(ctx.withOwner(cls.symbol)) {
          ancestors.foldLeft((List.empty[Tree], impl.body)) {
            case ((inlineDefs, childDefs), parent) =>
              val parentTraitInliner = InlineParentTrait(parent)
              // Inline body
              val overriddenSymbols = clsOverriddenSyms ++ inlineDefs.flatMap(_.symbol.allOverriddenSymbols)
              // Need to put the new defs first because we process in linearization order to make overridees correct,
              // but we want parent definitions to come first so that if child inline traits refer to values defined in 
              // a parent inline trait, these are defined. 
              val inlinedDefs1 = parentTraitInliner.expandDefs(overriddenSymbols) ::: inlineDefs 
              cls.symbol.flags = updateFlagsFromInlinedParent(cls.symbol.flags, parent.symbol.flags)
                    
              val childDefs1 = parentTraitInliner.adaptSuperCalls(childDefs)
              (parentTraitInliner.adaptSuperCalls(inlinedDefs1), childDefs1)
          }
        }

        val newbody = newDefs._1 ::: newDefs._2
        val paramAccessors = newbody.filter(_.symbol.is(ParamAccessor))
            
        for pacc <- paramAccessors
            otherstat <- newbody if !otherstat.symbol.is(ParamAccessor) && otherstat.denot.matches(pacc.denot.asSingleDenotation)
        do 
          report.error(
            s"""
              Inlining of inline trait created name conflict on ${pacc.denot.name}. 
              Constructor parameters of inline receivers may not collide with members of inline traits.
            """, 
            pacc.srcPos
          ) 
          
        val impl1 = cpy.Template(impl)(body = newbody)

        cpy.TypeDef(cls)(rhs = impl1)
      case _ =>
        cls
    }

  private class InlineParentTrait(parent: tpd.Tree)(using Context) extends Inliner(parent):
    import tpd.*
    import Inlines.*

    private val parentSym = symbolFromParent(parent)
    private val paramValues = ParamValueMap()
    private val inlinedSymbolMap: mutable.Map[Symbol, Symbol] = mutable.Map.empty

    private val child = ctx.owner
    private val childThisType = ctx.owner.thisType
    private val childThisTree = This(ctx.owner.asClass).withSpan(parent.span)

    def inlinedSelfType =
      inlinerTypeMap(parentSym.asClass.classDenot.givenSelfType)

    def expandDefs(overriddenDecls: Set[Symbol]): List[Tree] =
      paramValues.putParameterValues(parent)
      // Inline traits may not define inner classes; error elsewhere but skip now for best effort error msgs
      val stats = defsToInline(parentSym)
                         .filterNot(stat => overriddenDecls.contains(stat.symbol) && stat.symbol.is(Deferred))
                         .filterNot(stat => stat.isDef && stat.symbol.isClass) 

      val stats1 = stats.map{  // Private symbols must be entered before the RHSs are inlined
        case member: MemberDef => Left((member, inlinedSym(member.symbol, overriddenDecls)))
        case stat => Right(stat)
      }
      ctx.owner.info = ctx.owner.asClass.classInfo.integrateOpaqueMembers
      stats1.map{
        case Left((tree, inlinedSym)) => expandStat(tree, inlinedSym)
        case Right(tree) => inlinedRhs(tree)
      }
    end expandDefs

    def adaptSuperCalls(defs: List[Tree]) = 
      val ttmap = TreeTypeMap(treeMap = {
        // We go through all ancestor inline traits so eventually we will find the one with matching parentSym
        case sel@Select(Super(qual, mix), name) if sel.symbol.owner == parentSym =>
            // At that point either the method is overridden so needs mangling,
            // And we just copied and mangled it in this inlining phase.
            // If not, call directly by the original name. 
            // In both cases we are calling the method resulting from inlining, on the inline receiver class.
            val thisTree = This(ctx.owner.asClass)
            inlinedSymbolMap.get(sel.symbol) match
              case Some(renamed) => thisTree.select(renamed)
              case None => Select(thisTree, name)
        case tree => tree
      })
      defs.map(ttmap(_))

    protected class InlineTraitTypeMap extends InlinerTypeMap {
      override def apply(t: Type) = super.apply(t) match {
        case t: ThisType if t.cls == parentSym => childThisType
        case t => mapOver(t)
      }
    }

    protected class InlineTraitTreeMap extends InlinerTreeMap {
      override def apply(tree: Tree) = super.apply(tree) match {
        case tree: This if tree.symbol == parentSym =>
          Inlined(EmptyTree, Nil, childThisTree).withSpan(parent.span)
        case tree: This =>
          tree.tpe match {
            case thisTpe: ThisType if thisTpe.cls.isInlineTrait =>
              integrate(This(ctx.owner.asClass).withSpan(parent.span), thisTpe.cls)
            case _ =>
              tree
          }
        case sel@Select(Super(qual, mix), name) =>
          // We need to leave this intact so that adaptSuperCalls can redirect it later
          if sel.symbol.owner.isInlineTrait then   
            sel
          else
            report.error("Inline traits may not contain superclass references to classes or non-inline traits.", sel.srcPos)
            sel
        case sel@Select(qual, name) =>
          // Need to ensure we preserve the fact that this Select was inlined
          // potentially from a different file. Recreating it discards that info.
          // See: inline-trait-multiple-stages-generic-defs.
          inContext(ctx.withSource(tree.source)) { 
            inlinedSymbolMap.get(sel.symbol) match {
                case Some(renamed) => this(qual).select(renamed).withSpan(parent.span)
                case None => cpy.Select(sel)(this(qual), name)
            }
          }
        case ident: Ident if ident.isType =>
          // A type parameter of the inline trait written as an identifier in source (e.g. the `S`
          // in `new C[S] {}` if nested inside an inline trait) is not handled by the usual inlining machinery
          // because S is not a method type parameter. We have our own way of handling this in types
          // in the type map but need to also map the tree reference.
          // See tests/pos/specialized-trait-inlining-causes-implementation-required-loop-bad.scala.
          val mapped = inlinerTypeMap(ident.tpe)
          if mapped ne ident.tpe then TypeTree(mapped).withSpan(ident.span)
          else ident
        case tree =>
          tree
      }
    }

    override protected val inlinerTypeMap: InlinerTypeMap = InlineTraitTypeMap()
    
    override protected val inlinerTreeMap: InlinerTreeMap = InlineTraitTreeMap()

    override protected def computeThisBindings(): Unit = ()
    
    override protected def canElideThis(tpe: ThisType): Boolean = true

    override protected def inlineCtx(inlineTyper: InlineTyper)(using Context): Context =
      ctx.fresh.setTyper(inlineTyper).setNewScope

    extension (sym: Symbol)
      private def isTermParamAccessor: Boolean = !sym.isType && sym.is(ParamAccessor)

    private def expandStat(stat: tpd.Tree, inlinedSym: Symbol)(using Context): tpd.Tree = stat match
      case stat: ValDef =>
        inlinedValDef(stat, inlinedSym)
      case stat: DefDef =>
        inlinedDefDef(stat, inlinedSym)
      case stat: TypeDef =>
        inlinedTypeDef(stat, inlinedSym)

    private def inlinedSym(sym: Symbol, overriddenDecls: Set[Symbol], withoutFlags: FlagSet = EmptyFlags)(using Context): Symbol =
      assert(!sym.isClass)
      inlinedMemberSym(sym, overriddenDecls, withoutFlags)

    private def inlinedMemberSym(sym: Symbol, overriddenDecls: Set[Symbol], withoutFlags: FlagSet = EmptyFlags)(using Context): Symbol =
      var name = sym.name
      
      var flags = sym.flags | Synthetic
      if sym.isTermParamAccessor then flags &~= ParamAccessor
      
      // private override is illegal; 
      // if the inlined method was already override then we might make it private override by accident.
      val hasNewInlinedName = if sym.is(Local) || (overriddenDecls.contains(sym)) then
        name = name.expandedName(parentSym)
        flags |= (Private | Local)
        flags &~= Override          
        true 
      else
        flags |= Override
        false 
        
      val newSym = sym.copy(
        owner = ctx.owner,
        name = name,
        flags = flags &~ withoutFlags,
        info = inlinerTypeMap(sym.info),
        coord = spanCoord(parent.span)
      ).entered
      
      if hasNewInlinedName then inlinedSymbolMap.put(sym, newSym)
      
      newSym.annotations = sym.annotations
        
      ctx.inlineTraitState.registerInlineOrigin(newSym, sym)
      newSym

    private def inlinedValDef(vdef: ValDef, inlinedSym: Symbol)(using Context): ValDef =
      val rhs =
        paramValues
          .getValue(vdef.symbol.owner, vdef.symbol.name)
          .getOrElse(inlinedRhs(vdef, inlinedSym))
      
      val rhs1 = rhs.changeNonLocalOwners(inlinedSym)

      tpd.ValDef(inlinedSym.asTerm, rhs1).withSpan(parent.span)

    private def inlinedDefDef(ddef: DefDef, inlinedSym: Symbol)(using Context): DefDef =
      val rhsFun: List[List[Tree]] => Tree =
        if ddef.symbol.isSetter then
          _ => unitLiteral
        else
          paramss =>
            val oldParamSyms = ddef.paramss.flatten.map(_.symbol)
            val newParamSyms = paramss.flatten.map(_.symbol)
            val ddef1 = cpy.DefDef(ddef)(rhs = ddef.rhs.subst(oldParamSyms, newParamSyms))
            inlinedRhs(ddef1, inlinedSym)
      tpd.DefDef(inlinedSym.asTerm, rhsFun).withSpan(parent.span)

    private def inlinedTypeDef(tdef: TypeDef, inlinedSym: Symbol)(using Context): TypeDef =
      if inlinedSym.isOpaqueAlias then
        val inlinedRhsType = inlinerTypeMap(tdef.rhs.tpe)
        inlinedSym.info = inlinedSym.opaqueToBounds(TypeAlias(inlinedRhsType), tdef.rhs, List())
        inlinedSym.typeRef.recomputeDenot()
        
        ctx.typeAssigner
          .assignType(untpd.TypeDef(inlinedSym.name.asTypeName, TypeTree(inlinedRhsType)), inlinedSym)
          .withSpan(parent.span)
      else
        tpd.TypeDef(inlinedSym.asType).withSpan(parent.span)
      

    private def inlinedRhs(vddef: ValOrDefDef, inlinedSym: Symbol)(using Context): Tree =
      val rhs = vddef.rhs.changeOwner(vddef.symbol, inlinedSym)
      inlinedRhs(rhs)(using ctx.withOwner(inlinedSym))

    private def inlinedRhs(rhs: Tree)(using Context): Tree =
      if rhs.isEmpty then
        rhs
      else
        val symbolMap = mutable.Map[Symbol, Symbol]()
        // TODO: This inlines also some calls to inline defs that were made in the inline trait body, is that ok? 
        val rhs1 = Inlined(
          tpd.ref(parentSym).withSpan(parent.span), 
          Nil, 
          inlined(rhs)._2.withSpan(parent.span).cloneIn(parentSym.source)
        ).withSpan(parent.span)
        
        // In case of nested inline trait inlines, because BodyAnnotation is out of date,
        // body inlined misses nested expansion, but we have the symbols for the items that should be there
        // Remove them so that they can be inlined properly later.
        val ttmap = TreeTypeMap(treeMap = {
          case tree@TypeDef(name, tmpl: Template) if Inlines.needsInlining(tree) => 
            // Coord should correspond to original location because we will inline from there.
            val newSym = tree.symbol.copy(coord = spanCoord(tree.span))  
            newSym.info = ClassInfo(tree.symbol.owner.thisType, newSym.asClass, tree.symbol.asClass.parentTypes, Scopes.newScope)

            val newConstructorSymbol = tree.symbol.primaryConstructor.copy(owner = newSym)
            val rt = newSym.typeRef.appliedTo(newSym.typeParams.map(_.typeRef))
            def resultType(tpe: Type): Type = tpe match {
                case mt @ MethodType(paramNames) => mt.derivedLambdaType(paramNames, mt.paramInfos, rt)
                case pt : PolyType => pt.derivedLambdaType(pt.paramNames, pt.paramInfos, resultType(pt.resType))
            }
            newConstructorSymbol.info = resultType(newConstructorSymbol.info)
            newConstructorSymbol.info = PolyType.fromParams(newConstructorSymbol.owner.typeParams, newConstructorSymbol.info)

            symbolMap(tree.symbol.primaryConstructor) = newConstructorSymbol

            val childSyms = tree.symbol.info.decls
              .filter(sym => tmpl.body.exists(vddef => vddef.symbol == sym))
              .tapEach(sym => symbolMap(sym) = sym.copy(owner = newSym, coord=sym.coord))
              .map(symbolMap)

            childSyms.foreach(p => p.entered)
            newConstructorSymbol.entered

            val tmpl1 = tmpl.changeOwner(tree.symbol, newSym)

            val rhsFun: List[List[Tree]] => Tree =
              paramss =>
                val oldParamSyms = tmpl1.constr.paramss.flatten.map(_.symbol)
                val newParamSyms = paramss.flatten.map(_.symbol)
                tmpl1.constr.rhs.subst(oldParamSyms, newParamSyms)

            val ctor = tpd.DefDef(newConstructorSymbol.asTerm, rhsFun)
            symbolMap(tree.symbol) = newSym

            ctx.inlineTraitState.registerInlineOrigin(newSym, child, parentSym)

            tpd.ClassDefWithParents(newSym.asClass, ctor, tmpl1.parents, tmpl1.body)
          case tree @ Return(expr, from) 
            if ctx.owner.is(Method) && ctx.owner.overrides(from.symbol) =>
              cpy.Return(tree)(expr = expr, from = Ident(ctx.owner.termRef))
          case tree => tree
        })

        val rhs2 = ttmap(rhs1)
        TreeTypeMap(substFrom = symbolMap.keys.toList,
                    substTo = symbolMap.values.toList,
                    oldOwners = symbolMap.keys.toList,
                    newOwners = symbolMap.values.toList)(rhs2)

    private class ParamValueMap:
      private val values: mutable.Map[Symbol, Map[Name, Tree]] = mutable.Map.empty

      def putParameterValues(parent: Tree): Unit =
        def allArgs(tree: Tree, acc: Vector[List[Tree]]): List[List[Tree]] = tree match
          case Apply(fun, args) => allArgs(fun, acc :+ args)
          case TypeApply(fun, _) => allArgs(fun, acc)
          case _ => acc.toList
        def allParams(info: Type, acc: List[List[Name]]): List[List[Name]] = info match
          case mt: MethodType => allParams(mt.resultType, mt.paramNames :: acc)
          case pt: PolyType => allParams(pt.resultType, acc)
          case _ => acc
        val info =
          if parent.symbol.isClass then parent.symbol.primaryConstructor.info
          else parent.symbol.info
        val nameAndTrees = allParams(info, Nil).flatten.zip(allArgs(parent, Vector.empty).flatten).toMap
        values.put(symbolFromParent(parent), nameAndTrees)

      def getValue(parent: Symbol, param: Name): Option[Tree] =
        values.get(parent).flatMap(_.get(param))
    end ParamValueMap
  end InlineParentTrait

  object InlineTraitState:
    enum InlineContext:
      case InlineTraits, SpecializedTraits, None

  class InlineTraitState(
    // For symbols created during inlining of an inline trait, the chain of inlined symbols which produced it. 
    // The order is not important as this is used as a "seen list" for cycle checking. 
    // Persists across invocations of InlineParentTrait.
    val inlineOrigins: mutable.Map[Symbol, Set[Symbol]] = mutable.Map.empty[Symbol, Set[Symbol]].withDefaultValue(Set.empty),
    val inlineTraitsPhase: InlineTraitState.InlineContext = InlineTraitState.InlineContext.None
  ):

    def registerInlineOrigin(newSym: Symbol, owner: Symbol, parentSym: Symbol): Unit =
      inlineOrigins(newSym) = inlineOrigins(owner) + parentSym
      
    def registerInlineOrigin(newSym: Symbol, parentSym: Symbol): Unit =
      inlineOrigins(newSym) += parentSym

    def copyInPhase(phase: InlineTraitState.InlineContext) =
      InlineTraitState(inlineOrigins, phase)

  end InlineTraitState

end TraitInlines
