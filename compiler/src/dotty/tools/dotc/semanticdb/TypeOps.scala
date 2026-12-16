package dotty.tools
package dotc
package semanticdb

import core.Symbols.*
import core.Contexts.Context
import core.Types.*
import core.Annotations.Annotation
import core.Flags
import core.Names.Name
import core.StdNames.{nme, tpnme}
import ast.tpd

import collection.mutable

import dotty.tools.dotc.{semanticdb as s}
import Scala3.{FakeSymbol, SemanticSymbol, WildcardTypeSymbol, TypeParamRefSymbol, TermParamRefSymbol, RefinementSymbol}
import dotty.tools.dotc.util.chaining.*

private[semanticdb] class TypeOps(root: tpd.Tree):
  import SymbolScopeOps.*
  import Scala3.given
  private val paramRefSymtab = mutable.Map.empty[(LambdaType, Name), Symbol]
  private val refinementSymtab = mutable.Map.empty[(RefinedType, Name), Symbol]
  private var myRefinementClasses: TypeOps.RefinementClasses | Null = null

  // save generated fake symbols so we can insert them into symbols section of SemanticDB.
  // Insertion ordered: their hash codes depend on identity hash codes of names, and the
  // iteration order decides the numbering of local symbols.
  val fakeSymbols = mutable.LinkedHashSet.empty[FakeSymbol]
  given typeOps: TypeOps = this

  extension [T <: LambdaType | RefinedType](symtab: mutable.Map[(T, Name), Symbol])
    private def lookup(
      binder: T,
      name: Name,
    )(using Context): Option[Symbol] =
      symtab.get((binder, name))

  extension [T <: LambdaType | RefinedType](symtab: mutable.Map[(T, Name), Symbol])
    private def lookupOrErr(
      binder: T,
      name: Name,
      parent: Symbol,
    )(using Context): Option[Symbol] =
      // In case refinement or type param cannot be accessed from traverser and
      // no symbols are registered to the symbol table, fall back to Type.member
      symtab.lookup(binder, name) match
        case found @ Some(_) => found
        case None =>
          val member = binder.member(name).symbol
          if !member.exists then
            symbolNotFound(binder, name, parent)
            None
          else
            Some(member)

  private def symbolNotFound(binder: Type, name: Name, parent: Symbol)(using ctx: Context): Unit =
    warn(s"Ignoring ${name} of symbol ${parent}, type ${binder}")
  private def symbolNotFound(name: Name, parent: Symbol)(using ctx: Context): Unit =
    warn(s"Ignoring ${name} of symbol ${parent}")

  private def warn(msg: String)(using ctx: Context): Unit =
    report.warning(
      s"Internal error in extracting SemanticDB while compiling ${ctx.compilationUnit.source}: ${msg}"
    )

  private def registerFakeSymbol(sym: FakeSymbol)(using Context, SemanticSymbolBuilder): Unit =
    fakeSymbols.add(sym)

  /** Whether the written type of `sym`'s definition in this document may hold refinements */
  private def mayHoldRefinements(sym: Symbol)(using Context): Boolean =
    sym.exists && !sym.isClass && sym.source == root.source

  /** The refinement classes of this document */
  private def refinementClasses(using Context): TypeOps.RefinementClasses =
    if myRefinementClasses == null then myRefinementClasses = TypeOps.RefinementClasses(root)
    myRefinementClasses.nn

  /** The refinement class in the tree of `sym`'s definition, or of its original, whose tree has the type `refined`
   *  (or a `RecType` over it), once `sym`'s parameters are referred to as in that tree
   */
  private def refinementClassInTree(sym: Symbol, refined: RefinedType)(using Context): Symbol =
    if !mayHoldRefinements(sym) then NoSymbol
    else refinementClasses.classWithType(sym, refined)

  /** The refinement member `name` in the tree of `sym`'s definition, or of its original:
   *  the first one, or, if `unique`, the only one
   */
  private def refinementMemberInTree(sym: Symbol, name: Name, unique: Boolean = false)(using Context): Symbol =
    if !mayHoldRefinements(sym) then NoSymbol
    else
      val decls = refinementClasses.classesOf(sym).map(_.info.decl(name).symbol).filter(_.exists)
      if !decls.hasNext then NoSymbol
      else
        val first = decls.next()
        if unique && decls.hasNext then NoSymbol else first

  /** The refinement member `name` of a qualifier whose symbol is `qualSym` and whose widened type is `tp` */
  def refinementMember(qualSym: Symbol, tp: Type, name: Name)(using Context): Symbol =
    refinementMemberInTree(qualSym, name).orElse(abstractOrAliasMember(tp, name))

  /** The member `name` that an abstract type or alias in `tp` declares */
  private def abstractOrAliasMember(tp: Type, name: Name)(using Context): Symbol = tp match
    case tp: TypeRef => abstractOrAliasMember(tp.symbol, name)
    case tp: TypeParamRef => abstractOrAliasMember(paramRefSymtab.getOrElse((tp.binder, tp.paramName), NoSymbol), name)
    case tp: AppliedType =>
      abstractOrAliasMember(tp.tycon, name).orElse:
        val dealiased = tp.dealias
        if dealiased ne tp then abstractOrAliasMember(dealiased, name) else NoSymbol
    case tp: RefinedType => abstractOrAliasMember(tp.parent, name)
    case tp: RecType => abstractOrAliasMember(tp.parent, name)
    case tp: AndType => abstractOrAliasMember(tp.tp2, name).orElse(abstractOrAliasMember(tp.tp1, name))
    case tp: OrType => abstractOrAliasMember(tp.tp1, name)
    case tp: TypeProxy => abstractOrAliasMember(tp.underlying, name)
    case _ => NoSymbol

  private def abstractOrAliasMember(sym: Symbol, name: Name)(using Context): Symbol =
    if !sym.exists || sym.isClass then NoSymbol
    else refinementMemberInTree(sym, name).orElse:
      val rhs = sym.info.hiBound
      val info = refinedInfoOf(rhs, name)
      if !info.exists then abstractOrAliasMember(rhs, name)
      else if sym.isGlobal then // a member that another document declares under a global named type
        val flags = info match
          case _: (ExprType | MethodOrPoly) => Flags.Method
          case _ => Flags.EmptyFlags
        newSymbol(sym, name, flags, info)
      else NoSymbol

  /** The `refinedInfo` of the refinement `name` in `tp` itself, not behind an abstract type or alias */
  private def refinedInfoOf(tp: Type, name: Name)(using Context): Type = tp match
    case tp: RefinedType => if tp.refinedName == name then tp.refinedInfo else refinedInfoOf(tp.parent, name)
    case tp: RecType => refinedInfoOf(tp.parent, name)
    case tp: HKTypeLambda => refinedInfoOf(tp.resType, name)
    case tp: AndType => refinedInfoOf(tp.tp2, name).orElse(refinedInfoOf(tp.tp1, name))
    case tp: OrType => refinedInfoOf(tp.tp1, name).orElse(refinedInfoOf(tp.tp2, name))
    case _ => NoType

  private def enterParamRefs(method: Symbol)(using Context): Unit =
    def loop(tp: Type, paramss: List[List[Symbol]]): Unit = tp match
      case lam: LambdaType => paramss match
        case params :: rest =>
          for param <- params do paramRefSymtab((lam, param.name)) = param
          loop(lam.resType, rest)
        case _ =>
      case _ =>
    loop(method.info, method.paramSymss)

  extension (tpe: Type)
    private def lookupSym(name: Name)(using Context): Symbol = {
      def loop(ty: Type): Symbol = ty match
        case rt: RefinedType =>
          refinementSymtab.lookup(rt, name).getOrElse(
            loop(rt.parent)
          )
        case rec: RecType =>
          loop(rec.parent)
        case AndType(tp1, tp2) =>
          loop(tp1).orElse(loop(tp2))
        case OrType(tp1, tp2) =>
          loop(tp1).orElse(loop(tp2))
        case _ =>
          NoSymbol
      loop(tpe.dealias)
    }

    def toSemanticSig(using LinkMode, Context, SemanticSymbolBuilder)(sym: Symbol): s.Signature =
      def enterParamRef(tpe: Type): Unit =
        tpe match {
          case lam: LambdaType =>
            // Find the "actual" binder type for nested LambdaType
            // For example, `def foo(x: T)(y: T): T` and for `<y>.owner.info` would be like
            // `MethodType(...<x>, resType = MethodType(...<y>, resType = <T>))`.
            // (Let's say the outer `MethodType` "outer", and `MethodType` who is
            // `resType` of outer "inner")
            //
            // We try to find the "actual" binder of <y>: `inner`,
            // and register them to the symbol table with `(<y>, inner) -> <y>`
            // instead of `("y", outer) -> <y>`
            // We must also check for parameter shadowing such as def shadowParam(x: Int) = {val x = true}
            // We skip param symbol check if owner is not a LambdaType for proper MatchType paramRef entry in the paramRefSymtab
            // for more information: https://github.com/scala/scala3/pull/23161#discussion_r2097755983

            if (sym.is(Flags.Param) || !sym.owner.info.isInstanceOf[LambdaType]) &&  lam.paramNames.contains(sym.name) then
              paramRefSymtab((lam, sym.name)) = sym
            else
              enterParamRef(lam.resType)

          // for CaseType `case Array[t] => t` which is represented as [t] =>> MatchCase[Array[t], t]
          case m: MatchType =>
            m.cases.foreach(enterParamRef)

          // for class constructor
          // class C[T] { ... }
          case cls: ClassInfo if sym.info.isInstanceOf[LambdaType] =>
            val lam = sym.info.asInstanceOf[LambdaType]
            cls.cls.typeParams.foreach { param =>
              paramRefSymtab((lam, param.name)) = param
            }

          // type X[T] = ...
          case tb: TypeBounds =>
            enterParamRef(tb.lo)
            enterParamRef(tb.hi)

          case _ => ()
        }

      def enterRefined(tpe: Type): Unit =
        tpe match {
          case refined: RefinedType =>
            val key = (refined, sym.name)
            refinementSymtab(key) = sym

          case rec: RecType =>
            enterRefined(rec.parent)

          // Register symbol for opaque type,
          // opaque type alias will be stored into the refinement of
          // the self type of the enclosing class.
          // Key: the tuple of
          //   - self-type of enclosing class
          //   - name of the opaque type
          // Value: the symbol of the opaque type
          // See: SymDenotation.opaqueToBounds
          case cls: ClassInfo if sym.is(Flags.Opaque) =>
            cls.classSymbol.asClass.givenSelfType match
              case rt: RefinedType =>
                refinementSymtab((rt, sym.name)) = sym
              case _ => ()

          case cls: ClassInfo if (cls.cls.name == tpnme.REFINE_CLASS) =>
            enterRefined(sym.owner.owner.info)

          // type x = Person { refinement }
          case tb: TypeBounds =>
            // tb = TypeBounds(
            //   lo = RefinedType(...)
            //   hi = RefinedType(...)
            // )
            enterRefined(tb.lo)
            enterRefined(tb.hi)

          // def s(x: Int): { refinement } = ...
          case expr: ExprType =>
            enterRefined(expr.resType)
          case m: LambdaType =>
            enterRefined(m.resType)
          case AndType(t1, t2) =>
            enterRefined(t1)
            enterRefined(t2)
          case OrType(t1, t2) =>
            enterRefined(t1)
            enterRefined(t2)
          case _ => ()
        }
      if sym.exists && sym.owner.exists then
        enterParamRef(sym.owner.info)
        enterRefined(sym.owner.info)

      def loop(tpe: Type): s.Signature = tpe match {
        case _: MethodOrPoly =>
          var typeParamClause: Option[s.Scope] = None
          val paramClauses = new mutable.ListBuffer[s.Scope]
          var resType = tpe
          while ({
            resType match {
              case mt: MethodType =>
                val syms = mt.paramNames.lazyZip(mt.paramInfos).map { (name, info) =>
                  paramRefSymtab.lookup(mt, name).getOrElse {
                    TermParamRefSymbol(sym, name, info).tap(registerFakeSymbol)
                  }
                }.sscope
                paramClauses += syms
                resType = mt.resType
                true
              case pt: PolyType =>
                val syms = pt.paramNames.lazyZip(pt.paramInfos).map { (name, info) =>
                  paramRefSymtab.lookup(pt, name).getOrElse {
                    TypeParamRefSymbol(sym, name, info).tap(registerFakeSymbol)
                  }
                }.sscopeOpt
                typeParamClause = typeParamClause match
                  case Some(o) =>
                    syms match
                      case Some(n) => Some(s.Scope(o.symlinks ++ n.symlinks, o.hardlinks ++ n.hardlinks))
                      case _ => typeParamClause
                  case _ => syms
                resType = pt.resType
                true
              case _ =>
                false
            }
          }) {}

          s.MethodSignature(typeParamClause, paramClauses.toList, resType.toSemanticType(sym))

        case cls: ClassInfo =>
          val stparams = cls.cls.typeParams.sscopeOpt
          val sparents = cls.parents.map(_.toSemanticType(sym))
          val sself = cls.selfType.toSemanticType(sym)
          val decls = cls.decls.toList.sscopeOpt
          s.ClassSignature(stparams, sparents, sself, decls)

        case TypeBounds(lo, hi) =>
          // for `type X[T] = T` is equivalent to `[T] =>> T`
          def tparams(tpe: Type): (Type, List[SemanticSymbol]) = tpe match {
            case lambda: HKTypeLambda =>
              val paramSyms: List[SemanticSymbol] = lambda.paramNames.zip(lambda.paramInfos).map { (paramName, bounds) =>
                // def x[T[_]] = ???
                if paramName.isWildcard then
                  WildcardTypeSymbol(sym, bounds).tap(registerFakeSymbol)
                else
                  paramRefSymtab.lookup(lambda, paramName).getOrElse {
                    TypeParamRefSymbol(sym, paramName, bounds).tap(registerFakeSymbol)
                  }
              }
              (lambda.resType, paramSyms)
            case _ => (tpe, Nil)
          }
          val (loRes, loParams) = tparams(lo)
          val (hiRes, hiParams) = tparams(hi)
          val stparams = (loParams ++ hiParams).distinctBy(_.name).sscopeOpt
          val slo = loRes.toSemanticType(sym)
          val shi = hiRes.toSemanticType(sym)
          s.TypeSignature(stparams, slo, shi)

        case other =>
          s.ValueSignature(
            other.toSemanticType(sym)
          )
      }
      loop(tpe)

    def toSemanticType(sym: Symbol)(using LinkMode, SemanticSymbolBuilder, Context): s.Type =
      import ConstantOps.*
      def loop(tpe: Type): s.Type = tpe match {
        case t if t.isFromJavaObject =>
          loop(defn.AnyType)
        case ExprType(tpe) =>
          val stpe = loop(tpe)
          s.ByNameType(stpe)

        // sym of `TypeRef(_, sym)` may not be a Symbol but Name in some cases
        // e.g. in MatchType,
        // case x *: xs => x *: Concat[xs, Ys]
        // x and xs should have a typebounds <: Any, >: Nothing
        // but Any (and Nothing) are represented as TypeRef(<scala>, "Any" <- Name)
        case tr @ TypeRef(pre, _) if tr.symbol != NoSymbol =>
          val spre = if tpe.hasTrivialPrefix then s.Type.Empty else loop(pre)
          val ssym = tr.symbol.symbolName
          s.TypeRef(spre, ssym, Seq.empty)

        // when TypeRef refers the refinement of RefinedType e.g.
        // TypeRef for `foo.B` in `trait T[A] { val foo: { type B = A } = ???; def bar(b: foo.B) = () }` has NoSymbol
        case TypeRef(pre, name: Name) =>
          val spre = if tpe.hasTrivialPrefix then s.Type.Empty else loop(pre)
          val selected = pre match
            // another member of the same refinement, in a fake member's info
            case _: RecThis => pre.widen.dealias.lookupSym(name)
            case pre: TermRef => refinementMember(pre.symbol, pre.widen, name)
            case pre: TermParamRef =>
              refinementMember(paramRefSymtab.getOrElse((pre.binder, pre.paramName), NoSymbol), pre.widen, name)
            case _ => refinementMember(NoSymbol, pre.widen, name)
          if selected.exists then s.TypeRef(spre, selected.symbolName, Seq.empty)
          else s.Type.Empty

        case tr @ TermRef(pre, _) if tr.symbol != NoSymbol =>
          val spre = if(tpe.hasTrivialPrefix) s.Type.Empty else loop(pre)
          val ssym = tr.symbol.symbolName
          s.SingleType(spre, ssym)

        case TermRef(pre, name: Name) =>
          val spre = if tpe.hasTrivialPrefix then s.Type.Empty else loop(pre)
          val maybeSym = pre.widen.dealias match
            case rt: RefinedType =>
              refinementSymtab.lookupOrErr(rt, name, rt.typeSymbol)
            case _ => None
          maybeSym match
            case Some(sym) =>
              s.SingleType(spre, sym.symbolName)
            case None => s.Type.Empty

        case ThisType(TypeRef(_, sym: Symbol)) =>
          s.ThisType(sym.symbolName)

        case tref: TermParamRef =>
          val tsym = paramRefSymtab.lookup(tref.binder, tref.paramName) match
            case found @ Some(_) => found
            case None =>
              // The binder might be a copy of the method type whose parameters were
              // registered, e.g. for a dependent function type nested in the result
              // of a polymorphic function type. Fall back to a fake symbol in that case.
              tref.binder.paramNames.indexOf(tref.paramName) match
                case -1 =>
                  symbolNotFound(tref.binder, tref.paramName, sym)
                  None
                case idx =>
                  val info = tref.binder.paramInfos(idx)
                  Some(TermParamRefSymbol(sym, tref.paramName, info).tap(registerFakeSymbol))
          tsym match
            case Some(ref) =>
              val ssym = ref.symbolName
              s.SingleType(s.Type.Empty, ssym)
            case None =>
              s.Type.Empty

        case tref: TypeParamRef =>
          val tsym = paramRefSymtab.lookup(tref.binder, tref.paramName) match
            case found @ Some(sym) => found
            case None =>
              tref.binder.typeParams.find(param => param.paramName == tref.paramName) match
                case Some(param) =>
                  val info = param.paramInfo
                  Some(TypeParamRefSymbol(sym, tref.paramName, info).tap(registerFakeSymbol))
                case None =>
                  symbolNotFound(tref.binder, tref.paramName, sym)
                  None
          tsym match
            case Some(sym) =>
              val ssym = sym.symbolName
              s.TypeRef(s.Type.Empty, ssym, Seq.empty)
            case None =>
              s.Type.Empty

        case SuperType(thistpe, supertpe) =>
          val spre = loop(thistpe.typeSymbol.info)
          val ssym = supertpe.typeSymbol.symbolName
          s.SuperType(spre, ssym)

        // val clazzOf = classOf[...]
        case ConstantType(const) if const.tag == core.Constants.ClazzTag =>
          loop(const.typeValue)

        case ConstantType(const) =>
          s.ConstantType(const.toSemanticConst)

        case matchType: MatchType =>
          val scases = matchType.cases.map { caseType => caseType match {
            case lam: HKTypeLambda => // case Array[t] => t
              val paramSyms = lam.paramNames.flatMap { paramName =>
                val key = (lam, paramName)
                paramRefSymtab.get(key)
              }.sscope
              lam.resType match {
                case defn.MatchCase(key, body) =>
                  s.MatchType.CaseType(
                    loop(key),
                    loop(body)
                  )
                case _ => s.MatchType.CaseType() // shouldn't happen
              }
            case defn.MatchCase(key, body) =>
              val skey = loop(key)
              val sbody = loop(body)
              s.MatchType.CaseType(skey, sbody)
            case _ => s.MatchType.CaseType() // shouldn't happen
          }}
          val sscrutinee = loop(matchType.scrutinee)
          val sbound = loop(matchType.bound)
          s.MatchType(sscrutinee, scases)

        case rt @ RefinedType(parent, name, info) =>
          // `X { def x: Int; def y: Int }`
          // RefinedType(
          //   parent = RefinedType(
          //     parent = TypeRef(..., X)
          //     ...
          //   )
          //   refinedName = x
          //   refinedInfo = TypeRef(..., Int)
          // )
          type RefinedInfo = (core.Names.Name, Type)
          def flatten(tpe: Type, acc: List[RefinedInfo]): (Type, List[RefinedInfo]) = tpe match {
            case RefinedType(parent, name, info) =>
              flatten(parent, acc :+ (name, info))
            case _ =>
              (tpe, acc)
          }

          // flatten parent types to list
          // e.g. `X with Y with Z { refined }`
          // RefinedType(parent = AndType(X, AndType(Y, Z)), ...)
          // => List(X, Y, Z)
          def flattenParent(parent: Type): List[s.Type] = parent match {
            case AndType(tp1, tp2) =>
              flattenParent(tp1) ++ flattenParent(tp2)
            case _ => List(loop(parent))
          }

          val (parent, refinedInfos) = flatten(rt, List.empty)
          val stpe = s.IntersectionType(flattenParent(parent))

          val clsInfo = refinementClassInTree(sym, rt).info
          val decls: List[SemanticSymbol] = refinedInfos.map { (name, info) =>
            val decl = clsInfo.decl(name).symbol.orElse(refinementMemberInTree(sym, name, unique = true))
            if decl.exists then
              enterParamRefs(decl)
              decl
            else refinementSymtab.lookup(rt, name).getOrElse {
              RefinementSymbol(sym, name, info).tap(registerFakeSymbol)
            }
          }
          val sdecls = decls.sscopeOpt(using LinkMode.HardlinkChildren)
          s.StructuralType(stpe, sdecls)

        case rec: RecType =>
          loop(rec.parent) // should be handled as RefinedType

        // repeated params: e.g. `Int*`, which is the syntax sugar of
        // `Seq[Int] @Repeated` (or `Array[Int] @Repeated`)
        // See: Desugar.scala and TypeApplications.scala
        case AnnotatedType(AppliedType(_, targs), annot)
          if annot.matches(defn.RepeatedAnnot) && (targs.length == 1) =>
          val stpe = loop(targs(0))
          s.RepeatedType(stpe)

        case ann: AnnotatedType if ann.annot.symbol.info.isInstanceOf[ClassInfo] =>
          def flatten(tpe: Type, annots: List[Annotation]): (Type, List[Annotation]) = tpe match
            case AnnotatedType(parent, annot) if annot.symbol.info.isInstanceOf[ClassInfo] =>
              flatten(parent, annot +: annots)
            case other => (other, annots)

          val (parent, annots) = flatten(ann, List.empty)
          val sparent = loop(parent)
          val sannots = annots.map(a =>
            s.Annotation(loop(a.symbol.info.asInstanceOf[ClassInfo].selfType))
          )
          s.AnnotatedType(sannots, sparent)

        case AppliedType(tycon, args) if tycon == defn.RepeatedParamType && args.length == 1 =>
          val stpe = loop(args(0))
          s.RepeatedType(stpe)

        case app @ AppliedType(tycon, args) =>
          val targs = args.map:
            // For wildcard type C[_ <: T], it's internal type representation will be
            // `AppliedType(TypeBounds(lo = <Nothing>, hi = <T>))`.
            //
            // As scalameta for Scala2 does, we'll convert the wildcard type to
            // `ExistentialType(TypeRef(NoPrefix, C, <local0>), Scope(hardlinks = List(<local0>)))`
            // where `<local0>` has
            // display_name: "_" and,
            // signature: type_signature(..., lo = <Nothing>, hi = <T>)
            case bounds: TypeBounds =>
              val wildcardSym = WildcardTypeSymbol(sym, bounds)
              // DO NOT register the wildcard symbol to symbol section here
              // since it's not a symbol definition
              // registerFakeSymbol(wildcardSym)
              val ssym = wildcardSym.symbolName
              (Some(wildcardSym), s.TypeRef(s.Type.Empty, ssym, Seq.empty))
            case other =>
              val sarg = loop(other)
              (None, sarg)
          val wildcardSyms = targs.flatMap(_._1)
          val sargs = targs.map(_._2)

          val applied = loop(tycon) match
            case ref @ s.TypeRef(_, _, targs) =>
              // For curried applied type `F[T][U]` and tycon is also an `AppliedType`
              // Convert it to TypeRef(..., targs = List(T, U))
              ref.copy(typeArguments = targs ++ sargs)
            case _ =>
              s.Type.Empty

          if (wildcardSyms.isEmpty) applied
          else s.ExistentialType(
            applied,
            wildcardSyms.sscopeOpt(using LinkMode.HardlinkChildren)
          )

        case and: AndType =>
          def flatten(child: Type): List[Type] = child match
            case AndType(ct1, ct2) => flatten(ct1) ++ flatten(ct2)
            case other => List(other)
          val stpes = flatten(and).map(loop)
          s.IntersectionType(stpes)

        case or: OrType =>
          def flatten(child: Type): List[Type] = child match
            case OrType(ct1, ct2) => flatten(ct1) ++ flatten(ct2)
            case other => List(other)
          val stpes = flatten(or).map(loop)
          s.UnionType(stpes)

        case l: LazyRef =>
          loop(l.ref)

        case NoPrefix =>
          s.Type.Empty

        case lambda: HKTypeLambda =>
          val paramSyms: List[SemanticSymbol] = lambda.paramNames.zip(lambda.paramInfos).map { (paramName, bounds) =>
            // def x[T[_]] = ???
            if paramName.isWildcard then
              WildcardTypeSymbol(sym, bounds).tap(registerFakeSymbol)
            else
              paramRefSymtab.lookup(lambda, paramName).getOrElse {
                TypeParamRefSymbol(sym, paramName, bounds).tap(registerFakeSymbol)
              }
          }
          val parameters =
            paramSyms.sscopeOpt(using LinkMode.HardlinkChildren)
          val resType = loop(lambda.resType)
          s.LambdaType(
            parameters,
            resType
          )

        case tvar: TypeVar =>
          loop(tvar.stripped)

        case _ =>
          s.Type.Empty
      }
      loop(tpe)

    /** Return true if the prefix is like `_root_.this` */
    private def hasTrivialPrefix(using Context): Boolean =
      def checkTrivialPrefix(pre: Type, sym: Symbol)(using Context): Boolean =
        pre =:= sym.owner.thisType
      tpe match {
        case TypeRef(pre, sym: Symbol) =>
          checkTrivialPrefix(pre, sym)
        case tr @ TypeRef(pre, _) if tr.symbol != NoSymbol =>
          checkTrivialPrefix(pre, tr.symbol)
        case TermRef(pre, sym: Symbol) =>
          checkTrivialPrefix(pre, sym)
        case tr @ TermRef(pre, _) if tr.symbol != NoSymbol =>
          checkTrivialPrefix(pre, tr.symbol)
        case _ => false
      }

private[semanticdb] object TypeOps:
  /** The refinement and anonymous `Selectable` classes in each definition's tree, and each derived one's original */
  private class RefinementClasses(root: tpd.Tree)(using Context) extends tpd.TreeTraverser:
    import Scala3.given
    private val treeOf = mutable.HashMap.empty[Symbol, tpd.MemberDef]
    private val originalOf = mutable.HashMap.empty[Symbol, Symbol]
    traverse(root)

    /** The classes in the tree of `sym`'s definition, or of its original: its refinements, the last one met first,
     *  then the `Selectable` anonymous class of its right-hand side
     */
    def classesOf(sym: Symbol): Iterator[Symbol] =
      val tree = definitionOf(sym)
      val classes = refinementsOf(tree).iterator.map(refinementClassOf)
      tree match
        case tree: tpd.ValOrDefDef =>
          val anon = anonymousClass(tree.rhs)
          if anon.exists then classes ++ Iterator.single(anon) else classes
        case _ => classes

    /** The refinement class in the tree of `sym`, or of its original, whose tree has the type `refined`
     *  (or a `RecType` over it), once `sym`'s parameters are referred to as in that tree
     */
    def classWithType(sym: Symbol, refined: RefinedType): Symbol =
      val original = originalOf.getOrElse(sym, NoSymbol)
      val tree = treeOf.getOrElse(original.orElse(sym), tpd.EmptyTree)
      val refinements = refinementsOf(tree)
      if refinements.isEmpty then NoSymbol
      else
        val treeType = asTreeType(sym, original, tree, refined)
        refinements.find(refinedTypeOf(_) == treeType).map(refinementClassOf).getOrElse(NoSymbol)

    /** `tp`, a part of `sym`'s info, referring to parameters as `tree`, the definition of `sym` or `original`, does */
    private def asTreeType(sym: Symbol, original: Symbol, tree: tpd.Tree, tp: Type): Type =
      if original.exists then
        val derivedOwner = sym.owner
        val originalOwner = original.owner
        // a symbol of `sym`'s owner to the original's parameter of the same name (derived parameters, exports)
        val toOriginal = new TypeMap:
          def apply(tp: Type) = tp match
            case tp: NamedType if tp.symbol.maybeOwner eq derivedOwner =>
              val sibling = paramNamed(originalOwner, tp.name)
              if sibling.exists then sibling.namedType else mapOver(tp)
            case _ => mapOver(tp)
        toOriginal(tp)
      else tree match
        // Namer abstracts the info over these parameters
        case tpd.TypeDef(_, rhs: tpd.LambdaTypeTree) =>
          withParamSymbols(sym.info.hiBound, rhs.tparams.map(_.symbol) :: Nil, tp)
        case _ => withParamSymbols(sym.info, sym.paramSymss, tp)

    /** `tp`, with the symbol from `paramss` in place of each reference to a parameter that a lambda of `info` binds */
    private def withParamSymbols(info: Type, paramss: List[List[Symbol]], tp: Type): Type = info match
      case info: LambdaType if paramss.nonEmpty =>
        withParamSymbols(info.resType, paramss.tail, tp.substParams(info, paramss.head.map(_.namedType)))
      case _ => tp

    /** The definition of `sym`, or of its original, in this document, or `EmptyTree` */
    private def definitionOf(sym: Symbol): tpd.Tree =
      treeOf.getOrElse(originalOf.getOrElse(sym, sym), tpd.EmptyTree)

    override def traverse(tree: tpd.Tree)(using Context): Unit =
      tree match
        case tree: tpd.MemberDef =>
          val sym = tree.symbol
          if sym.exists && !sym.isClass then
            treeOf(sym) = tree
            tree match
              case tree: tpd.DefDef => enterDefDef(tree, sym)
              case tree: tpd.ValDef =>
                if sym.is(Flags.ParamAccessor) then enterOriginal(sym, globalCtor(sym.owner), sym.name)
              case tree: tpd.TypeDef => enterTypeDef(tree, sym)
              case _ =>
        case _ =>
      traverseChildren(tree)

    private def enterDefDef(tree: tpd.DefDef, sym: Symbol)(using Context): Unit =
      val original = // the method that the parameters of `sym` derive from
        if sym.is(Flags.Exported) then tpd.funPart(tree.rhs).symbol
        else if sym.is(Flags.Synthetic) then
          val owner = sym.name match
            case nme.apply => sym.owner.companionClass
            case nme.copy => sym.owner
            case _ => NoSymbol
          if owner.is(Flags.Case) then globalCtor(owner) else NoSymbol
        else NoSymbol
      if original.exists then
        for params <- tree.termParamss; param <- params do
          enterOriginal(param.symbol, original, param.name)

    private def enterTypeDef(tree: tpd.TypeDef, sym: Symbol)(using Context): Unit =
      if sym.isTypeParam && sym.owner.isClass then
        enterOriginal(sym, globalCtor(sym.owner), tree.name)

    private def enterOriginal(derived: Symbol, method: Symbol, name: Name): Unit =
      if method.exists then
        val original = paramNamed(method, name)
        if original.exists then originalOf(derived) = original

    /** The parameter of `method` named `name`, or `NoSymbol` */
    private def paramNamed(method: Symbol, name: Name): Symbol =
      method.paramSymss.iterator.flatten.find(_.name == name).getOrElse(NoSymbol)

    private def globalCtor(cls: Symbol)(using Context): Symbol =
      val ctor = cls.primaryConstructor
      if ctor.isGlobal then ctor else NoSymbol

    /** The refinements with a class in the written type of the definition `tree` */
    private def refinementsOf(tree: tpd.Tree): List[tpd.RefinedTypeTree] = tree match
      case tree: tpd.ValOrDefDef => refinementsIn(tree.tpt, Nil)
      case tree: tpd.TypeDef => refinementsIn(tree.rhs, Nil)
      case _ => Nil

    private def refinementsIn(tree: tpd.Tree, acc: List[tpd.RefinedTypeTree]): List[tpd.RefinedTypeTree] = tree match
      case tree: tpd.RefinedTypeTree =>
        refinementsIn(tree.tpt, if refinementClassOf(tree).exists then tree :: acc else acc)
      case tree: tpd.AppliedTypeTree => tree.args.foldLeft(acc)((acc, arg) => refinementsIn(arg, acc))
      case tree: tpd.LambdaTypeTree => refinementsIn(tree.body, acc)
      case tree: tpd.TypeBoundsTree => refinementsIn(tree.hi, refinementsIn(tree.lo, acc))
      case tree: tpd.Annotated => refinementsIn(tree.arg, acc)
      case tree: tpd.ByNameTypeTree => refinementsIn(tree.result, acc)
      case _ => acc

    /** The class of the refinement `tree`, or `NoSymbol` if it declares no member or has no type */
    private def refinementClassOf(tree: tpd.RefinedTypeTree): Symbol = tree.refinements match
      case member :: _ => member.symbol.maybeOwner
      case Nil => NoSymbol

    /** The type of the refinement `tree`, or the parent of its `RecType`, which `toSemanticType` converts instead */
    private def refinedTypeOf(tree: tpd.RefinedTypeTree): Type = tree.typeOpt match
      case tpe: RecType => tpe.parent
      case tpe => tpe

    /** The `Selectable` anonymous class that `rhs` instantiates, if any */
    private def anonymousClass(rhs: tpd.Tree)(using Context): Symbol = rhs match
      case rhs: tpd.Block => anonymousClass(rhs.expr)
      case rhs: tpd.Typed => anonymousClass(rhs.expr)
      case tpd.TypeApply(tpd.Select(expr, _), _) if rhs.symbol == defn.Any_typeCast => anonymousClass(expr)
      case rhs: tpd.Apply =>
        val ctor = rhs.symbol
        if !ctor.isConstructor then NoSymbol
        else
          val cls = ctor.owner
          if cls.isAnonymousClass && cls.derivesFrom(defn.SelectableClass) then cls else NoSymbol
      case _ => NoSymbol
  end RefinementClasses

private[semanticdb] object SymbolScopeOps:
  extension (syms: List[SemanticSymbol])
    def sscope(using linkMode: LinkMode)(using SemanticSymbolBuilder, TypeOps, Context): s.Scope =
      linkMode match
        case LinkMode.SymlinkChildren =>
          s.Scope(symlinks = syms.map(_.symbolName))
        case LinkMode.HardlinkChildren =>
          s.Scope(hardlinks = syms.map(_.symbolInfo(Set.empty)))

    def sscopeOpt(using LinkMode, SemanticSymbolBuilder, TypeOps, Context): Option[s.Scope] =
      if syms.nonEmpty then Some(syms.sscope) else None
