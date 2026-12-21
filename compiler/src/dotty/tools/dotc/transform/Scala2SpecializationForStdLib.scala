package dotty.tools.dotc.transform

import dotty.tools.dotc.ast.{TreeTypeMap, untpd}
import dotty.tools.dotc.ast.tpd.*
import dotty.tools.dotc.config.Feature
import dotty.tools.dotc.core.Constants.Constant
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Decorators.{toTermName, toTypeName}
import dotty.tools.dotc.core.DenotTransformers.InfoTransformer
import dotty.tools.dotc.core.Flags.*
import dotty.tools.dotc.core.Names.*
import dotty.tools.dotc.core.NameOps.setterName
import dotty.tools.dotc.core.Phases.*
import dotty.tools.dotc.core.Scopes.*
import dotty.tools.dotc.core.StdNames.{nme, tpnme}
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.core.SymDenotations.*
import dotty.tools.dotc.core.Types.*
import dotty.tools.dotc.transform.MegaPhase.MiniPhase

import scala.collection
import scala.collection.immutable
import scala.collection.mutable

/**
 * Implements just enough Scala2-style specialization for the standard library and only the standard library.
 *
 * THIS IS NOT TO BE USED ELSEWHERE. DO NOT TRY TO USE IT FOR YOUR OWN CODE. DO NOT ASK FOR IT TO BE SUPPORTED.
 */
object Scala2SpecializationForStdLib:
  /* The stdlib only has specialized types remaining, i.e., there are no `def`s with `@specialized` type params.
   * Per chapter 4 in Iulian Dragos's thesis (available at https://doi.org/10.5075/epfl-thesis-4820), type specialization means:
   * 1. Generate specialized versions of all methods whose signature contain a specialized type or an array of a specialized type.
   *    In the base class/trait, these delegate to the unspecialized method by boxing arguments and unboxing return values as needed.
   * 2. Generate a `def specInstance$: Boolean` method that returns `false` in the base class/trait.
   * 3. Wrap the primary constructor in `if !specInstance$ then ...`
   *    (This must come after the Constructors phase, which creates primary constructors)
   * 4. Generate specialized subclasses:
   *    a. handle 'final' classes:
   *      i. the original class must be 'final' when pickled if it was declared as such
   *      ii. the original class must not be 'final' when emitted
   *    b. subclass methods work in the opposite way:
   *      i. the unspecialized versions delegates via boxing/unboxing to their specialized form
   *         (this must be done after the Getters phase, otherwise we cannot delegate `val`s)
   *      ii. the specialized form is the original body but specialized
   *    c. subclass `specInstance$` methods return `true`
   *    d. subclass constructors are a specialized form of the super one (it calls the super one, which will have no effect due to the `specInstance$` check)
   * 5. Ensure that every creation of a class with specializations for which the type arguments match a specialization
   *    is replaced with a creation of the specialized form (e.g., for `C[@specialized(Int) T, U]`, `C[Int, String]` is replaced, but `C[String, Int]` isn't)
   * 6. Ensure that every method call on a class with specializations for which the type arguments of the class match a specialization
   *    are replaced with a call to the specialized method (e.g., for `def foo(n: T): Unit` on `C[@specialized(Int) T]`, any call to `foo` for which `T = Int` is replaced).
   *    (These last two must come after the typer, since we may have methods like `def x: T` that would be overloaded only on the return type,
   *     which isn't permitted, so we can't simply use `@targetName`)
   *
   * Because this is only for the standard library, steps 3, 5, and 6 are not needed.
   * The compiler already has SpecializeFunctions and SpecializeTuples for programs that use the stdlib.
   */

  // TODO: Get rid of this once #27515 is in -- it's caused by CC doing rechecking very late
  def ignoreTypeBoundsError()(using Context): Boolean =
    Feature.shouldBehaveAsScala2 && ctx.owner.name.endsWith(ourNames.specializationSuffix)

  /** Whether the given symbol represents a specialized type or member. */
  def isSpecializedSymbol(sym: Symbol)(using Context): Boolean =
    sym.name.endsWith(ourNames.specializationSuffix)

  /** Whether the field with the given symbol should be public at the JVM level for binary compatibility with Scala 2. */
  def fieldShouldBePublic(sym: Symbol)(using Context): Boolean =
    // - Non-specialized fields of classes that have specialized equivalents in specialized subtypes are public at the JVM level
    // - Specialized fields of specialized subtypes are public at the JVM level
    Feature.shouldBehaveAsScala2 && {
      val owner = sym.owner
      if owner.name.endsWith(ourNames.specializationSuffix) then
        sym.targetName.endsWith(ourNames.specializationSuffix)
      else
        def check(tp: Type): Boolean =
          tp.decls.exists(d => d.name.startsWith(sym.name.toString + ourNames.specializationPrefix)) || tp.parents.exists(check)
        check(owner.info)
    }

  // Avoid polluting nme.*
  private object ourNames:
    val Function1: TypeName = "Function1".toTypeName
    val annotation: TermName = "annotation".toTermName
    val unspecialized: TypeName = "unspecialized".toTypeName
    val specialized: TypeName = "specialized".toTypeName
    val specializable: TermName = "Specializable".toTermName
    val specInstance: TermName = "specInstance$".toTermName
    val specializationPrefix = "$mc"
    val specializationSuffix = "$sp"

  /** Name + specialized types -> specialized name */
  private def specializedName[T <: Name](name: T, specialization: Specialization, memberType: Type | Null)(using Context): name.ThisName =
    // Match what Scala 2 does: filter type parameters to those used and sort them by name, regardless of the order in which they're declared
    val usedSpec = memberType match
      case null | NoType => specialization
      // for specializing constructors, the constructor itself has type parameters, so we match on names
      case tpr: TypeParamRef => specialization.filter((t, _) => t.existsPart {
        case n: NamedType => n.name == tpr.paramName
        case _ => false
      })
      // (which can include arrays...)
      case AppliedType(tycon, List(tpr: TypeParamRef)) if tycon =:= defn.ArrayType => specialization.filter((t, _) => t.existsPart {
        case n: NamedType => n.name == tpr.paramName
        case _ => false
      })
      case tpe => specialization.filter((t, _) => tpe.existsPart(_ =:= t))
    val sortedSpec = usedSpec.toList.sortBy(_._1.asInstanceOf[NamedType].name.toString)
    val specString = sortedSpec.map(e => ctx.definitions.typeTag(e._2)).mkString("")
    assert(specString.nonEmpty, s"Unknown spec for $name: $specialization (with memberType $memberType)")
    // We have to go through String because ++ on DerivedName appends before deriving (i.e., `original$appended$derived`)
    name.likeSpaced((name.toString + ourNames.specializationPrefix + specString + ourNames.specializationSuffix).toTermName)

  private type Specialization = immutable.Map[Type, NamedType]
  private val emptySpecialization: Specialization = immutable.Map.empty
  private type ParameterSpecializations = immutable.Map[Type, List[NamedType]]

  private final class Specializer(specialization: Specialization, specializationsByType: collection.Map[Symbol, ParameterSpecializations],
                                  superTypeSymbol: Symbol, subTypeSymbol: Symbol = NoSymbol,
                                  unspecializedSymbols: List[Symbol] = Nil, specializedSymbols: List[Symbol] = Nil) {
    def specialize(tree: Tree)(using Context): Tree =
      specializeCore(tree).asInstanceOf[Tree]

    def specialize(tp: Type, topLevelPolyType: Boolean = false, scopeForTypeMembers: Option[MutableScope] = None, onlyArrays: Boolean = false)(using Context): Type =
      specializeCore(tp, topLevelPolyType, scopeForTypeMembers, onlyArrays).asInstanceOf[Type]

    def withExtraMemberSubst(unspecialized: Symbol, specialized: Symbol): Specializer =
      Specializer(specialization, specializationsByType, superTypeSymbol, subTypeSymbol, unspecialized :: unspecializedSymbols, specialized :: specializedSymbols)

    def needsSpecializing(sym: Symbol)(using Context): Boolean =
      // Same special cases as `getSpecializations`
      if sym.name == tpnme.PartialFunction then return false
      if sym.name == ourNames.Function1 then return true
      // Unlike final classes which can be specialized, final members cannot.
      // Also we don't need any specialized `var`s for the stdlib so let's not do vars/setters
      // (which cause problems later due to specialization name mangling making them not look like setters).
      // Type params also never need specializing by themselves, but could cause cyclic errors if we end up looking at their annotations,
      // because we look at their owner, and their owner could be something that needs specialization.
      val optOut = sym.isOneOf(Final | Mutable | TypeParam) || sym.isSetter || sym.annotations.iterator.exists { a => a.tree match
        case Apply(Select(New(Select(Ident(ourNames.annotation), ourNames.unspecialized)), nme.CONSTRUCTOR), Nil) => true
        case _ => false
      }
      // to check if a member needs specializing, we check if its type under specialization would change
      // except that only arrays are specialized as applied types, e.g., `def x: Iterable[T]` is not specialized for a specialized `T`
      // (whereas `def x: Array[T]` and `def x: T` are)
      !optOut && changesUnderSpecialization(sym)

    private def changesUnderSpecialization(sym: Symbol)(using Context): Boolean =
      val tp = sym.info
      val specTp = specialize(tp, onlyArrays = true)
      !(tp =:= specTp)

    private def specializeCore(item: Tree | Type, topLevelPolyType: Boolean = false, scopeForTypeMembers: Option[MutableScope] = None, onlyArrays: Boolean = false)(using Context): Tree | Type =
      val paramRefsSpecialization = mutable.Map.empty[TypeParamRef, Type]
      val paramRefsReplacement = mutable.Map.empty[TypeParamRef, Type]
      val typeMap = new TypeMap:
        override def apply(tp: Type): Type =
          tp match
            // Basic case: specialized type
            case tr: TypeRef =>
              // We can't actually use the map as a map since, e.g., `scala.Tuple1.T1` might also be `<root>.scala.Tuple1.T1`
              specialization.find((k, _) => k =:= tr) match
                case Some(spec) => spec._2
                case None =>
                  scopeForTypeMembers match
                    case Some(decls) if tr.prefix =:= superTypeSymbol.thisType =>
                      val sym = tr.symbol.copy(
                        owner = subTypeSymbol,
                        flags = tr.symbol.flags | Synthetic
                      )
                      decls.enter(sym)
                      sym.typeRef
                    case _ => mapOver(tp)
            // Specialized type parameter if we are specializing a top-level polytype
            case tpr: TypeParamRef =>
              paramRefsSpecialization.get(tpr).orElse(paramRefsReplacement.get(tpr)).getOrElse(mapOver(tpr))
            // Method type, whose parameter names must be mangled for specialization if their types are specialized
            case meth: MethodType =>
              val resultParamTypes = meth.paramInfos.map(apply)
              val resultParamNames = meth.paramNames.zip(meth.paramInfos).zip(resultParamTypes).map { case ((n, i), specializedI) =>
                if i =:= specializedI then n else specializedName(n, specialization, i)
              }
              meth.companion(resultParamNames, resultParamTypes, apply(meth.resType))
            // Applied type, which may be...
            case AppliedType(tycon: NamedType, args) =>
              if tycon == superTypeSymbol.typeRef then
                // ... the type being specialized, or...
                val (specializedArgs, unspecializedArgs) = args.partition {
                  case tpr: TypeParamRef => paramRefsSpecialization.contains(tpr)
                  case _ => false
                }
                if paramRefsSpecialization.nonEmpty && specializedArgs.size == paramRefsSpecialization.size then
                  val specialized = tycon.typeSymbol.owner.info.decls.lookup(specializedName(tycon.name, specialization, null)).typeRef
                  specialized.appliedTo(unspecializedArgs.map(apply))
                else mapOver(tp)
              else
                specializationsByType.get(tycon.typeSymbol) match
                  case Some(specsByParam) =>
                    // ...another type that may have the same specialization.
                    val specializedArgs = tycon.typeParamSymbols.zip(args).flatMap((tp, ta) => specialization.get(ta).map(sa => (tp, sa)))
                    if specializedArgs.isEmpty then
                      mapOver(tp)
                    else
                      // (but, e.g., `C[T]` may be specialized for `Int, Double` but extend `B[T]` that is only specialized for `Int`!)
                      val tyconHasSpecialization = specializedArgs.forall((tp, sa) => specsByParam(tp.typeRef).contains(sa))
                      if tyconHasSpecialization then
                        val unspecializedArgs = args.filterNot(specialization.contains)
                        val specialized = tycon.typeSymbol.owner.info.decls.lookup(specializedName(tycon.name, specialization, null)).typeRef
                        specialized.appliedTo(unspecializedArgs.map(apply))
                      else mapOver(tp)
                  case None =>
                    if !onlyArrays || tycon =:= defn.ArrayType then mapOver(tp)
                    else tp
            case _ =>
              mapOver(tp)

      def replaceSelectionOnThis(qual: Name)(using Context): Option[Tree] =
        val onSup = superTypeSymbol.info.member(qual)
        val onSub =
          if needsSpecializing(onSup.symbol) then
            val specQual = specializedName(qual, specialization, onSup.info)
            if onSup.symbol.is(Method)
            then subTypeSymbol.info.memberBasedOnFlags(specQual, required = Method).symbol
            else subTypeSymbol.info.memberBasedOnFlags(specQual, excluded = Method).symbol
          else NoSymbol
        if onSub.exists then
          Some(ref(onSub))
        else if onSup.exists then
          Some(Super(This(subTypeSymbol.asClass), tpnme.EMPTY).select(qual))
        else
          None

      val map = new TreeTypeMap(
        typeMap = typeMap,
        treeMap = {
          case tree@Select(This(Ident(n)), qual) if n == superTypeSymbol.name || n.isEmpty => replaceSelectionOnThis(qual).getOrElse(tree)
          case tree@Ident(qual) => replaceSelectionOnThis(qual).getOrElse(tree)
          case tree => tree
        },
        oldOwners = unspecializedSymbols,
        newOwners = specializedSymbols,
        substFrom = unspecializedSymbols,
        substTo = specializedSymbols
      )
      item match
        case poly: PolyType if topLevelPolyType =>
          def matchesByName(tp: Type, name: TypeName): Boolean = tp match
            case nt: NamedType => nt.name == name
            case _ => false

          val retainedIndices = poly.paramRefs.zipWithIndex.flatMap((pr, idx) =>
            specialization.find((k, _) => matchesByName(k, pr.paramName)) match
              case Some((k, v)) =>
                paramRefsSpecialization(pr) = v
                None
              case None =>
                Some(idx)
          )
          if retainedIndices.isEmpty then
            map.mapType(poly.resType)
          else
            PolyType(retainedIndices.map(poly.paramNames(_)))(
              p =>
                for (oldTpr, newTpr) <- retainedIndices.map(poly.paramRefs(_)).zip(p.paramRefs) do
                  paramRefsReplacement(oldTpr) = newTpr
                retainedIndices.map(poly.paramInfos(_)).map(pi => TypeBounds(map.mapType(pi.lo), map.mapType(pi.hi))),
              _ => map.mapType(poly.resType)
            )
        case tp: Type => map.mapType(tp)
        case t: Tree => map.apply(t)
  }

  /** Generates specialized subclasses (everything except what the phase below does) */
  final class PostPickler extends MiniPhase with InfoTransformer:
    private val _specializationsByType: mutable.Map[Symbol, ParameterSpecializations] = mutable.Map.empty
    /** Type symbol -> [type parameter -> specializations]. Only contains types that have specializations, i.e., value lengths != 0 */
    def specializationsByType: collection.Map[Symbol, ParameterSpecializations] = _specializationsByType

    override def phaseName: String =
      "scala2SpecializationForStdLib.PostPickler"

    override def changesMembers: Boolean = true

    override def changesParents: Boolean = true

    override protected def infoMayChange(sym: Symbol)(using Context): Boolean =
      sym.isClass && sym.is(Scala2x) && !sym.name.endsWith(ourNames.specializationSuffix)

    override def transformInfo(tp: Type, sym: Symbol)(using Context): Type = tp match
      case ci: ClassInfo if sym.is(Scala2x) =>
        var result = ci
        // First, add the needed symbols:
        for spec <- getSpecializations(sym) do
          // (1) for subtypes; and
          createSpecializedTypeSymbolIfNeeded(sym, spec)
          // (2) for the supertype members.
          val specializer = new Specializer(spec, specializationsByType, sym)
          val newDecls = result.decls.cloneScope
          sym.info.decls.filter(specializer.needsSpecializing).foreach(d => createSpecializedSymbolForSuperType(d, spec, scope = newDecls))
          result = result.derivedClassInfo(decls = newDecls)
        // Second, update parents if needed
        specializedBaseClasses(tp) match
          case Nil => ()
          // Replace the parent class if there is a more specialized one
          case hd :: tl if !hd.typeSymbol.is(Trait) => result = result.derivedClassInfo(declaredParents = hd :: result.parents.tail ++ tl)
          case traits => result = result.derivedClassInfo(declaredParents = result.parents ++ traits)
        result
      case _ =>
        tp

    override def transformTypeDef(td: TypeDef)(using Context): Tree = td.rhs match
      case t: Template if Feature.shouldBehaveAsScala2 =>
        val superTypeSymbol = td.symbol
        val specializations = getSpecializations(superTypeSymbol)
        // The current type may also have specialized parents
        val newSuperTypeParents = specializedBaseClasses(superTypeSymbol.info) match {
          case Nil => t.parents
          case hd :: tl if !hd.typeSymbol.is(Trait) =>
            // Replace the parent class if there is a more specialized one
            val originalNewCls = t.parents.head.asInstanceOf[Apply]
            val hdCtor = hd match {
              case AppliedType(hdTycon, hdArgs) => New(hdTycon).select(nme.CONSTRUCTOR).appliedToTypes(hdArgs)
              case _ => New(hd).select(nme.CONSTRUCTOR)
            }
            hdCtor.appliedToArgs(originalNewCls.args) :: t.parents.tail ++ tl.map(TypeTree(_))
          case traits => t.parents ++ traits.map(TypeTree(_))
        }
        // Collect the members that need a specialized version, which will exist in both the supertype and the specialized subtypes, but with different bodies.
        val membersNeedingSpecialization =
          if specializations.isEmpty then Nil
          else
            val testSpecializer = Specializer(specializations.head, specializationsByType, superTypeSymbol)
            t.body.collect { case m: ValOrDefDef if testSpecializer.needsSpecializing(m.symbol) => m }
        // Use the specialization maps to create the specialized members in the supertype.
        val superTypeSpecializedNames = mutable.Set.empty[Name]
        val superTypeSpecializedMethods = membersNeedingSpecialization.flatMap(m => specializations.flatMap(sp => specializedForSuperType(m.symbol, sp, superTypeSpecializedNames)))
        // We also need to make private nonspecialized vals protected,
        // so that specialized bodies in subtypes can use them.
        // e.g., in `class C[@specialized(Int) T](arr: Array[T]) { var pos = 0; def get = arr(pos) }`,
        // `get` will be specialized as it returns `T` , but `pos` won't, yet `get$mcI$sp`'s body is `this.arr$mcI$sp(super.pos)`.
        // We must also create the setter now, so `Getters` doesn't run into trouble trying to create it later.
        val extraMembers =
          if specializations.isEmpty then Nil
          else t.body.flatMap {
            case vd: ValDef if !membersNeedingSpecialization.contains(vd) =>
              val vdSym = vd.symbol.asTerm
              if vdSym.is(Private) then
                vdSym.resetFlag(Private)
                vdSym.setFlag(Protected)
                val newSetter = vdSym.copy(
                  name = vdSym.name.setterName,
                  flags = (vdSym.flags | Method | Accessor) &~ Mutable,
                  info = MethodType(vdSym.info.widenExpr :: Nil, defn.UnitType)
                ).enteredAfter(this)
                Some(DefDef(newSetter.asTerm, unitLiteral))
              else
                None
            case _ => None
          }
        // Finally, superclasses (not traits) have a specInstance$ that returns false
        val superTypeSpecInstance =
          if specializations.isEmpty || superTypeSymbol.is(Trait) then Nil
          else
            val superTypeSpecInstanceSymbol = newSymbol(
              superTypeSymbol,
              ourNames.specInstance, Method | Synthetic,
              MethodType(Nil, defn.BooleanType)
            ).enteredAfter(this)
            List(DefDef(superTypeSpecInstanceSymbol, _ => Literal(Constant(false))))
        val specializedSuperType = cpy.TypeDef(td)(rhs = cpy.Template(t)(
          parents = newSuperTypeParents,
          body = t.body ++ superTypeSpecializedMethods ++ extraMembers ++ superTypeSpecInstance
        ))
        // Then use the specialization maps to create specialized subtypes,
        val superTypeConstrSymbol = t.constr.symbol
        val specializedSubTypes = specializations.map(spec =>
          val subTypeSymbol = findSpecializedTypeSymbol(superTypeSymbol, spec)
          // Create members with the opposite forwarding direction as the supertype,
          val members =
            // with the caveat that `trait`s get no new bodies (presumably because Scala 2 originally targeted JDKs < 8 without default interface methods?)
            if td.symbol.is(Trait) then Nil
            else
              // Transform the vals first so they can be used when specializing the def bodies
              // (we must keep them in the same order so we can easily pick the constructor parameters later)
              val subTypeVals = t.body.collect {
                case vd: ValDef if membersNeedingSpecialization.contains(vd) => (vd, specializedForSubType(vd, spec, superTypeSymbol, subTypeSymbol))
                case vd: ValDef if vd.symbol.is(ParamAccessor) => (vd, accessorForSubType(vd, subTypeSymbol))
              }
              val specializedMemberDefs = membersNeedingSpecialization.flatMap {
                case dd: DefDef => specializedForSubType(dd, spec, subTypeVals.map(_._1), subTypeVals.map(_._2), superTypeSymbol, subTypeSymbol)
                case _ => Nil
              }
              // Subclasses have getters for the unspecialized vals that forward to the specialized ones
              val unspecializedMemberDefs = membersNeedingSpecialization.flatMap {
                case vd: ValDef if !vd.symbol.is(Private) => Some(unspecializedForSubType(vd, spec, superTypeSymbol, subTypeSymbol))
                case _ => None
              }
              // Subclasses have a specInstance$ that returns true
              val subTypeSpecInstanceSymbol = newSymbol(
                subTypeSymbol,
                ourNames.specInstance,
                Method | Override | Synthetic,
                MethodType(Nil, defn.BooleanType),
              ).enteredAfter(this)
              val subTypeSpecInstance = DefDef(subTypeSpecInstanceSymbol, _ => Literal(Constant(true)))
              subTypeVals.map(_._2) ++ specializedMemberDefs ++ unspecializedMemberDefs :+ subTypeSpecInstance
          val specializer = Specializer(spec, specializationsByType, superTypeSymbol, subTypeSymbol)
          val constrInfo = specializer.specialize(superTypeConstrSymbol.info, topLevelPolyType = true)
          val constrSymbol = superTypeConstrSymbol.copy(
            owner = subTypeSymbol,
            flags = superTypeConstrSymbol.flags | Synthetic,
            info = constrInfo
          ).enteredAfter(this)
          val parentArgs = members.map(_.symbol).filter(_.is(ParamAccessor)).map(ref)
          val constrDef = DefDef(constrSymbol.asTerm)
          ClassDef(subTypeSymbol.asClass, constrDef, members, parentArgs)
        )
        if specializedSubTypes.isEmpty then specializedSuperType
        else Thicket(specializedSuperType :: specializedSubTypes)
      case _ =>
        td

    private def getSpecializationsByType(sym: Symbol)(using Context): ParameterSpecializations =
      _specializationsByType.get(sym) match
        case Some(specs) => specs
        case None =>
          val result =
            // Hardcode these two because otherwise there is a cyclic dependency:
            // `Seq` is a `PartialFunction` which is a `Function1`, but `Function1` has `@specialized`
            // whose constructor takes a `Seq`!
            if sym.name == tpnme.PartialFunction then
              Map.empty
            else if sym.name == ourNames.Function1 then
              Map(
                (sym.typeParams.head.typeRef: Type) -> (defn.Function1SpecializedParamTypes: List[NamedType]),
                (sym.typeParams.last.typeRef: Type) -> (defn.Function1SpecializedReturnTypes: List[NamedType])
              )
            else
              sym.typeParams.flatMap(tp =>
                val types = tp.annotations.flatMap { a =>
                  if a.isEvaluating then Nil
                  else a.tree match
                    case Apply(Select(New(Ident(ourNames.specialized)), nme.CONSTRUCTOR), args) => specializationsForTypeParameter(args)
                    case _ => Nil
                }
                if types.isEmpty then None
                else Some((tp.typeRef: Type, types))
              ).toMap
          if result.nonEmpty then
            _specializationsByType(sym) = result
          result

    private def getSpecializations(sym: Symbol)(using Context): List[Specialization] =
      // Find which types the type params are specialized for.
      val specializedTypeParams = getSpecializationsByType(sym)
      // Then, transform that information to one [type param => specialized type] map per specialization
      // (e.g., [@specialized(Int, Double) X, @specialized(Short) Y, Z] => [[X => Int, Y => Short], [X => Double, Y => Short]]
      specializedTypeParams.foldLeft(List(emptySpecialization)) {
        case (acc, (tp, types)) =>
          for
            typ <- types
            rest <- acc
          yield rest + (tp -> typ)
      }.filter(_.nonEmpty)

    private def findSpecializedTypeSymbol(sym: Symbol, specialization: Specialization)(using Context): Symbol =
      val subTypeName = specializedName(sym.name, specialization, null)
      sym.owner.info.decl(subTypeName).symbol

    private def createSpecializedTypeSymbolIfNeeded(sym: Symbol, specialization: Specialization)(using Context): Symbol =
      val existing = findSpecializedTypeSymbol(sym, specialization)
      if existing.exists then
        return existing
      val subTypeName = specializedName(sym.name, specialization, null)
      // case-to-case inheritance is prohibited so never create a case class
      val subTypeFlags = ((sym.flags &~ CaseClass) &~ Touched) | Synthetic
      val subTypeCompleter = new LazyType {
        def complete(denot: SymDenotation)(using Context): Unit = {
          val cls = denot.asClass.classSymbol
          val decls = newScope(sym.owner.nestingLevel + 1)
          val specializer = Specializer(specialization, specializationsByType, sym, cls)
          val directParent = sym.typeRef.appliedTo(sym.typeParams.map(tp => specializer.specialize(tp.typeRef, scopeForTypeMembers = Some(decls))))
          val indirectParents = specializedBaseClasses(directParent)
          // for traits, Object must be their first supertype;
          // for classes, the supertype we're specializing must be first so that constructor arguments are forwarded properly,
          // and we don't want to inherit from their own class supertype
          val parents =
            if sym.is(Trait)
            then defn.ObjectType :: directParent :: indirectParents
            else directParent :: indirectParents
          denot.info = ClassInfo(sym.owner.thisType, cls, parents, decls)
        }
      }
      sym.copy(
        name = subTypeName.asInstanceOf[sym.ThisName],
        // specialized traits never have an $init$
        flags = if sym.is(Trait) then subTypeFlags | NoInitsTrait else subTypeFlags,
        info = subTypeCompleter
      ).enteredAfter(this)

    private def specializedFlags(sym: Symbol, specializedName: Name)(using Context): FlagSet =
      val flags = (sym.flags &~ Deferred) | Synthetic
      val parents = sym.owner.asClass.parentSyms
      val overridesParent = atPhase(this.next) { parents.exists(_.info.member(specializedName).exists) }
      if overridesParent then flags | Override else flags

    private def specializedBaseClasses(tp: Type)(using Context): List[Type] =
      tp.parents.flatMap {
        case app@AppliedType(tycon: NamedType, args) =>
          val specializations = getSpecializationsByType(app.typeSymbol)
          if specializations.isEmpty then
            specializedBaseClasses(app)
          else
            val thisSpecialization = tycon.typeParamSymbols.zip(args).flatMap((tpSym, a) =>
              specializations.get(tpSym.typeRef) match
                case Some(specializedTypes) =>
                  specializedTypes.find(st => st =:= a).map(st => (tpSym.typeRef -> st))
                case None =>
                  None
            ).toMap[Type, NamedType]
            if thisSpecialization.size == specializations.size then
              val specName = specializedName(tycon.name, thisSpecialization, null)
              val specialized = createSpecializedTypeSymbolIfNeeded(tycon.typeSymbol, thisSpecialization)
              val remainingTypeArgs = tycon.typeParamSymbols.zip(args).filterNot((tpSym, _) => thisSpecialization.contains(tpSym.typeRef)).map(_._2)
              List(specialized.typeRef.appliedTo(remainingTypeArgs))
            else
              Nil
        case other =>
          specializedBaseClasses(other)
      }

    private def specializationsForTypeParameter(annots: List[untpd.Tree])(using Context): List[NamedType] = annots match
      case untpd.Select(untpd.Ident(ourNames.specializable), name) :: Nil =>
        name.toString match
          case "Primitives" =>  List(defn.ByteType, defn.ShortType, defn.IntType, defn.LongType, defn.CharType, defn.FloatType, defn.DoubleType, defn.BooleanType, defn.UnitType)
          case "Everything" =>  List(defn.ByteType, defn.ShortType, defn.IntType, defn.LongType, defn.CharType, defn.FloatType, defn.DoubleType, defn.BooleanType, defn.UnitType /* not actually used: defn.AnyRefType */)
          // unused: case "Bits32AndUp" => List(defn.IntType, defn.LongType, defn.FloatType, defn.DoubleType)
          // unused: case "Integral" =>    List(defn.ByteType, defn.ShortType, defn.IntType, defn.LongType, defn.CharType)
          // unused: case "AllNumeric" =>  List(defn.ByteType, defn.ShortType, defn.IntType, defn.LongType, defn.CharType, defn.FloatType, defn.DoubleType)
          // unused: case "BestOfBreed" => List(defn.IntType, defn.DoubleType, defn.BooleanType, defn.UnitType, defn.AnyRefType)
          // unused: case "Unit" =>        List(defn.UnitType)
          case "Arg" =>         List(defn.IntType, defn.LongType, defn.FloatType, defn.DoubleType)
          case "Args" =>        List(defn.IntType, defn.LongType, defn.DoubleType)
          case "Return" =>      List(defn.IntType, defn.LongType, defn.FloatType, defn.DoubleType, defn.BooleanType, defn.UnitType)
      case Typed(SeqLiteral(idents, _), _) :: Nil =>
        idents.map { case untpd.Ident(n) => n match
          case nme.Byte => defn.ByteType
          case nme.Short => defn.ShortType
          case nme.Int => defn.IntType
          case nme.Long => defn.LongType
          case nme.Char => defn.CharType
          case nme.Float => defn.FloatType
          case nme.Double => defn.DoubleType
          case nme.Boolean => defn.BooleanType
          case nme.Unit => defn.UnitType
        }
      case _ => throw new AssertionError("Unexpected @specialized argument: " + annots)

    private def findSpecializedSymbolForSuperType(originalSym: Symbol, specialization: Specialization, scope: MutableScope | Null = null)(using Context): Symbol =
      val originalOwner = originalSym.owner
      val name = specializedName(originalSym.name, specialization, originalSym.info)
      originalOwner.info.decl(name).orElse(if scope == null then NoDenotation else scope.lookup(name)).symbol

    private def createSpecializedSymbolForSuperType(originalSym: Symbol, specialization: Specialization, scope: MutableScope | Null = null)(using Context): Symbol =
      val originalOwner = originalSym.owner
      val name = specializedName(originalSym.name, specialization, originalSym.info)
      val existing = findSpecializedSymbolForSuperType(originalSym, specialization, scope)
      if existing.exists then
        existing
      else if originalSym.is(Private) then
        // no point in generating something that won't be used
        NoSymbol
      else
        // we are generating a method, even if the original was a val
        val addedFlags = Method
        // it's no longer a param/case accessor, and it also can't be marked as accessor,
        // otherwise Memoize will assume it's pure, which it isn't since unboxing
        // is only valid on an instance of the corresponding specialized type
        val removedFlags = Accessor | ParamAccessor | CaseAccessor
        val flags = (specializedFlags(originalSym, name) | addedFlags) &~ removedFlags
        val specializer = Specializer(specialization, specializationsByType, originalOwner)
        val info =
          if originalSym.is(Method)
          then specializer.specialize(originalSym.info)
          else ExprType(specializer.specialize(originalSym.info))
        val newSym = originalSym.copy(
          name = name.asInstanceOf[originalSym.ThisName],
          flags = flags,
          info = info
        )
        if scope == null then newSym.enteredAfter(this)
        else scope.enter(newSym)
        newSym

    private def specializedForSuperType(originalSym: Symbol, specialization: Specialization, created: mutable.Set[Name])(using Context): Option[ValOrDefDef] =
      val sym = findSpecializedSymbolForSuperType(originalSym, specialization)
      // `created` is needed when multiple specializations share a member,
      // e.g., `case class X[A, B](a: A, b: B)` will have a `copy$default$1` for `a`;
      // if `A` is specialized and `B` has more than one specialization,
      // then we will specialize `copy$default$1` under multiple specializations with the same A
      if sym.exists && created.add(sym.name) then
        // Replace TypeParamRefs to a method's polytype with the actual method param
        def fixup(t: Type, paramss: List[List[Tree]]): Type = (originalSym.info, sym.info) match
          case (ogPoly: PolyType, poly: PolyType) =>
            val map = new TypeMap:
              override def apply(tp: Type): Type = tp match
                case tpr: TypeParamRef =>
                  val ogIdx = ogPoly.paramRefs.indexOf(tpr)
                  val idx = if ogIdx == -1 then poly.paramRefs.indexOf(tpr) else ogIdx
                  if idx == -1 then mapOver(tp)
                  else paramss.head(idx).tpe
                case _ =>
                  mapOver(tp)
            map.apply(t)
          case _ =>
            t
        // Some of the casts may not be necessary, but they won't hurt either
        Some(DefDef(sym.asTerm, paramss =>
          var base = ref(originalSym)
          var remainingParamss = paramss
          if paramss.headOption.exists(_.headOption.exists(_.isInstanceOf[TypeTree])) then
            base = base.appliedToTypeTrees(paramss.head)
            remainingParamss = paramss.tail
          val call = remainingParamss.zip(originalSym.info.paramInfoss).foldLeft(base) {
            case (fn, (args, infos)) =>
              // box to the generic parameter which is the argument type of the callee
              fn.appliedToArgs(args.zip(infos).map((a, i) => a.ensureConforms(fixup(i, paramss))))
          }
          // unbox to the specialized type which is the result type of the caller
          call.ensureConforms(fixup(sym.info.finalResultType, paramss))
        ))
      else
        None

    private def accessorForSubType(vd: ValDef, subTypeSymbol: Symbol)(using Context): ValDef =
      val originalSym = vd.symbol
      val newSym = originalSym.copy(
        owner = subTypeSymbol,
        flags = originalSym.flags | Synthetic | Override
      ).enteredAfter(this)
      ValDef(newSym.asTerm)

    private def specializedForSubType(vd: ValDef,
                                      specialization: Specialization,
                                      superTypeSymbol: Symbol, subTypeSymbol: Symbol)(using Context): ValDef =
      val originalSym = vd.symbol
      val specializer = Specializer(specialization, specializationsByType, superTypeSymbol, subTypeSymbol)
      val specName = specializedName(originalSym.name, specialization, originalSym.info)
      var specFlags = specializedFlags(originalSym, specName)
      if originalSym.is(ParamAccessor, butNot = Private) then
        specFlags |= Override
      val specSym = originalSym.copy(
        owner = subTypeSymbol,
        name = specName.asInstanceOf[originalSym.ThisName],
        flags = specFlags,
        info = specializer.specialize(originalSym.info)
      ).enteredAfter(this)
      ValDef(specSym.asTerm, specializer.specialize(vd.rhs))

    private def specializedForSubType(dd: DefDef, specialization: Specialization,
                                      unspecializedMembers: List[ValOrDefDef], specializedMembers: List[ValOrDefDef],
                                      superTypeSymbol: Symbol, subTypeSymbol: Symbol)(using Context): List[DefDef] =
      // Each def has two variants in subtypes:
      val originalSym = dd.symbol
      // the specialized one, which has a copy of the body but specialized,
      val specName = specializedName(originalSym.name, specialization, originalSym.info)
      val partialSpecializer = Specializer(specialization, specializationsByType, superTypeSymbol, subTypeSymbol, unspecializedMembers.map(_.symbol), specializedMembers.map(_.symbol))
      val specSym = originalSym.copy(
        owner = subTypeSymbol,
        name = specName.asInstanceOf[originalSym.ThisName],
        flags = specializedFlags(originalSym, specName) | Override,
        info = partialSpecializer.specialize(originalSym.info)
      ).enteredAfter(this)
      val fullSpecializer = partialSpecializer.withExtraMemberSubst(originalSym, specSym)
      val specDef = DefDef(specSym.asTerm, paramss =>
        val withSubstParams = dd.rhs.subst(dd.paramss.flatten.map(_.symbol), paramss.flatten.map(_.symbol))
        fullSpecializer.specialize(withSubstParams)
      )
      // and the original one, which merely forwards
      val newSym = originalSym.copy(
        owner = subTypeSymbol,
        flags = specSym.flags,
        info = specSym.info
      ).enteredAfter(this)
      val newDef = DefDef(newSym.asTerm, paramss => paramss.foldLeft(ref(specSym)) { case (fn, args) => fn.appliedToArgs(args) })
      List(specDef, newDef)

    private def unspecializedForSubType(vd: ValDef, specialization: Specialization,
                                        superTypeSymbol: Symbol, subTypeSymbol: Symbol)(using Context): DefDef =
      val originalSym = vd.symbol
      val specName = specializedName(originalSym.name, specialization, originalSym.info)
      val specSymbol = subTypeSymbol.info.memberBasedOnFlags(specName, originalSym.flags).symbol
      val addedFlags = Method | Override
      // Remove these for the same reason as specializedForSuperType above
      val removedFlags = Accessor | ParamAccessor | CaseAccessor
      val newSym = originalSym.copy(
        owner = specSymbol.owner,
        flags = (specializedFlags(originalSym, specName) | addedFlags) &~ removedFlags,
        info = ExprType(specSymbol.info)
      ).enteredAfter(this)
      DefDef(newSym.asTerm, _ => ref(specSymbol))

  /** Removes 'final' from specializable classes (step 4.a.ii) */
  final class PreErasure extends MiniPhase:
    override def phaseName: String =
      "scala2SpecializationForStdLib.PreErasure"

    override def transformTypeDef(tree: TypeDef)(using Context): Tree =
      if Feature.shouldBehaveAsScala2 then
        val ogPhase = ctx.base.phases.collectFirst{ case p: PostPickler => p }.get
        val sym = tree.symbol
        if ogPhase.specializationsByType.contains(sym) then
          sym.resetFlag(Final)
      tree
