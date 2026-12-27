package dotty.tools
package dotc
package core

import Periods.*
import Names.*
import Scopes.*
import Flags.*
import Decorators.*
import Contexts.*
import Phases.*
import SymDenotations.*
import Denotations.*
import printing.Texts.*
import printing.Printer
import Types.*
import util.Spans.*
import DenotTransformers.*
import StdNames.*
import NameOps.*
import NameKinds.{LazyImplicitName, QualifiedNameKind}
import Annotations.Annotation
import ast.*
import tpd.*
import Constants.Constant
import Variances.Variance
import reporting.Message
import collection.mutable
import io.AbstractFile
import util.{SourceFile, NoSource, Property, SourcePosition, SrcPos, EqHashMap, WrappedSourceFile}

import scala.annotation.internal.sharable
import config.Printers.typr

import scala.compiletime.uninitialized
import dotty.tools.tasty.TastyVersion

import scala.reflect.ClassTag

object Symbols extends SymUtils {

  implicit def eqSymbol: CanEqual[Symbol, Symbol] = CanEqual.derived

  /** Tree attachment containing the identifiers in a tree as a sorted array */
  val Ids: Property.Key[Array[String]] = new Property.Key

  /** A Symbol represents a Scala definition/declaration or a package.
   *  @param myCoord The coordinates of the symbol (a position or an index)
   *  @param id     A unique identifier of the symbol (unique per ContextBase)
   */
  class Symbol private[Symbols] (private var myCoord: Coord, val id: Int, val nestingLevel: Int)
    extends ParamInfo, SrcPos, printing.Showable {

    type ThisName <: Name

    //assert(id != 723)

    def coord: Coord = myCoord

    /** Set the coordinate of this class, this is only useful when the coordinate is
     *  not known at symbol creation. This is the case for root symbols
     *  unpickled from TASTY.
     *
     *  @pre coord == NoCoord
     */
    private[core] def coord_=(c: Coord): Unit = {
      // assert(myCoord == NoCoord)
        // This assertion fails for CommentPickling test.
        // TODO: figure out what's wrong in the setup of CommentPicklingTest and re-enable assertion.
      myCoord = c
    }

    private var myDefTree: Tree | Null = null

    /** The tree defining the symbol at pickler time, EmptyTree if none was retained */
    def defTree: Tree =
      if (myDefTree == null) tpd.EmptyTree else myDefTree.nn

    /** Set defining tree if this symbol retains its definition tree */
    def defTree_=(tree: Tree)(using Context): Unit =
      if (retainsDefTree) myDefTree = tree

    /** Does this symbol retain its definition tree?
     *  A good policy for this needs to balance costs and benefits, where
     *  costs are mainly memory leaks, in particular across runs.
     */
    def retainsDefTree(using Context): Boolean =
      ctx.settings.YretainTrees.value ||
      denot.owner.isTerm ||                // no risk of leaking memory after a run for these
      denot.isOneOf(InlineOrProxy) ||      // need to keep inline info
      ctx.settings.Whas.safeInit ||        // initialization check
      ctx.settings.YsafeInitGlobal.value

    /** The last denotation of this symbol */
    private var lastDenot: SymDenotation = uninitialized
    private var checkedPeriod: Period = Nowhere

    private[core] def invalidateDenotCache(): Unit = { checkedPeriod = Nowhere }

    /** Set the denotation of this symbol
     *  `denot` should always be initialized when a new Symbol is created.
     */
    private[core] def denot_=(d: SymDenotation): Unit = {
      util.Stats.record("Symbol.denot_=")
      lastDenot = d
      checkedPeriod = Nowhere
    }

    /** The current denotation of this symbol */
    final def denot(using Context): SymDenotation = {
      util.Stats.record("Symbol.denot")
      if checkedPeriod == ctx.period then lastDenot
      else computeDenot(lastDenot)
    }

    private def computeDenot(lastd: SymDenotation)(using Context): SymDenotation = {
      // Written that way so that it comes in at 32 bytes and is therefore inlineable for
      // the JIT (reputedly, cutoff is at 35 bytes)
      util.Stats.record("Symbol.computeDenot")
      val now = ctx.period
      checkedPeriod = now
      if lastd.validFor.contains(now) then lastd else recomputeDenot(lastd)
    }

    /** Overridden in NoSymbol */
    protected def recomputeDenot(lastd: SymDenotation)(using Context): SymDenotation = {
      util.Stats.record("Symbol.recomputeDenot")
      val newd = lastd.current.asInstanceOf[SymDenotation]
      if newd.exists || lastd.initial.validFor.firstPhaseId <= ctx.phaseId then
        lastDenot = newd
      else
        // We are trying to bring forward a symbol that is defined only at a later phase
        // (typically, a nested Java class, invisible before erasure).
        // In that case, keep lastDenot as it was and set the checked period to lastDenot's
        // previous validity, which means we will try another bring forward when the symbol
        // is referenced at a later phase. Otherwise we'd get stuck on NoDenotation here.
        // See #15562 and test i15562b in ReplCompilerTests
        checkedPeriod = lastd.validFor
      newd
    }

    /** The original denotation of this symbol, without forcing anything */
    final def originDenotation: SymDenotation =
      lastDenot.initial

    /** The last known denotation of this symbol, without going through `current` */
    final def lastKnownDenotation: SymDenotation =
      lastDenot

    private[dotc] def defRunId: RunId =
      lastDenot.validFor.runId

    private inline def associatedFileMatches(inline filter: AbstractFile => Boolean)(using Context): Boolean =
      try
        val file = associatedFile
        file != null && filter(file)
      catch case ex: StaleSymbol =>
        // can happen for constructor proxy companions. Test case is pos-macros/i9484.
        false

    /** Does this symbol come from a currently compiled source file? */
    final def isDefinedInCurrentRun(using Context): Boolean =
      span.exists && defRunId == ctx.runId && associatedFileMatches(ctx.run.nn.files.contains)

    /** Is this symbol valid in the current run and has an associated file that is
      * not a binary file. e.g. This will return true for
      * symbols defined by the user in a prior run of the REPL, that are still valid.
      */
    final def isDefinedInSource(using Context): Boolean =
      span.exists && isValidInCurrentRun && associatedFileMatches(!_.ext.isScalaBinary)

    /** Is this symbol valid in the current run, but comes from the classpath? */
    final def isDefinedInBinary(using Context): Boolean =
      isValidInCurrentRun && associatedFileMatches(_.ext.isScalaBinary)

    /** Is symbol valid in current run? */
    final def isValidInCurrentRun(using Context): Boolean =
      (lastDenot.validFor.runId == ctx.runId || stillValid(lastDenot)) &&
      (lastDenot.symbol eq this)
        // the last condition is needed because under ctx.staleOK overwritten
        // members keep denotations pointing to the new symbol, so the validity
        // periods check out OK. But once a package member is overridden it is not longer
        // valid. If the option would be removed, the check would be no longer needed.

    final def isTerm(using Context): Boolean = lastDenot.isTerm
    final def isType(using Context): Boolean = lastDenot.isType
    final def asTerm(using Context): TermSymbol = {
      assert(isTerm, s"asTerm called on not-a-Term $this")
      asInstanceOf[TermSymbol]
    }
    final def asType(using Context): TypeSymbol = {
      assert(isType, s"asType called on not-a-Type $this")
      asInstanceOf[TypeSymbol]
    }

    final def isClass: Boolean = isInstanceOf[ClassSymbol]
    final def asClass: ClassSymbol = asInstanceOf[ClassSymbol]

    /** Is the symbol a pattern bound symbol?
     */
    final def isPatternBound(using Context): Boolean =
      !isClass && this.is(Case, butNot = Enum | Module)

    /** The symbol's signature if it is completed or a method, NotAMethod otherwise. */
    final def signature(using Context): Signature =
      if lastDenot.isCompleted || lastDenot.is(Method) then
        denot.signature
      else
        Signature.NotAMethod

    /** Special cased here, because it may be used on naked symbols in substituters */
    final def isStatic(using Context): Boolean =
      lastDenot.initial.isStatic

    /** This symbol entered into owner's scope (owner must be a class). */
    final def entered(using Context): this.type = {
      if (this.owner.isClass) {
        this.owner.asClass.enter(this)
        if (this.is(Module)) this.owner.asClass.enter(this.moduleClass)
      }
      this
    }

    /** Enter this symbol in its class owner after given `phase`. Create a fresh
     *  denotation for its owner class if the class does not already have one
     *  that starts being valid after `phase`.
     *  @pre  Symbol is a class member
     */
    def enteredAfter(phase: DenotTransformer)(using Context): this.type =
      if ctx.phaseId != phase.next.id then
        atPhase(phase.next)(enteredAfter(phase))
      else this.owner match {
        case owner: ClassSymbol =>
          if (owner.is(Package)) {
            denot.validFor |= InitialPeriod
            if (this.is(Module)) this.moduleClass.validFor |= InitialPeriod
          }
          else owner.ensureFreshScopeAfter(phase)
          assert(this.is(Private) || phase.changesMembers, i"$this entered in $owner at undeclared phase $phase")
          entered
        case _ => this
      }

    /** Remove symbol from scope of owning class */
    final def drop()(using Context): Unit = {
      this.owner.asClass.delete(this)
      if (this.is(Module)) this.owner.asClass.delete(this.moduleClass)
    }

    /** Remove symbol from scope of owning class after given `phase`. Create a fresh
     *  denotation for its owner class if the class does not already have one that starts being valid after `phase`.
     *  @pre  Symbol is a class member
     */
    def dropAfter(phase: DenotTransformer)(using Context): Unit =
      if ctx.phaseId != phase.next.id then
        atPhase(phase.next)(dropAfter(phase))
      else {
        assert (!this.owner.is(Package))
        this.owner.asClass.ensureFreshScopeAfter(phase)
        assert(this.is(Private) || phase.changesMembers, i"$this deleted in ${this.owner} at undeclared phase $phase")
        drop()
      }

    /** This symbol, if it exists, otherwise the result of evaluating `that` */
    inline def orElse(inline that: Symbol)(using Context): Symbol =
      if (this.exists) this else that

    /** If this symbol satisfies predicate `p` this symbol, otherwise `NoSymbol` */
    def filter(p: Symbol => Boolean): Symbol = if (p(this)) this else NoSymbol

    /** The current name of this symbol */
    final def name(using Context): ThisName = denot.name.asInstanceOf[ThisName]

    /** The source or class file from which this class or
     *  the class containing this symbol was generated, null if not applicable.
     *  Note that the returned classfile might be from the top-level class
     *  containing this symbol instead of the directly enclosing class.
     */
    def associatedFile(using Context): AbstractFile | Null =
      val compUnitInfo = compilationUnitInfo
      if compUnitInfo == null then null
      else compUnitInfo.associatedFile

    /** The compilation unit info (associated file, tasty versions, ...).
     *  Note that the returned CompilationUnitInfo might be from the top-level class
     *  containing this symbol instead of the directly enclosing class.
     *  Overridden in ClassSymbol
     */
    def compilationUnitInfo(using Context): CompilationUnitInfo | Null =
      lastDenot.topLevelClass.compilationUnitInfo

    /** The info of the TASTy from which this symbol was loaded, None if not applicable. */
    def tastyInfo(using Context): Option[TastyInfo] =
      val compUnitInfo = compilationUnitInfo
      if compUnitInfo == null then None
      else compUnitInfo.tastyInfo

    /** The class file from which this class was generated, null if not applicable. */
    final def binaryFile(using Context): AbstractFile | Null = {
      val file = associatedFile
      if file != null && file.ext.isScalaBinary then file else null
    }

    /** A trap to avoid calling x.symbol on something that is already a symbol.
     *  This would be expanded to `toDenot(x).symbol` which is guaraneteed to be
     *  the same as `x`.
     *  With the given setup, all such calls will give implicit-not found errors
     */
    final def symbol(implicit ev: DontUseSymbolOnSymbol): Nothing = unsupported("symbol")

    final def source(using Context): SourceFile = {
      def valid(src: SourceFile): SourceFile =
        if (src.exists && !src.ext.isScalaBinary) src
        else NoSource

      if (!denot.exists) NoSource
      else
        valid(defTree.source) match {
          case NoSource =>
            valid(denot.owner.source) match {
              case NoSource =>
                this match {
                  case cls: ClassSymbol      => valid(cls.sourceOfClass)
                  case _ if denot.is(Module) => valid(denot.moduleClass.source)
                  case _ => NoSource
                }
              case src => src
            }
          case src => src
        }
    }

    /** A symbol related to `sym` that is defined in source code.
     *
     *  See `interactive.Interactive.enclosingSourceSymbols`
     */
    @annotation.tailrec final def sourceSymbol(using Context): Symbol =
      if (!denot.exists)
        this
      else if (denot.is(ModuleVal))
        this.moduleClass.sourceSymbol // The module val always has a zero-extent position
      else if denot.is(ExportedType) then
        denot.info.dropAlias.finalResultType.typeConstructor match
          case tp: NamedType => tp.symbol.sourceSymbol
          case _             => this
      else if denot.is(ExportedTerm) then
        val root = denot.maybeOwner match
          case cls: ClassSymbol => cls.rootTreeContaining(name.toString)
          case _                => EmptyTree
        val targets = root.collectSubTrees:
          case tree: DefDef if tree.symbol == denot.symbol => methPart(tree.rhs).tpe
        targets.match
          case (tp: NamedType) :: _ => tp.symbol.sourceSymbol
          case _                    => this
      else if denot.is(Synthetic) then
        val linked = denot.linkedClass
        if (linked.exists && !linked.is(Synthetic))
          linked
        else
          denot.owner.sourceSymbol
      else if (
        denot.is(TypeParam) &&
        denot.maybeOwner.maybeOwner.isAllOf(EnumCase) &&
        denot.maybeOwner.isPrimaryConstructor
      ) then
        val enclosingEnumCase = denot.maybeOwner.maybeOwner
        val caseTypeParam = enclosingEnumCase.typeParams.find(_.name == denot.name)
        if caseTypeParam.exists(_.is(Synthetic)) then
          val enumClass = enclosingEnumCase.info.firstParent.typeSymbol
          val sourceTypeParam = enumClass.typeParams.find(_.name == denot.name)
          sourceTypeParam.getOrElse(this)
        else
          caseTypeParam.getOrElse(this)
      else if (denot.isPrimaryConstructor)
        denot.owner.sourceSymbol
      else this

    /** The position of this symbol, or NoSpan if the symbol was not loaded
     *  from source or from TASTY. This is always a zero-extent position.
     */
    final def span: Span = if (coord.isSpan) coord.toSpan else NoSpan

    final def sourcePos(using Context): SourcePosition = {
      val src = if source.exists then source else ctx.source
      WrappedSourceFile.sourcePos(src, span)
    }

    /** This positioned item, widened to `SrcPos`. Used to make clear we only need the
     *  position, typically for error reporting.
     */
    final def srcPos: SrcPos = this

    // ParamInfo types and methods
    def isTypeParam(using Context): Boolean = denot.is(TypeParam)
    def paramName(using Context): ThisName = name.asInstanceOf[ThisName]
    def paramInfo(using Context): Type = denot.info
    def paramInfoAsSeenFrom(pre: Type)(using Context): Type = pre.memberInfo(this)

    /** The info of this class type parameter, where `this` references to enclosing
     *  classes are seen from the prefix of `tycon`, a reference to the parameter's class.
     *  References to type parameters of that class itself are left alone.
     */
    def paramInfoForTycon(tycon: Type)(using Context): Type =
      val cls = denot.owner
      val seenFromPrefix = new TypeOps.AsSeenFromMap(tycon.normalizedPrefix, cls.owner):
        // If a class extends one of its enclosing classes, its prefix can contain one
        // of its own instances. Make sure not to take arguments from there.
        override def apply(tp: Type) = tp match
          case tp: TypeRef if tp.symbol.maybeOwner == cls && tp.symbol.is(TypeParam) => tp
          case _ => super.apply(tp)
      seenFromPrefix(denot.info)

    def paramInfoOrCompleter(using Context): Type = denot.infoOrCompleter
    def paramVariance(using Context): Variance = denot.variance
    def paramRef(using Context): TypeRef = denot.typeRef

    /** Copy a symbol, overriding selective fields.
     *  Note that `coord` and `compilationUnitInfo` will be set from the fields in `owner`, not
     *  the fields in `sym`. */
    def copy(using Context)(
        owner: Symbol = this.owner,
        name: ThisName = name,
        flags: FlagSet = this.flags,
        info: Type = this.info,
        privateWithin: Symbol = this.privateWithin,
        coord: Coord = NoCoord, // Can be `= owner.coord` once we have new default args
        compUnitInfo: CompilationUnitInfo | Null = null // Can be `= owner.compilationUnitInfo` once we have new default args
    ): Symbol = {
      val coord1 = if (coord == NoCoord) owner.coord else coord
      val compilationUnitInfo1 = if (compUnitInfo == null) owner.compilationUnitInfo else compUnitInfo

      if isClass then
        newClassSymbol(owner, name.asTypeName, flags, _ => info, privateWithin, coord1, compilationUnitInfo1)
      else
        newSymbol(owner, name, flags, info, privateWithin, coord1)
    }

// -------- Printing --------------------------------------------------------

    /** The prefix string to be used when displaying this symbol without denotation */
    protected def prefixString: String = "Symbol"

    override def toString: String =
      lastDenot.toString // + "#" + id // !!! DEBUG

    def toText(printer: Printer): Text = printer.toText(this)

    def showLocated(using Context): String = ctx.printer.locatedText(this).show
    def showExtendedLocation(using Context): String = ctx.printer.extendedLocationText(this).show
    def showDcl(using Context): String = ctx.printer.dclText(this).show
    def showKind(using Context): String = ctx.printer.kindString(this)
    def showName(using Context): String = ctx.printer.nameString(this)
    def showFullName(using Context): String = ctx.printer.fullNameString(this)

    override def hashCode(): Int = id // for debugging.
  }

  /** Forwarders that make the operations of a symbol's denotation available on the symbol.
   *  They replace an implicit conversion from symbols to denotations.
   */
  object Symbol:
    extension (sym: Symbol)
      def accessBoundary(base: Symbol)(using Context): Symbol = sym.denot.accessBoundary(base)
      def accessedFieldOrGetter(using Context): Symbol = sym.denot.accessedFieldOrGetter
      def addAnnotation(annot: Annotation)(using Context): Unit = sym.denot.addAnnotation(annot)
      def addAnnotation(cls: ClassSymbol)(using Context): Unit = sym.denot.addAnnotation(cls)
      def addAnnotations(annots: IterableOnce[Annotation])(using Context): Unit = sym.denot.addAnnotations(annots)
      def allOverriddenSymbols(using Context): Iterator[Symbol] = sym.denot.allOverriddenSymbols
      def alternatives(using Context): List[SingleDenotation] = sym.denot.alternatives
      def annotations(using Context): List[Annotation] = sym.denot.annotations
      def annotations_=(using Context)(annots: List[Annotation]): Unit = sym.denot.annotations = annots
      def annotationsCarrying(meta: Set[Symbol], orNoneOf: Set[Symbol] = Set.empty, andAlso: Set[Symbol] = Set.empty)(using Context): List[Annotation] = sym.denot.annotationsCarrying(meta, orNoneOf, andAlso)
      def annotationsUNSAFE(using Context): List[Annotation] = sym.denot.annotationsUNSAFE
      def appliedRef(using Context): Type = sym.denot.appliedRef
      def asSeenFrom(pre: Type)(using Context): SingleDenotation = sym.denot.asSeenFrom(pre)
      def asSingleDenotation(using Context): SingleDenotation = sym.denot.asSingleDenotation
      def binaryClassName(using Context): String = sym.denot.binaryClassName
      def canMatchInheritedSymbols(using Context): Boolean = sym.denot.canMatchInheritedSymbols
      def children(using Context): List[Symbol] = sym.denot.children
      def companionClass(using Context): Symbol = sym.denot.companionClass
      def companionModule(using Context): Symbol = sym.denot.companionModule
      def completer(using Context): LazyType = sym.denot.completer
      def containsOpaques(using Context): Boolean = sym.denot.containsOpaques
      def copySymDenotation(using Context)(symbol: Symbol = sym, owner: Symbol = sym.denot.owner, name: Name = sym.denot.name, initFlags: FlagSet = UndefinedFlags, info: Type | Null = null, privateWithin: Symbol | Null = null, annotations: List[Annotation] | Null = null, rawParamss: List[List[Symbol]] | Null = null): SymDenotation =
          sym.denot.copySymDenotation(symbol, owner, name, initFlags, info, privateWithin, annotations, rawParamss)
      def current(using Context): SingleDenotation = sym.denot.current
      def currentPackageDecls(using Context): MutableScope = sym.denot.currentPackageDecls
      def debugString(using Context): String = sym.denot.debugString
      def definedPeriodsString(using Context): String = sym.denot.definedPeriodsString
      def derivedSingleDenotation(using Context)(symbol: Symbol, info: Type, pre: Type = sym.denot.prefix, isRefinedMethod: Boolean = sym.denot.isRefinedMethod): SingleDenotation =
          sym.denot.derivedSingleDenotation(symbol, info, pre, isRefinedMethod)
      def derivesFrom(base: Symbol)(using Context): Boolean = sym.denot.derivesFrom(base)
      def derivesFrom(base: Symbol, defaultIfUnknown: Boolean)(using Context): Boolean = sym.denot.derivesFrom(base, defaultIfUnknown)
      def effectiveName(using Context): Name = sym.denot.effectiveName
      def effectiveOwner(using Context): Symbol = sym.denot.effectiveOwner
      def enclosingClass(using Context): Symbol = sym.denot.enclosingClass
      def enclosingClassNamed(name: Name)(using Context): Symbol = sym.denot.enclosingClassNamed(name)
      def enclosingExtensionMethod(using Context): Symbol = sym.denot.enclosingExtensionMethod
      def enclosingMethod(using Context): Symbol = sym.denot.enclosingMethod
      def enclosingMethodOrStatic(using Context): Symbol = sym.denot.enclosingMethodOrStatic
      def enclosingPackageClass(using Context): Symbol = sym.denot.enclosingPackageClass
      def enclosingSubClass(using Context): Symbol = sym.denot.enclosingSubClass
      def ensureCompleted()(using Context): Unit = sym.denot.ensureCompleted()
      def ensureNotPrivate(using Context): SymDenotation = sym.denot.ensureNotPrivate
      def exists(using Context): Boolean = sym.denot.exists
      def extendedOverriddenSymbols(using Context): Iterator[Symbol] = sym.denot.extendedOverriddenSymbols
      def extensionParam(using Context): Symbol = sym.denot.extensionParam
      def findMember(name: Name, pre: Type, required: FlagSet, excluded: FlagSet)(using Context): Denotation = sym.denot.findMember(name, pre, required, excluded)
      def flags(using Context): FlagSet = sym.denot.flags
      def flags_=(using Context)(flags: FlagSet): Unit = sym.denot.flags = flags
      def flagsString(using Context): String = sym.denot.flagsString
      def flagsUNSAFE(using Context): FlagSet = sym.denot.flagsUNSAFE
      def flatName(using Context): Name = sym.denot.flatName
      def fullName(using Context): Name = sym.denot.fullName
      def fullNameSeparated(kind: QualifiedNameKind)(using Context): Name = sym.denot.fullNameSeparated(kind)
      def fullNameSeparated(prefixKind: QualifiedNameKind, kind: QualifiedNameKind, name: Name)(using Context): Name = sym.denot.fullNameSeparated(prefixKind, kind, name)
      def getAnnotation(cls: Symbol)(using Context): Option[Annotation] = sym.denot.getAnnotation(cls)
      def hasAnnotation(cls: Symbol)(using Context): Boolean = sym.denot.hasAnnotation(cls)
      def hasDefaultParams(using Context): Boolean = sym.denot.hasDefaultParams
      def hasPublicInBinary(using Context): Boolean = sym.denot.hasPublicInBinary
      def hasTargetName(name: Name)(using Context): Boolean = sym.denot.hasTargetName(name)
      def info(using Context): Type = sym.denot.info
      private[dotc] def info_=(using Context)(tp: Type): Unit = sym.denot.info = tp
      def infoOrCompleter(using Context): Type = sym.denot.infoOrCompleter
      def initial(using Context): SymDenotation = sym.denot.initial
      def is(flag: Flag)(using Context): Boolean = sym.denot.is(flag)
      def is(flag: Flag, butNot: FlagSet)(using Context): Boolean = sym.denot.is(flag, butNot)
      def isAbsent(canForce: Boolean = true)(using Context): Boolean = sym.denot.isAbsent(canForce)
      def isAbstractOrAliasType(using Context): Boolean = sym.denot.isAbstractOrAliasType
      def isAbstractOrParamType(using Context): Boolean = sym.denot.isAbstractOrParamType
      def isAccessPrivilegedThisType(pre: Type)(using Context): Boolean = sym.denot.isAccessPrivilegedThisType(pre)
      def isAccessibleFrom(pre: Type, superAccess: Boolean = false)(using Context): Boolean = sym.denot.isAccessibleFrom(pre, superAccess)
      def isAliasType(using Context): Boolean = sym.denot.isAliasType
      def isAllOf(fs: FlagSet)(using Context): Boolean = sym.denot.isAllOf(fs)
      def isAllOf(fs: FlagSet, butNot: FlagSet)(using Context): Boolean = sym.denot.isAllOf(fs, butNot)
      def isAnnotation(using Context): Boolean = sym.denot.isAnnotation
      def isAnonymousClass(using Context): Boolean = sym.denot.isAnonymousClass
      def isAnonymousFunction(using Context): Boolean = sym.denot.isAnonymousFunction
      def isAnonymousModuleVal(using Context): Boolean = sym.denot.isAnonymousModuleVal
      def isAsConcrete(that: Symbol)(using Context): Boolean = sym.denot.isAsConcrete(that)
      def isClassConstructor(using Context): Boolean = sym.denot.isClassConstructor
      def isCoDefinedGiven(cls: Symbol)(using Context): Boolean = sym.denot.isCoDefinedGiven(cls)
      def isCoDefinedWith(other: Symbol)(using Context): Boolean = sym.denot.isCoDefinedWith(other)
      def isCompleted(using Context): Boolean = sym.denot.isCompleted
      def isCompleting(using Context): Boolean = sym.denot.isCompleting
      def isConstructor(using Context): Boolean = sym.denot.isConstructor
      def isContainedIn(boundary: Symbol)(using Context): Boolean = sym.denot.isContainedIn(boundary)
      def isEffectiveRoot(using Context): Boolean = sym.denot.isEffectiveRoot
      def isEffectivelyErased(using Context): Boolean = sym.denot.isEffectivelyErased
      def isEffectivelyFinal(using Context): Boolean = sym.denot.isEffectivelyFinal
      def isEffectivelySealed(using Context): Boolean = sym.denot.isEffectivelySealed
      def isEmptyPackage(using Context): Boolean = sym.denot.isEmptyPackage
      def isErased(using Context): Boolean = sym.denot.isErased
      def isError(using Context): Boolean = sym.denot.isError
      def isExtensibleClass(using Context): Boolean = sym.denot.isExtensibleClass
      def isGetter(using Context): Boolean = sym.denot.isGetter
      def isImport(using Context): Boolean = sym.denot.isImport
      def isIncompleteIn(base: Symbol)(using Context): Boolean = sym.denot.isIncompleteIn(base)
      def isInlineMethod(using Context): Boolean = sym.denot.isInlineMethod
      def isInlineTrait(using Context): Boolean = sym.denot.isInlineTrait
      def isJavaStaticAccessedInTrait(cls: Symbol)(using Context): Boolean = sym.denot.isJavaStaticAccessedInTrait(cls)
      def isJavaStaticsClass(using Context): Boolean = sym.denot.isJavaStaticsClass
      def isLinkedWith(other: Symbol)(using Context): Boolean = sym.denot.isLinkedWith(other)
      def isLocalDummy(using Context): Boolean = sym.denot.isLocalDummy
      def isLocalToCompilationUnit(using Context): Boolean = sym.denot.isLocalToCompilationUnit
      def isMutableVar(using Context): Boolean = sym.denot.isMutableVar
      def isMutableVarOrAccessor(using Context): Boolean = sym.denot.isMutableVarOrAccessor
      def isNoInitsRealClass(using Context): Boolean = sym.denot.isNoInitsRealClass
      def isNotRuntimeClass(using Context): Boolean = sym.denot.isNotRuntimeClass
      def isNullableClass(using Context): Boolean = sym.denot.isNullableClass
      def isNullableClassAfterErasure(using Context): Boolean = sym.denot.isNullableClassAfterErasure
      def isNumericValueClass(using Context): Boolean = sym.denot.isNumericValueClass
      def isOneOf(fs: FlagSet)(using Context): Boolean = sym.denot.isOneOf(fs)
      def isOneOf(fs: FlagSet, butNot: FlagSet)(using Context): Boolean = sym.denot.isOneOf(fs, butNot)
      def isOpaqueAlias(using Context): Boolean = sym.denot.isOpaqueAlias
      def isPackageObject(using Context): Boolean = sym.denot.isPackageObject
      def isPrimaryConstructor(using Context): Boolean = sym.denot.isPrimaryConstructor
      def isPrimitiveValueClass(using Context): Boolean = sym.denot.isPrimitiveValueClass
      def isProperlyContainedIn(boundary: Symbol)(using Context): Boolean = sym.denot.isProperlyContainedIn(boundary)
      def isProvisional(using Context): Boolean = sym.denot.isProvisional
      def isPublic(using Context): Boolean = sym.denot.isPublic
      def isRawSpecializedTraitImplementationClass(using Context): Boolean = sym.denot.isRawSpecializedTraitImplementationClass
      def isRealClass(using Context): Boolean = sym.denot.isRealClass
      def isRealMethod(using Context): Boolean = sym.denot.isRealMethod
      def isRefinementClass(using Context): Boolean = sym.denot.isRefinementClass
      def isRetainedInlineMethod(using Context): Boolean = sym.denot.isRetainedInlineMethod
      def isRoot(using Context): Boolean = sym.denot.isRoot
      def isScala2Macro(using Context): Boolean = sym.denot.isScala2Macro
      def isScala2MacroInScala3(using Context): Boolean = sym.denot.isScala2MacroInScala3
      def isSecondaryConstructor(using Context): Boolean = sym.denot.isSecondaryConstructor
      def isSelfSym(using Context): Boolean = sym.denot.isSelfSym
      def isSerializable(using Context): Boolean = sym.denot.isSerializable
      def isSetter(using Context): Boolean = sym.denot.isSetter
      def isSignaturePolymorphic(using Context): Boolean = sym.denot.isSignaturePolymorphic
      def isSkolem(using Context): Boolean = sym.denot.isSkolem
      def isSpecializedMethod(using Context): Boolean = sym.denot.isSpecializedMethod
      def isSpecializedTrait(using Context): Boolean = sym.denot.isSpecializedTrait
      def isSpecializedTraitImplementationClass(using Context): Boolean = sym.denot.isSpecializedTraitImplementationClass
      def isSpecializedTraitInterface(using Context): Boolean = sym.denot.isSpecializedTraitInterface
      def isStableMember(using Context): Boolean = sym.denot.isStableMember
      def isStaticConstructor(using Context): Boolean = sym.denot.isStaticConstructor
      def isStaticOwner(using Context): Boolean = sym.denot.isStaticOwner
      def isSubClass(base: Symbol)(using Context): Boolean = sym.denot.isSubClass(base)
      def isTopLevelClass(using Context): Boolean = sym.denot.isTopLevelClass
      def isTopLevelDefinitionsObject(using Context): Boolean = sym.denot.isTopLevelDefinitionsObject
      def isTransparentClass(using Context): Boolean = sym.denot.isTransparentClass
      def isValueClass(using Context): Boolean = sym.denot.isValueClass
      def isValueClassConvertMethod(using Context): Boolean = sym.denot.isValueClassConvertMethod
      def isWeakOwner(using Context): Boolean = sym.denot.isWeakOwner
      def isWrappedToplevelDef(using Context): Boolean = sym.denot.isWrappedToplevelDef
      def javaBinaryName(using Context): String = sym.denot.javaBinaryName
      def javaClassName(using Context): String = sym.denot.javaClassName
      def javaSimpleName(using Context): String = sym.denot.javaSimpleName
      def javaTypeRef(using Context): TypeRef = sym.denot.javaTypeRef
      def keepAnnotationsCarrying(phase: DenotTransformer, meta: Set[Symbol], orNoneOf: Set[Symbol] = Set.empty, andAlso: Set[Symbol] = Set.empty)(using Context): Unit = sym.denot.keepAnnotationsCarrying(phase, meta, orNoneOf, andAlso)
      def kindString(using Context): String = sym.denot.kindString
      def lexicallyEnclosingClass(using Context): Symbol = sym.denot.lexicallyEnclosingClass
      def linkedClass(using Context): Symbol = sym.denot.linkedClass
      def mapInfo(f: Type => Type)(using Context): SingleDenotation = sym.denot.mapInfo(f)
      def markAbsent()(using Context): Unit = sym.denot.markAbsent()
      def matchNullaryLoosely(using Context): Boolean = sym.denot.matchNullaryLoosely
      def matches(other: SingleDenotation)(using Context): Boolean = sym.denot.matches(other)
      def matchingDecl(using Context)(inClass: Symbol, site: Type, name: Name = sym.denot.name): Symbol =
          sym.denot.matchingDecl(inClass, site, name)
      def matchingDeclAlternatives(using Context)(inClass: Symbol, site: Type, name: Name = sym.denot.name): Denotation =
          sym.denot.matchingDeclAlternatives(inClass, site, name)
      def matchingMember(site: Type)(using Context): Symbol = sym.denot.matchingMember(site)
      def mayDeriveFrom(base: Symbol)(using Context): Boolean = sym.denot.mayDeriveFrom(base)
      def maybeOwner(using Context): Symbol = sym.denot.maybeOwner
      def memberCanMatchInheritedSymbols(using Context): Boolean = sym.denot.memberCanMatchInheritedSymbols
      def membersNeedAsSeenFrom(pre: Type)(using Context): Boolean = sym.denot.membersNeedAsSeenFrom(pre)
      def moduleClass(using Context): Symbol = sym.denot.moduleClass
      def namedType(using Context): NamedType = sym.denot.namedType
      def nextOverriddenSymbol(using Context): Symbol = sym.denot.nextOverriddenSymbol
      def opaqueAlias(using Context): Type = sym.denot.opaqueAlias
      def opaqueToBounds(info: Type, rhs: tpd.Tree, tparams: List[TypeSymbol])(using Context): Type = sym.denot.opaqueToBounds(info, rhs, tparams)
      def originalName(using Context): Name = sym.denot.originalName
      def originalOwner(using Context): Symbol = sym.denot.originalOwner
      def originalSignaturePolymorphic(using Context): Denotation = sym.denot.originalSignaturePolymorphic
      def overrides(other: Symbol)(using Context): Boolean = sym.denot.overrides(other)
      def overridingSymbol(inClass: ClassSymbol)(using Context): Symbol = sym.denot.overridingSymbol(inClass)
      def owner(using Context): Symbol = sym.denot.owner
      def ownersIterator(using Context): Iterator[Symbol] = sym.denot.ownersIterator
      def paramSymss(using Context): List[List[Symbol]] = sym.denot.paramSymss
      def primaryConstructor(using Context): Symbol = sym.denot.primaryConstructor
      def privateWithin(using Context): Symbol = sym.denot.privateWithin
      def protectedOwner(using Context): Symbol = sym.denot.protectedOwner
      def rawParamss(using Context): List[List[Symbol]] = sym.denot.rawParamss
      def rawParamss_=(using Context)(pss: List[List[Symbol]]): Unit = sym.denot.rawParamss = pss
      def reachablePrefix(using Context): Type = sym.denot.reachablePrefix
      def reachableRawTypeRef(using Context): Type = sym.denot.reachableRawTypeRef
      def reachableTermRef(using Context): Type = sym.denot.reachableTermRef
      def reachableThisType(using Context): Type = sym.denot.reachableThisType
      def registerCompanion(target: Symbol)(using Context): Unit = sym.denot.registerCompanion(target)
      def registeredCompanion(using Context): Symbol = sym.denot.registeredCompanion
      def registeredCompanion_=(using Context)(c: Symbol): Unit = sym.denot.registeredCompanion = c
      def removeAnnotation(cls: Symbol)(using Context): Unit = sym.denot.removeAnnotation(cls)
      def requiredClass(pname: PreName)(using Context): ClassSymbol = sym.denot.requiredClass(pname)
      def requiredMethod(pname: PreName)(using Context): TermSymbol = sym.denot.requiredMethod(pname)
      def requiredMethod(pname: PreName, argTypes: List[Type])(using Context): TermSymbol = sym.denot.requiredMethod(pname, argTypes)
      def requiredMethodRef(name: PreName)(using Context): TermRef = sym.denot.requiredMethodRef(name)
      def requiredMethodRef(name: PreName, argTypes: List[Type])(using Context): TermRef = sym.denot.requiredMethodRef(name, argTypes)
      def requiredType(pname: PreName)(using Context): TypeSymbol = sym.denot.requiredType(pname)
      def requiredValue(pname: PreName)(using Context): TermSymbol = sym.denot.requiredValue(pname)
      def requiredValueRef(name: PreName)(using Context): TermRef = sym.denot.requiredValueRef(name)
      def resetFlag(flags: FlagSet)(using Context): Unit = sym.denot.resetFlag(flags)
      def scalacLinkedClass(using Context): Symbol = sym.denot.scalacLinkedClass
      def sealedDescendants(using Context): List[Symbol] = sym.denot.sealedDescendants
      def seesOpaques(using Context): Boolean = sym.denot.seesOpaques
      def setFlag(flags: FlagSet)(using Context): Unit = sym.denot.setFlag(flags)
      def setFlagFrom(phase: DenotTransformer, flags: FlagSet)(using Context): Unit = sym.denot.setFlagFrom(phase, flags)
      def setNoInitsFlags(parentFlags: FlagSet, bodyFlags: FlagSet)(using Context): Unit = sym.denot.setNoInitsFlags(parentFlags, bodyFlags)
      def setParamss(paramss: List[List[Symbol]])(using Context): Unit = sym.denot.setParamss(paramss)
      def setParamssFromDefs(paramss: List[tpd.ParamClause])(using Context): Unit = sym.denot.setParamssFromDefs(paramss)
      def setPrivateWithin(pw: Symbol)(using Context): Unit = sym.denot.setPrivateWithin(pw)
      def setStableConstructor()(using Context): Unit = sym.denot.setStableConstructor()
      def setTargetName(name: Name)(using Context): Unit = sym.denot.setTargetName(name)
      def skipLocalOwners(using Context): Symbol = sym.denot.skipLocalOwners
      def skipStrictValDef(using Context): Symbol = sym.denot.skipStrictValDef
      def skipWeakOwner(using Context): Symbol = sym.denot.skipWeakOwner
      def sourceModule(using Context): Symbol = sym.denot.sourceModule
      def suchThat(p: Symbol => Boolean)(using Context): SingleDenotation = sym.denot.suchThat(p)
      def targetName(using Context): Name = sym.denot.targetName
      def termRef(using Context): TermRef = sym.denot.termRef
      def thisType(using Context): Type = sym.denot.thisType
      def topLevelClass(using Context): Symbol = sym.denot.topLevelClass
      def transformAnnotations(f: Annotation => Annotation)(using Context): Unit = sym.denot.transformAnnotations(f)
      def typeParamCreationFlags(using Context): FlagSet = sym.denot.typeParamCreationFlags
      def typeParams(using Context): List[TypeSymbol] = sym.denot.typeParams
      def typeRef(using Context): TypeRef = sym.denot.typeRef
      def underlyingSymbol(using Context): Symbol = sym.denot.underlyingSymbol
      def unforcedAnnotation(cls: Symbol)(using Context): Option[Annotation] = sym.denot.unforcedAnnotation(cls)
      def unforcedDecls(using Context): Scope = sym.denot.unforcedDecls
      def unforcedInfo(using Context): Option[Type] = sym.denot.unforcedInfo
      def updateAnnotation(annot: Annotation)(using Context): Unit = sym.denot.updateAnnotation(annot)
      def updateAnnotationsAfter(phase: DenotTransformer, annots: List[Annotation])(using Context): Unit = sym.denot.updateAnnotationsAfter(phase, annots)
      def validFor(using Context): Period = sym.denot.validFor
      def validFor_=(using Context)(p: Period): Unit = sym.denot.validFor = p
      def variance(using Context): Variance = sym.denot.variance
  end Symbol

  type TermSymbol = Symbol { type ThisName = TermName }
  type TypeSymbol = Symbol { type ThisName = TypeName }

  class ClassSymbol private[Symbols] (coord: Coord, val compUnitInfo: CompilationUnitInfo | Null, id: Int, nestingLevel: Int)
    extends Symbol(coord, id, nestingLevel) {

    type ThisName = TypeName

    type TreeOrProvider = tpd.TreeProvider | tpd.Tree

    private var myTree: TreeOrProvider = tpd.EmptyTree

    /** If this is a top-level class and `-Yretain-trees` (or `-from-tasty`) is set.
      * Returns the TypeDef tree (possibly wrapped inside PackageDefs) for this class, otherwise EmptyTree.
      * This will force the info of the class.
      */
    def rootTree(using Context): Tree = rootTreeContaining("")

    /** Same as `tree` but load tree only if `id == ""` or the tree might contain `id`.
     *  For Tasty trees this means consulting whether the name table defines `id`.
     *  For already loaded trees, we maintain the referenced ids in an attachment.
     */
    def rootTreeContaining(id: String)(using Context): Tree = {
      denot.infoOrCompleter match {
        case _: NoCompleter =>
        case _ => denot.ensureCompleted()
      }
      myTree match {
        case fn: TreeProvider =>
          if (id.isEmpty || fn.mightContain(id)) {
            val tree = fn.tree
            myTree = tree
            tree
          }
          else tpd.EmptyTree
        case tree: Tree @ unchecked =>
          if (id.isEmpty || mightContain(tree, id)) tree else tpd.EmptyTree
      }
    }

    def rootTreeOrProvider: TreeOrProvider = myTree

    private[dotc] def rootTreeOrProvider_=(t: TreeOrProvider)(using Context): Unit =
      myTree = t

    private def mightContain(tree: Tree, id: String)(using Context): Boolean = {
      val ids = tree.getAttachment(Ids) match {
        case Some(ids) => ids
        case None =>
          val idSet = mutable.SortedSet[String]()
          tree.foreachSubTree {
            case tree: tpd.NameTree if tree.name.toTermName.isInstanceOf[SimpleName] =>
              idSet += tree.name.toString
            case _ =>
          }
          val ids = idSet.toArray
          tree.putAttachment(Ids, ids)
          ids
      }
      ids.binarySearch(id) >= 0
    }

    /** The source or class file from which this class was generated, null if not applicable. */
    override def compilationUnitInfo(using Context): CompilationUnitInfo | Null =
      if compUnitInfo != null || this.is(Package) || this.owner.is(Package) then compUnitInfo
      else super.compilationUnitInfo

    private var mySource: SourceFile = NoSource

    final def sourceOfClass(using Context): SourceFile = atPhaseNoLater(flattenPhase) {
      if !mySource.exists && !denot.is(Package) then
        // this allows sources to be added in annotations after `sourceOfClass` is first called
        val file = associatedFile
        if file != null && !file.ext.isScalaBinary then
          mySource = ctx.getSource(file)
        else if !mySource.exists then
          val compUnitInfo = compilationUnitInfo
          if compUnitInfo != null then
            compUnitInfo.tastyInfo.flatMap(_.attributes.sourceFile) match
              case Some(path) => mySource = ctx.getSource(path)
              case _ =>
          if !mySource.exists then
            mySource = {
              denot.topLevelClass.unforcedAnnotation(defn.SourceFileAnnot) match
                case Some(sourceAnnot) => sourceAnnot.argumentConstant(0) match
                  case Some(Constant(path: String)) => ctx.getSource(path)
                  case _ => NoSource
                case _ => NoSource
            }
      mySource
    }

    final def classDenot(using Context): ClassDenotation =
      denot.asInstanceOf[ClassDenotation]

    override protected def prefixString: String = "ClassSymbol"
  }

  /** Forwarders that make the operations of a class symbol's class denotation available
   *  on the symbol. They replace an implicit conversion from class symbols to class denotations.
   */
  object ClassSymbol:
    extension (cls: ClassSymbol)
      def baseClasses(using onBehalf: BaseData, ctx: Context): List[ClassSymbol] = cls.classDenot.baseClasses
      def baseClassesLength(using onBehalf: BaseData, ctx: Context): Int = cls.classDenot.baseClassesLength
      def baseTypeOf(tp: Type)(using Context): Type = cls.classDenot.baseTypeOf(tp)
      def classInfo(using Context): ClassInfo = cls.classDenot.classInfo
      def delete(sym: Symbol)(using Context): Unit = cls.classDenot.delete(sym)
      def ensureFreshScopeAfter(phase: DenotTransformer)(using Context): Unit = cls.classDenot.ensureFreshScopeAfter(phase)
      def enter(sym: Symbol, scope: Scope = EmptyScope)(using Context): Unit = cls.classDenot.enter(sym, scope)
      def findMemberNoShadowingBasedOnFlags(name: Name, pre: Type, required: FlagSet = EmptyFlags, excluded: FlagSet = EmptyFlags)(using Context): Denotation = cls.classDenot.findMemberNoShadowingBasedOnFlags(name, pre, required, excluded)
      def givenSelfType(using Context): Type = cls.classDenot.givenSelfType
      def invalidateBaseTypeCache()(using Context): Unit = cls.classDenot.invalidateBaseTypeCache()
      def invalidateMemberCaches()(using Context): Unit = cls.classDenot.invalidateMemberCaches()
      def mayHaveCommonChild(that: ClassSymbol)(using Context): Boolean = cls.classDenot.mayHaveCommonChild(that)
      def memberNames(keepOnly: NameFilter)(using onBehalf: MemberNames, ctx: Context): Set[Name] = cls.classDenot.memberNames(keepOnly)
      def membersNamed(name: Name)(using Context): PreDenotation = cls.classDenot.membersNamed(name)
      def nonPrivateMembersNamed(name: Name)(using Context): PreDenotation = cls.classDenot.nonPrivateMembersNamed(name)
      def paramAccessors(using Context): List[Symbol] = cls.classDenot.paramAccessors
      def paramGetters(using Context): List[Symbol] = cls.classDenot.paramGetters
      def parentSyms(using Context): List[Symbol] = cls.classDenot.parentSyms
      def parentTypes(using Context): List[Type] = cls.classDenot.parentTypes
      def replace(prev: Symbol, replacement: Symbol)(using Context): Unit = cls.classDenot.replace(prev, replacement)
      def superClass(using Context): Symbol = cls.classDenot.superClass
      def unforcedRegisteredCompanion(using Context): Symbol = cls.classDenot.unforcedRegisteredCompanion
  end ClassSymbol

  @sharable object NoSymbol extends Symbol(NoCoord, 0, 0) {
    override def compilationUnitInfo(using Context): CompilationUnitInfo | Null = CompilationUnitInfo(NoSource.file)
    override def recomputeDenot(lastd: SymDenotation)(using Context): SymDenotation = NoDenotation
  }

  NoDenotation // force it in order to set `denot` field of NoSymbol

  /** Makes all denotation operations available on symbols */
  implicit def toDenot(sym: Symbol)(using Context): SymDenotation = sym.denot

  /** Makes all class denotation operations available on class symbols */
  implicit def toClassDenot(cls: ClassSymbol)(using Context): ClassDenotation = cls.classDenot

  /** The Definitions object */
  def defn(using Context): Definitions = ctx.definitions

  /** The current class */
  def currentClass(using Context): ClassSymbol = ctx.owner.enclosingClass.asClass

  type MutableSymbolMap[T] = EqHashMap[Symbol, T]
  def MutableSymbolMap[T](): EqHashMap[Symbol, T] = EqHashMap[Symbol, T]()
  def MutableSymbolMap[T](initialCapacity: Int): EqHashMap[Symbol, T] = EqHashMap[Symbol, T](initialCapacity)

// ---- Symbol creation methods ----------------------------------

  /** Create a symbol from its fields (info may be lazy) */
  def newSymbol[N <: Name](using Context)(
      owner: Symbol,
      name: N,
      flags: FlagSet,
      info: Type,
      privateWithin: Symbol = NoSymbol,
      coord: Coord = NoCoord,
      nestingLevel: Int = ctx.nestingLevel): Symbol { type ThisName = N } = {
    val sym = new Symbol(coord, ctx.base.nextSymId, nestingLevel).asInstanceOf[Symbol { type ThisName = N }]
    val denot = SymDenotation(sym, owner, name, flags, info, privateWithin)
    sym.denot = denot
    sym
  }

  /** Create a class symbol from its non-info fields and a function
   *  producing its info (the produced info may be lazy).
   */
  def newClassSymbol(
      owner: Symbol,
      name: TypeName,
      flags: FlagSet,
      infoFn: ClassSymbol => Type,
      privateWithin: Symbol = NoSymbol,
      coord: Coord = NoCoord,
      compUnitInfo: CompilationUnitInfo | Null = null)(using Context): ClassSymbol
  = {
    val cls = new ClassSymbol(coord, compUnitInfo, ctx.base.nextSymId, ctx.nestingLevel)
    val denot = SymDenotation(cls, owner, name, flags, infoFn(cls), privateWithin)
    cls.denot = denot
    cls
  }

  /** Create a class symbol from its non-info fields and the fields of its info. */
  def newCompleteClassSymbol(
      owner: Symbol,
      name: TypeName,
      flags: FlagSet,
      parents: List[TypeRef],
      decls: Scope,
      selfInfo: Type = NoType,
      privateWithin: Symbol = NoSymbol,
      coord: Coord = NoCoord,
      compUnitInfo: CompilationUnitInfo | Null = null)(using Context): ClassSymbol =
    newClassSymbol(
        owner, name, flags,
        ClassInfo(owner.thisType, _, parents, decls, selfInfo),
        privateWithin, coord, compUnitInfo)

  /** Same as `newCompleteClassSymbol` except that `parents` can be a list of arbitrary
   *  types which get normalized into type refs and parameter bindings.
   */
  def newNormalizedClassSymbol(
      owner: Symbol,
      name: TypeName,
      flags: FlagSet,
      parentTypes: List[Type],
      selfInfo: Type = NoType,
      privateWithin: Symbol = NoSymbol,
      coord: Coord = NoCoord,
      compUnitInfo: CompilationUnitInfo | Null = null)(using Context): ClassSymbol = {
    def completer = new LazyType {
      def complete(denot: SymDenotation)(using Context): Unit = {
        val cls = denot.asClass.classSymbol
        val decls = newScope
        denot.info = ClassInfo(owner.thisType, cls, parentTypes.map(_.dealias), decls, selfInfo)
      }
    }
    newClassSymbol(owner, name, flags, completer, privateWithin, coord, compUnitInfo)
  }

  /** Same as the other `newNormalizedClassSymbol` except that `parents` can be a function returning a list of arbitrary
   *  types which get normalized into type refs and parameter bindings and annotations can be assigned in the completer.
   */
  def newNormalizedClassSymbol(
      owner: Symbol,
      name: TypeName,
      flags: FlagSet,
      parentTypes: Symbol => List[Type],
      selfInfo: Type,
      privateWithin: Symbol,
      annotations: List[Tree],
      coord: Coord,
      compUnitInfo: CompilationUnitInfo | Null)(using Context): ClassSymbol = {
    def completer = new LazyType {
      def complete(denot: SymDenotation)(using Context): Unit = {
        val cls = denot.asClass.classSymbol
        val decls = newScope
        val parents = parentTypes(cls).map(_.dealias)
        assert(parents.nonEmpty && !parents.head.typeSymbol.is(dotc.core.Flags.Trait), "First parent must be a class")
        denot.info = ClassInfo(owner.thisType, cls, parents, decls, selfInfo)
        denot.annotations = annotations.map(Annotations.Annotation(_))
      }
    }
    newClassSymbol(owner, name, flags, completer, privateWithin, coord, compUnitInfo)
  }

  def newRefinedClassSymbol(coord: Coord = NoCoord)(using Context): ClassSymbol =
    newCompleteClassSymbol(ctx.owner, tpnme.REFINE_CLASS, NonMember, parents = Nil, newScope, coord = coord)

  /** Create a module symbol with associated module class
   *  from its non-info fields and a function producing the info
   *  of the module class (this info may be lazy).
   */
  def newModuleSymbol(
      owner: Symbol,
      name: TermName,
      modFlags: FlagSet,
      clsFlags: FlagSet,
      infoFn: (TermSymbol, ClassSymbol) => Type, // typically a ModuleClassCompleterWithDecls
      privateWithin: Symbol = NoSymbol,
      coord: Coord = NoCoord,
      compUnitInfo: CompilationUnitInfo | Null = null)(using Context): TermSymbol
  = {
    val base = owner.thisType
    val modclsFlags = clsFlags | ModuleClassCreationFlags
    val modclsName = name.toTypeName.adjustIfModuleClass(modclsFlags)
    val module = newSymbol(
      owner, name, modFlags | ModuleValCreationFlags, NoCompleter, privateWithin, coord)
    val modcls = newClassSymbol(
      owner, modclsName, modclsFlags, infoFn(module, _), privateWithin, coord, compUnitInfo)
    module.info =
      if (modcls.isCompleted) TypeRef(owner.thisType, modcls)
      else new ModuleCompleter(modcls)
    module
  }

  /** Create a module symbol with associated module class
   *  from its non-info fields and the fields of the module class info.
   *  @param flags  The combined flags of the module and the module class
   *                These are masked with RetainedModuleValFlags/RetainedModuleClassFlags.
   */
  def newCompleteModuleSymbol(
      owner: Symbol,
      name: TermName,
      modFlags: FlagSet,
      clsFlags: FlagSet,
      parents: List[TypeRef],
      decls: Scope,
      privateWithin: Symbol = NoSymbol,
      coord: Coord = NoCoord,
      compUnitInfo: CompilationUnitInfo | Null = null)(using Context): TermSymbol =
    newModuleSymbol(
        owner, name, modFlags, clsFlags,
        (module, modcls) => ClassInfo(
          owner.thisType, modcls, parents, decls, TermRef(owner.thisType, module)),
        privateWithin, coord, compUnitInfo)

  /** Same as `newCompleteModuleSymbol` except that `parents` can be a list of arbitrary
   *  types which get normalized into type refs and parameter bindings.
   */
  def newNormalizedModuleSymbol(
      owner: Symbol,
      name: TermName,
      modFlags: FlagSet,
      clsFlags: FlagSet,
      parentTypes: List[Type],
      decls: Scope,
      privateWithin: Symbol = NoSymbol,
      coord: Coord = NoCoord,
      compUnitInfo: CompilationUnitInfo | Null = null)(using Context): TermSymbol = {
    def completer(module: Symbol) = new LazyType {
      def complete(denot: SymDenotation)(using Context): Unit = {
        val cls = denot.asClass.classSymbol
        val decls = newScope
        denot.info = ClassInfo(owner.thisType, cls, parentTypes.map(_.dealias), decls, TermRef(owner.thisType, module))
      }
    }
    newModuleSymbol(
        owner, name, modFlags, clsFlags,
        (module, modcls) => completer(module),
        privateWithin, coord, compUnitInfo)
  }

  /** Same as `newNormalizedModuleSymbol` except that `parents` can be a function returning a list of arbitrary
   *  types which get normalized into type refs and parameter bindings.
   */
  def newNormalizedModuleSymbol(
      owner: Symbol,
      name: TermName,
      modFlags: FlagSet,
      clsFlags: FlagSet,
      parentTypes: ClassSymbol => List[Type],
      decls: Scope,
      privateWithin: Symbol,
      coord: Coord,
      compUnitInfo: CompilationUnitInfo | Null)(using Context): TermSymbol = {
    def completer(module: Symbol) = new LazyType {
      def complete(denot: SymDenotation)(using Context): Unit = {
        val cls = denot.asClass.classSymbol
        val decls = newScope
        val parents = parentTypes(cls).map(_.dealias)
        assert(parents.nonEmpty && !parents.head.typeSymbol.is(dotc.core.Flags.Trait), "First parent must be a class")
        denot.info = ClassInfo(owner.thisType, cls, parents, decls, TermRef(owner.thisType, module))
      }
    }
    newModuleSymbol(
        owner, name, modFlags, clsFlags,
        (module, modcls) => completer(module),
        privateWithin, coord, compUnitInfo)
  }

  /** Create a package symbol with associated package class
   *  from its non-info fields and a lazy type for loading the package's members.
   */
  def newPackageSymbol(
      owner: Symbol,
      name: TermName,
      infoFn: (TermSymbol, ClassSymbol) => LazyType)(using Context): TermSymbol =
    newModuleSymbol(owner, name, PackageCreationFlags, PackageCreationFlags, infoFn)
  /** Create a package symbol with associated package class
   *  from its non-info fields its member scope.
   */
  def newCompletePackageSymbol(
      owner: Symbol,
      name: TermName,
      modFlags: FlagSet = EmptyFlags,
      clsFlags: FlagSet = EmptyFlags,
      decls: Scope = newScope(0))(using Context): TermSymbol =
    newCompleteModuleSymbol(
      owner, name,
      modFlags | PackageCreationFlags, clsFlags | PackageCreationFlags,
      Nil, decls)

  /** Define a new symbol associated with a Bind or pattern wildcard and, by default, make it gadt narrowable. */
  def newPatternBoundSymbol(
      name: Name,
      info: Type,
      span: Span,
      addToGadt: Boolean = true,
      flags: FlagSet = EmptyFlags)(using Context): Symbol = {
    val sym = newSymbol(ctx.owner, name, Case | flags, info, coord = span)
    if (addToGadt && name.isTypeName) ctx.gadtState.addToConstraint(sym)
    sym
  }

  /** Create a stub symbol that will issue a missing reference error
   *  when attempted to be completed.
   */
  def newStubSymbol(owner: Symbol, name: Name, compUnitInfo: CompilationUnitInfo | Null = null)(using Context): Symbol = {
    def stubCompleter = new StubInfo()
    val normalizedOwner = if (owner.is(ModuleVal)) owner.moduleClass else owner
    typr.println(s"creating stub for ${name.show}, owner = ${normalizedOwner.denot.debugString}, compilation unit = $compUnitInfo")
    typr.println(s"decls = ${normalizedOwner.unforcedDecls.toList.map(_.debugString).mkString("\n  ")}") // !!! DEBUG
    //if (base.settings.debug.value) throw new Error()
    val stub = name match {
      case name: TermName =>
        newModuleSymbol(normalizedOwner, name, EmptyFlags, EmptyFlags, stubCompleter, compUnitInfo = compUnitInfo)
      case name: TypeName =>
        newClassSymbol(normalizedOwner, name, EmptyFlags, stubCompleter, compUnitInfo = compUnitInfo)
    }
    stub
  }

  /** Create the local template dummy of given class `cls`.
   *  In a template
   *
   *     trait T { val fld: Int; { val x: int = 2 }; val fld2 = { val y = 2; y }}
   *
   *  the owner of `x` is the local dummy of the template. The owner of the local
   *  dummy is then the class of the template itself. By contrast, the owner of `y`
   *  would be `fld2`. There is a single local dummy per template.
   */
  def newLocalDummy(cls: Symbol, coord: Coord = NoCoord)(using Context): TermSymbol =
    newSymbol(cls, nme.localDummyName(cls), NonMember, NoType)

  /** Create an import symbol pointing back to given qualifier `expr`. */
  def newImportSymbol(owner: Symbol, expr: Tree, coord: Coord = NoCoord)(using Context): TermSymbol =
    newImportSymbol(owner, ImportType(expr), coord = coord)

  /** Create an import symbol with given `info`. */
  def newImportSymbol(owner: Symbol, info: Type, coord: Coord)(using Context): TermSymbol =
    newSymbol(owner, nme.IMPORT, Synthetic | NonMember, info, coord = coord)

  /** Create a class constructor symbol for given class `cls`. */
  def newConstructor(
      cls: ClassSymbol,
      flags: FlagSet,
      paramNames: List[TermName],
      paramTypes: List[Type],
      privateWithin: Symbol = NoSymbol,
      coord: Coord = NoCoord)(using Context): TermSymbol =
    newSymbol(cls, nme.CONSTRUCTOR, flags | Method, MethodType(paramNames, paramTypes, cls.typeRef), privateWithin, coord)

  /** Create an anonymous function symbol */
  def newAnonFun(owner: Symbol, info: Type, coord: Coord = NoCoord)(using Context): TermSymbol =
    newSymbol(owner, nme.ANON_FUN, Synthetic | Method, info, coord = coord)

  /** Create an empty default constructor symbol for given class `cls`. */
  def newDefaultConstructor(cls: ClassSymbol)(using Context): TermSymbol =
    newConstructor(cls, EmptyFlags, Nil, Nil)

  def newLazyImplicit(info: Type, coord: Coord = NoCoord)(using Context): TermSymbol =
    newSymbol(ctx.owner, LazyImplicitName.fresh(), EmptyFlags, info, coord = coord)

  /** Create a symbol representing a selftype declaration for class `cls`. */
  def newSelfSym(
      cls: ClassSymbol,
      name: TermName = nme.WILDCARD,
      selfInfo: Type = NoType)(using Context): TermSymbol =
    newSymbol(cls, name, SelfSymFlags, selfInfo.orElse(cls.classInfo.selfType), coord = cls.coord)

  /** Create new type parameters with given owner, names, and flags.
   *  @param boundsFn  A function that, given type refs to the newly created
   *                   parameters returns a list of their bounds.
   */
  def newTypeParams(
    owner: Symbol,
    names: List[TypeName],
    flags: FlagSet,
    boundsFn: List[TypeRef] => List[Type])(using Context): List[TypeSymbol] = {

    val tparamBuf = new mutable.ListBuffer[TypeSymbol]
    val trefBuf = new mutable.ListBuffer[TypeRef]
    for (name <- names) {
      val tparam = newSymbol(
        owner, name, flags | owner.typeParamCreationFlags, NoType, coord = owner.coord)
      tparamBuf += tparam
      trefBuf += TypeRef(owner.thisType, tparam)
    }
    val tparams = tparamBuf.toList
    val bounds = boundsFn(trefBuf.toList)
    for (tparam, bound) <- tparams.lazyZip(bounds) do
      tparam.info = bound
    tparams
  }

  /** Create a new skolem symbol. This is not the same as SkolemType, even though the
   *  motivation (create a singleton referencing to a type) is similar.
   */
  def newSkolem(owner: Symbol, tp: Type)(using Context): TermSymbol =
    newSymbol(owner, nme.SKOLEM, SyntheticArtifact | NonMember | Permanent, tp)

  def newErrorSymbol(owner: Symbol, name: Name, msg: Message)(using Context): Symbol = {
    val errType = ErrorType(msg)
    newSymbol(owner, name, SyntheticArtifact,
        if (name.isTypeName) TypeAlias(errType) else errType)
  }

  /** Map given symbols, subjecting their attributes to the mappings
   *  defined in the given TreeTypeMap `ttmap`.
   *  Cross symbol references are brought over from originals to copies.
   *  Do not copy any symbols if all attributes of all symbols stay the same
   *  and mapAlways is false.
   */
  def mapSymbols(originals: List[Symbol], ttmap: TreeTypeMap, mapAlways: Boolean = false)(using Context): List[Symbol] =
    if (originals.forall(sym =>
        (ttmap.mapType(sym.info) eq sym.info) &&
        !(ttmap.oldOwners contains sym.owner)) && !mapAlways)
      originals
    else {
      val copies: List[Symbol] = for (original <- originals) yield
        val odenot = original.denot
        original.copy(
          owner = ttmap.mapOwner(odenot.owner),
          flags = odenot.flags &~ Touched,
          info = NoCompleter,
          privateWithin = ttmap.mapOwner(odenot.privateWithin),
          coord = original.coord)
      val ttmap1 = ttmap.withSubstitution(originals, copies)
      originals.lazyZip(copies) foreach { (original, copy) =>
        val odenot = original.denot
        val completer = new LazyType:

          def complete(denot: SymDenotation)(using Context): Unit =

            val oinfo = original.info match
              case ClassInfo(pre, _, parents, decls, selfInfo) =>
                assert(original.isClass)
                val parents1 = parents.mapConserve(ttmap.mapType)
                val otypeParams = original.typeParams
                if otypeParams.isEmpty then
                  ClassInfo(pre, copy.asClass, parents1, decls.cloneScope, selfInfo)
                else
                  // copy type params, enter other definitions unchanged
                  // type parameters need to be copied early, since other type
                  // computations depend on them.
                  val decls1 = newScope
                  val newTypeParams = mapSymbols(original.typeParams, ttmap1, mapAlways = true)
                  newTypeParams.foreach(decls1.enter)
                  for sym <- decls do if !sym.is(TypeParam) then decls1.enter(sym)
                  val parents2 = parents1.map(_.substSym(otypeParams, newTypeParams))
                  val selfInfo1 = selfInfo match
                    case selfInfo: Type => selfInfo.substSym(otypeParams, newTypeParams)
                    case _ => selfInfo
                  ClassInfo(pre, copy.asClass, parents2, decls1, selfInfo1)
              case oinfo => oinfo

            denot.info = oinfo // needed as otherwise we won't be able to go from Sym -> parents & etc
                               // Note that this is a hack, but hack commonly used in Dotty
                               // The same thing is done by other completers all the time
            denot.info = ttmap1.mapType(oinfo)
            denot.annotations = odenot.annotations.mapConserve(ttmap1.apply)

        end completer

        copy.info = completer
        copy.denot match
          case cd: ClassDenotation =>
            cd.registeredCompanion = original.registeredCompanion.subst(originals, copies)
          case _ =>
      }

      copies.foreach(_.ensureCompleted()) // avoid memory leak

      // Update Child annotations of classes encountered previously to new values
      // if some child is among the mapped symbols
      for orig <- ttmap1.substFrom do
        if orig.is(Sealed) && orig.children.exists(originals.contains) then
          val sealedCopy = orig.subst(ttmap1.substFrom, ttmap1.substTo)
          sealedCopy.annotations = sealedCopy.annotations.mapConserve(ttmap1.apply)

      copies
    }

  /** Matches lists of term symbols, including the empty list.
   *  All symbols in the list are assumed to be of the same kind.
   */
  object TermSymbols:
    def unapply(xs: List[Symbol])(using Context): Option[List[TermSymbol]] = xs match
      case (x: Symbol) :: _ if x.isType => None
      case _ => Some(xs.asInstanceOf[List[TermSymbol]])

  /** Matches lists of type symbols, excluding the empty list.
   *  All symbols in the list are assumed to be of the same kind.
   */
  object TypeSymbols:
    def unapply(xs: List[Symbol])(using Context): Option[List[TypeSymbol]] = xs match
      case (x: Symbol) :: _ if x.isType => Some(xs.asInstanceOf[List[TypeSymbol]])
      case _ => None

  type DontUseSymbolOnSymbol

// ----- Locating predefined symbols ----------------------------------------

  def requiredPackage(path: PreName)(using Context): TermSymbol = {
    val name = path.toTermName
    staticRef(name, isPackage = true).requiredSymbol("package", name)(_.is(Package)).asTerm
  }

  def requiredPackageRef(path: PreName)(using Context): TermRef = requiredPackage(path).termRef

  def requiredClass(path: PreName)(using Context): ClassSymbol = {
    val name = path.toTypeName
    staticRef(name).requiredSymbol("class", name)(_.isClass) match {
      case cls: ClassSymbol => cls
      case sym => defn.AnyClass
    }
  }

  def requiredClass[T](using evidence: ClassTag[T], ctx: Context): Symbol =
    requiredClass(evidence.runtimeClass.getName)

  def requiredClassRef(path: PreName)(using Context): TypeRef = requiredClass(path).typeRef

  /** Get ClassSymbol if class is either defined in current compilation run
   *  or present on classpath. Returns NoSymbol otherwise.
   */
  def getClassIfDefined(path: PreName)(using Context): Symbol =
    staticRef(path.toTypeName, generateStubs = false)
      .disambiguate(_.isClass).symbol

  /** Get a List of ClassSymbols which are either defined in current compilation
   *  run or present on classpath.
   */
  def getClassesIfDefined(paths: List[PreName])(using Context): List[ClassSymbol] =
    paths.map(getClassIfDefined).filter(_.exists).map(_.asInstanceOf[ClassSymbol])

  /** Get ClassSymbol if package is either defined in current compilation run
   *  or present on classpath. Returns NoSymbol otherwise.
   */
  def getPackageClassIfDefined(path: PreName)(using Context): Symbol =
    staticRef(path.toTypeName, isPackage = true, generateStubs = false)
      .disambiguate(_.is(PackageClass)).symbol

  def requiredModule(path: PreName)(using Context): TermSymbol = {
    val name = path.toTermName
    staticRef(name).requiredSymbol("object", name)(_.is(Module)).asTerm
  }

  /** Get module symbol if the module is either defined in current compilation run
   *  or present on classpath. Returns NoSymbol otherwise.
   */
  def getModuleIfDefined(path: PreName)(using Context): Symbol =
    staticRef(path.toTermName, generateStubs = false)
      .disambiguate(_.is(Module)).symbol

  def requiredModuleRef(path: PreName)(using Context): TermRef = requiredModule(path).termRef

  def requiredMethod(path: PreName)(using Context): TermSymbol = {
    val name = path.toTermName
    staticRef(name).requiredSymbol("method", name)(_.is(Method)).asTerm
  }

  def requiredMethodRef(path: PreName)(using Context): TermRef = requiredMethod(path).termRef
}
