package dotty.tools.dotc
package sbt

import java.nio.file.Path
import java.util.EnumSet
import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Decorators.*
import dotty.tools.dotc.core.Flags.*
import dotty.tools.dotc.core.NameOps.*
import dotty.tools.dotc.core.Names.*
import dotty.tools.dotc.core.StdNames.{nme, str}
import dotty.tools.dotc.core.Phases.*
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.core.Denotations.StaleSymbol
import dotty.tools.dotc.core.Types.*
import dotty.tools.dotc.typer.Applications.*
import dotty.tools.dotc.typer.Typer
import dotty.tools.dotc.util.{NoSourcePosition, SrcPos}
import dotty.tools.{io, printOnAssertionError}
import dotty.tools.io.AbstractFile
import xsbti.UseScope
import xsbti.api.DependencyContext
import xsbti.api.DependencyContext.*

import scala.jdk.CollectionConverters.*
import scala.collection.mutable
import scala.io.Codec

/** This phase collects information on classes' dependencies for sbt.
 *  For Scala sources, they are sent in `Inlining`, after the dependencies of inlined code are added.
 *
 *  This is used by sbt for incremental recompilation. Briefly, when a file
 *  changes sbt will recompile it, if its API has changed (determined by what
 *  `ExtractAPI` sent) then sbt will determine which reverse-dependencies
 *  (determined by what `ExtractDependencies` sent) of the API have to be
 *  recompiled depending on what changed.
 *
 *  See the documentation of `ExtractDependenciesCollector`, `ExtractAPI`,
 *  `ExtractAPICollector` and
 *  http://www.scala-sbt.org/0.13/docs/Understanding-Recompilation.html for more
 *  information on how sbt incremental compilation works.
 *
 *  The following flags affect this phase:
 *   -Yforce-sbt-phases
 *
 *  @see ExtractAPI
 */
class ExtractDependencies extends Phase {
  import ExtractDependencies.*

  override def phaseName: String = ExtractDependencies.name

  override def description: String = ExtractDependencies.description

  override def isRunnable(using Context): Boolean = {
    super.isRunnable && ctx.runZincPhases
  }

  // Check no needed. Does not transform trees
  override def isCheckable: Boolean = false

  // when `-Xjava-tasty` is set we actually want to run this phase on Java sources
  override def skipIfJava(using Context): Boolean = false

  // This phase should be run directly after `Frontend`, if it is run after
  // `PostTyper`, some dependencies will be lost because trees get simplified.
  // See the scripted test `constants` for an example where this matters.
  // TODO: Add a `Phase#runsBefore` method ?

  protected def run(using Context): Unit = {
    val unit = ctx.compilationUnit
    val rec = unit.depRecorder
    val collector = ExtractDependenciesCollector(rec)
    collector.traverse(unit.tpdTree)
    lazy val inlineCallCollector = InlineCallDependenciesCollector(rec)
    for (owner, call, body) <- rec.inlineCallsInTyper do
      inContext(ctx.withOwner(owner)):
        inlineCallCollector.record(call)
        recordInlineBody(call.symbol, body, inlineCallCollector)
    rec.inlineCallsInTyper.clear()
    // Java units are normally dropped after typer, so don't reach here.
    // With `-Xjava-tasty`, they do reach here, but they don't reach `Inlining`, where dependencies
    // are reported to zinc. So do that here for Java units.
    if unit.typedAsJava then rec.sendToZinc()
  }
}

object ExtractDependencies {
  val name: String = "sbt-deps"
  val description: String = "collects information on classes' dependencies for sbt"

  /** Construct String name for the given sym.
   * See https://github.com/sbt/zinc/blob/v1.9.6/internal/zinc-apiinfo/src/main/scala/sbt/internal/inc/ClassToAPI.scala#L86-L99
   *
   * For a Java nested class M of a class C returns C's canonical name + "." + M's simple name.
   */
  def classNameAsString(sym: Symbol)(using Context): String =
    def isJava(sym: Symbol)(using Context): Boolean =
      Option(sym.source) match
        case Some(src) => src.toString.endsWith(".java")
        case None      => false
    def classNameAsString0(sym: Symbol)(using Context): String =
      sym.fullName.stripModuleClassSuffix.toString
    def javaClassNameAsString(sym: Symbol)(using Context): String =
      if sym.owner.isClass && !sym.owner.isEffectiveRoot then
        javaClassNameAsString(sym.owner) + "." + sym.name.stripModuleClassSuffix.toString
      else classNameAsString0(sym)
    if isJava(sym) then javaClassNameAsString(sym)
    else classNameAsString0(sym)

  /** Record the dependencies of the inline call `call`, which is about to be expanded
   *  to the body `body` of the called method.
   *
   *  The expansion can drop references that determined it, for example by constant folding,
   *  so the class containing the call has to depend on everything the call and the body refer to.
   */
  def recordInlineCall(call: tpd.Tree, body: tpd.Tree)(using Context): Unit =
    if ctx.runZincPhases then
      if ctx.isAfterTyper then
        // A call written in source was traversed by `ExtractDependencies`, or as part of an inline body.
        // Calls that only exist after typer, like the ones in macro expansions, are not recorded.
        recordInlineBody(call.symbol, body, InlineCallDependenciesCollector(ctx.compilationUnit.depRecorder))
      else
        // Leave it to `ExtractDependencies`: types might not be fully inferred yet,
        // and traversing them could force symbols that are being completed.
        ctx.compilationUnit.depRecorder.inlineCallsInTyper += ((ctx.owner, call, body))

  private def recordInlineBody(method: Symbol, body: tpd.Tree, collector: => InlineCallDependenciesCollector)(using Context): Unit =
    if ctx.compilationUnit.depRecorder.addInlinedMethod(method) then
      collector.record(body)

  /** Report an internal error in incremental compilation. */
  def internalError(msg: => String, pos: SrcPos = NoSourcePosition)(using Context): Unit =
    report.error(em"Internal error in the incremental compiler while compiling ${ctx.compilationUnit.source}: $msg", pos)
}

/** Extract the dependency information of a compilation unit.
 *
 *  This extracts the symbol dependencies in the written code.
 *  There are further extractions performed in the Inlining phase later.
 *
 *  To understand why we track the used names see the section "Name hashing
 *  algorithm" in http://www.scala-sbt.org/0.13/docs/Understanding-Recompilation.html
 *  To understand why we need to track dependencies introduced by inheritance
 *  specially, see the subsection "Dependencies introduced by member reference and
 *  inheritance" in the "Name hashing algorithm" section.
 */
private class ExtractDependenciesCollector(rec: DependencyRecorder) extends AbstractExtractDependenciesCollector(rec):
  import tpd.*

  /** Traverse the tree of a source file and record the dependencies and used names which
   *  can be retrieved using DependencyRecorder.
   */
  override def traverse(tree: Tree)(using Context): Unit =
    printOnAssertionError(i"assertion failed while traversing $tree"):
      recordTree(tree)

      recordInlineCallArgs(tree)
        
      tree match
        case tree: Inlined if !tree.inlinedFromOuterScope =>
          // The inlined call is normally ignored by TreeTraverser but we need to
          // record it as a dependency
          traverse(tree.call)
          // traverseChildren(tree)
        case vd: ValDef if vd.symbol.is(ModuleVal) =>
          // Don't visit module val
        case t: Template if t.symbol.owner.is(ModuleClass) =>
          // Don't visit self type of module class
          traverse(t.constr)
          t.parents.foreach(traverse)
          t.body.foreach(traverse)
        case _ =>
          traverseChildren(tree)
end ExtractDependenciesCollector

/** Records the dependencies of inline calls and of the bodies they expand to. */
private class InlineCallDependenciesCollector(rec: DependencyRecorder) extends ExtractDependenciesCollector(rec):
  private var callCtx: Context = NoContext

  /** Record the dependencies of `tree`, which is either an inline call or the body it expands to.
   *  All of them are attributed to the owner of the call, which is the owner of the given context,
   *  including the ones of definitions nested in the body.
   */
  def record(tree: tpd.Tree)(using Context): Unit =
    callCtx = ctx
    traverse(tree)

  override def traverse(tree: tpd.Tree)(using Context): Unit =
    super.traverse(tree)(using callCtx)

  // The parameters and local definitions of an inline method are copied to the call site
  override protected def ignoreDependency(sym: Symbol)(using Context): Boolean =
    super.ignoreDependency(sym) || sym.isLocal

/** Extract the dependency information of a compilation unit.
 *
 *  To understand why we track the used names see the section "Name hashing
 *  algorithm" in http://www.scala-sbt.org/0.13/docs/Understanding-Recompilation.html
 *  To understand why we need to track dependencies introduced by inheritance
 *  specially, see the subsection "Dependencies introduced by member reference and
 *  inheritance" in the "Name hashing algorithm" section.
 */
trait AbstractExtractDependenciesCollector(rec: DependencyRecorder) extends tpd.TreeTraverser { thisTreeTraverser =>
  import tpd.*

  private def addMemberRefDependency(sym: Symbol)(using Context): Unit =
    if (!ignoreDependency(sym)) {
      rec.addUsedName(sym)
      // packages have class symbol. Only record them as used names but not dependency
      if (!sym.is(Package)) {
        val enclOrModuleClass = if (sym.is(ModuleVal)) sym.moduleClass else sym.enclosingClass
        assert(enclOrModuleClass.isClass, s"$enclOrModuleClass, $sym")

        rec.addClassDependency(enclOrModuleClass, DependencyByMemberRef)
      }
    }

  private def addInheritanceDependency(parent: Symbol, context: DependencyContext)(using Context): Unit =
    if !ignoreDependency(parent) then
      rec.addClassDependency(parent, context)

  private def addInheritanceDependencies(tree: Closure)(using Context): Unit =
    // If the tpt is empty, this is a non-SAM lambda, so no need to register
    // an inheritance relationship.
    if !tree.tpt.isEmpty then
      addInheritanceDependency(tree.tpt.tpe.classSymbol, LocalDependencyByInheritance)

  private def addInheritanceDependencies(tree: Template)(using Context): Unit =
    if (tree.parents.nonEmpty) {
      val depContext = depContextOf(tree.symbol.owner)
      for parent <- tree.parents do
        addInheritanceDependency(parent.tpe.classSymbol, depContext)
    }

  // Only reference DependencyByMacroExpansion if it an be found on the classpath,
  // as it was added later to the zinc.apiinfo DependencyContext enum
  // e.g. pre 1.10.x sbt would throw java.lang.NoSuchFieldError errors here
  lazy val allowsDependencyByMacroExpansion =
    classOf[DependencyContext].getFields().exists(_.getName() == "DependencyByMacroExpansion")

  private def addMacroDependency(trees: List[Tree])(using Context): Unit =
    if (allowsDependencyByMacroExpansion) {
      val traverser = new TypeDependencyTraverser {
        def addDependency(symbol: Symbol) =
          if (!ignoreDependency(symbol)) {
            val enclOrModuleClass = if (symbol.is(ModuleVal)) symbol.moduleClass else symbol.enclosingClass
            assert(enclOrModuleClass.isClass, s"$enclOrModuleClass, $symbol")

            rec.addClassDependency(enclOrModuleClass, DependencyByMacroExpansion)
          }
      }
      trees.foreach(tree => traverser.traverse(tree.tpe))
    }

  private def depContextOf(cls: Symbol)(using Context): DependencyContext =
    if cls.isLocal then LocalDependencyByInheritance
    else DependencyByInheritance

  protected def ignoreDependency(sym: Symbol)(using Context): Boolean =
    try
      !sym.exists ||
      sym.isAbsent(canForce = false) || // ignore dependencies that have a symbol but do not exist.
                                        // e.g. java.lang.Object companion object
      sym.isEffectiveRoot ||
      sym.isAnonymousFunction ||
      sym.isAnonymousClass
    catch case ex: StaleSymbol =>
      // can happen for constructor proxies. Test case is pos-macros/i13532.
      true

  protected def recordInlineCallArgs(tree: Tree)(using Context) =
    tree match
      case TypeApply(fun, args) if fun.symbol.is(Inline) =>
        addMacroDependency(args)
      case _ =>

  protected def recordTree(tree: Tree)(using Context): Unit =
    tree match
      case Match(selector, _) =>
        addPatMatDependency(selector.tpe)
      case Import(expr, selectors) =>
        def lookupImported(name: Name) =
          expr.tpe.member(name).symbol
        def addImported(name: Name) = {
          // importing a name means importing both a term and a type (if they exist)
          addMemberRefDependency(lookupImported(name.toTermName))
          addMemberRefDependency(lookupImported(name.toTypeName))
        }
        for sel <- selectors if !sel.isWildcard do
          addImported(sel.name)
          if sel.rename != sel.name then
            rec.addUsedRawName(sel.rename)
      case exp @ Export(expr, selectors) =>
        val dep = expr.tpe.classSymbol
        if dep.exists && selectors.exists(_.isWildcard) then
          // If an export is a wildcard, that means that the enclosing class
          // has forwarders to all the applicable signatures in `dep`,
          // those forwarders will cause member/type ref dependencies to be
          // recorded. However, if `dep` adds more members with new names,
          // there has been no record that the enclosing class needs to
          // recompile to capture the new members. We add an
          // inheritance dependency in the presence of wildcard exports
          // to ensure all new members of `dep` are forwarded to.
          val depContext = depContextOf(ctx.owner.lexicallyEnclosingClass)
          rec.addClassDependency(dep, depContext)
      case t: Literal =>
        // A constant adapted to another type is replaced by a literal
        t.getAttachment(Typer.AdaptedTree).foreach(traverse)
      case t: TypeTree =>
        addTypeDependency(t.tpe)
      case ref: RefTree =>
        addMemberRefDependency(ref.symbol)
        addTypeDependency(ref.tpe)
      case t: Closure =>
        addInheritanceDependencies(t)
      case t: Template =>
        addInheritanceDependencies(t)
      case UnApply(fun, _, _) =>
        // PatternMatcher (which runs after this phase) lowers case-class patterns
        // to direct product-selector calls (_1, _2, …) or case-accessor calls.
        // Those calls are never present in the typed tree seen here, so they would
        // not normally be recorded as used names.

        // Always record both unapply and unapplySeq on the extractor so that adding
        // one alongside the other triggers recompilation.  The typer tries unapply
        // first and falls back to unapplySeq (see trySelectUnapply); if the set of
        // available methods changes the winner can change.  The class dependency on
        // the extractor owner is already established by traversal of `fun`.
        rec.addUsedRawName(nme.unapply)
        rec.addUsedRawName(nme.unapplySeq)

        // For a *synthetic* case-class unapply (`def unapply(x: C): C = x`), record
        // the primary constructor of C.  Its zinc-mangled name (`C;init;`) encodes
        // the full parameter list: any change to parameter types, arity, or names
        // changes the name hash and triggers recompilation.
        val linkedCls = fun.symbol.owner.linkedClass
        if fun.symbol.is(Synthetic) && linkedCls.is(Case) then
          addMemberRefDependency(linkedCls.primaryConstructor)
        else
          // For other extractors that return a product type, record the _N selectors
          // so that return-type changes trigger recompilation.  Also record the
          // selector one past the current arity (_N+1) so that a new member being
          // added to the product type is detected.  The class dependency needed to
          // make that raw-name watch effective is established by the selector loop.
          val selectors = productSelectors(fun.tpe.widen.finalResultType)
          selectors.foreach(addMemberRefDependency)
          if selectors.nonEmpty then
            rec.addUsedRawName(nme.selectorName(selectors.length))
      case _ => ()

  /**Reused EqHashSet, safe to use as each TypeDependencyTraverser is used atomically
   * Avoid cycles by remembering both the types (testcase:
   * tests/run/enum-values.scala) and the symbols of named types (testcase:
   * tests/pos-java-interop/i13575) we've seen before.
   */
  private val scratchSeen = new util.EqHashSet[Symbol | Type](128)

  /** Traverse a used type and record all the dependencies we need to keep track
   *  of for incremental recompilation.
   *
   *  As a motivating example, given a type `T` defined as:
   *
   *    type T >: L <: H
   *    type L <: A1
   *    type H <: B1
   *    class A1 extends A0
   *    class B1 extends B0
   *
   *  We need to record a dependency on `T`, `L`, `H`, `A1`, `B1`. This is
   *  necessary because the API representation that `ExtractAPI` produces for
   *  `T` just refers to the strings "L" and "H", it does not contain their API
   *  representation. Therefore, the name hash of `T` does not change if for
   *  example the definition of `L` changes.
   *
   *  We do not need to keep track of superclasses like `A0` and `B0` because
   *  the API representation of a class (and therefore its name hash) already
   *  contains all necessary information on superclasses.
   *
   *  A natural question to ask is: Since traversing all referenced types to
   *  find all these names is costly, why not change the API representation
   *  produced by `ExtractAPI` to contain that information? This way the name
   *  hash of `T` would change if any of the types it depends on change, and we
   *  would only need to record a dependency on `T`. Unfortunately there is no
   *  simple answer to the question "what does T depend on?" because it depends
   *  on the prefix and `ExtractAPI` does not compute types as seen from every
   *  possible prefix, the documentation of `ExtractAPI` explains why.
   *
   *  The tests in sbt `types-in-used-names-a`, `types-in-used-names-b`,
   *  `as-seen-from-a` and `as-seen-from-b` rely on this.
   */
  private abstract class TypeDependencyTraverser(using Context) extends TypeTraverser() {
    protected def addDependency(symbol: Symbol): Unit

    scratchSeen.clear(resetToInitial = false)

    def traverse(tp: Type): Unit = if scratchSeen.add(tp) then {
      tp match {
        case tp: NamedType =>
          val sym = tp.symbol
          if !sym.is(Package) && scratchSeen.add(sym) then
            addDependency(sym)
            if !sym.isClass then traverse(tp.info)
            traverse(tp.prefix)
        case tp: ThisType =>
          traverse(tp.underlying)
        case tp: ConstantType =>
          traverse(tp.underlying)
        case tp: ParamRef =>
          traverse(tp.underlying)
        case _ =>
          traverseChildren(tp)
      }
    }
  }

  def addTypeDependency(tpe: Type)(using Context): Unit = {
    val traverser = new TypeDependencyTraverser {
      def addDependency(symbol: Symbol) = addMemberRefDependency(symbol)
    }
    traverser.traverse(tpe)
  }

  def addPatMatDependency(tpe: Type)(using Context): Unit = {
    val traverser = new TypeDependencyTraverser {
      def addDependency(symbol: Symbol) =
        if (!ignoreDependency(symbol) && symbol.is(Sealed)) {
          rec.addUsedName(symbol, includeSealedChildren = true)
        }
    }
    traverser.traverse(tpe)
  }
}

/** Record dependencies using `addUsedName`/`addClassDependency` and inform Zinc using `sendToZinc()`.
 *
 *  Note: As an alternative design choice, we could directly call the appropriate
 *  callback as we record each dependency, this way we wouldn't need to record
 *  them locally and we could get rid of `sendToZinc()`, but this may be less
 *  efficient since it would mean calling `classNameAsString` on each call
 *  to `addUsedName` rather than once per class.
 */
class DependencyRecorder {
  import ExtractDependencies.*

  /** A map from a non-local class to the names and classes it uses, this does not include
   *  names which are only defined and not referenced.
   */
  def foundDeps: util.ReadOnlyMap[Symbol, FoundDepsInClass] = _foundDeps

  /** Record a reference to the name of `sym` from the current non-local
   *  enclosing class.
   *
   *  @param includeSealedChildren  See documentation of `addUsedRawName`.
   */
  def addUsedName(sym: Symbol, includeSealedChildren: Boolean = false)(using Context): Unit =
    addUsedRawName(sym.zincMangledName, includeSealedChildren)

  /** Record a reference to `name` from the current non-local enclosing class (aka, "from class").
   *
   *  Most of the time, prefer to use `addUsedName` which takes
   *  care of name mangling.
   *
   *  Zinc will use this information to invalidate the current non-local
   *  enclosing class if something changes in the set of definitions named
   *  `name` among the possible dependencies of the from class.
   *
   *  @param includeSealedChildren  If true, the addition or removal of children
   *                                to a sealed class called `name` will also
   *                                invalidate the from class.
   *                                Note that this only has an effect if zinc's
   *                                `IncOptions.useOptimizedSealed` is enabled,
   *                                otherwise the addition or removal of children
   *                                always lead to invalidation.
   *
   *  TODO: If the compiler reported to zinc all usages of
   *  `SymDenotation#{children,sealedDescendants}` (including from macro code),
   *  we should be able to turn `IncOptions.useOptimizedSealed` on by default
   *  safely.
   */
  def addUsedRawName(name: Name, includeSealedChildren: Boolean = false)(using Context): Unit = {
    val lastFoundCache = resolveDependencyFromClass
    if (lastFoundCache != null) {
      lastFoundCache.recordName(name, includeSealedChildren)
    }
  }

  // The two possible value of `UseScope`. To avoid unnecessary allocations,
  // we use vals here, but that means we must be careful to never mutate these sets.
  private val DefaultScopes = EnumSet.of(UseScope.Default)
  private val PatMatScopes = EnumSet.of(UseScope.Default, UseScope.PatMatTarget)

  /** An object that maintain the set of used names and class dependencies from within a class */
  final class FoundDepsInClass {
    /** Each key corresponds to a name used in the class. To understand the meaning
     *  of the associated value, see the documentation of parameter `includeSealedChildren`
     *  of `addUsedRawName`.
     */
    private val _names = mutable.Map.empty[Name, DefaultScopes.type | PatMatScopes.type]

    /** Each key corresponds to a class dependency used in the class.
     */
    private val _classes = util.EqHashMap[Symbol, EnumSet[DependencyContext]]()

    /** The inline methods that have a call expanded in the class. */
    private val _inlinedMethods = util.EqHashSet[Symbol]()

    private[DependencyRecorder] def addInlinedMethod(sym: Symbol): Boolean = _inlinedMethods.add(sym)

    def addDependency(fromClass: Symbol, context: DependencyContext): Unit =
      val set = _classes.getOrElseUpdate(fromClass, EnumSet.noneOf(classOf[DependencyContext]))
      set.add(context)

    def classes: Iterator[(Symbol, EnumSet[DependencyContext])] = _classes.iterator

    def names: Iterator[(Name, EnumSet[UseScope])] = _names.iterator

    private[DependencyRecorder] def recordName(name: Name, includeSealedChildren: Boolean): Unit = {
      if (includeSealedChildren)
        _names(name) = PatMatScopes
      else
        _names.getOrElseUpdate(name, DefaultScopes)
    }

    def namesString: String = {
      val builder = new StringBuilder
      val sortedNames = names.iterator.map((name, scopes) => (name.mangledString, scopes)).toList.sortBy(_._1)
      sortedNames.foreach { case (mangledName, scopes) =>
        builder.append(mangledName)
        builder.append(" in [")
        scopes.forEach(scope => builder.append(scope.toString))
        builder.append("]")
        builder.append(", ")
      }
      builder.toString()
    }

    def classesString: String = {
      val builder = new StringBuilder
      val sortedClasses = names.iterator.map((clazz, scopes) => (clazz.toString, scopes)).toList.sortBy(_._1)
      sortedClasses.foreach { case (clazzName, scopes) =>
        builder.append(clazzName)
        builder.append(" in [")
        scopes.forEach(scope => builder.append(scope.toString))
        builder.append("]")
        builder.append(", ")
      }
      builder.toString()
    }
  }

  /** Record that a call to the inline method `sym` is expanded in the current
   *  non-local enclosing class.
   *
   *  @return  false if that was already recorded or if there is no such class
   */
  def addInlinedMethod(sym: Symbol)(using Context): Boolean =
    val lastFoundCache = resolveDependencyFromClass
    lastFoundCache != null && lastFoundCache.addInlinedMethod(sym)

  /** The inline calls expanded by typer, each with its owner and the body it was expanded to. */
  private[sbt] val inlineCallsInTyper = mutable.ListBuffer.empty[(Symbol, tpd.Tree, tpd.Tree)]

  /** Record a dependency to the class `to` in a given `context`
   *  from the current non-local enclosing class.
  */
  def addClassDependency(toClass: Symbol, context: DependencyContext)(using Context): Unit =
    val lastFoundCache = resolveDependencyFromClass
    if (lastFoundCache != null)
      lastFoundCache.addDependency(toClass, context)

  private val _foundDeps = new util.EqHashMap[Symbol, FoundDepsInClass]

  /** Send the collected dependency information to Zinc and clear the local caches. */
  def sendToZinc()(using Context): Unit =
    if ctx.settings.YdumpSbtInc.value then dumpInc()
    ctx.withIncCallback: cb =>
      val siblingClassfiles = mutable.Map.empty[AbstractFile, Path]
      _foundDeps.iterator.foreach:
        case (clazz, foundDeps) =>
          val className = classNameAsString(clazz)
          foundDeps.names.foreach: (usedName, scopes) =>
            cb.usedName(className, usedName.toString, scopes)
          for (toClass, deps) <- foundDeps.classes do
            for dep <- deps.asScala do
              recordClassDependency(cb, clazz, toClass, dep, siblingClassfiles)
    clear()

  /** Write the dependencies to a `.inc` file next to the source, for `-Ydump-sbt-inc`. */
  private def dumpInc()(using Context): Unit =
    ctx.compilationUnit.source.jfile.ifPresent(jpath => {
      val sortedDeps = _foundDeps.iterator.map { case (clazz, found) => (clazz.toString, found) }.toList.sortBy(_._1)
      val pw = io.File(jpath.toPath)(using Codec.UTF8).changeExtension(io.FileExtension.Inc).toFile.printWriter()
      try
        pw.println("Used Names:")
        pw.println("===========")
        sortedDeps.foreach { case (clazz, found) => pw.println(s"$clazz: ${found.classesString}") }
        pw.println()
        pw.println("Dependencies:")
        pw.println("=============")
        sortedDeps.foreach { case (clazz, found) => pw.println(s"$clazz: ${found.namesString}") }
      finally pw.close()
    })

   /** Clear all state. */
  def clear(): Unit =
    _foundDeps.clear()
    inlineCallsInTyper.clear()
    lastOwner = NoSymbol
    lastDepSource = NoSymbol
    lastFoundCache = null
    _responsibleForImports = NoSymbol

  /** Handles dependency on given symbol by trying to figure out if represents a term
   *  that is coming from either source code (not necessarily compiled in this compilation
   *  run) or from class file and calls respective callback method.
   */
  private def recordClassDependency(cb: interfaces.IncrementalCallback, fromClass: Symbol, toClass: Symbol,
      depCtx: DependencyContext, siblingClassfiles: mutable.Map[AbstractFile, Path])(using Context): Unit = {
    val fromClassName = classNameAsString(fromClass)
    val sourceFile = ctx.compilationUnit.source

    /**For a `.tasty` file, constructs a sibling class to the `jpath`.
     * Does not validate if it exists as a real file.
     *
     * Because classpath scanning looks for tasty files first, `dep.fromClass` will be
     * associated to a `.tasty` file. However Zinc records all dependencies either based on `.jar` or `.class` files,
     * where classes are in directories on the filesystem.
     *
     * So if the dependency comes from an upstream `.tasty` file and it was not packaged in a jar, then
     * we need to call this to resolve the classfile that will eventually exist at runtime.
     *
     * The way this works is that by the end of compilation analysis,
     * we should have called `cb.generatedNonLocalClass` with the same class file name.
     *
     * FIXME: we still need a way to resolve the correct classfile when we split tasty and classes between
     * different outputs (e.g. scala2-library-bootstrapped).
     */
    def cachedSiblingClass(pf: AbstractFile): Path =
      siblingClassfiles.getOrElseUpdate(pf, {
        val jpath = pf.jpath.nn
        val moduleSuffix = if fromClass.is(Module) then str.MODULE_SUFFIX else ""
        jpath.getParent.resolve(jpath.getFileName.toString.stripSuffix(".tasty") + moduleSuffix + ".class")
      })

    def binaryDependency(path: Path, binaryClassName: String): Unit =
      cb.binaryDependency(path, binaryClassName, fromClassName, sourceFile, depCtx)

    val depClass = toClass
    val depFile = depClass.associatedFile
    if depFile != null then {
      // Cannot ignore inheritance relationship coming from the same source (see sbt/zinc#417)
      def allowLocal = depCtx == DependencyByInheritance || depCtx == LocalDependencyByInheritance
      val isTasty = depFile.ext.isTasty

      def processExternalDependency(): Unit = {
        val binaryClassName = depClass.binaryClassName
        depFile.enclosing match
          case Some(archive) if archive.jpath != null => // The dependency comes from a JAR
            binaryDependency(archive.jpath.nn, binaryClassName)
          case _ if depFile.jpath != null =>
            binaryDependency(if isTasty then cachedSiblingClass(depFile) else depFile.jpath.nn, binaryClassName)
          case _ =>
            internalError(s"Ignoring dependency $depFile of unknown class ${depFile.getClass}", fromClass.srcPos)
      }

      if isTasty || depFile.ext.isClass || depFile.ext.isSig then
        processExternalDependency()
      else if allowLocal || depFile != sourceFile.file then
        // We cannot ignore dependencies coming from the same source file because
        // the dependency info needs to propagate. See source-dependencies/trait-trait-211.
        val toClassName = classNameAsString(depClass)
        cb.classDependency(toClassName, fromClassName, depCtx)
    }
  }

  private var lastOwner: Symbol | Null = null
  private var lastDepSource: Symbol | Null = null
  private var lastFoundCache: FoundDepsInClass | Null = null

  /** The source of the dependency according to `nonLocalEnclosingClass`
   *  if it exists, otherwise fall back to `responsibleForImports`.
   *
   *  This is backed by a cache which is invalidated when `ctx.owner` changes.
   */
  private def resolveDependencyFromClass(using Context): FoundDepsInClass | Null = {
    if (lastOwner != ctx.owner) {
      lastOwner = ctx.owner
      val source = nonLocalEnclosingClass
      val fromClass = if (source.is(PackageClass)) responsibleForImports else source
      if lastDepSource != fromClass then
        lastDepSource = fromClass
        lastFoundCache = _foundDeps.getOrElseUpdate(fromClass, new FoundDepsInClass)
    }

    if lastDepSource != null && lastDepSource.nn.exists then
      lastFoundCache
    else
      null
  }

  /** The closest non-local enclosing class from `ctx.owner`. */
  private def nonLocalEnclosingClass(using Context): Symbol = {
    var clazz = ctx.owner.enclosingClass
    var owner = clazz

    while (!owner.is(PackageClass)) {
      if (owner.isTerm) {
        clazz = owner.enclosingClass
        owner = clazz
      } else {
        owner = owner.owner
      }
    }
    clazz
  }

  private[dotc] var _responsibleForImports: Symbol | Null = null

  /** Top level import dependencies are registered as coming from a first top level
   *  class/trait/object declared in the compilation unit. If none exists, issue a warning and return NoSymbol.
   */
  private def responsibleForImports(using Context): Symbol = {
    import tpd.*
    def firstClassOrModule(tree: Tree) = {
      val acc = new TreeAccumulator[Symbol] {
        def apply(x: Symbol, t: Tree)(using Context) =
          t match {
            case typeDef: TypeDef =>
              typeDef.symbol
            case other =>
              foldOver(x, other)
          }
      }
      acc(NoSymbol, tree)
    }

    if (_responsibleForImports == null) {
      val tree = ctx.compilationUnit.tpdTree
      _responsibleForImports = firstClassOrModule(tree)
      if (!_responsibleForImports.nn.exists)
          report.warning("""|No class, trait or object is defined in the compilation unit.
                            |The incremental compiler cannot record the dependency information in such case.
                            |Some errors like unused import referring to a non-existent class might not be reported.
                            |""".stripMargin, tree.sourcePos)
    }
    _responsibleForImports.nn
  }
}
