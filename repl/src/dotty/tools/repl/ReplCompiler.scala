package dotty.tools
package repl

import dotc.ast.Trees.*
import dotc.ast.{tpd, untpd}
import dotc.ast.tpd.isInstantiation
import dotc.core.Contexts.*
import dotc.core.CompilationUnitInfo
import dotc.core.Decorators.*
import dotc.core.Denotations.SingleDenotation
import dotc.core.Flags.*
import dotc.core.NameKinds.SimpleNameKind
import dotc.core.Names.*
import dotc.core.NameKinds.{ReplAssignName, TempResultName}
import dotc.core.Phases.{Phase, checkCapturesPhase}
import dotc.core.Contexts.atPhase
import dotc.config.Feature
import dotc.core.StdNames.*
import dotc.core.Symbols.*
import dotc.reporting.{Diagnostic, StoreReporter}
import dotc.transform.{CheckUnused, CheckShadowing, PostTyper, UnrollDefinitions, WInferUnion}
import dotc.typer.ImportInfo.{withRootImports, RootRef}
import dotc.typer.TyperPhase
import dotc.util.Spans.*
import dotc.util.{ParsedComment, Property, SourceFile}
import dotc.{CompilationUnit, Compiler, Run, cc}
import dotc.util.chaining.*

import scala.collection.mutable

/** This subclass of `Compiler` is adapted for use in the REPL.
 *
 *  - compiles parsed expression in the current REPL state:
 *    - adds the appropriate imports in scope
 *    - wraps expressions into a dummy object
 *  - provides utility to query the type of an expression
 *  - provides utility to query the documentation of an expression
 */
class ReplCompiler extends Compiler:

  override protected def frontendPhases: List[List[Phase]] = List(
    List(Parser()),
    List(ReplPhase()),
    List(TyperPhase(addRootImports = false)),
    List(WInferUnion(), CheckUnused.PostTyper(), CheckShadowing()),
    List(CollectTopLevelImports()),
    List(PostTyper()),
    List(cc.Setup()),
    List(cc.CheckCaptures()),
    List(UnrollDefinitions()),
  )

  def newRun(initCtx: Context, state: State): Run =
    new Run(this, initCtx):
      /** Import previous runs and user defined imports */
      override protected def rootContext(using Context): Context = {
        def importContext(imp: tpd.Import)(using Context) =
          ctx.importContext(imp, imp.symbol)

        def importPreviousRun(id: Int)(using Context) = {
          // we first import the wrapper object id
          val path = nme.EMPTY_PACKAGE ++ "." ++ ReplCompiler.objectNames(id)
          val ctx0 = ctx.fresh
            .setNewScope
            .withRootImports(RootRef(() => requiredModuleRef(path)) :: Nil)

          // then its user defined imports
          val imports = state.imports.getOrElse(id, Nil)
          if imports.isEmpty then ctx0
          else imports.foldLeft(ctx0.fresh.setNewScope)((ctx, imp) =>
            importContext(imp)(using ctx))
        }

        val rootCtx = super.rootContext.fresh
          .withRootImports
          .fresh.setOwner(defn.EmptyPackageClass): Context
        (state.validObjectIndexes).foldLeft(rootCtx)((ctx, id) =>
          importPreviousRun(id)(using ctx))
      }
    .tap(_.suppressions.initSuspendedMessages(state.context.run))
  end newRun

  private def packaged(stats: List[untpd.Tree])(using Context): untpd.PackageDef =
    import untpd.*
    PackageDef(Ident(nme.EMPTY_PACKAGE), stats)

  final def compile(parsed: Parsed, printSummary: Boolean = true)(using state: State): Either[(List[Diagnostic], State), (CompilationUnit, State)] =
    assert(!parsed.trees.isEmpty)

    given Context = state.context
    val unit = ReplCompilationUnit(ctx.source, ctx.compilationUnit.info).tap { unit =>
      unit.untpdTree = packaged(parsed.trees)
      unit.untpdTree.putAttachment(ReplCompiler.ReplState, state)
    }
    ctx.run.nn.compileUnits(unit :: Nil)
    if printSummary then ctx.run.nn.printSummary()

    val newState = unit.tpdTree.getAttachment(ReplCompiler.ReplState).get
    if !ctx.reporter.hasErrors then Right(unit, newState)
    else Left(ctx.reporter.removeBufferedMessages, newState)
  end compile

  final def typeOf(expr: String)(using state: State): Either[List[Diagnostic], String] =
    if Feature.ccEnabledSomewhere(using state.context) && checkCapturesPhase(using state.context).exists then
      typeOfWithCC(expr)
    else
      typeCheck(expr).map { (_, tpdTree) =>
        given Context = state.context
        lastUserTree(tpdTree).fold(
          """Couldn't compute the type of your expression, so sorry :(
            |
            |Please report this to my masters at github.com/lampepfl/dotty
          """.stripMargin
        )(_.tpe.widen.show)
      }

  /** The last user tree in `expr`, unwrapping the `TempResultName` val added by `typeCheck` (#16494).
   *
   *  @param valdef the typed `expr` value from `typeCheck`
   *  @return the trailing expression or definition, if any
   */
  private def lastUserTree(valdef: tpd.ValDef)(using Context): Option[tpd.Tree] = valdef.rhs match
    case block: tpd.Block =>
      block.stats.lastOption.map:
        case result: tpd.ValDef if result.name.is(TempResultName) => result.rhs
        case stat => stat
    case _ => None

  /** Compute the type of `expr` using the full compilation pipeline,
   *  until the capture checking phases. This ensures that the
   *  displayed type reflects capture annotations.
   */
  private def typeOfWithCC(expr: String)(using state: State): Either[List[Diagnostic], String] =
    val src = SourceFile.virtual(str.REPL_SESSION_LINE + (state.objectIndex + 1), expr)
    ParseResult(src) match
      case parsed: Parsed =>
        // Stop after CC — we only need types, not bytecode.
        val ccCtx = state.context.fresh
          .setSource(parsed.source)
          .setSetting(state.context.settings.YstopAfter, List("cc"))
        val compileState = state.copy(context = ccCtx)
        compile(parsed)(using compileState).fold(
          (errs, _) => Left(errs),
          (unit, newState) =>
            given Context = newState.context
            atPhase(checkCapturesPhase) {
              // Find the result val in the wrapper module
              val wrapperName = (str.REPL_SESSION_LINE + newState.objectIndex).toTermName
              val wrapperSym = defn.RootClass.info.member(nme.EMPTY_PACKAGE).symbol
                .info.member(wrapperName).symbol
              if wrapperSym.exists then
                val fields = wrapperSym.info.fields
                  .filterNot(_.symbol.isOneOf(ParamAccessor | Private | Synthetic | Artifact | Module))
                  .filter(_.symbol.name.is(SimpleNameKind))
                fields.lastOption match
                  case Some(field) => Right(field.symbol.info.widen.show)
                  case None =>
                    Left(List(new Diagnostic.Error(
                      s"Couldn't compute the type of your expression",
                      src.atSpan(Span(0, expr.length)))))
              else
                Left(List(new Diagnostic.Error(
                  s"Couldn't compute the type of your expression",
                  src.atSpan(Span(0, expr.length)))))
            }
        )
      case SyntaxErrors(_, errs, _) => Left(errs)
      case _ => Left(List(new Diagnostic.Error(
        s"Couldn't parse '$expr' to valid scala",
        src.atSpan(Span(0, expr.length)))))

  def docOf(expr: String)(using state: State): Either[List[Diagnostic], String] = inContext(state.context) {

    /** Extract the "selected" symbol from `tree`.
     *
     *  Because the REPL typechecks an expression, special syntax is needed to get the documentation
     *  of certain symbols:
     *
     *  - To select the documentation of classes, the user needs to pass a call to the class' constructor
     *    (e.g. `new Foo` to select `class Foo`)
     *  - When methods are overloaded, the user needs to enter a lambda to specify which functions he wants
     *    (e.g. `foo(_: Int)` to select `def foo(x: Int)` instead of `def foo(x: String)`
     *
     *  This function returns the right symbol for the received expression, and all the symbols that are
     *  overridden.
     */
    def extractSymbols(tree: tpd.Tree): Iterator[Symbol] = {
      val sym = tree match {
        case tree if tree.isInstantiation => tree.symbol.owner
        case tpd.closureDef(defdef) => defdef.rhs.symbol
        case _ => tree.symbol
      }
      Iterator(sym) ++ sym.allOverriddenSymbols
    }

    typeCheck(expr).map { (_, tpdTree) => lastUserTree(tpdTree) match
      case Some(stat) =>
        if (stat.tpe.isError) stat.tpe.show
        else {
          val symbols = extractSymbols(stat)
          val doc = for {
            sym <- symbols
            comment <- ParsedComment.docOf(sym)
          } yield comment.renderAsMarkdown

          if (doc.hasNext) doc.next()
          else s"// No doc for `$expr`"
        }

      case None =>
        """Couldn't display the documentation for your expression, so sorry :(
          |
          |Please report this to my masters at github.com/lampepfl/dotty
          """.stripMargin
    }
  }

  final def typeCheck(expr: String, errorsAllowed: Boolean = false)(using state: State): Either[List[Diagnostic], (untpd.ValDef, tpd.ValDef)] =
    typeCheck(expr, errorsAllowed, newStoreReporter)

  private[repl] final def typeCheck(
    expr: String,
    errorsAllowed: Boolean,
    reporter: StoreReporter
  )(using state: State): Either[List[Diagnostic], (untpd.ValDef, tpd.ValDef)] = {

    def wrapped(expr: String, sourceFile: SourceFile, state: State)(using Context): Either[List[Diagnostic], untpd.PackageDef] = {
      def wrap(trees: List[untpd.Tree]): untpd.PackageDef = {
        import untpd.*

        val stats = trees.map: tree =>
          if tree.isTerm then
            ValDef(TempResultName.fresh(), TypeTree(), tree)
              .withMods(Modifiers(Synthetic)) // hidden from "did you mean" suggestions
              .withSpan(tree.span)
          else tree
        val valdef = ValDef("expr".toTermName, TypeTree(), Block(stats, syntheticUnitLiteral).withSpan(Span(0, expr.length)))
        val tmpl = Template(emptyConstructor, Nil, Nil, EmptyValDef, List(valdef))
        val wrapper = TypeDef("$wrapper".toTypeName, tmpl)
          .withMods(Modifiers(Final))
          .withSpan(Span(0, expr.length))
        PackageDef(Ident(nme.EMPTY_PACKAGE), List(wrapper))
      }

      ParseResult(sourceFile) match {
        case Parsed(_, trees, _, _) =>
          Right(wrap(trees))
        case SyntaxErrors(_, reported, trees) =>
          if (errorsAllowed) Right(wrap(trees))
          else Left(reported)
        case _ => Left(List(
          new Diagnostic.Error(
            s"Couldn't parse '$expr' to valid scala",
            sourceFile.atSpan(Span(0, expr.length))
          )
        ))
      }
    }

    def error[Tree <: untpd.Tree](sourceFile: SourceFile): Either[List[Diagnostic], Tree] =
      Left(List(new Diagnostic.Error(s"Invalid scala expression", sourceFile.atSpan(Span(0, sourceFile.textContent().length)))))

    def unwrappedTypeTree(tree: tpd.Tree, sourceFile0: SourceFile)(using Context): Either[List[Diagnostic], tpd.ValDef] = {
      import tpd.*
      tree match {
        case PackageDef(_, List(TypeDef(_, tmpl: Template))) =>
          tmpl.body
              .collectFirst { case dd: ValDef if dd.name.show == "expr" => Right(dd) }
              .getOrElse(error[tpd.ValDef](sourceFile0))
        case _ =>
          error[tpd.ValDef](sourceFile0)
      }
    }

    def unwrappedUntypedTree(tree: untpd.Tree, sourceFile0: SourceFile)(using Context): Either[List[Diagnostic], untpd.ValDef] =
      import untpd.*
      tree match {
        case PackageDef(_, List(TypeDef(_, tmpl: Template))) =>
          tmpl.body
              .collectFirst { case dd: ValDef if dd.name.show == "expr" => Right(dd) }
              .getOrElse(error[untpd.ValDef](sourceFile0))
        case _ =>
          error[untpd.ValDef](sourceFile0)
      }

    inContext(state.context.fresh
      .setReporter(reporter)
      .setSetting(state.context.settings.YstopAfter, List("typer"))
    ) {
      val unit = CompilationUnit("<typecheck>", expr)
      wrapped(expr, unit.source, state).flatMap { pkg =>
        unit.untpdTree = pkg
        ctx.run.nn.compileUnits(unit :: Nil, ctx)

        if (errorsAllowed || !ctx.reporter.hasErrors)
          for
            tpdTree <- unwrappedTypeTree(unit.tpdTree, unit.source)
            untpdTree <- unwrappedUntypedTree(unit.untpdTree, unit.source)
          yield untpdTree -> tpdTree
        else
          Left(ctx.reporter.removeBufferedMessages)
      }
    }
  }
object ReplCompiler:
  val ReplState: Property.StickyKey[State] = Property.StickyKey()
  val objectNames = mutable.Map.empty[Int, TermName]

  def reclaimableResults(fields: Seq[SingleDenotation], valIndex: Int)(using Context): Int =
    def reclaimable(denotation: SingleDenotation) =
      val number = denotation.symbol.name.show.drop(str.REPL_RES_PREFIX.length)
      number.toIntOption.exists(_ < valIndex)
        && denotation.symbol.info == defn.UnitType

    fields.toList.reverse
      .filter(_.symbol.name.show.startsWith(str.REPL_RES_PREFIX))
      .takeWhile(reclaimable)
      .length
end ReplCompiler

class ReplCompilationUnit(source: SourceFile, info: CompilationUnitInfo) extends CompilationUnit(source, info):
  override def isSuspendable: Boolean = false

/** A placeholder phase that receives parse trees.
 *
 *  It is called "parser" for the convenience of collective muscle memory.
 *
 *  This enables -Vprint:parser.
 */
class Parser extends Phase:
  def phaseName: String = "parser"
  protected def run(using Context): Unit = ()
end Parser

/** A phase that assembles wrapped parse trees from user input.
 *
 *  Ths `ReplState` attachment indicates Repl wrapping is required.
 *
 *  This enables -Vprint:repl so that users can see how their code snippet was wrapped.
 */
class ReplPhase extends Phase:
  def phaseName: String = "repl"

  protected def run(using Context): Unit =
    ctx.compilationUnit.untpdTree match
    case pkg @ PackageDef(_, stats) =>
      pkg.getAttachment(ReplCompiler.ReplState).foreach {
        case given State =>
          val defs = definitions(stats)
          val res = wrapped(defs, Span(0, stats.last.span.end))
          res.putAttachment(ReplCompiler.ReplState, defs.state)
          ctx.compilationUnit.untpdTree = res
      }
    case _ =>
  end run

  private case class Definitions(stats: List[untpd.Tree], state: State)

  private def definitions(trees: List[untpd.Tree])(using Context, State): Definitions =
    import untpd.*

    // If trees is of the form `{ def1; def2; def3 }` then `List(def1, def2, def3)`
    val flattened = trees match {
      case List(Block(stats, expr)) =>
        if (expr eq EmptyTree) stats // happens when expr is not an expression
        else stats :+ expr
      case _ =>
        trees
    }

    val state = summon[State]
    var valIdx = state.valIndex
    val defs = mutable.ListBuffer.empty[Tree]

    /** If the user inputs a definition whose name is of the form REPL_RES_PREFIX and a number,
     *  such as `val res9 = 1`, we bump `valIdx` to avoid name clashes.  lampepfl/dotty#3536 */
    def maybeBumpValIdx(tree: Tree): Unit = tree match
      case apply: Apply   => for a <- apply.args  do maybeBumpValIdx(a)
      case tuple: Tuple   => for t <- tuple.trees do maybeBumpValIdx(t)
      case patDef: PatDef => for p <- patDef.pats do maybeBumpValIdx(p)
      case tree: NameTree => tree.name.show.stripPrefix(str.REPL_RES_PREFIX).toIntOption match
        case Some(n) if n >= valIdx => valIdx = n + 1
        case _                      =>
      case _              =>

    flattened.foreach {
      case expr @ Assign(id: Ident, _) =>
        // special case simple reassignment (e.g. x = 3)
        // in order to print the new value in the REPL
        val assignName = ReplAssignName(id.name.toTermName)
        val assign = ValDef(assignName, TypeTree(), id).withSpan(expr.span)
        defs += expr += assign
      case expr if expr.isTerm =>
        val resName = (str.REPL_RES_PREFIX + valIdx).toTermName
        valIdx += 1
        val vd = ValDef(resName, TypeTree(), expr).withSpan(expr.span)
        defs += vd
      case other =>
        maybeBumpValIdx(other)
        defs += other
    }

    Definitions(defs.toList, state.copy(objectIndex = state.objectIndex + 1, valIndex = valIdx))
  end definitions

  /** Wrap trees in an object and add imports from the previous compilations.
   *
   *  The resulting structure is something like:
   *
   *  ```
   *  package <none> {
   *    object rs$line$nextId {
   *      import rs$line${i <- 0 until nextId}.*
   *
   *      <trees>
   *    }
   *  }
   *  ```
   */
  private def wrapped(defs: Definitions, span: Span)(using Context): untpd.PackageDef =
    import untpd.*

    val objectName = ctx.source.file.nn.name
    assert(objectName.startsWith(str.REPL_SESSION_LINE))
    assert(objectName.endsWith(defs.state.objectIndex.toString))
    val objectTermName = objectName.toTermName
    ReplCompiler.objectNames.update(defs.state.objectIndex, objectTermName)

    val tmpl = Template(emptyConstructor, Nil, Nil, EmptyValDef, defs.stats)
    val module = ModuleDef(objectTermName, tmpl).withSpan(span)

    PackageDef(Ident(nme.EMPTY_PACKAGE), List(module))
end ReplPhase
