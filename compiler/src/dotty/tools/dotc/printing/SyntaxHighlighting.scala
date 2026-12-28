package dotty.tools.dotc
package printing

import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.ast.Trees.ApplyKind
import dotty.tools.dotc.config.Feature
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Names.Name
import dotty.tools.dotc.core.StdNames.*
import dotty.tools.dotc.parsing.Parsers.Parser
import dotty.tools.dotc.parsing.Scanners.Scanner
import dotty.tools.dotc.parsing.Tokens.*
import dotty.tools.dotc.reporting.Reporter
import dotty.tools.dotc.util.Spans.Span
import dotty.tools.dotc.util.SourceFile

import java.util.Arrays
import scala.collection.mutable.ArrayBuffer

/** This object provides functions for syntax highlighting in the REPL */
object SyntaxHighlighting {

  /** The name of the virtual source file used for highlighting */
  val VirtualSourceName = "<highlighting>"

  /** if true, log erroneous positions being highlighted */
  private inline val debug = true

  // Keep in sync with SyntaxHighlightingTests
  val NoColor: String         = Console.RESET
  val CommentColor: String    = Console.BLUE
  val KeywordColor: String    = Console.YELLOW
  val DefinitionColor: String = Console.CYAN
  val LiteralColor: String    = Console.GREEN
  val TypeColor: String       = Console.GREEN

  def highlight(in: String)(using Context): String = {
    def freshCtx = ctx.fresh.setReporter(Reporter.NoReporter)
    if (in.isEmpty || ctx.settings.color.value == "never") in
    else {
      val source = SourceFile.virtual(VirtualSourceName, in)

      given Context = freshCtx
        .setCompilationUnit(CompilationUnit(source, mustExistIfNotNull = false)(using freshCtx))

      val colorAt = Array.fill(in.length)(NoColor)

      def highlightRange(from: Int, to: Int, color: String) =
        if from < to then
          Arrays.fill(colorAt.asInstanceOf[Array[AnyRef]], from, to, color)

      def highlightPosition(span: Span, color: String) = if (span.exists)
        if (span.start < 0 || span.end > in.length) {
          if (debug)
            println(s"Trying to highlight erroneous position $span. Input size: ${in.length}")
        }
        else
          highlightRange(span.start, span.end, color)

      final case class IdentToken(start: Int, end: Int, name: Name, prevToken: Token)
      val identTokens = ArrayBuffer[IdentToken]()

      val scanner = new Scanner(source)
      var prevToken: Token = EMPTY
      while (scanner.token != EOF) {
        val start = scanner.offset
        val token = scanner.token
        val name = scanner.name
        val isSoftModifier = scanner.isSoftModifierInModifierPosition
        scanner.nextToken()
        val end = scanner.lastOffset

        if token == IDENTIFIER then
          identTokens += IdentToken(start, end, name.nn, prevToken)
        prevToken = token

        // Branch order is important. For example,
        // `true` is at the same time a keyword and a literal
        token match {
          case _ if literalTokens.contains(token) =>
            highlightRange(start, end, LiteralColor)

          case STRINGPART =>
            // String interpolation parts include `$` but
            // we don't highlight it, hence the `-1`
            highlightRange(start, end - 1, LiteralColor)

          case _ if alphaKeywords.contains(token) || isSoftModifier =>
            highlightRange(start, end, KeywordColor)

          case IDENTIFIER if name.nn == nme.??? =>
            highlightRange(start, end, Console.RED_B)

          case IDENTIFIER if name.nn.head.isUpper && name.nn.exists(!_.isUpper) =>
            highlightRange(start, end, KeywordColor)

          case _ =>
        }
      }

      for (comment <- scanner.comments)
        highlightPosition(comment.span, CommentColor)

      def highlightIdentAt(offset: Int, expected: Name): Unit =
        identTokens.find(t => t.start == offset && t.name == expected).foreach: t =>
          highlightRange(t.start, t.end, KeywordColor)

      def highlightFirstIdentIn(from: Int, to: Int, expected: Name): Unit =
        identTokens.find(t => t.start >= from && t.end <= to && t.name == expected).foreach: t =>
          highlightRange(t.start, t.end, KeywordColor)

      def highlightLastIdentBefore(pos: Int, expected: Name): Unit =
        identTokens.findLast(t => t.end <= pos && t.name == expected).foreach: t =>
          highlightRange(t.start, t.end, KeywordColor)

      def spanStartOrEnd(span: Span): Int =
        if span.exists && !span.isZeroExtent then span.start else in.length

      object TreeHighlighter extends untpd.UntypedTreeTraverser {
        import untpd.*

        def ignored(tree: NameTree) = {
          val name = tree.name.toTermName
          // trees named <error> and <init> have weird positions
          name == nme.ERROR || name == nme.CONSTRUCTOR
        }

        def highlightMods(mods: Modifiers): Unit =
          for mod <- mods.mods do
            highlightPosition(mod.span, KeywordColor)
          for annotation <- mods.annotations do
            // The `consume` soft modifier is desugared into a synthetic annotation
            // whose span covers the `consume` keyword rather than starting with `@`.
            val color =
              if annotation.span.exists && annotation.span.start >= 0
                 && annotation.span.start < in.length && in(annotation.span.start) != '@'
              then KeywordColor
              else TypeColor
            highlightPosition(annotation.span, color)

        def highlight(trees: List[Tree])(using Context): Unit =
          trees.foreach(traverse)

        def traverse(tree: Tree)(using Context): Unit = {
          tree match {
            case tree: MemberDef /* ValOrDefDef | ModuleDef | TypeDef */ =>
              highlightMods(tree.rawMods)
              if tree.rawMods.isAllOf(Flags.Given | Flags.Synthetic) then
                val pos = spanStartOrEnd(tree.span)
                identTokens.findLast(t =>
                  t.end <= pos && t.name == nme.using && t.prevToken == LPAREN
                ).foreach(t => highlightRange(t.start, t.end, KeywordColor))
              if tree.rawMods.is(Flags.Erased) && !tree.rawMods.mods.exists(_.isInstanceOf[Mod.Erased]) then
                highlightLastIdentBefore(spanStartOrEnd(tree.span), nme.erased)
              if !ignored(tree) then
                highlightPosition(tree.nameSpan, DefinitionColor)
                highlightPosition(tree.endSpan, DefinitionColor)
            case tree: NameTree if ignored(tree) =>
              ()
            case tree: PatDef =>
              highlightMods(tree.mods)
            case tree: ExtMethods =>
              if tree.span.exists then
                highlightIdentAt(tree.span.start, nme.extension)
                identTokens.findLast(t =>
                  t.end == tree.span.end && t.start > tree.span.start
                  && t.name == nme.extension && t.prevToken == END
                ).foreach(t => highlightRange(t.start, t.end, KeywordColor))
            case tree: InlineIf =>
              if tree.span.exists then
                highlightIdentAt(tree.span.start, nme.inline)
            case tree: InlineMatch =>
              if tree.span.exists then
                highlightLastIdentBefore(tree.span.start, nme.inline)
            case tree: Apply if tree.applyKind == ApplyKind.Using =>
              if tree.fun.span.exists && tree.span.exists then
                val upper = tree.args.headOption.filter(_.span.exists).map(_.span.start).getOrElse(tree.span.end)
                highlightFirstIdentIn(tree.fun.span.end, upper, nme.using)
            case tree: Template if tree.derived.nonEmpty =>
              val (derivedTypes, useRefs) = tree.derived.span(!_.isInstanceOf[UseRef])
              for first <- derivedTypes.headOption do
                highlightLastIdentBefore(spanStartOrEnd(first.span), nme.derives)
              if Feature.ccEnabled then
                for first <- useRefs.headOption do
                  highlightLastIdentBefore(spanStartOrEnd(first.span), nme.uses)
            case tree: UseRef if tree.initially && Feature.ccEnabled =>
              if tree.ref.span.exists && tree.span.exists then
                highlightFirstIdentIn(tree.ref.span.end, tree.span.end, nme.initially)
            case tree: ImportOrExport =>
              for sel <- tree.selectors
                  if !sel.renamed.isEmpty && sel.imported.span.exists && sel.renamed.span.exists
              do
                highlightFirstIdentIn(sel.imported.span.end, sel.renamed.span.start, nme.as)
            case tree: ContextBoundTypeTree if !tree.ownName.isEmpty =>
              if tree.tycon.span.exists && tree.span.exists then
                highlightFirstIdentIn(tree.tycon.span.end, tree.span.end, nme.as)
            case tree: Ident if tree.isType =>
              highlightPosition(tree.span, TypeColor)
            case tree: Select if tree.isType =>
              highlightPosition(tree.nameSpan, TypeColor)
            case _: TypeTree =>
              highlightPosition(tree.span, TypeColor)
            case _ =>
          }
          traverseChildren(tree)
        }
      }

      ctx.handleRecursive("syntax highlighting", () => in):
        val parser = new Parser(source)
        val trees = parser.blockStatSeq(outermost = true)
        TreeHighlighter.highlight(trees)


        val highlighted = new StringBuilder()

        for (idx <- colorAt.indices) {
          val prev = if (idx == 0) NoColor else colorAt(idx - 1)
          val curr = colorAt(idx)
          if (curr != prev)
            highlighted.append(curr)
          highlighted.append(in(idx))
        }

        if (colorAt.last != NoColor)
          highlighted.append(NoColor)

        highlighted.toString
    }
  }

}
