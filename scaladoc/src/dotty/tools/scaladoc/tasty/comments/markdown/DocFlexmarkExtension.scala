package dotty.tools.scaladoc
package tasty.comments
package markdown

import com.vladsch.flexmark.html._
import com.vladsch.flexmark.html.renderer._
import com.vladsch.flexmark.parser._
import com.vladsch.flexmark.ext.wikilink._
import com.vladsch.flexmark.ext.wikilink.internal.WikiLinkLinkRefProcessor
import com.vladsch.flexmark.util.ast._
import com.vladsch.flexmark.ast._
import com.vladsch.flexmark.util.options._
import com.vladsch.flexmark.util.sequence.BasedSequence
import com.vladsch.flexmark._

import dotty.tools.scaladoc.snippets._
import scala.jdk.CollectionConverters._
import com.vladsch.flexmark.util.data.MutableDataHolder
import com.vladsch.flexmark.util.data.DataHolder
import com.vladsch.flexmark.html.renderer.NodeRenderingHandler.CustomNodeRenderer

class DocLinkNode(
  val target: DocLink,
  val body: String,
  seq: BasedSequence
) extends WikiNode(seq, false, false, false, false)

case class ExtendedFencedCodeBlock(
  name: Option[String],
  codeBlock: ast.FencedCodeBlock,
  compilationResult: Option[SnippetCompilationResult]
) extends BlankLine(codeBlock.getContentChars())

case class Section(
  header: Heading,
  body: List[Node]
) extends BlankLine(header.getContentChars())

class DocFlexmarkParser(resolveLink: String => DocLink) extends Parser.ParserExtension:

  def parserOptions(opt: MutableDataHolder): Unit = () // noop

  class Factory extends LinkRefProcessorFactory:
    override def getBracketNestingLevel(options: DataHolder) = 1
    override def getWantExclamationPrefix(options: DataHolder) = false
    override def apply(doc: Document): LinkRefProcessor =
      new WikiLinkLinkRefProcessor(doc):
        override def createNode(nodeChars: BasedSequence): Node =
          val chars = nodeChars.toString.substring(2, nodeChars.length - 2)
          val (target, body) = DocFlexmarkParser.splitWikiLink(chars)
          new DocLinkNode(resolveLink(target), body, nodeChars)


  override def extend(parserBuilder: Parser.Builder) =
    parserBuilder.linkRefProcessorFactory(new Factory)

object DocFlexmarkParser {
  def splitWikiLink(chars: String): (String, String) =
    // split on a space which is not backslash escaped (regex uses "zero-width negative lookbehind")
    chars.split("(?<!(?<!\\\\)\\\\) ", /*max*/ 2) match {
      case Array(target) => (target, "")
      case Array(target, userText) => (target, userText)
    }
}

case class DocFlexmarkRenderer(renderLink: (DocLink, String) => String)
  extends HtmlRenderer.HtmlRendererExtension:
    def rendererOptions(opt: MutableDataHolder): Unit = () // noop

    object Handler extends CustomNodeRenderer[DocLinkNode]:
      override def render(node: DocLinkNode, c: NodeRendererContext, html: HtmlWriter): Unit =
        html.raw(renderLink(node.target, node.body))

    // Checks comment HTML again because the cleaner skips code and links,
    // and flexmark may parse those differently.
    private def inlineHtml[N <: Node](cls: Class[N]) = NodeRenderingHandler[N](cls, (node, _, html) =>
      val chars = node.getChars.toString
      // The footnote separator is Scaladoc's own markup, not the comment's.
      html.raw(if chars == FootnoteSeparatorExtension.separator then chars else SafeHtml.sanitize(chars))
    )

    private def blockHtml[N <: Node](cls: Class[N]) = NodeRenderingHandler[N](cls, (node, _, html) =>
      html.line()
      html.rawPre(SafeHtml.sanitize(node.getChars.toString))
      html.line()
    )

    object Render extends NodeRenderer:
      override def getNodeRenderingHandlers: JSet[NodeRenderingHandler[?]] =
        JSet(
          new NodeRenderingHandler(classOf[DocLinkNode], Handler),
          inlineHtml(classOf[HtmlInline]),
          inlineHtml(classOf[HtmlInlineComment]),
          blockHtml(classOf[HtmlBlock]),
          blockHtml(classOf[HtmlCommentBlock]),
        )

    // Covers markdown links and images. Flexmark's own check misses schemes in upper case or written with entities.
    object UrlCheck extends IndependentAttributeProviderFactory:
      override def apply(context: LinkResolverContext): AttributeProvider = (_, _, attributes) =>
        for key <- List("href", "src") if attributes.contains(key) && !SafeHtml.isSafeUrl(attributes.getValue(key).nn) do
          attributes.remove(key)

    object Factory extends NodeRendererFactory:
      override def apply(options: DataHolder): NodeRenderer = Render

    def extend(htmlRendererBuilder: HtmlRenderer.Builder, tpe: String): Unit =
      htmlRendererBuilder.nodeRendererFactory(Factory).attributeProviderFactory(UrlCheck)

object DocFlexmarkRenderer:
  def render(node: Node)(renderLink: (DocLink, String) => String) =
    val opts = MarkdownParser.mkMarkdownOptions(
      Seq(
        DocFlexmarkRenderer(renderLink),
        SnippetRenderingExtension(),
        SectionRenderingExtension
      )
    )
    HtmlRenderer.builder(opts).build().render(node)
