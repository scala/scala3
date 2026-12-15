package dotty.tools.scaladoc
package renderers

import util.HTML._
import scala.jdk.CollectionConverters._
import java.net.URI
import java.net.URL
import java.util.{List => JList, Set => JSet}
import scala.util.Try
import org.jsoup.Jsoup
import java.nio.file.Paths

// TODO merge it with new renderer
trait SignatureRenderer:
  def currentDri: DRI
  def link(dri: DRI): Option[String]

  def renderElement(e: SignaturePart, modifiers: AppliedAttr*): AppliedTag = renderElementWith(e, modifiers*)

  def renderLink(name: String, dri: DRI, modifiers: AppliedAttr*) =
    renderLinkContent(name, dri, modifiers*)

  def unresolvedLink(content: TagArg, modifiers: AppliedAttr*) =
    span(Attr("data-unresolved-link") := "", modifiers)(content)

  def renderLinkContent(content: TagArg, dri: DRI, modifiers: AppliedAttr*) =
    link(dri) match
      case Some(link) => a(href := link, modifiers)(content)
      case _ => unresolvedLink(content, modifiers*)

  def renderElementWith(e: SignaturePart, modifiers: AppliedAttr*) = e match
    case Name(name, dri) =>
      val attrs = Seq(Attr("t") := "n") ++ modifiers
      renderLink(name, dri, attrs*)
    case Type(name, Some(dri)) =>
      val attrs = Seq(Attr("t") := "t") ++ modifiers
      renderLink(name, dri, attrs*)
    case Type(name, None) => span(Attr("t") := "t")(name)
    case Keyword(name) => span(Attr("t") := "k")(name)
    // Quotes stay unescaped. Jsoup reads U+FFFF after an entity as the end of the page, and `Char.MaxValue` has type `'\uFFFF'`.
    case Plain(name) => raw(name.escapeText)
    case Toggleable(feature, on, off, hint) =>
      // Both variants are emitted; CSS shows exactly one of them, depending on
      // whether the feature is toggled on (default) or off in the browser.
      val onAttrs = Seq(cls := "feature-on") ++ Option.when(hint.nonEmpty)(titleAttr := hint)
      span(cls := feature.wrapperClass)(
        span(onAttrs*)(on.map(renderElement(_))) +:
          (if off.isEmpty then Nil else Seq(span(cls := "feature-off")(off.map(renderElement(_)))))
      )
