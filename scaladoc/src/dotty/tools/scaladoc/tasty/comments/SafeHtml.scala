package dotty.tools.scaladoc
package tasty.comments

import java.util.regex.Matcher
import org.jsoup.parser.Parser.unescapeEntities
import util.HTML.escapeReservedTokens

/** Decides which HTML from doc comments reaches the page. Allowlisted tags are rebuilt from their
 *  allowlisted attributes, so a comment can neither run script nor stand in for Scaladoc's own elements.
 */
object SafeHtml:

  private val TagNames = Set(
    "a", "abbr", "address", "area", "blockquote", "br", "b", "caption", "cite", "code", "col", "colgroup",
    "dd", "del", "dfn", "em", "hr", "img", "ins", "i", "kbd", "label", "legend", "pre", "q", "samp",
    "small", "span", "strong", "sub", "sup", "table", "tbody", "td", "tfoot", "th", "thead", "tr", "var"
  )

  // No `id`, `name` or `class`, since Scaladoc's scripts look up elements by these.
  private val AttributeNames = Set(
    "href", "src", "style", "alt", "title", "width", "height", "align", "valign", "colspan", "rowspan", "border",
    "cellpadding", "cellspacing", "bgcolor", "target", "rel", "lang", "dir", "span", "scope", "headers", "clear",
    "nowrap"
  )

  // Properties that cannot move an element out of the text flow, with values that cannot load anything.
  private val StyleProperties = Set(
    "color", "background-color", "border", "border-collapse", "width", "height", "padding", "text-align",
    "vertical-align", "white-space", "text-decoration", "font-family", "font-size", "font-style", "font-weight"
  )
  private val StyleDeclaration = """\s*([a-zA-Z-]+)\s*:([^;:()\\"'<>]*)""".r

  private val Attribute = raw"""([^\s"'>/=]+)(?:\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s"'=<>`]+)))?""".r
  private val Tag =
    raw"""<(?<close>/?)(?<name>[A-Za-z][A-Za-z0-9]*)(?<attributes>(?:\s+${Attribute.regex})*)\s*(?<selfClose>/?)>""".r.pattern

  private val KnownScheme = "(?s)(?i:https?|ftp|mailto):.*".r
  // Browsers drop whitespace and control characters before reading the scheme. So a URL without a
  // known scheme may not contain those or `:` before `?` or `#`.
  private val NoScheme = """(?s)[^:\s\p{Cntrl}?#]*(?:[?#].*)?""".r

  /** Whether following a link to `url` (with entities already decoded) cannot run script. */
  def isSafeUrl(url: String): Boolean = KnownScheme.matches(url) || NoScheme.matches(url)

  /** `s` rebuilt as a safe tag, if it is a single allowlisted tag. */
  def safeTag(s: String): Option[String] =
    val m = Tag.matcher(s)
    if m.matches() then rebuild(m) else None

  /** Rebuilds safe tags and escapes all other markup. */
  def sanitize(html: String): String =
    val sb = StringBuilder()
    val m = Tag.matcher(html)
    var i = 0
    while i < html.length do
      val tag = if html(i) == '<' && m.region(i, html.length).lookingAt() then rebuild(m) else None
      tag match
        case Some(t) =>
          sb.append(t)
          i = m.end
        case None =>
          sb.append(html(i) match
            case '<' => "&lt;"
            case '>' => "&gt;"
            case c => c.toString)
          i += 1
    sb.toString

  private def rebuild(m: Matcher): Option[String] =
    val name = m.group("name").nn.toLowerCase
    Option.when(TagNames(name)):
      if m.group("close") == "/" then s"</$name>"
      else
        val attributes = Attribute.findAllMatchIn(m.group("attributes").nn).flatMap { a =>
          val key = a.group(1).nn.toLowerCase
          val value = Option(a.group(2)).orElse(Option(a.group(3))).orElse(Option(a.group(4))).map(unescapeEntities(_, true))
          Option.when(AttributeNames(key) && value.forall(isSafeValue(key, _))):
            value.fold(s" $key")(v => s""" $key="${v.escapeReservedTokens}"""")
        }
        s"<$name${attributes.mkString}${m.group("selfClose")}>"

  private def isSafeValue(key: String, value: String): Boolean = key match
    case "href" | "src" => isSafeUrl(value)
    case "style" => value.split(';').forall(d => d.isBlank || isSafeDeclaration(d))
    case _ => true

  private def isSafeDeclaration(declaration: String): Boolean = declaration match
    case StyleDeclaration(property: String, _) => StyleProperties(property.toLowerCase)
    case _ => false
