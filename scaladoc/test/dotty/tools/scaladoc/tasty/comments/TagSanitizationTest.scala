package dotty.tools.scaladoc
package tasty
package comments

import org.junit.Test
import org.junit.Assert.*

import java.nio.file.Files
import org.jsoup.Jsoup
import scala.jdk.CollectionConverters.*

class TagSanitizationTest extends BaseHtmlTest:
  private def docHtml(cls: String): String =
    super.docHtml("sanitization", cls, "markdown")

  @Test def scriptTag(): Unit =
    val html = docHtml("Script")
    assertEquals("<p>alert('hello')</p>", html)

  @Test def scriptTagWithSpaces(): Unit =
    val html = docHtml("ScriptWithSpaces")
    assertEquals("<p>&lt; script &gt;alert('hello')</p>", html)

  @Test def scriptTagWithSafeChar(): Unit =
    val html = docHtml("FakeSafeScript")
    assertEquals("<p>alert('hello')</p>", html)

  @Test def notATag(): Unit =
    val html = docHtml("NotATag")
    assertEquals("<p>Example &lt; Second &lt;: Third &lt;= Fourth</p>", html)

  @Test def notATagButHasGreaterThan(): Unit =
    val html = docHtml("NotATagButHasGreaterThan")
    assertEquals("<p>Example &lt; Second &gt;: Third</p>", html)

  @Test def notATagButNoSpaces(): Unit =
    val html = docHtml("NotATagButNoSpaces")
    assertEquals("<p>a&lt;b</p>", html)

  @Test def tagOutsideCode(): Unit =
    val html = docHtml("TagOutsideCode")
    assertFalse(html, html.contains("<script>"))
    assertFalse(html, html.contains("</script>"))

  @Test def linkToTagLike(): Unit =
    val html = docHtml("LinkToTagLike")
    // ensure we don't treat the text between <:< and >:> as a tag content
    assertTrue(html, html.contains("or"))

  /** Fails if any element in `html` can run script. */
  private def assertNoScript(html: String): Unit =
    for el <- Jsoup.parseBodyFragment(html).body.select("*").asScala do
      assertFalse(html, Set("script", "svg", "iframe", "object", "form")(el.tagName))
      for attr <- el.attributes.asScala do
        assertFalse(html, attr.getKey.startsWith("on"))
        if Set("href", "src")(attr.getKey) then
          assertFalse(html, attr.getValue.trim.toLowerCase.matches("(javascript|vbscript|data):.*"))

  private def bothSyntaxes(cls: String)(check: String => Unit): Unit =
    for syntax <- List("wiki", "markdown") do check(super.docHtml("sanitization", cls, syntax))

  @Test def goodTags(): Unit = bothSyntaxes("GoodTags") { html =>
    assertTrue(html, html.contains("""<img src="http://example.com/a.png" alt="kept">"""))
    assertTrue(html, html.contains("""<a href="../b.html?x=1&amp;y=2#frag">relative</a>"""))
    assertTrue(html, html.contains("<b><i>ab</i> bab</b>"))
  }

  @Test def unsafeAttributes(): Unit = bothSyntaxes("UnsafeAttributes")(assertNoScript)

  @Test def splitTag(): Unit = bothSyntaxes("SplitTag") { html =>
    assertNoScript(html)
    assertFalse(html, html.contains("<b "))
  }

  @Test def codeSplitTag(): Unit = bothSyntaxes("CodeSplitTag")(assertNoScript)

  @Test def returnSplitTag(): Unit = bothSyntaxes("ReturnSplitTag")(assertNoScript)

  @Test def preBlock(): Unit = bothSyntaxes("PreBlock") { html =>
    assertTrue(html, html.contains("a\n  ^"))
  }

  @Test def uncheckedRegions(): Unit = bothSyntaxes("UncheckedRegions")(assertNoScript)

  @Test def wikiLinks(): Unit = bothSyntaxes("WikiLinks") { html =>
    assertNoScript(html)
    assertTrue(html, html.contains("""<a href="https://example.com/&quot;onmouseover=&quot;alert(1)">"""))
    assertTrue(html, html.contains("""<a href="https://example.com/?a=1&amp;b=2">ok</a>"""))
  }

  @Test def markdownLinks(): Unit =
    val html = super.docHtml("sanitization", "MarkdownLinks", "markdown")
    assertNoScript(html)
    assertTrue(html, html.contains("""<a href="https://example.com/?a=1&amp;b=2">ok</a>"""))
    assertTrue(html, html.contains("""<a href="../x.html#y">relative</a>"""))

  @Test def strippedAttributes(): Unit = bothSyntaxes("StrippedAttributes") { html =>
    assertNoScript(html)
    for kept <- List("""<a href="a.html">kept</a>""", """<table cellpadding="2">""", """<td nowrap style="color:#fff">""",
        """<a href="foo.html">unquoted</a>""", """<a href="a&amp;b.html">amp</a>""", """<img src="x.png">""",
        "<span>entities</span>", "<span>paren</span>") do
      assertTrue(html, html.contains(kept))
  }

  @Test def codeFenceInfo(): Unit = assertNoScript(super.docHtml("sanitization", "CodeFenceInfo", "markdown"))

  /** Fails if comment- or symbol-derived content anywhere on the page of `cls` can run script. */
  private def assertNoScriptOnPage(cls: String): Unit =
    val dest = Files.createTempDirectory("test-doc").toFile
    try
      val args = Scaladoc.Args(name = projectName, tastyFiles = tastyFiles("sanitization"), output = dest,
        projectVersion = Some(projectVersion))
      Scaladoc.run(args)(using testContext)
      val page = Jsoup.parse(dotty.tools.scaladoc.util.IO.read(dest.toPath.resolve(s"tests/sanitization/$cls.html")))
      for el <- page.select("*").asScala; attr <- el.attributes.asScala do
        assertFalse(el.outerHtml, attr.getKey.startsWith("on") && attr.getValue.contains("alert"))
      val diagram = page.select("script#dot").html
      assertFalse(diagram, diagram.contains("<img") || diagram.contains("URL=\""))
    finally dotty.tools.scaladoc.util.IO.delete(dest)

  @Test def signatures(): Unit = assertNoScriptOnPage("Signatures")

  @Test def literalParent(): Unit = assertNoScriptOnPage("LiteralParent")

  @Test def diagramLabels(): Unit = assertNoScriptOnPage("SignatureBase")
