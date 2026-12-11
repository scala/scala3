package tests.sanitization

/** <script>alert('hello')</script> */
class Script

/** < script   >alert('hello')</script
> */
class ScriptWithSpaces

/** <script>alert('hello')</script> */
class FakeSafeScript

/** Example < Second <: Third <= Fourth */
class NotATag

/** Example < Second >: Third */
class NotATagButHasGreaterThan

/** a<b */
class NotATagButNoSpaces

/**
 * test
 * ```
 * example = false
 * ```
 * <script>alert('hello')</script>
 */
class TagOutsideCode

/**
 * see [[<:<]], or [[>:>]]
 */
class LinkToTagLike

/** <img src='http://example.com/a.png' alt="kept">
  * <a href="../b.html?x=1&y=2#frag">relative</a>
  * <b><i>ab</i> bab</b>
  */
class GoodTags

/** <img src=x onerror="alert(1)">
  * <img src="x"/ONLOAD=alert(1) title=t>
  * <a href="javascript:alert(1)">a</a>
  * <a href="jav&#x61;script:alert(1)">b</a>
  * <a href=" JavaScript:alert(1)">c</a>
  * <img src="data:text/html,x">
  * <b title=">" onmouseover="alert(1)">x</b>
  */
class UnsafeAttributes

/** A tag split by a section:
  * <b title="
  * @param x "><img src=x onerror="alert(1)">
  */
class SplitTag(x: Int)

/** <b>```<img src=x onerror="alert(1)">```</b>
  * <b>`<img src=x onerror="alert(1)"></b>
  * a [[<img src=x onerror="alert(1)">
  */
class UncheckedRegions

/** [[https://example.com/"><svg/onload=alert(1)>]]
  * [[https://example.com/"onmouseover="alert(1)]]
  * [[javascript:alert(2) click me]]
  * [[data:text/html,x]]
  * [[https://example.com/?a=1&b=2 ok]]
  * [[JavaScript:alert(3)]]
  */
class WikiLinks

/** [click](javascript:alert(1))
  * ![img](javascript:alert(1))
  * <javascript:alert(1)>
  * [a](JavaScript:alert(1))
  * [b](&#106;avascript:alert(1))
  * [c](java&Tab;script:alert(1))
  * [d](javascript&colon;alert(1))
  * [e](vbscript:alert(1)) [f](data:text/html,x)
  * ![g](JaVaScRiPt:alert(1))
  * [h][r]
  * <JavaScript:alert(1)>
  * [ok](https://example.com/?a=1&b=2) [relative](../x.html#y)
  *
  * [r]: JavaScript:alert(1)
  */
class MarkdownLinks

/** a
  * @group `<img src=x onerror="alert(1)">
  */
class GroupName:
  /** b
    * @group `<img src=x onerror="alert(2)">
    */
  def m = 1

/** A tag split by the end of a code block:
  * {{{
  * <b title="}}}"><img src=x onerror="alert(1)">
  */
class CodeSplitTag

/** A tag split by a section:
  * <b title="
  * @return "><img src=x onerror="alert(1)">
  */
class ReturnSplitTag

/** Before
  *
  * <pre>
  * a
  *    ^
  * </pre>
  */
class PreBlock

/** <a id="dot" name="x" class="y" style="position:fixed" href="a.html">kept</a>
  * <table cellpadding="2"><tr><td nowrap style="color:#fff">cell</td></tr></table>
  * <a href=foo.html>unquoted</a> <a href="a&amp;b.html">amp</a>
  * <img src="x.png" onerror="alert(1)">
  * <span style="color:red&#59;position&#58;fixed">entities</span> <span style="width:1px&#59;background:url&#40;x&#41;">paren</span>
  */
class StrippedAttributes

/** ```x"onmouseover="alert(1)
  * code
  * ```
  */
class CodeFenceInfo

trait SignatureBase[T]

class Signatures:
  val literal: "<img src=x onerror=alert(1)>" = "<img src=x onerror=alert(1)>"
  def refinement: AnyRef { def `<img src=x onerror=alert(2)>`: Int } = ???

class LiteralParent extends SignatureBase["</script><img src=x onerror=alert(3)>"]

class `Quote", URL="javascript:alert(4)", x="` extends SignatureBase[Int]
