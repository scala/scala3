package dotty.tools.dotc.printing

import dotty.tools.DottyTest
import dotty.tools.dotc.core.Contexts.Context
import org.junit.Assert.*
import org.junit.{Ignore, Test}

/** Adapted from Ammonite HighlightTests
 */
class SyntaxHighlightingTests extends DottyTest {
  import SyntaxHighlighting.*

  private def test(source: String, expected: String)(using testCtx: Context = ctx): Unit = {
    val highlighted = SyntaxHighlighting.highlight(source)(using testCtx.withColors)
      .replace(NoColor,         ">")
      .replace(CommentColor,    "<C|")
      .replace(KeywordColor,    "<K|")
      .replace(DefinitionColor, "<D|")
      .replace(LiteralColor,    "<L|")
      // .replace(TypeColor,       "<L|") Same as LiteralColor

    if (expected != highlighted) {
      // assertEquals produces weird expected/found message
      fail(s"""|
               |expected:      $expected
               |highlighted:   $highlighted""".stripMargin)
    }
  }

  @Test
  def comments = {
    test("// a", "<C|// a>")
    test("/** a */", "<C|/** a */>")
    test("/* a */", "<C|/* a */>")
  }

  @Test
  def types = {
    test("type Foo", "<K|type> <D|Foo>")
    test("type Foo =", "<K|type> <D|Foo> =")
    test("type Foo = Int", "<K|type> <D|Foo> = <L|Int>")
    test("type A = String | Int", "<K|type> <D|A> = <L|String> <L||> <L|Int>")
    test("type B = String & Int", "<K|type> <D|B> = <L|String> <L|&> <L|Int>")
    test("type Id[A] = A", "<K|type> <D|Id>[<D|A>] = <L|A>")
    test("type Foo = [X] =>> List[X]", "<K|type> <D|Foo> = [<D|X>] =>> <L|List>[<L|X>]")
  }

  @Test
  def literals = {
    test("1", "<L|1>")
    test("1.1", "<L|1.1>")
    test("1.1.toString", "<L|1.1>.toString")
    test("1L", "<L|1L>")
    test("1Lx", "<L|1L>x")
    test("1f", "<L|1f>")
    test("1.1f", "<L|1.1f>")
    test("1.1fx", "1.1fx")
  }

  @Test
  def strings = {
    // For some reason we currently use literal color for string
    test("\"Hello\"", "<L|\"Hello\">")
    test("\"\"\"Hello\"\"\"", "<L|\"\"\"Hello\"\"\">")

    test("s\"Hello\"", "<L|s\"Hello\">")
    test("s\"Hello $name\"", "<L|s\"Hello >$name<L|\">")
    test("s\"Hello ${name}\"", "<L|s\"Hello >${name}<L|\">")
    test("raw\"Hello\"", "<L|raw\"Hello\">")
  }

  @Test
  def annotations = {
    test("@deprecated class Foo", "<L|@deprecated> <K|class> <D|Foo>")
    test("@Test() class Foo", "<L|@Test()> <K|class> <D|Foo>")
    test("@Test(\"Hello\") class Foo", "<L|@Test(\"Hello\")> <K|class> <D|Foo>")
    test("@Test(\"Hello\")(\"World\") class Foo", "<L|@Test(\"Hello\")(\"World\")> <K|class> <D|Foo>")
    test("@annotation.tailrec def foo = 1", "<L|@annotation.tailrec> <K|def> <D|foo> = <L|1>")
  }

  @Test
  def expressions = {
    test("if (true) 1 else 2", "<K|if> (<L|true>) <L|1> <K|else> <L|2>")
    test("1 + 2 + 3", "<L|1> + <L|2> + <L|3>")
  }

  @Test
  def valOrDefDef = {
    test("val",           "<K|val>")
    test("val foo",       "<K|val> <D|foo>")
    test("val foo =",     "<K|val> <D|foo> =")
    test("val foo = 123", "<K|val> <D|foo> = <L|123>")
    test(
      "val foo: List[List[Int]] = List(List(1))",
      "<K|val> <D|foo>: <L|List>[<L|List>[<L|Int>]] = <K|List>(<K|List>(<L|1>))"
    )

    test("var",                "<K|var>")
    test("var foo",            "<K|var> <D|foo>")
    test("var foo:",           "<K|var> <D|foo>:")
    test("var foo: Int",       "<K|var> <D|foo>: <L|Int>")
    test("var foo: Int =",     "<K|var> <D|foo>: <L|Int> =")
    test("var foo: Int = 123", "<K|var> <D|foo>: <L|Int> = <L|123>")

    test("def",                          "<K|def>")
    test("def foo",                      "<K|def> <D|foo>")
    test("def foo(",                     "<K|def> <D|foo>(")
    test("def foo(bar",                  "<K|def> <D|foo>(<D|bar>")
    test("def foo(bar:",                 "<K|def> <D|foo>(<D|bar>:")
    test("def foo(bar: Int",             "<K|def> <D|foo>(<D|bar>: <L|Int>")
    test("def foo(bar: Int)",            "<K|def> <D|foo>(<D|bar>: <L|Int>)")
    test("def foo(bar: Int):",           "<K|def> <D|foo>(<D|bar>: <L|Int>):")
    test("def foo(bar: Int): Int",       "<K|def> <D|foo>(<D|bar>: <L|Int>): <L|Int>")
    test("def foo(bar: Int): Int =",     "<K|def> <D|foo>(<D|bar>: <L|Int>): <L|Int> =")
    test("def foo(bar: Int): Int = 123", "<K|def> <D|foo>(<D|bar>: <L|Int>): <L|Int> = <L|123>")

    test("def f1(x: Int) = 123", "<K|def> <D|f1>(<D|x>: <L|Int>) = <L|123>")
    test("def f2[T](x: T) = { 123 }", "<K|def> <D|f2>[<D|T>](<D|x>: <L|T>) = { <L|123> }")

    test("def f3[T[_", "<K|def> <D|f3>[<D|T>[_")
  }

  @Test
  @Ignore("TODO: Not implemented")
  def patterns = {
    test("val Foo(x) = foo", ???)
    test("val foo @ Foo(x) = bar", ???)
    test("x match { case Foo | Bar => 1 }", ???)
  }

  @Test
  def softKeywords = {
    test("inline def foo = 1", "<K|inline> <K|def> <D|foo> = <L|1>")
    test("@inline def foo = 1", "<L|@inline> <K|def> <D|foo> = <L|1>")
    test("class inline", "<K|class> <D|inline>")
    test("val inline = 2", "<K|val> <D|inline> = <L|2>")
    test("def inline = 2", "<K|def> <D|inline> = <L|2>")
    test("def foo(inline: Int) = 2", "<K|def> <D|foo>(<D|inline>: <L|Int>) = <L|2>")
    test(
      """enum Foo:
        |  case foo
        |end Foo""".stripMargin,
      """<K|enum> <D|Foo>:
        |  <K|case> <D|foo>
        |<K|end> <D|Foo>""".stripMargin
    )
    test(
      """class Foo:
        |end Foo""".stripMargin,
      """<K|class> <D|Foo>:
        |<K|end> <D|Foo>""".stripMargin
    )
    test(
      """object Foo:
        |end Foo""".stripMargin,
      """<K|object> <D|Foo>:
        |<K|end> <D|Foo>""".stripMargin
    )
    test(
      """def foo =
        |  ()
        |end foo""".stripMargin,
      """<K|def> <D|foo> =
        |  ()
        |<K|end> <D|foo>""".stripMargin
    )
    test(
      """val foo =
        |  ()
        |end foo""".stripMargin,
      """<K|val> <D|foo> =
        |  ()
        |<K|end> <D|foo>""".stripMargin
    )

    // extension
    test(
      """extension [T](t: T)
        |  def hello: String = s"hello, I am $t"""".stripMargin,
      """<K|extension> [<D|T>](<D|t>: <L|T>)
        |  <K|def> <D|hello>: <L|String> = <L|s"hello, I am >$t<L|">""".stripMargin
    )
    test("extension [T](t: T)", "<K|extension> [<D|T>](<D|t>: <L|T>)")
    test(
      """extension (x: Int)
        |  def double = x * 2
        |end extension""".stripMargin,
      """<K|extension> (<D|x>: <L|Int>)
        |  <K|def> <D|double> = x * <L|2>
        |<K|end> <K|extension>""".stripMargin
    )
    test("val extension = 1", "<K|val> <D|extension> = <L|1>")
    test("def extension(x: Int) = x", "<K|def> <D|extension>(<D|x>: <L|Int>) = x")
    test("extension + 1", "extension + <L|1>")
    test("extension (x: Int) def foo = extension", "<K|extension> (<D|x>: <L|Int>) <K|def> <D|foo> = extension")

    // using
    test("def foo(using x: Int) = x", "<K|def> <D|foo>(<K|using> <D|x>: <L|Int>) = x")
    test("def foo(using ", "<K|def> <D|foo>(<K|using> ")
    test("def foo(using Int) = 1", "<K|def> <D|foo>(<K|using> <L|Int>) = <L|1>")
    test("def foo(using Int, String) = 1", "<K|def> <D|foo>(<K|using> <L|Int>, <L|String>) = <L|1>")
    test("class Foo(using Int)", "<K|class> <D|Foo>(<K|using> <L|Int>)")
    test("class Foo(using x: Int)", "<K|class> <D|Foo>(<K|using> <D|x>: <L|Int>)")
    test("foo(using x)", "foo(<K|using> x)")
    test("foo(using ", "foo(<K|using> ")
    test(
      "extension [T](using Ord[T])(x: T) def bar = x",
      "<K|extension> [<D|T>](<K|using> <L|Ord>[<L|T>])(<D|x>: <L|T>) <K|def> <D|bar> = x"
    )
    test("val using = 1", "<K|val> <D|using> = <L|1>")

    // derives
    test("class Foo derives Eq, Show", "<K|class> <D|Foo> <K|derives> <L|Eq>, <L|Show>")
    test("class Foo derives ", "<K|class> <D|Foo> <K|derives> ")
    test("val derives = 1", "<K|val> <D|derives> = <L|1>")

    // as
    test("import foo.{Bar as Baz}", "<K|import> foo.{<K|Bar> <K|as> <K|Baz>}")
    test("import foo.Bar as Baz", "<K|import> foo.<K|Bar> <K|as> <K|Baz>")
    test("import foo.Bar as _", "<K|import> foo.<K|Bar> <K|as> _")
    test("import foo.{as as bar}", "<K|import> foo.{as <K|as> bar}")
    test("import foo.as", "<K|import> foo.as")
    test(
      "object O { export foo.{Bar as Baz} }",
      "<K|object> <D|O> { <K|export> foo.{<K|Bar> <K|as> <K|Baz>} }"
    )
    test("def f[A: Show as s]: Unit = ()", "<K|def> <D|f>[<D|A>: <L|Show> <K|as> s]: <L|Unit> = ()")
    test("def f[A: Show as as]: Unit = ()", "<K|def> <D|f>[<D|A>: <L|Show> <K|as> as]: <L|Unit> = ()")
    test("val as = 1", "<K|val> <D|as> = <L|1>")

    // inline in expressions and parameters
    test("inline if true then 1 else 2", "<K|inline> <K|if> <L|true> <K|then> <L|1> <K|else> <L|2>")
    test("inline x match { case 1 => 2 }", "<K|inline> x <K|match> { <K|case> <L|1> => <L|2> }")
    test("def foo(inline x: Int) = x", "<K|def> <D|foo>(<K|inline> <D|x>: <L|Int>) = x")
    test("def foo(inline ", "<K|def> <D|foo>(<K|inline> ")
    test("class Foo(inline x: Int)", "<K|class> <D|Foo>(<K|inline> <D|x>: <L|Int>)")
    test("inline val (a, b) = (1, 2)", "<K|inline> <K|val> (a, b) = (<L|1>, <L|2>)")
    test("val x = inline", "<K|val> <D|x> = inline")

    // other soft modifiers
    test("open class Foo", "<K|open> <K|class> <D|Foo>")
    test("transparent inline def foo = 1", "<K|transparent> <K|inline> <K|def> <D|foo> = <L|1>")
    test("infix def foo(x: Int) = x", "<K|infix> <K|def> <D|foo>(<D|x>: <L|Int>) = x")
    test("into class Foo", "<K|into> <K|class> <D|Foo>")
    test("object O { opaque type Foo = Int }", "<K|object> <D|O> { <K|opaque> <K|type> <D|Foo> = <L|Int> }")

    // erased / tracked
    test(
      """import language.experimental.erasedDefinitions
        |def foo(erased x: Int) = 1
        |def baz(using erased x: Int) = 1
        |def bar(erased: Int) = 1""".stripMargin,
      """<K|import> language.experimental.erasedDefinitions
        |<K|def> <D|foo>(<K|erased> <D|x>: <L|Int>) = <L|1>
        |<K|def> <D|baz>(<K|using> <K|erased> <D|x>: <L|Int>) = <L|1>
        |<K|def> <D|bar>(<D|erased>: <L|Int>) = <L|1>""".stripMargin
    )
    test(
      """import language.experimental.modularity
        |class Foo(tracked val x: Int)
        |class Bar(tracked x: Int)""".stripMargin,
      """<K|import> language.experimental.modularity
        |<K|class> <D|Foo>(<K|tracked> <K|val> <D|x>: <L|Int>)
        |<K|class> <D|Bar>(<K|tracked> <D|x>: <L|Int>)""".stripMargin
    )

    // capture-checking soft keywords (consume, update, uses, initially)
    val ccCtx = ctx.fresh.setSetting(ctx.settings.language, List("experimental.captureChecking").asInstanceOf)
    test("def foo(consume x: Object^): Unit = ()", "<K|def> <D|foo>(<K|consume> <D|x>: <L|Object>^): <L|Unit> = ()")(using ccCtx)
    test("def foo(consume ", "<K|def> <D|foo>(<K|consume> ")(using ccCtx)
    test("class Foo { consume def bar(): Unit = () }", "<K|class> <D|Foo> { <K|consume> <K|def> <D|bar>(): <L|Unit> = () }")(using ccCtx)
    test("class Foo { @consume def bar(): Unit = () }", "<K|class> <D|Foo> { <L|@consume> <K|def> <D|bar>(): <L|Unit> = () }")(using ccCtx)
    test("class Foo { update def bar(): Unit = () }", "<K|class> <D|Foo> { <K|update> <K|def> <D|bar>(): <L|Unit> = () }")(using ccCtx)
    test("class Foo(x: Object^) uses x initially", "<K|class> <D|Foo>(<D|x>: <L|Object>^) <K|uses> x <K|initially>")(using ccCtx)
    test("class Foo(x: Object) uses x initially", "<K|class> <D|Foo>(<D|x>: <L|Object>) uses x initially")
  }

  @Test
  def hexPeriod = {
    test("val n = 0x.", "<K|val> <D|n> = <L|0x>.")
  }

  @Test
  def backquoted = {
    test("xs.map(`aa` => aa)", "xs.map(`<D|aa>` => aa)")
    test("xs.map((`bb`: Int) => bb)", "xs.map((`<D|bb>`: <L|Int>) => bb)")
    test("xs.map(aa => aa)", "xs.map(<D|aa> => aa)")
    test("xs.map(implicit `cc` => cc)", "xs.map(<K|implicit> `<D|cc>` => cc)")
    test("xs.map(implicit (`dd`: Int) => dd)", "xs.map(<K|implicit> (`<D|dd>`: <L|Int>) => dd)")
    test(
      "type F = (`ee`: Int, `ff`: Int) => Int",
      "<K|type> <D|F> = (`<D|ee>`: <L|Int>, `<D|ff>`: <L|Int>) => <L|Int>"
    )
    test(
      """import scala.language.experimental.erasedDefinitions
        |val f = (erased gg: Int) => 0
        |type G = (erased hh: Int) => Int""".stripMargin,
      """<K|import> scala.language.experimental.erasedDefinitions
        |<K|val> <D|f> = (<K|erased> <D|gg>: <L|Int>) => <L|0>
        |<K|type> <D|G> = (<K|erased> <D|hh>: <L|Int>) => <L|Int>""".stripMargin
    )
    test(
      """def `cc` =
        |  ()
        |end `cc`""".stripMargin,
      """<K|def> `<D|cc>` =
        |  ()
        |<K|end> `<D|cc>`""".stripMargin
    )
  }
}
