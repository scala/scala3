package dotty.tools.pc.tests.tokens

import java.nio.file.Path

import dotty.tools.pc.base.BaseSemanticTokensSuite

import org.junit.Test

class SemanticTokensSuite extends BaseSemanticTokensSuite:

  @Test def `class, object, var, val(readonly), method, type, parameter, String(single-line)` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |class <<Test>>/*class*/{
          |
          |  var <<wkStr>>/*variable,definition*/ = "Dog-"
          |  val <<nameStr>>/*variable,definition,readonly*/ = "Jack"
          |
          |  def <<Main>>/*method,definition*/={
          |
          |    val <<preStr>>/*variable,definition,readonly*/= "I am "
          |    var <<postStr>>/*variable,definition*/= "in a house. "
          |    <<wkStr>>/*variable*/=<<nameStr>>/*variable,readonly*/ <<+>>/*method*/ "Cat-"
          |
          |    <<testC>>/*class*/.<<bc>>/*method,static*/(<<preStr>>/*variable,readonly*/
          |      <<+>>/*method*/ <<wkStr>>/*variable*/
          |      <<+>>/*method*/ <<preStr>>/*variable,readonly*/)
          |  }
          |}
          |
          |object <<testC>>/*class*/{
          |
          |  def <<bc>>/*method,definition,static*/(<<msg>>/*parameter,declaration,readonly*/:<<String>>/*type*/)={
          |    <<println>>/*method,static*/(<<msg>>/*parameter,readonly*/)
          |  }
          |}
          |""".stripMargin
    )

  @Test def `metals-6823` =
    check(
      s"""|package <<example>>/*namespace*/
            |
            | @<<main>>/*class*/ def <<main1>>/*method,definition,static*/(): <<Unit>>/*class,abstract*/ =
            |     val <<array>>/*variable,definition,readonly*/ = <<Array>>/*class*/(1, 2, 3)
            |     <<println>>/*method,static*/(<<array>>/*variable,readonly*/)
            |
            |@<<main>>/*class*/ def <<main2>>/*method,definition,static*/(): <<Unit>>/*class,abstract*/ =
            |   val <<list>>/*variable,definition,readonly*/ = <<List>>/*class*/(1, 2, 3)
            |   <<println>>/*method,static*/(<<list>>/*variable,readonly*/)
            |
            |@<<main>>/*class*/ def <<main3>>/*method,definition,static*/(): <<Unit>>/*class,abstract*/ =
            |   val <<list>>/*variable,definition,readonly*/ = <<List>>/*class*/(1, 2, 3)
            |   <<println>>/*method,static*/(<<list>>/*variable,readonly*/)
            |""".stripMargin
    )

  @Test def `Comment(Single-Line, Multi-Line)` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |object <<Main>>/*class*/{
          |
          |   /**
          |   * Test of Comment Block
          |   */  val <<x>>/*variable,definition,readonly,static*/ = 1
          |
          |  def <<add>>/*method,definition,static*/(<<a>>/*parameter,declaration,readonly*/ : <<Int>>/*class,abstract*/) = {
          |    // Single Line Comment
          |    <<a>>/*parameter,readonly*/ <<+>>/*method*/ 1 // com = 1
          |  }
          |}
          |""".stripMargin
    )

  @Test def `number literal, Static` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |object <<ab>>/*class*/ {
          |  var  <<iVar>>/*variable,definition,static*/:<<Int>>/*class,abstract*/ = 1
          |  val  <<iVal>>/*variable,definition,readonly,static*/:<<Double>>/*class,abstract*/ = 4.94065645841246544e-324d
          |  val  <<fVal>>/*variable,definition,readonly,static*/:<<Float>>/*class,abstract*/ = 1.40129846432481707e-45
          |  val  <<lVal>>/*variable,definition,readonly,static*/:<<Long>>/*class,abstract*/ = 9223372036854775807L
          |}
          |
          |object <<sample10>>/*class*/ {
          |  def <<main>>/*method,definition,static*/(<<args>>/*parameter,declaration,readonly*/: <<Array>>/*class*/[<<String>>/*type*/]) ={
          |    <<println>>/*method,static*/(
          |      (<<ab>>/*class*/.<<iVar>>/*variable,static*/ <<+>>/*method*/ <<ab>>/*class*/.<<iVal>>/*variable,readonly,static*/).<<toString>>/*method*/
          |    )
          |  }
          |}
          |""".stripMargin
    )

  @Test def `abstract(modifier), trait, type parameter` =
    check(
      s"""|
          |package <<a>>/*namespace*/.<<b>>/*namespace*/
          |object <<Sample5>>/*class*/ {
          |
          |  type <<PP>>/*type,definition*/ = <<Int>>/*class,abstract*/
          |  def <<main>>/*method,definition,static*/(<<args>>/*parameter,declaration,readonly*/: <<Array>>/*class*/[<<String>>/*type*/]) ={
          |      val <<itr>>/*variable,definition,readonly*/ = new <<IntIterator>>/*class*/(5)
          |      var <<str>>/*variable,definition*/ = <<itr>>/*variable,readonly*/.<<next>>/*method*/().<<toString>>/*method*/ <<+>>/*method*/ ","
          |          <<str>>/*variable*/ += <<itr>>/*variable,readonly*/.<<next>>/*method*/().<<toString>>/*method*/
          |      <<println>>/*method,static*/("count:"<<+>>/*method*/<<str>>/*variable*/)
          |  }
          |
          |  trait <<Iterator>>/*interface,abstract*/[<<A>>/*typeParameter,definition,abstract*/] {
          |    def <<next>>/*method,declaration*/(): <<A>>/*typeParameter,abstract*/
          |  }
          |
          |  abstract class <<hasLogger>>/*class,abstract*/ {
          |    def <<log>>/*method,definition*/(<<str>>/*parameter,declaration,readonly*/:<<String>>/*type*/) = {<<println>>/*method,static*/(<<str>>/*parameter,readonly*/)}
          |  }
          |
          |  class <<IntIterator>>/*class*/(<<to>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
          |  extends <<hasLogger>>/*class,abstract*/ with <<Iterator>>/*interface,abstract*/[<<Int>>/*class,abstract*/]  {
          |    private var <<current>>/*variable,definition*/ = 0
          |    override def <<next>>/*method,definition*/(): <<Int>>/*class,abstract*/ = {
          |      if (<<current>>/*variable*/ <<<>>/*method*/ <<to>>/*variable,readonly*/) {
          |        <<log>>/*method*/("main")
          |        val <<t>>/*variable,definition,readonly*/ = <<current>>/*variable*/
          |        <<current>>/*variable*/ = <<current>>/*variable*/ <<+>>/*method*/ 1
          |        <<t>>/*variable,readonly*/
          |      } else 0
          |    }
          |  }
          |}
          |
          |
          |""".stripMargin
    )

  @Test def `deprecated` =
    check(
      s"""|package <<example>>/*namespace*/
          |object <<sample9>>/*class*/ {
          |  @<<deprecated>>/*class*/("this method will be removed", "FooLib 12.0")
          |  def <<oldMethod>>/*method,definition,static,deprecated*/(<<x>>/*parameter,declaration,readonly*/: <<Int>>/*class,abstract*/) = <<x>>/*parameter,readonly*/
          |
          |  def <<main>>/*method,definition,static*/(<<args>>/*parameter,declaration,readonly*/: <<Array>>/*class*/[<<String>>/*type*/]) ={
          |    val <<str>>/*variable,definition,readonly*/ = <<oldMethod>>/*method,static,deprecated*/(2).<<toString>>/*method*/
          |     <<println>>/*method,static*/("Hello, world!"<<+>>/*method*/ <<str>>/*variable,readonly*/)
          |  }
          |}
          |""".stripMargin
    )

  @Test def `import(Out of File)` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |import <<scala>>/*namespace*/.<<collection>>/*namespace*/.<<immutable>>/*namespace*/.<<SortedSet>>/*class*/
          |
          |object <<sample3>>/*class*/ {
          |
          |  def <<sorted1>>/*method,definition,static*/(<<x>>/*parameter,declaration,readonly*/: <<Int>>/*class,abstract*/)
          |     = <<SortedSet>>/*class*/(<<x>>/*parameter,readonly*/)
          |}
          |
          |""".stripMargin
    )

  @Test def `anonymous-class` =
    check(
      s"""|package <<example>>/*namespace*/
          |object <<A>>/*class*/ {
          |  trait <<Methodable>>/*interface,abstract*/[<<T>>/*typeParameter,definition,abstract*/] {
          |    def <<method>>/*method,declaration*/(<<asf>>/*parameter,declaration,readonly*/: <<T>>/*typeParameter,abstract*/): <<Int>>/*class,abstract*/
          |  }
          |
          |  abstract class <<Alp>>/*class,abstract*/(<<alp>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/) extends <<Methodable>>/*interface,abstract*/[<<String>>/*type*/] {
          |    def <<method>>/*method,definition*/(<<adf>>/*parameter,declaration,readonly*/: <<String>>/*type*/) = 123
          |  }
          |  val <<a>>/*variable,definition,readonly,static*/ = new <<Alp>>/*class,abstract*/(<<alp>>/*parameter,readonly*/ = 10) {
          |    override def <<method>>/*method,definition*/(<<adf>>/*parameter,declaration,readonly*/: <<String>>/*type*/): <<Int>>/*class,abstract*/ = 321
          |  }
          |}""".stripMargin
    )

  @Test def `import-rename` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |import <<util>>/*namespace*/.{<<Failure>>/*class*/ => <<NoBad>>/*class*/}
          |
          |class <<Imports>>/*class*/ {
          |  // rename reference
          |  <<NoBad>>/*class*/(null)
          |}""".stripMargin
    )

  @Test def `pattern-match` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |class <<Imports>>/*class*/ {
          |
          |  val <<a>>/*variable,definition,readonly*/ = <<Option>>/*class*/(<<Option>>/*class*/(""))
          |  <<a>>/*variable,readonly*/ match {
          |    case <<Some>>/*class*/(<<Some>>/*class*/(<<b>>/*variable,definition,readonly*/)) => <<b>>/*variable,readonly*/
          |    case <<Some>>/*class*/(<<b>>/*variable,definition,readonly*/) => <<b>>/*variable,readonly*/
          |    case <<other>>/*variable,definition,readonly*/ =>
          |  }
          |}""".stripMargin
    )

  @Test def `pattern-match-value` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |object <<A>>/*class*/ {
          |  val <<x>>/*variable,definition,readonly,static*/ = <<List>>/*class*/(1,2,3)
          |  val <<s>>/*variable,definition,readonly,static*/ = <<Some>>/*class*/(1)
          |  val <<Some>>/*class*/(<<s1>>/*variable,definition,readonly,static*/) = <<s>>/*variable,readonly,static*/
          |  val <<Some>>/*class*/(<<s2>>/*variable,definition,readonly,static*/) = <<s>>/*variable,readonly,static*/
          |}
          |""".stripMargin
    )

  @Test def `enum` =
    check(
      """|package <<example>>/*namespace*/
         |
         |enum <<FooEnum>>/*enum,abstract*/:
         |  case <<Bar>>/*enum,static*/, <<Baz>>/*enum,static*/
         |object <<FooEnum>>/*class*/
         |""".stripMargin
    )

  @Test def `enum1` =
    check(
      """|package <<example>>/*namespace*/
         |
         |enum <<FooEnum>>/*enum,abstract*/:
         |  case <<A>>/*enum*/(<<a>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
         |  case <<B>>/*enum*/(<<a>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/, <<b>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
         |  case <<C>>/*enum*/(<<a>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/, <<b>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/, <<c>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
         |
         |""".stripMargin
    )

  // Issue: Sequential parameters are not highlighted
  // https://github.com/scalameta/metals/issues/4985
  @Test def `named-arguments` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |def <<m>>/*method,definition,static*/(<<xs>>/*parameter,declaration,readonly*/: <<Int>>/*class,abstract*/*) = <<xs>>/*parameter,readonly*/.<<map>>/*method*/(<<_>>/*parameter,readonly*/ <<+>>/*method*/ 1)
          |val <<a>>/*variable,definition,readonly,static*/ = <<m>>/*method,static*/(xs = 1,2,3)
          |""".stripMargin
    )

  // Issue: Structural types are not highlighted
  // https://github.com/scalameta/metals/issues/4984
  @Test def `structural-types` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |import <<reflect>>/*namespace*/.<<Selectable>>/*class*/.<<reflectiveSelectable>>/*method,static*/
          |
          |object <<StructuralTypes>>/*class*/:
          |  type <<User>>/*type,definition*/ = {
          |    def <<name>>/*method,declaration*/: <<String>>/*type*/
          |    def <<age>>/*method,declaration*/: <<Int>>/*class,abstract*/
          |  }
          |
          |  val <<user>>/*variable,definition,readonly,static*/ = null.<<asInstanceOf>>/*method*/[<<User>>/*type*/]
          |  <<user>>/*variable,readonly,static*/.<<name>>/*method*/
          |  <<user>>/*variable,readonly,static*/.<<age>>/*method*/
          |
          |  val <<V>>/*variable,definition,readonly,static*/: <<Object>>/*class*/ {
          |    def <<scalameta>>/*method,declaration*/: <<String>>/*type*/
          |  } = new:
          |    def <<scalameta>>/*method,definition*/ = "4.0"
          |  <<V>>/*variable,readonly,static*/.<<scalameta>>/*method*/
          |end <<StructuralTypes>>/*class,definition*/
          |""".stripMargin
    )

  @Test def `vars` =
    check(
      s"""|package <<example>>/*namespace*/
          |
          |object <<A>>/*class*/ {
          |  val <<a>>/*variable,definition,readonly,static*/ = 1
          |  var <<b>>/*variable,definition,static*/ = 2
          |  val <<c>>/*variable,definition,readonly,static*/ = <<List>>/*class*/(1,<<a>>/*variable,readonly,static*/,<<b>>/*variable,static*/)
          |  <<b>>/*variable,static*/ = <<a>>/*variable,readonly,static*/
          |""".stripMargin
    )

  @Test def `predef` =
    check(
      """
        |object <<Main>>/*class*/ {
        |val <<a>>/*variable,definition,readonly,static*/ = <<List>>/*class*/(1,2,3)
        |val <<y>>/*variable,definition,readonly,static*/ = <<Vector>>/*class*/(1,2)
        |val <<z>>/*variable,definition,readonly,static*/ = <<Set>>/*class*/(1,2,3)
        |val <<w>>/*variable,definition,readonly,static*/ = <<Right>>/*class*/(1)
        |}""".stripMargin
    )

  @Test def `predef1` =
    check(
      """
        |object <<Main>>/*class*/ {
        |  val <<a>>/*variable,definition,readonly,static*/ = <<List>>/*class*/(1,2,3)
        |  val <<y>>/*class,definition*/ = <<List>>/*class*/
        |  val <<z>>/*class,definition*/ = <<scala>>/*namespace*/.<<collection>>/*namespace*/.<<immutable>>/*namespace*/.<<List>>/*class*/
        |}
        |""".stripMargin
    )

  @Test def `val-object` =
    check(
      """
        |case class <<X>>/*class*/(<<a>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
        |object <<X>>/*class*/
        |
        |object <<Main>>/*class*/ {
        |  val <<x>>/*class,definition*/ = <<X>>/*class*/
        |  val <<y>>/*variable,definition,readonly,static*/ = <<X>>/*class*/(1)
        |}
        |""".stripMargin
    )

  @Test def `case-class` =
    check(
      """|case class <<Foo>>/*class*/(<<i>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/, <<j>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
         |
         |object <<A>>/*class*/ {
         |  val <<f>>/*variable,definition,readonly,static*/ = <<Foo>>/*class*/(1,2)
         |}
         |""".stripMargin
    )

  @Test def `import-selector` =
    check(
      """|package <<a>>/*namespace*/
         |
         |import <<a>>/*namespace*/.<<Tag>>/*class*/.<<@@>>/*type*/
         |
         |object <<A>>/*class*/ {
         |  case class <<B>>/*class*/(<<c>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
         |}
         |
         |object <<Tag>>/*class*/ {
         |  type <<@@>>/*type,definition*/ = <<Int>>/*class,abstract*/
         |}
         |""".stripMargin
    )

  @Test def `main-annot` =
    check(
      """|@<<main>>/*class*/ def <<main>>/*method,definition,static*/(<<args>>/*parameter,declaration,readonly*/: <<Array>>/*class*/[<<String>>/*type*/]): <<Unit>>/*class,abstract*/ = ()
         |""".stripMargin
    )

  // When for-comprehension includes line with `=`, we get `scala.x$1`, `scala.x$2` symbols on `foo`.
  // Both `scala` and `x$#` have position on `foo`, and we don't want to highlight it as a `scala` package,
  // so we need `namespace` to have lower priority than `variable`.
  @Test def `for-comprehension` =
    check(
      """|package <<example>>/*namespace*/
         |
         |object <<B>>/*class*/ {
         |  val <<a>>/*variable,definition,readonly,static*/ = for {
         |    <<foo>>/*parameter,declaration,readonly*/ <- <<List>>/*class*/("a", "b", "c")
         |    <<_>>/*class,abstract*/ = <<println>>/*method,static*/("print!")
         |  } yield <<foo>>/*parameter,readonly*/
         |}
         |""".stripMargin
    )

  @Test def `named-arg-backtick` =
    check(
      """|object <<Main>>/*class*/ {
           |  def <<foo>>/*method,definition,static*/(<<`type`>>/*parameter,declaration,readonly*/: <<String>>/*type*/): <<String>>/*type*/ = <<`type`>>/*parameter,readonly*/
           |  val <<x>>/*variable,definition,readonly,static*/ = <<foo>>/*method,static*/(
           |    <<`type`>>/*parameter,readonly*/ = "abc"
           |  )
           |}
          |""".stripMargin
    )

  @Test def `end-marker` =
    check(
      """|def <<foo>>/*method,definition,static*/ =
           |  1
           |end <<foo>>/*method,definition,static*/
           |""".stripMargin
    )

  @Test def `constructor` =
    check(
      """
        |object <<Bar>>/*class*/ {
        |  class <<Abc>>/*class*/[<<T>>/*typeParameter,definition,abstract*/](<<a>>/*variable,declaration,readonly*/: <<T>>/*typeParameter,abstract*/)
        |}
        |
        |object <<O>>/*class*/ {
        |  val <<x>>/*variable,definition,readonly,static*/ = new <<Bar>>/*class*/.<<Abc>>/*class*/(2)
        |  val <<y>>/*variable,definition,readonly,static*/ = new <<Bar>>/*class*/.<<Abc>>/*class*/[<<Int>>/*class,abstract*/](2)
        |  val <<z>>/*variable,definition,readonly,static*/ = <<Bar>>/*class*/.<<Abc>>/*class*/(2)
        |  val <<w>>/*variable,definition,readonly,static*/ = <<Bar>>/*class*/.<<Abc>>/*class*/[<<Int>>/*class,abstract*/](2)
        |}""".stripMargin
    )

  @Test def `constructor1` =
    check(
      """
        |object <<Main>>/*class*/ {
        |  class <<Abc>>/*class*/[<<T>>/*typeParameter,definition,abstract*/](<<abc>>/*variable,declaration,readonly*/: <<T>>/*typeParameter,abstract*/)
        |  object <<Abc>>/*class*/
        |  val <<x>>/*variable,definition,readonly,static*/ = new <<Abc>>/*class*/(123)
        |}""".stripMargin
    )

  @Test def `constructor2` =
    check(
      """
        |object <<Main>>/*class*/ {
        |  class <<Abc>>/*class*/[<<T>>/*typeParameter,definition,abstract*/](<<abc>>/*variable,declaration,readonly*/: <<T>>/*typeParameter,abstract*/)
        |  object <<Abc>>/*class*/ {
        |    def <<apply>>/*method,definition,static*/[<<T>>/*typeParameter,definition,abstract*/](<<abc>>/*parameter,declaration,readonly*/: <<T>>/*typeParameter,abstract*/, <<bde>>/*parameter,declaration,readonly*/: <<T>>/*typeParameter,abstract*/) = new <<Abc>>/*class*/(<<abc>>/*parameter,readonly*/)
        |  }
        |  val <<x>>/*variable,definition,readonly,static*/ = <<Abc>>/*class*/(123, 456)
        |}""".stripMargin
    )

  @Test def `i5977` =
    check(
      """
        |sealed trait <<ExtensionProvider>>/*interface,abstract*/ {
        |  extension [<<A>>/*typeParameter,definition,abstract*/] (<<self>>/*parameter,declaration,readonly*/: <<A>>/*typeParameter,abstract*/) {
        |    def <<typeArg>>/*method,declaration*/[<<B>>/*typeParameter,definition,abstract*/]: <<B>>/*typeParameter,abstract*/
        |    def <<inferredTypeArg>>/*method,declaration*/[<<C>>/*typeParameter,definition,abstract*/](<<value>>/*parameter,declaration,readonly*/: <<C>>/*typeParameter,abstract*/): <<C>>/*typeParameter,abstract*/
        |}
        |
        |object <<Repro>>/*class*/ {
        |  def <<usage>>/*method,definition,static*/[<<A>>/*typeParameter,definition,abstract*/](<<f>>/*parameter,declaration,readonly*/: <<ExtensionProvider>>/*interface,abstract*/ ?=> <<A>>/*typeParameter,abstract*/ => <<Any>>/*class,abstract*/): <<Any>>/*class,abstract*/ = <<???>>/*method,static*/
        |
        |  <<usage>>/*method,static*/[<<Int>>/*class,abstract*/](<<_>>/*parameter,readonly*/.<<inferredTypeArg>>/*method*/("str"))
        |  <<usage>>/*method,static*/[<<Int>>/*class,abstract*/](<<_>>/*parameter,readonly*/.<<inferredTypeArg>>/*method*/[<<String>>/*type*/]("str"))
        |  <<usage>>/*method,static*/[<<Option>>/*class,abstract*/[<<Int>>/*class,abstract*/]](<<_>>/*parameter,readonly*/.<<typeArg>>/*method*/[<<Some>>/*class*/[<<Int>>/*class,abstract*/]].<<value>>/*variable,readonly*/.<<inferredTypeArg>>/*method*/("str"))
        |  <<usage>>/*method,static*/[<<Option>>/*class,abstract*/[<<Int>>/*class,abstract*/]](<<_>>/*parameter,readonly*/.<<typeArg>>/*method*/[<<Some>>/*class*/[<<Int>>/*class,abstract*/]].<<value>>/*variable,readonly*/.<<inferredTypeArg>>/*method*/[<<String>>/*type*/]("str"))
        |}
        |""".stripMargin
    )

  @Test def `local-object-with-end-i7246` =
    check(
      """|def <<bar>>/*method,definition,static*/ =
         |  object <<foo>>/*class*/:
         |    def <<aaa>>/*method,definition,static*/ = <<???>>/*method,static*/
         |  end <<foo>>/*class,definition*/
         |""".stripMargin
    )

  @Test def i7256 =
    check(
      """|object <<Test>>/*class*/:
         |  def <<methodA>>/*method,definition,static*/: <<Unit>>/*class,abstract*/ = <<???>>/*method,static*/
         |export <<Test>>/*class*/.<<methodA>>/*method,static*/
         |""".stripMargin
    )

  @Test def `static` =
    check(
      """|package <<example>>/*namespace*/
         |
         |import <<java>>/*namespace*/.<<awt>>/*namespace*/.<<image>>/*namespace*/.<<BufferedImage>>/*class*/
         |
         |object <<Consts>>/*class*/ {
         |  val <<Limit>>/*variable,definition,readonly,static*/: <<Int>>/*class,abstract*/ = 3
         |  def <<twice>>/*method,definition,static*/(<<x>>/*parameter,declaration,readonly*/: <<Int>>/*class,abstract*/): <<Int>>/*class,abstract*/ = <<x>>/*parameter,readonly*/ * 2
         |}
         |
         |class <<Holder>>/*class*/ {
         |  val <<field>>/*variable,definition,readonly*/: <<Int>>/*class,abstract*/ = 1
         |  def <<run>>/*method,definition*/(): <<Int>>/*class,abstract*/ = {
         |    val <<local>>/*variable,definition,readonly*/ = <<Consts>>/*class*/.<<twice>>/*method,static*/(<<Consts>>/*class*/.<<Limit>>/*variable,readonly,static*/)
         |    val <<img>>/*variable,definition,readonly*/ = new <<BufferedImage>>/*class*/(1, 1, <<BufferedImage>>/*class*/.<<TYPE_INT_RGB>>/*variable,readonly,static*/)
         |    <<local>>/*variable,readonly*/ <<+>>/*method*/ <<field>>/*variable,readonly*/ <<+>>/*method*/ <<img>>/*variable,readonly*/.<<getWidth>>/*method*/()
         |  }
         |}
         |""".stripMargin
    )

  @Test def `named-tuple-members` =
    check(
      """|object <<A>>/*class*/:
         |  type <<PersonNN>>/*type,definition*/ = (<<name>>/*variable,readonly*/: <<String>>/*type*/, <<age>>/*variable,readonly*/: <<Int>>/*class,abstract*/)
         |  final case class <<PersonCC>>/*class*/(<<name>>/*variable,declaration,readonly*/: <<String>>/*type*/, <<age>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
         |
         |  val <<pNN>>/*variable,definition,readonly*/: <<PersonNN>>/*type*/ = (<<name>>/*variable,readonly*/ = "John", <<age>>/*variable,readonly*/ = 30)
         |  val <<pCC>>/*variable,definition,readonly*/: <<PersonCC>>/*class*/ = <<PersonCC>>/*class*/(<<name>>/*parameter,readonly*/ = "John", <<age>>/*parameter,readonly*/ = 30)
         |
         |  val <<nn>>/*variable,definition,readonly*/ = <<pNN>>/*variable,readonly*/.<<name>>/*variable,readonly*/
         |  val <<cc>>/*variable,definition,readonly*/ = <<pCC>>/*variable,readonly*/.<<name>>/*variable,readonly*/
         |  val <<nnAge>>/*variable,definition,readonly*/ = <<pNN>>/*variable,readonly*/.<<age>>/*variable,readonly*/
         |  val <<ccAge>>/*variable,definition,readonly*/ = <<pCC>>/*variable,readonly*/.<<age>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-issue-repro` =
    check(
      """|object <<A>>/*class*/:
         |  type <<PersonNN>>/*type,definition*/ = (<<name>>/*variable,readonly*/: <<String>>/*type*/)
         |  type <<PersonTup>>/*type,definition*/ = (<<String>>/*type*/, <<Int>>/*class,abstract*/)
         |  final case class <<PersonCC>>/*class*/(<<name>>/*variable,declaration,readonly*/: <<String>>/*type*/)
         |  val <<pNN>>/*variable,definition,readonly*/: <<PersonNN>>/*type*/ = <<???>>/*method*/
         |  val <<pCC>>/*variable,definition,readonly*/: <<PersonCC>>/*class*/ = <<???>>/*method*/
         |  val <<pTup>>/*variable,definition,readonly*/: <<PersonTup>>/*type*/ = <<???>>/*method*/
         |  def <<main>>/*method,definition*/ = <<println>>/*method*/((<<pNN>>/*variable,readonly*/.<<name>>/*variable,readonly*/, <<pCC>>/*variable,readonly*/.<<name>>/*variable,readonly*/, <<pTup>>/*variable,readonly*/.<<_1>>/*variable,readonly*/))
         |""".stripMargin
    )

  @Test def `named-tuple-method-qualifier` =
    check(
      """|object <<A>>/*class*/:
         |  def <<person>>/*method,definition*/(): (<<name>>/*variable,readonly*/: <<String>>/*type*/, <<age>>/*variable,readonly*/: <<Int>>/*class,abstract*/) = <<???>>/*method*/
         |  val <<a>>/*variable,definition,readonly*/ = <<person>>/*method*/().<<name>>/*variable,readonly*/
         |  val <<b>>/*variable,definition,readonly*/ = <<person>>/*method*/().<<age>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-literal-qualifier` =
    check(
      """|object <<A>>/*class*/:
         |  val <<a>>/*variable,definition,readonly*/ = (<<name>>/*variable,readonly*/ = "a", <<age>>/*variable,readonly*/ = 1).<<name>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-generic` =
    check(
      """|object <<A>>/*class*/:
         |  def <<f>>/*method,definition*/[<<T>>/*typeParameter,definition,abstract*/](<<x>>/*parameter,declaration,readonly*/: (<<name>>/*variable,readonly*/: <<T>>/*typeParameter,abstract*/)) = <<x>>/*parameter,readonly*/.<<name>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-nested` =
    check(
      """|object <<A>>/*class*/:
         |  val <<x>>/*variable,definition,readonly*/: (<<inner>>/*variable,readonly*/: (<<name>>/*variable,readonly*/: <<String>>/*type*/, <<age>>/*variable,readonly*/: <<Int>>/*class,abstract*/)) = <<???>>/*method*/
         |  val <<a>>/*variable,definition,readonly*/ = <<x>>/*variable,readonly*/.<<inner>>/*variable,readonly*/.<<name>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-chain` =
    check(
      """|object <<A>>/*class*/:
         |  val <<x>>/*variable,definition,readonly*/: (<<name>>/*variable,readonly*/: <<String>>/*type*/, <<age>>/*variable,readonly*/: <<Int>>/*class,abstract*/) = <<???>>/*method*/
         |  val <<a>>/*variable,definition,readonly*/ = <<x>>/*variable,readonly*/.<<name>>/*variable,readonly*/.<<length>>/*method*/
         |  val <<b>>/*variable,definition,readonly*/ = <<x>>/*variable,readonly*/.<<name>>/*variable,readonly*/.<<toUpperCase>>/*method*/
         |""".stripMargin
    )

  @Test def `named-tuple-backticked` =
    check(
      """|object <<A>>/*class*/:
         |  val <<x>>/*variable,definition,readonly*/: (<<`my-name`>>/*variable,readonly*/: <<String>>/*type*/) = <<???>>/*method*/
         |  val <<a>>/*variable,definition,readonly*/ = <<x>>/*variable,readonly*/.<<`my-name`>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-param-qualifier` =
    check(
      """|object <<A>>/*class*/:
         |  def <<f>>/*method,definition*/(<<x>>/*parameter,declaration,readonly*/: (<<name>>/*variable,readonly*/: <<String>>/*type*/)) = <<x>>/*parameter,readonly*/.<<name>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-generic-val` =
    check(
      """|object <<A>>/*class*/:
         |  def <<f>>/*method,definition*/[<<T>>/*typeParameter,definition,abstract*/] =
         |    val <<x>>/*variable,definition,readonly*/: (<<name>>/*variable,readonly*/: <<T>>/*typeParameter,abstract*/) = <<???>>/*method*/
         |    <<x>>/*variable,readonly*/.<<name>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-pattern` =
    check(
      """|object <<A>>/*class*/:
         |  val <<x>>/*variable,definition,readonly*/: (<<name>>/*variable,readonly*/: <<String>>/*type*/, <<age>>/*variable,readonly*/: <<Int>>/*class,abstract*/) = <<???>>/*method*/
         |  val <<a>>/*variable,definition,readonly*/ = <<x>>/*variable,readonly*/ match
         |    case (<<name>>/*variable,readonly*/ = <<n>>/*variable,definition,readonly*/, <<age>>/*variable,readonly*/ = <<m>>/*variable,definition,readonly*/) => <<n>>/*variable,readonly*/
         |    case <<t>>/*variable,definition,readonly*/ @ (<<name>>/*variable,readonly*/ = "a", <<age>>/*variable,readonly*/ = 1) => <<t>>/*variable,readonly*/.<<name>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-from-case-class` =
    check(
      """|object <<A>>/*class*/:
         |  case class <<Person>>/*class*/(<<name>>/*variable,declaration,readonly*/: <<String>>/*type*/, <<age>>/*variable,declaration,readonly*/: <<Int>>/*class,abstract*/)
         |  val <<p>>/*variable,definition,readonly*/: <<NamedTuple>>/*class*/.<<From>>/*type,abstract*/[<<Person>>/*class*/] = <<???>>/*method*/
         |  val <<a>>/*variable,definition,readonly*/ = <<p>>/*variable,readonly*/.<<age>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-explicit-apply` =
    check(
      """|object <<A>>/*class*/:
         |  val <<x>>/*variable,definition,readonly*/: (<<name>>/*variable,readonly*/: <<String>>/*type*/) = <<???>>/*method*/
         |  val <<a>>/*variable,definition,readonly*/ = <<x>>/*variable,readonly*/.<<apply>>/*method*/(0)
         |""".stripMargin
    )

  @Test def `named-tuple-for` =
    check(
      """|object <<A>>/*class*/:
         |  val <<xs>>/*variable,definition,readonly*/: <<List>>/*type*/[(<<name>>/*variable,readonly*/: <<String>>/*type*/)] = <<???>>/*method*/
         |  for (<<name>>/*variable,readonly*/ = <<n>>/*variable,definition,readonly*/) <- <<xs>>/*variable,readonly*/ do <<println>>/*method*/(<<n>>/*variable,readonly*/)
         |  val <<ns>>/*variable,definition,readonly*/ = for (<<name>>/*variable,readonly*/ = <<n>>/*variable,definition,readonly*/) <- <<xs>>/*variable,readonly*/ yield <<n>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-partial-function` =
    check(
      """|object <<A>>/*class*/:
         |  val <<xs>>/*variable,definition,readonly*/: <<List>>/*type*/[(<<name>>/*variable,readonly*/: <<String>>/*type*/)] = <<???>>/*method*/
         |  val <<ns>>/*variable,definition,readonly*/ = <<xs>>/*variable,readonly*/.<<map>>/*method*/ { case (<<name>>/*variable,readonly*/ = <<n>>/*variable,definition,readonly*/) => <<n>>/*variable,readonly*/ }
         |""".stripMargin
    )

  @Test def `named-tuple-alias-names` =
    check(
      """|object <<A>>/*class*/:
         |  type <<Names>>/*type,definition*/ = ("name", "age")
         |  val <<x>>/*variable,definition,readonly*/: <<NamedTuple>>/*class*/.<<NamedTuple>>/*type,abstract*/[<<Names>>/*type*/, (<<String>>/*type*/, <<Int>>/*class,abstract*/)] = <<???>>/*method*/
         |  val <<y>>/*variable,definition,readonly*/ = <<x>>/*variable,readonly*/.<<name>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-explicit-literal` =
    check(
      """|object <<A>>/*class*/:
         |  val <<x>>/*variable,definition,readonly*/: <<NamedTuple>>/*class*/.<<NamedTuple>>/*type,abstract*/[("<<name>>/*variable,readonly*/", "<<age>>/*variable,readonly*/"), (<<String>>/*type*/, <<Int>>/*class,abstract*/)] = <<???>>/*method*/
         |  val <<y>>/*variable,definition,readonly*/ = <<x>>/*variable,readonly*/.<<name>>/*variable,readonly*/
         |""".stripMargin
    )

  @Test def `named-tuple-interpolation` =
    check(
      """|object <<A>>/*class*/:
         |  val <<x>>/*variable,definition,readonly*/: (<<name>>/*variable,readonly*/: <<String>>/*type*/) = <<???>>/*method*/
         |  val <<s>>/*variable,definition,readonly*/ = <<s>>/*method*/"${<<x>>/*variable,readonly*/.<<name>>/*variable,readonly*/}"
         |""".stripMargin
    )
