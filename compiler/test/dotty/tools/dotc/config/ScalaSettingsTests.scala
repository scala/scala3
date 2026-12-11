package dotty.tools.dotc
package config

import CommandLineParser.tokenize
import Settings.*
import dotty.tools.Useables.given
import dotty.tools.dotc.config.ScalaSettingCategories.*
import dotty.tools.dotc.reporting.StoreReporter
import core.Contexts.{Context, ContextBase}
import dotty.tools.vulpix.TestConfiguration
import org.junit.Test
import org.junit.Assert.*
import core.Decorators.toMessage
import dotty.tools.io.*

import java.net.URI
import java.nio.file.{Files, FileSystemException, Paths}
import scala.util.Using
import scala.io.Codec

import scala.annotation.nowarn

class ScalaSettingsTests:

  @Test def `A setting with aliases is accepted`: Unit =
    class MySettings extends SettingGroup:
      val classpath: Setting[String] = PathSetting(RootSetting, "classpath", "Specify where to find user class files.", ".", aliases = List("--class-path", "-cp"))
    val settings = MySettings()
    val args = tokenize("-cp path/to/classes1:other/path/to/classes2")
    val summary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
    val res  = settings.processArguments(summary, processAll = true, skipped = Nil)
    val classpath = settings.classpath.valueIn(res.sstate)
    assertEquals(2, args.length)
    assertTrue(s"found warnings: ${res.warnings}", res.warnings.isEmpty)
    assertTrue(s"found errors: ${res.errors}", res.errors.isEmpty)
    assertTrue("wrong classpath", classpath == "path/to/classes1:other/path/to/classes2")

  @Test def `A multistring setting is multivalued`: Unit =
    class SUT extends SettingGroup:
      val language: Setting[List[String]] = MultiStringSetting(RootSetting, "language", "feature", "Enable one or more language features.")
    val sut  = SUT()
    val args = tokenize("-language:implicitConversions,dynamics")
    val sumy = ArgsSummary(sut.defaultState, args, errors = Nil, warnings = Nil)
    val res  = sut.processArguments(sumy, processAll = true, skipped = Nil)
    val set  = sut.language.valueIn(res.sstate)
    assertEquals(1, args.length)
    assertTrue("No warnings!", res.warnings.isEmpty)
    assertTrue("No errors!", res.errors.isEmpty)
    assertTrue("Has the feature", set.contains("implicitConversions"))
    assertTrue("Has the feature", set.contains("dynamics"))

  @Test def `t9719 Apply -language more than once`: Unit =
    class SUT extends SettingGroup:
      val language: Setting[List[String]] = MultiStringSetting(RootSetting, "language", "feature", "Enable one or more language features.")
    val sut  = SUT()
    val args = tokenize("-language:implicitConversions -language:dynamics")
    val sumy = ArgsSummary(sut.defaultState, args, errors = Nil, warnings = Nil)
    val res  = sut.processArguments(sumy, processAll = true, skipped = Nil)
    val set  = sut.language.valueIn(res.sstate)
    assertEquals(2, args.length)
    assertTrue("No warnings!", res.warnings.isEmpty)
    assertTrue("No errors!", res.errors.isEmpty)
    assertTrue("Has the feature", set.contains("implicitConversions"))
    assertTrue("Has the feature", set.contains("dynamics"))

  @Test def `Don't warn if multistring element is supplied multiply`: Unit =
    class SUT extends SettingGroup:
      val language: Setting[List[String]] = MultiStringSetting(RootSetting, "language", "feature", "Enable one or more language features.")
    val sut  = SUT()
    val args = tokenize("-language:dynamics -language:implicitConversions -language:dynamics")
    val sumy = ArgsSummary(sut.defaultState, args, errors = Nil, warnings = Nil)
    val res  = sut.processArguments(sumy, processAll = true, skipped = Nil)
    val set  = sut.language.valueIn(res.sstate)
    assertEquals(3, args.length)
    assertTrue("Mustn't warn", res.warnings.isEmpty)
    assertTrue("No errors!", res.errors.isEmpty)
    assertTrue("Has the feature", set.contains("implicitConversions"))
    assertTrue("Has the feature", set.contains("dynamics"))

  @Test def `WConf setting is parsed`: Unit =
    import reporting.{Diagnostic, NoExplanation}
    import reporting.WConf.Action
    val sets = ScalaSettings
    val args = List("-Wconf:cat=deprecation:s,cat=feature:e", "-Wconf:msg=a problem\\.:s")
    val sumy = ArgsSummary(sets.defaultState, args, errors = Nil, warnings = Nil)
    val proc = sets.processArguments(sumy, processAll = true, skipped = Nil)
    val conf = sets.Wconf.valueIn(proc.sstate)
    val sut  = reporting.WConf.fromSettings(conf).getOrElse(???)
    val msg  = "There was a problem!".toMessage
    val depr = new Diagnostic.DeprecationWarning(msg, util.NoSourcePosition, origin="")
    assertEquals(Action.Silent, sut.action(depr))
    val feat = new Diagnostic.FeatureWarning(msg, util.NoSourcePosition)
    assertEquals(Action.Error, sut.action(feat))
    val warn = new Diagnostic.Warning(msg, util.NoSourcePosition)
    assertEquals(Action.Default, sut.action(warn))
    val nowr = new Diagnostic.Warning("This is a problem.".toMessage, util.NoSourcePosition)
    assertEquals(Action.Silent, sut.action(nowr))

  @nowarn("cat=deprecation")
  @Test def `Deprecated options are correctly mapped to their replacements`: Unit =
    def createTestCase(oldSetting: Setting[?], newSetting: Setting[?], value: String = "") =
      s"${oldSetting.name}$value" -> newSetting

    val settings = ScalaSettings
    List[(String, Setting[?])](
      // Fill this with newly-deprecated options, optionally with a value:
      createTestCase(settings.YkindProjector         , settings.XkindProjector, ":underscores"),
    ).map: (deprecatedArgument, newSetting) =>
      val args = List(deprecatedArgument)
      val argSummary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
      val conf = settings.processArguments(argSummary, processAll = true, skipped = Nil)
      assert(!newSetting.isDefaultIn(conf.sstate), s"Setting $deprecatedArgument was not forwarded to ${newSetting.name}")

  @nowarn("cat=deprecation")
  @Test def `Deprecated options should not be set if old option was incorrect`: Unit =
    def createTestCase(oldSetting: Setting[?], newSetting: Setting[?], value: String = ":illegal") =
      s"${oldSetting.name}:$value" -> newSetting

    val settings = ScalaSettings
    List[(String, Setting[?])](
      // Fill this with newly-deprecated options:
      createTestCase(settings.YkindProjector         , settings.XkindProjector),
    ).map: (deprecatedArgument, newSetting) =>
      val args = List(deprecatedArgument)
      val argSummary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
      val conf = settings.processArguments(argSummary, processAll = true, skipped = Nil)
      assert(newSetting.isDefaultIn(conf.sstate), s"Setting $deprecatedArgument was forwarded to ${newSetting.name}, when it should be ignored because first option was erroreus")

  @nowarn("cat=deprecation")
  @Test def `Aliases of deprecated options are correctly mapped to their replacements`: Unit =
    val settings = ScalaSettings
    val tests = List[Setting[?] *: Setting[?] *: Tuple](
      // Fill this with newly-deprecated options, optionally with a value:
      settings.YkindProjector          -> settings.XkindProjector :* ":underscores",
    )
    for
      test <- tests
      (old: Setting[?], fwd: Setting[?]) = test.take(2): @unchecked
      alias <- old.allFullNames
    do
      assert(old.deprecationMessage != "")
      val argString = if test.size > 2 then s"$alias${test(2)}" else alias
      val argSummary = ArgsSummary(settings.defaultState, arguments = argString :: Nil, errors = Nil, warnings = Nil)
      val conf = settings.processArguments(argSummary, processAll = true, skipped = Nil)
      def problem = s"Setting alias $argString was not forwarded to ${fwd.name}"
      assert(!fwd.isDefaultIn(conf.sstate), problem)

  @Test def `i18367 rightmost WConf flags take precedence over flags to the left`: Unit =
    import reporting.Diagnostic
    import reporting.WConf.Action
    val sets = ScalaSettings
    val args = List("-Wconf:cat=deprecation:e", "-Wconf:cat=deprecation:s")
    val sumy = ArgsSummary(sets.defaultState, args, errors = Nil, warnings = Nil)
    val proc = sets.processArguments(sumy, processAll = true, skipped = Nil)
    val conf = sets.Wconf.valueIn(proc.sstate)
    val msg  = "Don't use that!".toMessage
    val depr = new Diagnostic.DeprecationWarning(msg, util.NoSourcePosition, origin="")
    val sut  = reporting.WConf.fromSettings(conf).getOrElse(???)
    assertEquals(Action.Silent, sut.action(depr))


  private def wconfSrcFilterTest(argsStr: String,
                                 warning: reporting.Diagnostic.Warning): Either[List[String], reporting.WConf.Action] =
    import reporting.Diagnostic
    val settings = ScalaSettings
    val args = ArgsSummary(settings.defaultState, List(argsStr), errors = Nil, warnings = Nil)
    val proc = settings.processArguments(args, processAll = true, skipped = Nil)
    val wconfStr = settings.Wconf.valueIn(proc.sstate)
    val wconf = reporting.WConf.fromSettings(wconfStr)
    wconf.map(_.action(warning))

  private def diagnosticWarning(source: util.SourceFile) = reporting.Diagnostic.Warning(
    "A warning".toMessage,
    util.SourcePosition(source = source, span = util.Spans.Span(1L))
  )

  private def virtualFile(uri: String) =
    util.SourceFile.virtual(new URI(uri), "")

  private def plainFile(path: Path) =
    util.SourceFile(new PlainFile(path), new PlainDirectory(Directory(".")), Codec.UTF8)

  @Test def `WConf src filter silences warnings from a matching path for virtual file`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=path/.*:s",
      warning = diagnosticWarning(virtualFile("file:///some/path/file.scala"))
    )
    assertEquals(result, Right(reporting.WConf.Action.Silent))

  @Test def `WConf src filter doesn't silence warnings from a non-matching path`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=another/.*:s",
      warning = diagnosticWarning(virtualFile("file:///some/path/file.scala"))
    )
    assertEquals(Right(reporting.WConf.Action.Default), result)

  @Test def `WConf src filter silences warnings from a matching path for real file`: Unit =
    val result = Using.resource(Files.createTempFile("myfile", ".scala").nn) { file =>
      wconfSrcFilterTest(
        argsStr = "-Wconf:src=myfile.*?\\.scala:s",
        warning = diagnosticWarning(plainFile(Path(file)))
      )
    }(using Files.deleteIfExists(_))
    assertEquals(result, Right(reporting.WConf.Action.Silent))

  @Test def `WConf src filter doesn't silence warnings from a non-matching path for real file`: Unit =
    val result = Using.resource(Files.createTempFile("myfile", ".scala").nn) { file =>
      wconfSrcFilterTest(
        argsStr = "-Wconf:src=another.*?\\.scala:s",
        warning = diagnosticWarning(plainFile(Path(file)))
      )
    }(using Files.deleteIfExists(_))
    assertEquals(Right(reporting.WConf.Action.Default), result)

  @Test def `Wconf src filter matches symbolic links without resolving them`: Unit =
    try
      val result = Using.Manager { use =>
        def f(file: java.nio.file.Path) = use(file)(using Files.deleteIfExists(_))

        val tempDir = f(Files.createTempDirectory("wconf-src-symlink-test"))
        val externalDir = f(Files.createDirectory(Paths.get(tempDir.toString, "external")))
        val cacheDir = f(Files.createDirectory(Paths.get(tempDir.toString, "cache")))
        val actualFile = f(Files.createFile(Paths.get(cacheDir.toString, "myfile.scala")))
        val symlinkPath = Paths.get(externalDir.toString, "myfile.scala")
        val symlink = f(Files.createSymbolicLink(symlinkPath, actualFile)) // may bail early if unsupported

        wconfSrcFilterTest(
          argsStr = "-Wconf:src=external/.*\\.scala:s",
          warning = diagnosticWarning(plainFile(Path(symlink)))
        )
      }.get
      assertEquals(Right(reporting.WConf.Action.Silent), result)
    // Symbolic links may be unsupported, or disabled on Windows without the required privilege
    catch case _: (UnsupportedOperationException | FileSystemException) => ()

  @Test def `Wconf src filter normalizes paths`: Unit =
    val path = Path("foo/./bar/../quux/../baz/File.scala")
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=foo/baz/.*\\.scala:s",
      warning = diagnosticWarning(plainFile(path))
    )
    assertEquals(result, Right(reporting.WConf.Action.Silent))

  @Test def `Wconf src filter only matches entire directory path components`: Unit =
    val path = Path("foobar/File.scala")
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=bar/.*\\.scala:s",
      warning = diagnosticWarning(plainFile(path))
    )
    assertEquals(Right(reporting.WConf.Action.Default), result)

  @Test def `Wconf src filter only matches exact path endings`: Unit =
    val path = Path("foobar/File.scala++")
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=foobar/.*\\.scala:s",
      warning = diagnosticWarning(plainFile(path))
    )
    assertEquals(Right(reporting.WConf.Action.Default), result)

  @Test def `Wconf src filter matches a pattern starting with a slash at any segment`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=/path/.*:s",
      warning = diagnosticWarning(virtualFile("file:///some/path/file.scala"))
    )
    assertEquals(Right(reporting.WConf.Action.Silent), result)

  @Test def `Wconf src filter accepts a pattern ending with a dollar`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=path/file\\.scala$:s",
      warning = diagnosticWarning(virtualFile("file:///some/path/file.scala"))
    )
    assertEquals(Right(reporting.WConf.Action.Silent), result)

  @Test def `Wconf src filter with a leading caret matches from the start of the path`: Unit =
    // On Windows the path starts with a drive letter; `\x3A` is a `:`, which `-Wconf` would split on
    def resultFor(uri: String) = wconfSrcFilterTest(
      argsStr = "-Wconf:src=^(/[A-Za-z]\\x3A)?/some/path/.*:s",
      warning = diagnosticWarning(virtualFile(uri))
    )
    assertEquals(Right(reporting.WConf.Action.Silent), resultFor("file:///some/path/file.scala"))
    assertEquals(Right(reporting.WConf.Action.Silent), resultFor("file:///D:/some/path/file.scala"))
    assertEquals(Right(reporting.WConf.Action.Default), resultFor("file:///other/some/path/file.scala"))

  @Test def `Wconf src filter with a leading inline flag and slash matches`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=(?i)/SOME/PATH/.*:s",
      warning = diagnosticWarning(virtualFile("file:///some/path/file.scala"))
    )
    assertEquals(Right(reporting.WConf.Action.Silent), result)

  @Test def `Wconf src filter anchors every branch of an alternation`: Unit =
    def resultFor(pattern: String) = wconfSrcFilterTest(
      argsStr = s"-Wconf:src=$pattern:s",
      warning = diagnosticWarning(virtualFile("file:///some/path/myfile.scala"))
    )
    assertEquals(Right(reporting.WConf.Action.Default), resultFor("other\\.scala|file\\.scala"))
    assertEquals(Right(reporting.WConf.Action.Default), resultFor("(other|file)\\.scala"))
    assertEquals(Right(reporting.WConf.Action.Silent), resultFor("other\\.scala|myfile\\.scala"))

  @Test def `Wconf src filter with an unterminated quote matches`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=\\Qfile.scala:s",
      warning = diagnosticWarning(virtualFile("file:///some/path/file.scala"))
    )
    assertEquals(Right(reporting.WConf.Action.Silent), result)

  @Test def `Wconf src filter ending with an escaped dollar is anchored at the end`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=file\\$:s",
      warning = diagnosticWarning(virtualFile("file:///some/path/file$Bar.scala"))
    )
    assertEquals(Right(reporting.WConf.Action.Default), result)

  @Test def `Wconf src filter matching everything also matches a warning without a position`: Unit =
    // The path of a position-less warning is empty
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=.*:s",
      warning = reporting.Diagnostic.Warning("A warning".toMessage, util.NoSourcePosition)
    )
    assertEquals(Right(reporting.WConf.Action.Silent), result)

  @Test def `Wconf src filter resolves a relative virtual path against the working directory`: Unit =
    // `VirtualFile.jpath` is `Path.of(path)`, so `Foo.scala` is matched as `<cwd>/Foo.scala`
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=Foo\\.scala:s",
      warning = diagnosticWarning(util.SourceFile.virtual("Foo.scala", ""))
    )
    assertEquals(Right(reporting.WConf.Action.Silent), result)

  @Test def `Wconf src filter matches against the URI-encoded path`: Unit =
    def resultFor(pattern: String) = wconfSrcFilterTest(
      argsStr = s"-Wconf:src=$pattern:s",
      warning = diagnosticWarning(plainFile(Path("my dir/File.scala")))
    )
    assertEquals(Right(reporting.WConf.Action.Default), resultFor("my dir/.*"))
    assertEquals(Right(reporting.WConf.Action.Silent), resultFor("my%20dir/.*"))

  @Test def `nowarn src filter matches like the Wconf one`: Unit =
    // `@nowarn("...")` parses its filters with `WConf.parseFilters` as well
    def matchesBar(uri: String) =
      reporting.WConf.parseFilters("src=bar/.*").map(_.forall(_.matches(diagnosticWarning(virtualFile(uri)))))
    assertEquals(Right(true), matchesBar("file:///w/bar/A.scala"))
    assertEquals(Right(false), matchesBar("file:///w/foobar/A.scala"))

  @Test def `WConf src filter reports an error on an invalid regex`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = """-Wconf:src=\:s""",
      warning = diagnosticWarning(virtualFile("file:///some/path/file.scala"))
    )
    assertTrue(
      result.left.exists(errors =>
        errors.sizeIs == 1 && errors.headOption.exists(_.startsWith("invalid pattern"))
      )
    )

  @Test def `WConf src filter can be mixed with other filters with rightmost taking precedence`: Unit =
    val result = wconfSrcFilterTest(
      argsStr = "-Wconf:src=.*:s,cat=deprecation:e",
      warning = reporting.Diagnostic.DeprecationWarning(
        "A warning".toMessage,
        util.SourcePosition(
          source = virtualFile("file:///some/path/file.scala"),
          span = util.Spans.Span(1L)
        ),
        origin="",
      )
    )
    assertEquals(result, Right(reporting.WConf.Action.Error))

  @Test def `illegal source versions are not accepted when parsing the settings`: Unit =
    for source <- SourceVersion.illegalInSettings do
      val settings = ScalaSettings
      val result = settings.processArguments(List("-source", source.toString()), true)
      assertEquals(0, result.warnings.length)
      assertEquals(1, result.errors.length)

  @Test def `deprecated aliases warn`: Unit =
    val settings = ScalaSettings
    val args = "-Xfatal-warnings" :: "-Xprint" :: "typer" :: Nil
    val result = settings.processArguments(args, processAll = true)
    assertEquals(2, result.warnings.length)
    assertEquals("Option -Xfatal-warnings is a deprecated alias: use -Werror instead", result.warnings.head)
    assertEquals(0, result.errors.length)

  private def deprecatedLanguageSettingWarnings(deprecation: Boolean): (Int, List[String]) =
    val rep = new StoreReporter()
    val base = new ContextBase {}
    given Context = base.initialCtx.fresh
      .setReporter(rep)
      .setSetting(ScalaSettings.classpath, TestConfiguration.basicClasspath)
      .setSetting(ScalaSettings.language, List("experimental.strictEqualityPatternMatching").asInstanceOf)
      .setSetting(ScalaSettings.deprecation, deprecation)
    base.initialize()(using summon[Context])
    Feature.checkDeprecatedSettingFeatures
    (rep.warningCount, rep.removeBufferedMessages.map(_.message))

  @Test def `deprecated -language features warn with option name when -deprecation is on`: Unit =
    val (count, messages) = deprecatedLanguageSettingWarnings(deprecation = true)
    assertEquals(1, count)
    assertEquals(
      "Option -language:experimental.strictEqualityPatternMatching is deprecated: `strictEqualityPatternMatching` is now standard, no language import is needed",
      messages.head,
    )

  @Test def `deprecated -language features are summarized when -deprecation is off`: Unit =
    val (count, _) = deprecatedLanguageSettingWarnings(deprecation = false)
    assertEquals(0, count)

  @Test def `deprecated -language fewerBraces warns with option name when -deprecation is on`: Unit =
    val rep = new StoreReporter()
    val base = new ContextBase {}
    given Context = base.initialCtx.fresh
      .setReporter(rep)
      .setSetting(ScalaSettings.classpath, TestConfiguration.basicClasspath)
      .setSetting(ScalaSettings.language, List("experimental.fewerBraces").asInstanceOf)
      .setSetting(ScalaSettings.deprecation, true)
    base.initialize()(using summon[Context])
    Feature.checkDeprecatedSettingFeatures
    assertEquals(1, rep.warningCount)
    assertEquals(
      "Option -language:experimental.fewerBraces is deprecated: `fewerBraces` is now standard, no language import is needed",
      rep.removeBufferedMessages.head.message,
    )

  // see sbt-test/pipelining/pipelining-test/test
  @Test def `-Xearly-tasty-output preferPrevious does not warn on change of value`: Unit =
    val settings = ScalaSettings
    val conf = Using.resource(Files.createTempDirectory("testDir")): dir =>
      val args = List("-Ypickle-write", s"$dir/foo.jar", "-Ypickle-write", s"$dir/bar.jar")
      val argSummary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
      settings.processArguments(argSummary, processAll = true, skipped = Nil)
    assert(conf.warnings.isEmpty, s"WARN: ${conf.warnings}")
    assert(conf.errors.isEmpty, s"ERROR: ${conf.errors}")

  @Test def `-Xjava-tasty preferPrevious warns on change of value`: Unit =
    val settings = ScalaSettings
    val args = List("-Xjava-tasty", "-Xjava-tasty:false")
    val argSummary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
    val conf = settings.processArguments(argSummary, processAll = true, skipped = Nil)
    assertEquals(s"Warnings [${conf.warnings}]", 1, conf.warnings.size)
    assertEquals("Ignoring conflicting value for Boolean flag -Xjava-tasty", conf.warnings.head)
    assert(conf.errors.isEmpty, s"ERROR: ${conf.errors}")

end ScalaSettingsTests
