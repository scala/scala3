package dotty.tools.scaladoc

import java.nio.file.{Files, Paths}

import dotty.tools.dotc.plugins.{PluginPhase, StandardPlugin}

import org.junit.Test
import org.junit.Assert.*

class EarlyPhasePlugin extends StandardPlugin:
  val name = "early-phase"
  val description = "plugin with a phase between `parser` and `typer`"
  override def initialize(options: List[String])(using CompilerContext): List[PluginPhase] =
    List(new PluginPhase:
      val phaseName = "early-phase"
      override val runsAfter = Set("parser")
      override val runsBefore = Set("typer"))

class InliningPhasePlugin extends StandardPlugin:
  val name = "inlining-phase"
  val description = "plugin with a phase after `inlining`"
  override def initialize(options: List[String])(using CompilerContext): List[PluginPhase] =
    List(new PluginPhase:
      val phaseName = "inlining-phase"
      override val runsAfter = Set("inlining"))

class UnsupportedSettingsTest:

  /** Compiler plugins are not supported by Scaladoc: their phases may depend on phases
   *  (e.g. `typer`) that do not exist when reading TASTy, so they must not be loaded.
   */
  @Test
  def pluginsAreNotLoaded(): Unit =
    val tasty = tastyFiles("nested").head
    val dest = Files.createTempDirectory("test-doc")
    val args = Array(
      "-d", dest.toString,
      "-Xplugin:some-plugin.jar",
      "-P:some-plugin:option",
      tasty.getAbsolutePath,
    )
    val (docArgs, ctx) =
      try Scaladoc.extract(args, testContext)
      finally util.IO.delete(dest.toFile)
    assertTrue("Arguments should be parsed", docArgs.isDefined)
    given CompilerContext = ctx
    assertEquals(Nil, ctx.settings.plugin.value)
    assertEquals(Nil, ctx.settings.pluginOptions.value)
    assertTrue(
      "Unsupported setting should be reported",
      ctx.reportedDiagnostics.warningMsgs.exists(_.contains("Setting -Xplugin is currently not supported.")),
    )

  /** Compiler settings that Scaladoc does not use must not reach nested compilations,
   *  such as those of snippets, which take all the settings set in the context.
   */
  @Test
  def unusedCompilerSettingsAreReset(): Unit =
    val tasty = tastyFiles("nested").head
    val dest = Files.createTempDirectory("test-doc")
    val args = Array(
      "-d", dest.toString,
      "-Ycheck-reentrant",
      "-explain",
      tasty.getAbsolutePath,
    )
    val (docArgs, ctx) =
      try Scaladoc.extract(args, testContext)
      finally util.IO.delete(dest.toFile)
    assertTrue("Arguments should be parsed", docArgs.isDefined)
    given CompilerContext = ctx
    assertFalse("Unused setting should be reset", ctx.settings.YcheckReentrant.value)
    assertTrue("Shared setting should be kept", ctx.settings.explain.value)

  // i27802
  @Test
  def pluginWithPhaseAfterParser(): Unit = generatesDocsWithPlugin(classOf[EarlyPhasePlugin])

  // i27802
  @Test
  def pluginWithPhaseAfterInlining(): Unit = generatesDocsWithPlugin(classOf[InliningPhasePlugin])

  /** Runs the whole of Scaladoc with a real plugin, whose phases cannot be scheduled in a `-from-tasty` run. */
  private def generatesDocsWithPlugin(pluginClass: Class[? <: StandardPlugin]): Unit =
    val dest = Files.createTempDirectory("test-doc")
    val pluginDir = Files.createTempDirectory("test-plugin")
    try
      Files.writeString(pluginDir.resolve("plugin.properties"), s"pluginClass=${pluginClass.getName}")
      val pluginClasses = Paths.get(pluginClass.getProtectionDomain.getCodeSource.getLocation.toURI)
      val ctx = testContext
      val args = Array(
        "-d", dest.toString,
        "-usejavacp",
        s"-Xplugin:$pluginDir${java.io.File.pathSeparator}$pluginClasses",
      ) ++ tastyFiles("nested").map(_.getAbsolutePath)
      Scaladoc.run(args, ctx)
      val diagnostics = ctx.reportedDiagnostics
      assertNoErrors(diagnostics)
      assertTrue(
        "Unsupported setting should be reported",
        diagnostics.warningMsgs.contains("Setting -Xplugin is currently not supported."),
      )
      assertTrue("Documentation should be generated", Files.exists(dest.resolve("index.html")))
    finally
      // the output directory is gone if Scaladoc crashed
      if Files.exists(dest) then util.IO.delete(dest.toFile)
      util.IO.delete(pluginDir.toFile)
