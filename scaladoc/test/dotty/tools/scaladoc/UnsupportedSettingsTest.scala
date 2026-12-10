package dotty.tools.scaladoc

import java.nio.file.Files

import org.junit.Test
import org.junit.Assert.*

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
