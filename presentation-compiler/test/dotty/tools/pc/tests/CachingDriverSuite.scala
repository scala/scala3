package dotty.tools.pc.tests

import java.io.File
import java.net.URI
import java.util.Collections

import scala.language.unsafeNulls
import scala.meta.pc.SemanticdbFileManager
import scala.meta.pc.SourcePathMode

import dotty.tools.dotc.CompilationUnit
import dotty.tools.pc.CachingDriver
import dotty.tools.pc.base.TestResources

import org.junit.Assert.{assertEquals, assertNotSame, assertSame, assertTrue}
import org.junit.Test

class CachingDriverSuite:
  private val driver = CachingDriver(
    List("-classpath", TestResources.classpath.mkString(File.pathSeparator)),
    () => Collections.emptyList(),
    SemanticdbFileManager.EMPTY,
    SourcePathMode.DISABLED
  )
  private val uri = URI.create("file:/A.scala")
  private val original = "object A"
  private val edited = "object A { val x = 1 }"

  private def compile(uri: URI, code: String): CompilationUnit =
    driver.run(uri, code)
    assertTrue(s"Missing compilation unit for $uri", driver.compilationUnits.contains(uri))
    val unit = driver.compilationUnits(uri)
    assertEquals(code, unit.source.textContent())
    unit

  @Test def `reopen-with-unchanged-content`: Unit =
    val first = compile(uri, original)
    driver.close(uri)
    assertNotSame(first, compile(uri, original))

  @Test def `reopen-with-changed-content`: Unit =
    val first = compile(uri, original)
    driver.close(uri)
    assertNotSame(first, compile(uri, edited))

  @Test def `reuse-unchanged-open-file`: Unit =
    val first = compile(uri, original)
    assertSame(first, compile(uri, original))

  @Test def `recompile-changed-open-file`: Unit =
    val first = compile(uri, original)
    assertNotSame(first, compile(uri, edited))

  @Test def `recompile-after-switching-files`: Unit =
    val first = compile(uri, original)
    compile(URI.create("file:/B.scala"), "object B")
    assertNotSame(first, compile(uri, original))
