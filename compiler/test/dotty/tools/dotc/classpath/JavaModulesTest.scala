package dotty.tools.dotc
package classpath

import dotty.tools.DottyTest

import org.junit.Assert.*
import org.junit.Test

class JavaModulesTest extends DottyTest:
  private def exports(module: String): List[String] =
    JavaModules.exportedPackages(module) match
      case JavaModules.Lookup.Packages(pkgs) => pkgs
      case other => throw AssertionError(s"module $module should be importable, but was $other")

  @Test def javaBase(): Unit =
    val pkgs = exports("java.base")
    for expected <- List("java.lang", "java.util", "java.io", "java.nio.file") do
      assertTrue(s"java.base should export $expected", pkgs.contains(expected))

  @Test def qualifiedExportsAreExcluded(): Unit =
    val pkgs = exports("java.base")
    val leaked = pkgs.filter(p => p.startsWith("jdk.internal") || p.startsWith("sun."))
    assertEquals("qualified exports must not leak", Nil, leaked)

  @Test def transitiveRequiresAreFollowed(): Unit =
    val pkgs = exports("java.sql")
    assertTrue("own exports", pkgs.contains("java.sql"))
    assertTrue("via requires transitive java.logging", pkgs.contains("java.util.logging"))
    assertTrue("via requires transitive java.xml", pkgs.contains("org.w3c.dom"))

  @Test def mandatedRequiresIsNotFollowed(): Unit =
    assertFalse("java.util must not come from java.sql", exports("java.sql").contains("java.util"))

  @Test def resultIsSortedAndDistinct(): Unit =
    val pkgs = exports("java.base")
    assertEquals("sorted", pkgs.sorted, pkgs)
    assertEquals("distinct", pkgs.distinct, pkgs)

  @Test def unknownModule(): Unit =
    assertEquals(JavaModules.Lookup.NotFound, JavaModules.exportedPackages("not.a.real.module"))

  @Test def aggregatorModulesAreNotRoots(): Unit =
    assertEquals(JavaModules.Lookup.NotReadable, JavaModules.exportedPackages("java.se"))
