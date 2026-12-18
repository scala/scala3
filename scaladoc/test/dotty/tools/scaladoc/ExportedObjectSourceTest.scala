package dotty.tools.scaladoc

import org.junit.Assert.assertEquals
import org.junit.Test

class ExportedObjectSourceTest extends ScaladocTest("i27875"):

  @Test
  def exportedObjectsAreLocatedAtTheirExportClause(): Unit = withModule { module =>
    def collect(m: Member): Seq[Member] = m +: m.members.flatMap(collect)
    val sourceLines = collect(module.rootPackage)
      .find(_.fullName == "tests.i27875.Lift")
      .toList
      .flatMap(_.members)
      .collect { case m if m.kind.isInstanceOf[Kind.Exported] => m.name -> m.sources.map(_.lineNumber) }
      .toMap
    // zero-based lines of the `export` clauses in the test case
    assertEquals(Map("optionBranch" -> Some(11), "Syntax" -> Some(12)), sourceLines)
  }
