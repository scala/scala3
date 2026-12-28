package dotty.tools.scaladoc

import org.junit.Assert.assertEquals
import org.junit.Test

class DefinitionClassesTest extends ScaladocTest("definitionClasses"):

  @Test
  def runTest(): Unit = withModule { module =>
    def collect(m: Member): Seq[Member] = m +: m.members.flatMap(collect)
    val observe = collect(module.rootPackage)
      .find(_.fullName == "tests.definitionClasses.DiscreteAccumulator")
      .toList
      .flatMap(_.members)
      .filter(m => m.name == "observe" && m.inheritedFrom.isEmpty)
      .map(_.origin match
        case o: Origin.Overrides => o.overriddenMembers.map(_.name)
        case o => Seq(o.toString)
      )
    assertEquals(
      List(Seq("Accumulator")),
      observe
    )
  }
