package dotty.tools
package dotc
package parsing

import dotty.tools.nio.*
import util.*
import scala.io.Codec
import Tokens.*, Parsers.*
import ast.untpd.*
import scala.collection.mutable.ListBuffer

class ParserTest extends DottyTest {

  var parsed = 0
  val parsedTrees = new ListBuffer[Tree]

  def reset() = {
    parsed = 0
    parsedTrees.clear()
  }

  private def parseSource(source: SourceFile): Tree = {
    //println("***** parsing " + source.file)
    val parser = new Parser(source)
    val tree = parser.parse()
    parsed += 1
    parsedTrees += tree
    tree
  }

  def parseText(code: String): Tree = parseSource(SourceFile.virtual("<code>", code))
}
