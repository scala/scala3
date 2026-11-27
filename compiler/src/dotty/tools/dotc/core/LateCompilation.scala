package dotty.tools
package dotc
package core

import Contexts.*
import Symbols.*
import io.AbstractFile
import ast.untpd

/** How source files loaded on demand (from the source path) are processed. */
trait LateCompilation:

  /** Whether a late-loaded file is typechecked in full, rather than completed on demand.
   */
  def typeCheck(using Context): Boolean

  /** Transform the tree of a late-loaded Scala file after parsing, before its symbols are entered.
   *  For instance, the presentation compiler prunes bodies that cannot affect signatures.
   */
  def parsed(file: AbstractFile, tree: untpd.Tree)(using Context): untpd.Tree = tree

  /** Called once a late-loaded file is entered, with the symbols it entered into packages. */
  def entered(file: AbstractFile, roots: List[Symbol])(using Context): Unit = ()

object LateCompilation:

  /** Retained trees need typed trees for every loaded file. */
  object Default extends LateCompilation:
    def typeCheck(using Context): Boolean = ctx.settings.YretainTrees.value
