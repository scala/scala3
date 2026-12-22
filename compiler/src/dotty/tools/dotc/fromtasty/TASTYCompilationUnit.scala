package dotty.tools.dotc.fromtasty

import dotty.tools.dotc.CompilationUnit
import dotty.tools.dotc.util.SourceFile

class TASTYCompilationUnit(val className: String, sourceFile: SourceFile) extends CompilationUnit(sourceFile, null) {
  override def toString: String = s"class file $className"
}
