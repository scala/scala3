package scala.quoted
package staging

import dotty.tools.dotc.{CompilationUnit, NoCompilationUnit}

/** Compilation unit containing the contents of a quoted expression */
private class ExprCompilationUnit(val exprBuilder: Quotes => Expr[?]) extends CompilationUnit(NoCompilationUnit.source, NoCompilationUnit.info)
