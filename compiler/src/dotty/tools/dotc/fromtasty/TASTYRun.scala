package dotty.tools
package dotc
package fromtasty

import nio.*
import core.Contexts.*
import dotty.tools.dotc.util.SourceFile

class TASTYRun(comp: Compiler, ictx: Context) extends Run(comp, ictx) {
  override def compile(files: List[File]): Unit = {
    val units = tastyUnits(files)
    compileUnits(units)
  }

  private def tastyUnits(files: List[File]): List[TASTYCompilationUnit] =
    val fromTastyIgnoreList = ctx.settings.YfromTastyIgnoreList.value.toSet
    // Resolve class names of tasty and jar files
    files.flatMap { file =>
      if file.extension.isJar then
        val jarContainer = FileContainer.getFromFile(file, ctx.settings.javaOutputVersion.value, ctx.settings.XjarCompressionLevel.value).get
        jarContainer
          .recursiveEntries
          .collect{ case f: File if f.extension.isTasty => (f, f.pathRelativeTo(jarContainer).stripPrefix("/")) }
          .filter((_, p) => !fromTastyIgnoreList(p.replace('/', FileSystemEntry.separator)))
          .map((f, e) => new TASTYCompilationUnit(e.stripSuffix(".tasty").replace('/', '.'), SourceFile.fromFile(f)))
          .toList
      else if file.extension.isTasty then
        TastyFileUtil.getClassName(file)
          .map(cn => new TASTYCompilationUnit(cn, SourceFile.fromFile(file)))
      else if file.extension.isBetasty && ctx.withBestEffortTasty then
        TastyFileUtil.getClassName(file, withBestEffortTasty = true)
          .map(cn => new TASTYCompilationUnit(cn, SourceFile.fromFile(file)))
      else
        report.error(s"File extension given to TASTY compiler is not `tasty` or `jar`: ${file.path}")
        Nil
    }
}
