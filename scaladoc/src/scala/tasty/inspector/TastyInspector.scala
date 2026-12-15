// Renamed copy of tasty-inspector/src/scala/tasty/inspector/TastyInspector.scala
// FIXME remove this copy of the file
// Since copying, an inspectAllTastyFilesInContext method was added for scaladoc only
// to fix regressions introduced by the switch from old to a new TastyInspector

package scala.tasty.inspector

import scala.quoted._
import scala.quoted.runtime.impl.QuotesImpl

import dotty.tools.dotc.Compiler
import dotty.tools.dotc.Driver
import dotty.tools.dotc.Run
import dotty.tools.dotc.core.Contexts.{Context, ctx}
import dotty.tools.dotc.core.Mode
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.fromtasty._
import dotty.tools.dotc.quoted.QuotesCache
import dotty.tools.dotc.util.ClasspathFromClassloader
import dotty.tools.dotc.CompilationUnit
import dotty.tools.unsupported
import dotty.tools.dotc.report
import dotty.tools.nio.*
import dotty.tools.dotc.classpath.ClassPath

object ScaladocInternalTastyInspector:

  /** Load and process TASTy files using TASTy reflect
   *
   *  @param tastyFiles List of paths of `.tasty` files
   *
   *  @return boolean value indicating whether the process succeeded
   */
  def inspectTastyFiles(tastyFiles: List[String])(inspector: Inspector): Boolean =
    inspectAllTastyFiles(tastyFiles, Nil, Nil)(inspector)

  /** Load and process TASTy files in a `jar` file using TASTy reflect
   *
   *  @param jars Path of `.jar` file
   *
   *  @return boolean value indicating whether the process succeeded
   */
  def inspectTastyFilesInJar(jar: String)(inspector: Inspector): Boolean =
    inspectAllTastyFiles(Nil, List(jar), Nil)(inspector)

  private def checkFiles(tastyFiles: List[String], jars: List[String]): Unit =
    def checkFile(fileName: String, extCheck: FileExtension => Boolean, ext: String): Unit =
      File.getOnDisk(fileName) match
        case Some(file) =>
          if !extCheck(file.extension) then
            throw new IllegalArgumentException(s"File extension is not `.$ext`: $file")
        case None =>
          throw new IllegalArgumentException(s"File not found: ${fileName}")
    tastyFiles.foreach(checkFile(_, _.isTasty, "tasty"))
    jars.foreach(checkFile(_, _.isJar, "jar"))

  /** Added for Scaladoc-only.
   *  Meant to fix regressions introduces by the switch from old to new TastyInspector:
   *    - https://github.com/scala/scala3/issues/18231
   *    - https://github.com/scala/scala3/issues/20476
   *  Stable TastyInspector API does not support passing compiler context.
   */
  def inspectAllTastyFilesInContext(tastyFiles: List[String], jars: List[String], dependenciesClasspath: List[String])(inspector: Inspector)(using Context): Boolean =
    checkFiles(tastyFiles, jars)
    val classes = tastyFiles ::: jars
    classes.isEmpty
    || !inspectorDriver(inspector)
        .process(
          ("-from-tasty" :: "-Yretain-trees" :: classes).toArray,
          // pass the classpath via context setting instead of a flag
          // this avoids warnings about classpath set repeatedly (#22875)
          ctx.fresh.setSetting(ctx.settings.classpath, fullClasspath(dependenciesClasspath))
        )
        .hasErrors

  /** Load and process TASTy files using TASTy reflect
   *
   *  @param tastyFiles List of paths of `.tasty` files
   *  @param jars List of path of `.jar` files
   *  @param dependenciesClasspath Classpath with extra dependencies needed to load class in the `.tasty` files
   *
   *  @return boolean value indicating whether the process succeeded
   */
  def inspectAllTastyFiles(tastyFiles: List[String], jars: List[String], dependenciesClasspath: List[String])(inspector: Inspector): Boolean =
    checkFiles(tastyFiles, jars)
    val files = tastyFiles ::: jars
    inspectFiles(dependenciesClasspath, files)(inspector)

  private def inspectorDriver(inspector: Inspector) =
    class InspectorDriver extends Driver:
      override protected def newCompiler(implicit ctx: Context): Compiler = new TastyFromClass

    class TastyInspectorPhase extends Phase:
      override def phaseName: String = "tastyInspector"

      override def runOn(units: List[CompilationUnit])(using ctx0: Context): List[CompilationUnit] =
        // NOTE: although this is a phase, do not expect this to be run with an xsbti.CompileProgress
        val ctx = QuotesCache.init(ctx0.fresh)
        runOnImpl(units)(using ctx)

      private def runOnImpl(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        val quotesImpl = QuotesImpl()
        class TastyImpl(val path: String, val ast: quotesImpl.reflect.Tree) extends Tasty[quotesImpl.type] {
          val quotes = quotesImpl
        }
        val tastys = units.map(unit => new TastyImpl(unit.source.path , unit.tpdTree.asInstanceOf[quotesImpl.reflect.Tree]))
        inspector.inspect(using quotesImpl)(tastys)
        units

      override def run(implicit ctx: Context): Unit = unsupported("run")
    end TastyInspectorPhase

    class TastyFromClass extends TASTYCompiler:

      override protected def frontendPhases: List[List[Phase]] =
        List(new ReadTasty) :: // Load classes from tasty
        Nil

      override protected def picklerPhases: List[List[Phase]] = Nil

      override protected def transformPhases: List[List[Phase]] = Nil

      override protected def backendPhases: List[List[Phase]] =
        List(new TastyInspectorPhase) ::  // Perform a callback for each compilation unit
        Nil

      override def newRun(implicit ctx: Context): Run =
        reset()
        val ctx2 = ctx.fresh
            .addMode(Mode.ReadPositions)
            .setSetting(ctx.settings.XreadComments, true)
        new TASTYRun(this, ctx2)

    new InspectorDriver

  private def fullClasspath(classpath: List[String]): String =
    val currentClasspath = ClasspathFromClassloader(getClass.getClassLoader)
    (classpath :+ currentClasspath).mkString(ClassPath.pathSeparator)

  private def inspectorArgs(classpath: List[String], classes: List[String]): Array[String] =
    ("-from-tasty" :: "-Yretain-trees" :: "-classpath" :: fullClasspath(classpath) :: classes).toArray


  private def inspectFiles(classpath: List[String], classes: List[String])(inspector: Inspector): Boolean =
    classes match
      case Nil => true
      case _ =>
        val reporter = inspectorDriver(inspector).process(inspectorArgs(classpath, classes))
        !reporter.hasErrors

  end inspectFiles


end ScaladocInternalTastyInspector
