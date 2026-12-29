package dotty.tools.repl.worksheet

import dotty.tools.dotc.config.Feature
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Denotations.Denotation
import dotty.tools.dotc.core.Flags.*
import dotty.tools.dotc.core.NameKinds.SimpleNameKind
import dotty.tools.dotc.core.NameOps.*
import dotty.tools.dotc.core.Phases.checkCapturesPhase
import dotty.tools.dotc.core.Phases.typerPhase
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.StdNames.str
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.io.PlainFile.toPlainFile
import dotty.tools.repl.DependencyResolver
import dotty.tools.repl.Rendering
import dotty.tools.repl.Rendering.showUser
import dotty.tools.repl.ReplBytecodeInstrumentation
import dotty.tools.repl.ReplCompiler
import dotty.tools.repl.ScalaClassLoader.*
import dotty.tools.repl.State

import java.io.ByteArrayOutputStream
import java.io.InterruptedIOException
import java.io.OutputStream
import java.io.PrintStream
import java.nio.channels.ClosedByInterruptException
import java.nio.charset.StandardCharsets
import scala.util.control.NonFatal

private final case class StatementOutcome(
    rendered: Option[WorksheetStatement],
    state: State,
    failure: Option[WorksheetDiagnostic]
)

private final class StatementRunner(startup: ReplStartup, screenWidth: Int):
  @volatile private var cancelRequested = false

  def beginEvaluation(): Unit = cancelRequested = false

  def isCancelled: Boolean = cancelRequested

  private def rendering: Rendering = startup.driver.replRendering

  def addToClasspath(files: List[java.io.File], state: State): Unit =
    if files.nonEmpty then
      given Context = state.context
      DependencyResolver.addToCompilerClasspath(files)
      rendering.addToClasspath(files.map(_.toPath.toPlainFile))

  def beginRun(state: State): Unit =
    ReplBytecodeInstrumentation.setStopFlag(
      rendering.classLoader()(using state.context),
      cancelRequested
    )

  def runOne(compiled: CompiledStatement, state: State): StatementOutcome =
    val loader = rendering.classLoader()(using state.context)
    loader.asContext:
      val (outcome, output) = StatementRunner.capturing:
        try Right(binders(compiled.objectIndex)(using state.context))
        catch
          case exception: ExceptionInInitializerError => Left(exception)
          case death: ThreadDeath => Left(death)
          case NonFatal(exception) => Left(exception)
      outcome match
        case Right(values) =>
          StatementOutcome(
            WorksheetRendering.render(compiled.input.position, values, output, screenWidth),
            state,
            None
          )
        case Left(exception) =>
          val cause = Rendering.rootCause(exception)
          val message =
            if isCancellation(cause) then WorksheetDiagnostic.cancelled
            else
              s"${cause.getClass.getName}: ${Option(cause.getMessage).getOrElse("")}"
                .stripSuffix(": ") + stackTrace(cause)
          StatementOutcome(
            None,
            state.invalidateCurrentObject,
            Some(
              WorksheetDiagnostic(
                compiled.input.position,
                message,
                WorksheetDiagnosticSeverity.Error
              )
            )
          )

  private def isCancellation(cause: Throwable): Boolean = cause match
    case _: ThreadDeath => true
    case _: InterruptedException | _: ClosedByInterruptException | _: InterruptedIOException =>
      cancelRequested
    case _ => false

  private def stackTrace(exception: Throwable, seen: Set[Throwable] = Set.empty): String =
    val calls = exception.getStackTrace
      .takeWhile(!_.getClassName.startsWith(str.REPL_SESSION_LINE))
      .map(call => s"\n\tat $call")
    val cause = Option(exception.getCause)
      .filterNot(seen + exception)
      .map(cause => s"\nCaused by: $cause${stackTrace(cause, seen + exception)}")
    (calls ++ cause).mkString

  private def binders(objectIndex: Int)(using Context): List[RenderedBinder] =
    val renderPhase =
      if Feature.ccEnabledSomewhere && checkCapturesPhase.exists then checkCapturesPhase
      else typerPhase.next

    atPhase(renderPhase) {
      val path = nme.EMPTY_PACKAGE ++ "." ++ ReplCompiler.objectNames(objectIndex)
      val module = requiredModule(path)
      val rendered = module.info.fields
        .filterNot(_.symbol.isOneOf(ParamAccessor | Private | Synthetic | Artifact | Module))
        .filter(_.symbol.name.is(SimpleNameKind))
        .toList
        .flatMap(binder)
      if rendered.isEmpty then
        Class.forName(module.moduleClass.fullName.encode.toString, true, rendering.classLoader())
      rendered
    }

  private def binder(denotation: Denotation)(using Context): Option[RenderedBinder] =
    val symbol = denotation.symbol
    val name = symbol.name.show.stripSuffix(str.REPL_ASSIGN_SUFFIX)
    val tpe = symbol.info.widen.show
    if symbol.is(Lazy) then Some(RenderedBinder.Declaration(symbol.showUser))
    else
      rendering
        .valueOf(symbol, s"$name: $tpe = ".length)
        .map(value => RenderedBinder.Value(name, tpe, value.plainText))

  def cancel(): Unit =
    cancelRequested = true
    Option(rendering.myClassLoader).foreach(ReplBytecodeInstrumentation.setStopFlag(_, true))

private object StatementRunner:
  @volatile private var latest = new ByteArrayOutputStream

  /** A pool thread keeps the `Console` of the statement that started it, and sessions share pool
   *  threads. So what it prints after that statement has ended goes to the latest one of any session.
   */
  private final class Output(own: ByteArrayOutputStream) extends OutputStream:
    @volatile var hasEnded = false
    private def target = if hasEnded then latest else own
    override def write(byte: Int): Unit = target.write(byte)
    override def write(bytes: Array[Byte], offset: Int, length: Int): Unit =
      target.write(bytes, offset, length)

  def capturing[A](body: => A): (A, String) =
    val buffer = new ByteArrayOutputStream
    latest = buffer
    val output = new Output(buffer)
    val stream = new PrintStream(output, true, StandardCharsets.UTF_8)
    val result = Console.withOut(stream)(Console.withErr(stream)(body))
    stream.flush()
    output.hasEnded = true
    (result, buffer.toString(StandardCharsets.UTF_8))
