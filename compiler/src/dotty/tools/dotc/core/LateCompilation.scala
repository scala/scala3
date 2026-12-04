package dotty.tools
package dotc
package core

import Contexts.*
import Periods.*
import io.AbstractFile
import ast.untpd

/** How source files loaded on demand (from -sourcepath) are processed. */
trait LateCompilation:

  /** Whether a late-loaded file is typechecked in full, rather than completed on demand.
   */
  def typeCheck(using Context): Boolean

  /** Transform the tree of a late-loaded Scala file after parsing, before its symbols are entered.
   */
  def parsed(file: AbstractFile, tree: untpd.Tree)(using Context): untpd.Tree = tree

  /** Whether completers and lazy annotations of late-loaded files, created in an earlier run of
   *  an interactive compiler, can still run in a later run, instead of resulting in error types."
   */
  def completeInLaterRuns: Boolean = false

object LateCompilation:

  object Default extends LateCompilation:
    // Retained trees need typed trees for every loaded file
    def typeCheck(using Context): Boolean = ctx.settings.YretainTrees.value

  /** Should the context `c`, captured in an earlier run, be moved onto the current run by
   *  `rebaseContextRun`?
   */
  private def canRebaseContextRun(c: Context)(using Context): Boolean =
    val unit: CompilationUnit | Null = c.compilationUnit
    ctx.run != null
    && c.runId < ctx.runId
    && ctx.mode.is(Mode.Interactive)
    && ctx.base.lateCompilation.completeInLaterRuns
    && unit != null && unit.isLateCompiled

  /** The context `c` of a late-compiled file (a file of the source path loaded on demand), captured
   *  in an earlier run by a completer or a lazy annotation, moved onto the current run. `c` itself
   *  if it shouldn't be moved.
   *
   *  Rebased copies (now with replaced run-related values) are
   *  cached for the run, so the completers of a file share their outer contexts as they did before.
   */
  def rebaseContextRun(c: Context)(using Context): Context =
    if !canRebaseContextRun(c) then c
    else
      val run = ctx.run.nn
      val runId = ctx.runId
      val typerState = run.runContext.typerState
      def rebase(c: Context): Context =
        if c.run == null || c.runId == runId then c
        else
          run.rebasedContexts.lookup(c) match
            case null =>
              val copy = c.freshOver(rebase(c.outer))
                .setPeriod(Period(runId, c.phaseId))
                .setRun(run)
                .setTyperState(typerState)
              run.rebasedContexts(c) = copy
              copy
            case copy => copy.nn
      rebase(c)
