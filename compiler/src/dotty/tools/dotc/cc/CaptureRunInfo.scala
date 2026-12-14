package dotty.tools.dotc
package cc

import core.Contexts.{Context, atPhase, ctx}
import core.Flags.SelfName
import core.Phases.Phase
import core.Symbols.Symbol
import core.Types.{ThisType, Type}
import util.EqHashMap
import config.Printers.capt

trait CaptureRunInfo:
  self: Run =>
  private var maxSize = 0
  private var maxPath: List[CaptureSet.DerivedVar] = Nil

  /** Reified post-CC infos of definitions whose inferred types or self types were
   *  materialized for pickling, installed via `CheckCaptures.transformSym` so
   *  downstream phases (including `Pickler`, `sbt.ExtractAPI`, `Inlining`, and
   *  `RefChecks`) see the same types as TASTy.
   */
  private val materializedInfos = EqHashMap[Symbol, Type]()

  def recordMaterializedInfo(sym: Symbol, info: Type): Unit =
    materializedInfos(sym) = info

  def lookupMaterializedInfo(sym: Symbol): Type | Null =
    materializedInfos.lookup(sym)

  /** Force `CheckCaptures.transformSym` on every recorded symbol so its post-CC
   *  denotation is installed immediately, and also update its pre-CC denotation
   *  so subsequent runs in multi-run compilers (e.g. REPL, where `updateValidity`
   *  brings prior-run denotations forward across runs) see the materialized info
   *  during `Setup` as well, matching TASTy unpickling. Finally clear the map so
   *  no symbols are retained.
   */
  def applyAndClearMaterializedInfos(ccPhase: Phase)(using Context): Unit =
    if materializedInfos.size > 0 then
      try
        if ccPhase.next.exists then
          atPhase(ccPhase.next):
            val it = materializedInfos.keysIterator
            while it.hasNext do
              it.next().denot
        if ccPhase.prev.exists then
          atPhase(ccPhase.prev):
            val it = materializedInfos.iterator
            while it.hasNext do
              val (sym, matInfo) = it.next()
              val d = sym.denot
              if d.exists then
                d.info = matInfo
                if sym.isClass then
                  sym.thisType.asInstanceOf[ThisType].invalidateCaches()
                else if sym.is(SelfName) && sym.owner.isClass then
                  sym.owner.thisType.asInstanceOf[ThisType].invalidateCaches()
      finally
        materializedInfos.clear()

  def clearMaterializedInfos(): Unit =
    materializedInfos.clear()

  def recordPath(size: Int, path: => List[CaptureSet.DerivedVar]): Unit =
    if size > maxSize then
      maxSize = size
      maxPath = path

  def printMaxPath()(using Context): Unit =
    if maxSize > 0 then
      println(s"max derived capture set path length: $maxSize")
      println(s"max derived capture set path: ${maxPath.map(_.summarize).reverse}")

  protected def reset(): Unit =
    maxSize = 0
    maxPath = Nil
    materializedInfos.clear()
end CaptureRunInfo
