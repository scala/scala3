package dotty.tools.pc

import scala.meta.pc.OffsetParams

import dotty.tools.dotc.ast.tpd.*
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags.*
import dotty.tools.dotc.core.Names.termName
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.interactive.InteractiveDriver
import dotty.tools.dotc.util.SourcePosition
import dotty.tools.pc.utils.InteractiveEnrichments.*

import org.eclipse.lsp4j as l

final class PcRenameProvider(
    driver: InteractiveDriver,
    params: OffsetParams,
    name: Option[String]
) extends WithSymbolSearchCollector[l.TextEdit](driver, params):
  import PcRenameProvider.Refused

  private val forbiddenMethods =
    Set("equals", "hashCode", "unapply", "apply", "<init>", "unary_!", "!")

  private val soughtSymbolNames = soughtSymbols match
    case Some((symbols, _)) =>
      symbols.filterNot(_.isError).map(symbol => symbol.decodedName.toString)
    case None => Set.empty[String]

  def canRenameSymbol(sym: Symbol)(using Context): Boolean =
    val decodedName = sym.decodedName
    def isForbiddenMethod = sym.is(Method) && forbiddenMethods(decodedName)
    def local = sym.ownersIterator.drop(1).exists(ow => ow.is(Method))
    def isInWorksheet = sym.source.path.isWorksheet
    !isForbiddenMethod && (local || isInWorksheet) && soughtSymbolNames(decodedName)

  def prepareRename(): Option[l.Range] =
    soughtSymbols.flatMap((symbols, pos) =>
      if symbols.forall(canRenameSymbol) then Some(pos.toLsp)
      else None
    )

  private val plainNewName = name.fold("newName")(_.stripBackticks)
  val newName = if name.isEmpty then plainNewName else plainNewName.backticked

  private def unaryOp(name: String): String =
    val op = name.stripPrefix(nme.UNARY_PREFIX.toString)
    if (op ne name) && nme.raw.isUnary(termName(op)) then op else ""

  private val soughtUnaryOps =
    val res = Set.newBuilder[String]
    soughtSymbolNames.foreach: name =>
      val op = unaryOp(name)
      if op.nonEmpty then res += op
    res.result()
  private val newUnaryOp = unaryOp(plainNewName)
  private val flipsAssociativity =
    soughtSymbolNames.exists(_.endsWith(":")) != plainNewName.endsWith(":")

  private def isInfix(tree: Tree | EndMarker, start: Int): Boolean = tree match
    // the collector's `new` workaround passes a constructor `Select`; a bare call has a qualifier of zero width
    case sel: Select if !sel.symbol.isConstructor && sel.qualifier.span.isCorrect =>
      val i = text.lastIndexWhere(c => !c.isWhitespace && c != '`', start - 1)
      i >= 0 && text(i) != '.'
    case _ => false

  def collect(
      parent: Option[Tree]
  )(tree: Tree | EndMarker, toAdjust: SourcePosition, sym: Option[Symbol]): l.TextEdit =
    val (pos, stripBackticks) = toAdjust.adjust(text, forRename = true)
    if soughtUnaryOps.nonEmpty && pos.span.isCorrect &&
      soughtUnaryOps(sourceText.substring(pos.start, pos.end))
    then if newUnaryOp.isEmpty then Refused else l.TextEdit(pos.toLsp, newUnaryOp)
    else if flipsAssociativity && isInfix(tree, pos.start) then Refused
    else l.TextEdit(pos.toLsp, if stripBackticks then plainNewName else newName)

  def rename(): List[l.TextEdit] =
    val (symbols, _) = soughtSymbols.getOrElse(Set.empty, pos)
    if symbols.nonEmpty && symbols.forall(canRenameSymbol(_))
    then
      val edits = result()
      if edits.contains(Refused) then Nil else edits
    else Nil
end PcRenameProvider

object PcRenameProvider:
  /** Marks a use that cannot keep its form under the new name; never sent to the client. */
  private val Refused = l.TextEdit()
