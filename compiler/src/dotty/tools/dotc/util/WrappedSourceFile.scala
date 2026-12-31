package dotty.tools
package dotc
package util

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Decorators.*
import dotty.tools.dotc.util.Spans.*

object WrappedSourceFile:
  enum MagicHeaderInfo:
    case HasHeader(offset: Int, originalFile: SourceFile)
    case NoHeader

  import MagicHeaderInfo.*

  /** Convert a (source, span) pair into a SourcePosition, remapping through the
   * magic offset header if applicable. */
  def sourcePos(sourceFile: SourceFile, span: Span)(using Context): SourcePosition =
    lookupMagicHeader(sourceFile) match
      case HasHeader(offset, originalFile) if span.exists && span.start >= offset =>
        originalFile.atSpan(span.shift(-offset))
      case _ => sourceFile.atSpan(span)

  private def lookupMagicHeader(sourceFile: SourceFile)(using Context): MagicHeaderInfo =
    ctx.base.magicHeaderCache.getOrElseUpdate(sourceFile, {
      val magicHeader = ctx.settings.YmagicOffsetHeader.value
      if magicHeader.isEmpty then NoHeader
      else
        val text = sourceFile.textContent()
        val headerQuoted = java.util.regex.Pattern.quote("///" + magicHeader)
        val regex = s"(?m)^$headerQuoted:(.+)$$".r
        regex.findFirstMatchIn(text) match
          case Some(m) =>
            val sourceStartOffset = sourceFile.nextLine(m.start)
            val name = m.group(1).nn
            val src = ctx.getSource(name)
            if src.hasContent then
              HasHeader(sourceStartOffset, src)
            else
              report.warning(em"original source file not found: $name")
              NoHeader
          case None => NoHeader
    })
