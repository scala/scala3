package dotty.tools
package dotc
package util

import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Decorators.*
import dotty.tools.dotc.util.Spans.*
import dotty.tools.nio.*

import scala.annotation.threadUnsafe
import scala.annotation.internal.sharable
import scala.collection.mutable
import scala.compiletime.uninitialized
import scala.io.Codec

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

abstract class SourceFile extends interfaces.SourceFile {
  private var cachedCharArrayContent: Array[Char] | Null = null
  @deprecated("Use `textContent` to not require a copy of the data.")
  override def content(): Array[Char] =
    initialize(cachedCharArrayContent, cachedCharArrayContent = _, textContent().toCharArray)

  @deprecated("Do not use java.io.")
  override def jfile: java.util.Optional[java.io.File] =
    try
      val f = new java.io.File(path)
      if f.exists() then java.util.Optional.of(f) else java.util.Optional.empty()
    catch case _: Exception => java.util.Optional.empty()

  /** Whether this source file represents incomplete input, i.e., the user might type more. */
  def maybeIncomplete: Boolean = false

  /** The name of this source file. */
  def name: String

  /** The extension of this source file. */
  def extension: FileExtension

  /** The path of this source file. */
  def path: String

  /** The path of this source file relative to the source root. */
  def pathRelativeToSourceRoot: String

  /** The textual content of this source file, or an empty string if this is not a textual source file. */
  def textContent(): String

  /** Overwrites the textual content of this source file with the given content. */
  def overwriteTextContent(content: String): Unit

  def apply(idx: Int): Char = textContent().charAt(idx)

  /** length of the original source file
   * Note that when the source is from Tasty, textContent() could be empty even though length > 0.
   * Use textContent().length to determine the length of textContent(). */
  def length: Int =
    if lineIndicesCache != null then lineIndicesCache.last
    else textContent().length

  /** true for all source files when the compiler has access to the underlying file */
  def hasContent: Boolean = true

  /** true for all source files except `NoSourceFile` */
  def exists: Boolean = true

  def atSpan(span: Span): SourcePosition =
    if (span.exists) SourcePosition(this, span)
    else NoSourcePosition

  private def calculateLineIndicesFromContents() = {
    val cs = textContent()
    val buf = new mutable.ArrayBuilder.ofInt // unboxed, unlike ArrayBuffer[Int]
    buf.sizeHint(cs.length / 30 + 2) // guess a short average line length to avoid regrowing
    buf.addOne(0)
    var i = 0
    while i < cs.length do
      val isLineBreak =
        val ch = cs(i)
        // don't identify the CR in CR LF as a line break, since LF will do.
        if ch == Chars.CR then i + 1 == cs.length || cs(i + 1) != Chars.LF
        else Chars.isLineBreakChar(ch)
      if isLineBreak then buf.addOne(i + 1)
      i += 1
    buf.addOne(cs.length) // sentinel, so that findLine below works smoother
    buf.result()
  }

  private var lineIndicesCache: Array[Int] = uninitialized

  private def lineIndices: Array[Int] =
    initialize(lineIndicesCache, lineIndicesCache = _, calculateLineIndicesFromContents())

  def setLineIndicesFromLineSizes(sizes: => Array[Int]): Unit =
    if lineIndicesCache == null then
      val lines = sizes.length
      val indices = new Array[Int](lines + 1)
      var i = 0
      val penultimate = lines - 1
      while i < penultimate do
        indices(i + 1) = indices(i) + sizes(i) + 1 // `+1` for the '\n' at the end of the line
        i += 1
      indices(lines) = indices(penultimate) + sizes(penultimate) // last line does not end with '\n'
      lineIndicesCache = indices

  /** Map line to offset of first character in line */
  def lineToOffset(index: Int): Int = lineIndices(index)

  /** Like `lineToOffset`, but doesn't crash if the index is out of bounds. */
  def lineToOffsetOpt(index: Int): Option[Int] =
    if (index < 0 || index >= lineIndices.length)
      None
    else
      Some(lineToOffset(index))

  /** A cache to speed up offsetToLine searches to similar lines */
  private var lastLine = 0

  /** Convert offset to line in this source file
   * Lines are numbered from 0
   */
  def offsetToLine(offset: Int): Int =
    lastLine = Util.bestFit(lineIndices, lineIndices.length, offset, lastLine)
    if (offset >= length) lastLine -= 1 // compensate for the sentinel
    lastLine

  /** The index of the first character of the line containing position `offset` */
  def startOfLine(offset: Int): Int =
    require(offset >= 0)
    lineToOffset(offsetToLine(offset))

  /** The start index of the line following the one containing position `offset` */
  def nextLine(offset: Int): Int =
    lineToOffset(offsetToLine(offset) + 1 min lineIndices.length - 1)

  /** The content of the line containing position `offset` */
  def lineContent(offset: Int): String =
    if textContent.isEmpty then
      ""
    else
      textContent.substring(startOfLine(offset), nextLine(offset))

  /** The column corresponding to `offset`, starting at 0 */
  def column(offset: Int): Int =
    val idx = startOfLine(offset)
    offset - idx

  /** The padding of the column corresponding to `offset`, includes tabs */
  def startColumnPadding(offset: Int): String =
    var idx = startOfLine(offset)
    val pad = new StringBuilder
    val text = textContent()
    while (idx != offset) {
      pad.append(if idx < text.length && text(idx) == '\t' then '\t' else ' ')
      idx += 1
    }
    pad.result()

  override def toString: String =
    s"<source file at $path>"
}

object SourceFile {
  implicit def fromContext(using Context): SourceFile = ctx.source

  /** Creates a source file from the given text or binary file. */
  def fromFile(file: File)(using Context): SourceFile =
    if file.extension.isScala || file.extension.isJava then
      new TextSourceFile(file, ctx.settings.sourceroot.value, Codec(ctx.settings.encoding.value))
    else if file.extension.isClass || file.extension.isTasty || file.extension.isBetasty then
      new BinarySourceFile(file, ctx.settings.sourceroot.value)
    else
      throw new AssertionError(s"SourceFile.fromFile called with unknown file type. File name: '${file.name}'")

  /** Creates a source file from the given path, assumed to not exist on disk. */
  def missing(path: String): SourceFile =
    new MissingSourceFile(path)

  /** Creates a source file with the given path and content, optionally marked as maybe incomplete. */
  def virtual(path: String, content: String, maybeIncomplete: Boolean = false): SourceFile =
    new VirtualSourceFile(path, content, maybeIncomplete)

  /** Source file based on a file the compiler has access to. */
  private abstract class FileBasedSourceFile(val file: File, sourceRoot: FileContainer) extends SourceFile {
    override def name: String =
      file.name

    override def extension: FileExtension =
      file.extension

    override def path: String =
      file.path

    @threadUnsafe override lazy val pathRelativeToSourceRoot: String =
      // Consistently use '/' as separator so any path loaded from anywhere
      // is guaranteed to have the same separator. Otherwise, we'd see, e.g., "a\path",
      // and wonder "is this a Windows 2-part path, or a non-Windows file name with a backslash in it?"
      file.pathRelativeTo(sourceRoot).replace(FileSystemEntry.separator, '/')

    override def equals(obj: Any): Boolean = obj match
      case other: FileBasedSourceFile => file == other.file
      case _ => false

    override def hashCode(): Int =
      file.hashCode()
  }

  /** Source file based on a path the compiler knows about but has no access to. */
  private abstract class PathBasedSourceFile(val path: String) extends SourceFile {
    @threadUnsafe override val name: String =
      val idx = path.lastIndexOf(FileSystemEntry.separator)
      if idx == -1 then path else path.substring(idx + 1)

    override def extension: FileExtension =
      FileExtension.fromPath(path)

    override def pathRelativeToSourceRoot: String =
      path

    override def equals(obj: Any): Boolean = obj match
      case other: PathBasedSourceFile => path == other.path
      case _ => false

    override def hashCode(): Int =
      path.hashCode()
  }


  /** .scala or .java file that the compiler can read. */
  private final class TextSourceFile(file: File, sourceRoot: FileContainer, codec: Codec) extends FileBasedSourceFile(file, sourceRoot) {
    private var cachedTextContent: String | Null = null

    override def textContent(): String =
      initialize(cachedTextContent, cachedTextContent = _, file.readText(codec))

    override def overwriteTextContent(content: String): Unit =
      file.writeText(content, codec)
      cachedTextContent = content
  }

  /** .class, .tasty, or .betasty file that the compiler can read. */
  private final class BinarySourceFile(file: File, sourceRoot: FileContainer) extends FileBasedSourceFile(file, sourceRoot) {
    override def hasContent: Boolean = false
    override def textContent(): String = ""
    override def overwriteTextContent(content: String): Unit = throw new IllegalStateException("Cannot write text to a binary file")
  }

  /** Source file whose existence is implied by a position in TASTY, but that the compiler has no access to. */
  private final class MissingSourceFile(path: String) extends PathBasedSourceFile(path) {
    override def hasContent: Boolean = false
    override def textContent(): String = ""
    override def overwriteTextContent(content: String): Unit = throw new IllegalStateException("Cannot write text to an unknown file")
  }

  /** Source file that only exists in memory, uniquely identified by a path.
   *  (This one technically could be replaced by ScalaSourceFile with a virtual file, but parts of the compiler tests depend on specific paths,
   *   e.g., we must be able to create a virtual source file with an exact path that happens to also exist on disk) */
  private final class VirtualSourceFile(path: String, var myContent: String, override val maybeIncomplete: Boolean) extends PathBasedSourceFile(path) {
    override def textContent(): String =
      myContent

    override def overwriteTextContent(content: String): Unit =
      myContent = content
  }
}

/** The lack of information about a source file, e.g., for synthetic definitions. */
@sharable object NoSourceFile extends SourceFile {
  override def textContent(): String = ""
  override def overwriteTextContent(content: String): Unit = throw new IllegalStateException("Cannot write text to a missing file")
  override def name: String = "<no file>"
  override def extension: FileExtension = FileExtension.empty
  override def path: String = "<no file>"
  override def pathRelativeToSourceRoot: String = "<no file>"
  override def hasContent: Boolean = false
  override def exists: Boolean = false
  override def atSpan(span: Span): SourcePosition = NoSourcePosition
  override def toString: String = "<no file>"
}
