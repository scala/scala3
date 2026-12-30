package dotty.tools.nio

import java.io.{BufferedReader, BufferedWriter, InputStream, OutputStream}
import java.nio.file.{FileAlreadyExistsException, OpenOption, StandardCopyOption, StandardOpenOption, Files as JFiles, Path as JPath}

import scala.annotation.stableNull
import scala.jdk.CollectionConverters.IterableHasAsScala
import scala.io.Codec

private object DiskFile:
  def get(path: String): Option[File] =
    val jpath = JPath.of(path).normalize()
    Option.when(JFiles.isRegularFile(jpath))(new DiskFile(jpath, null))

  def getOrCreate(path: String): File =
    val jpath = JPath.of(path).normalize()
    if !JFiles.isRegularFile(jpath) then
      val parent = jpath.getParent
      if parent != null then JFiles.createDirectories(parent)
      try JFiles.createFile(jpath)
      catch case e: FileAlreadyExistsException =>
        // could have been created in the meantime, so recheck
        if !JFiles.isRegularFile(jpath) then throw new IllegalArgumentException(s"$path exists but is not a file")
    new DiskFile(jpath, null)

  def createTemporary(nameHint: String): File =
    new DiskFile(JFiles.createTempFile("", nameHint), null)

  def moveTo(file: File, path: String): Unit = file match
    case df: DiskFile => JFiles.move(JPath.of(df.path), JPath.of(path), StandardCopyOption.REPLACE_EXISTING)
    case _ => throw new IllegalArgumentException("Not a disk file, cannot move it")

  // We explicitly delete the existing file when not appending,
  // to ensure we do _not_ follow symlinks. E.g., if a symlink `foo/bar` exists to `baz`
  // and we want to write without appending to `foo/bar`, we must replace the symlink with a file, not replace `baz`
  private val options: Array[OpenOption] = Array(StandardOpenOption.APPEND, StandardOpenOption.CREATE)

// Invariant: `underlying` is normalized
private final class DiskFile(private val underlying: JPath, namespace: String | Null) extends File, DiskEntry(underlying, namespace):
  DiskLog.fileOpen(underlying)
  
  override def lastModifiedTime(): Long =
    DiskLog.fileAttributeRead(underlying, "lastModifiedTime")
    JFiles.getLastModifiedTime(underlying).toMillis

  override def delete(): Unit =
    DiskLog.fileDelete(underlying)
    JFiles.deleteIfExists(underlying)

  override def input(): InputStream =
    DiskLog.fileRead(underlying, "stream")
    JFiles.newInputStream(underlying)

  override def reader(codec: Codec): BufferedReader =
    DiskLog.fileRead(underlying, "reader")
    JFiles.newBufferedReader(underlying, codec.charSet)

  override def readBytes(): Array[Byte] =
    DiskLog.fileRead(underlying, "bytes")
    JFiles.readAllBytes(underlying)

  override def readText(codec: Codec): String =
    DiskLog.fileRead(underlying, "text")
    JFiles.readString(underlying, codec.charSet)

  override def readLines(codec: Codec): Iterable[String] =
    DiskLog.fileRead(underlying, "lines")
    JFiles.readAllLines(underlying, codec.charSet).asScala

  override def output(append: Boolean): OutputStream =
    DiskLog.fileWrite(underlying, "stream")
    if !append then JFiles.deleteIfExists(underlying)
    JFiles.newOutputStream(underlying, DiskFile.options*)

  override def writer(codec: Codec, append: Boolean): BufferedWriter =
    DiskLog.fileWrite(underlying, "writer")
    if !append then JFiles.deleteIfExists(underlying)
    JFiles.newBufferedWriter(underlying, codec.charSet, DiskFile.options*)

  override def writeText(str: String, codec: Codec, append: Boolean): Unit =
    DiskLog.fileWrite(underlying, "text")
    if !append then JFiles.deleteIfExists(underlying)
    JFiles.writeString(underlying, str, codec.charSet, DiskFile.options*)

  override def copyTo(other: File): Unit = other match
    case other if this == other => ()
    case otherDiskFile: DiskFile =>
      DiskLog.fileCopy(underlying, otherDiskFile.underlying)
      JFiles.deleteIfExists(otherDiskFile.underlying)
      JFiles.copy(underlying, otherDiskFile.underlying)
    case _ => super.copyTo(other)

  override def hashCode(): Int =
    underlying.hashCode()

  override def equals(obj: Any): Boolean = obj match
    case otherDiskFile: DiskFile => underlying.equals(otherDiskFile.underlying)
    case _ => false