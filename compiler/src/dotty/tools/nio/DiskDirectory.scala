package dotty.tools.nio

import java.io.IOException
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileAlreadyExistsException, FileVisitResult, SimpleFileVisitor, Files as JFiles, Path as JPath}

import scala.annotation.stableNull
import scala.collection.mutable

private object DiskDirectory:
  def get(path: String): Option[FileContainer] =
    val jpath = JPath.of(path).normalize()
    Option.when(JFiles.isDirectory(jpath))(new DiskDirectory(jpath, null))

  def getOrCreate(path: String): FileContainer =
    val jpath = JPath.of(path).normalize()
    if !JFiles.isDirectory(jpath) then
      try JFiles.createDirectories(jpath)
      catch case e: FileAlreadyExistsException =>
        // could have been created in the meantime, so recheck
        if !JFiles.isDirectory(jpath) then throw new IllegalArgumentException(s"$path exists but is not a directory")
    new DiskDirectory(jpath, null)

  def workingDirectory(): FileContainer =
    new DiskDirectory(JPath.of(".").normalize(), null)

  def createTemporary(nameHint: String): FileContainer =
    new DiskDirectory(JFiles.createTempDirectory(nameHint).normalize(), null)

  private val VisitOptions: java.util.Set[java.nio.file.FileVisitOption] =
    java.util.Set.of(java.nio.file.FileVisitOption.FOLLOW_LINKS)

// Invariant: `underlying` is normalized
private final class DiskDirectory(private val underlying: JPath, namespace: String | Null) extends FileContainer, DiskEntry(underlying, namespace):
  override def entries: Iterable[FileSystemEntry] =
    entries(includeFiles = true, includeDirs = true)

  override def files: Iterable[File] =
    entries(includeFiles = true, includeDirs = false)

  override def containers: Iterable[FileContainer] =
    entries(includeFiles = false, includeDirs = true)

  override def getFile(path: String, extension: String | Null = null, separator: Char = FileSystemEntry.separator): Option[File] =
    val jpath = underlying.resolve(FileContainer.getPath(path, extension, separator)).normalize()
    Option.when(JFiles.isRegularFile(jpath))(new DiskFile(jpath, namespace))

  override def getContainer(path: String, separator: Char = FileSystemEntry.separator): Option[FileContainer] =
    val jpath = underlying.resolve(FileContainer.getPath(path, null, separator)).normalize()
    Option.when(JFiles.isDirectory(jpath))(new DiskDirectory(jpath, namespace))

  override def getOrCreateFile(path: String, extension: String | Null = null, separator: Char = FileSystemEntry.separator): File =
    val jpath = underlying.resolve(FileContainer.getPath(path, extension, separator)).normalize()
    if JFiles.isRegularFile(jpath) then
      new DiskFile(jpath, namespace)
    else
      try
        val parent = jpath.getParent
        if parent != null then JFiles.createDirectories(parent)
        new DiskFile(JFiles.createFile(jpath), namespace)
      catch case _: FileAlreadyExistsException => throw new IllegalArgumentException(s"$jpath already exists but is not a file")

  override def getOrCreateContainer(path: String, separator: Char = FileSystemEntry.separator): FileContainer =
    val jpath = underlying.resolve(FileContainer.getPath(path, null, separator)).normalize()
    try new DiskDirectory(JFiles.createDirectories(jpath), namespace)
    catch case _: FileAlreadyExistsException => throw new IllegalArgumentException(s"$jpath already exists but is not a directory")

  override def deleteRecursively(): Unit =
    try
      JFiles.walkFileTree(underlying, new SimpleFileVisitor[JPath]() {
        override def visitFile(file: JPath, attrs: BasicFileAttributes): FileVisitResult =
          JFiles.delete(file)
          FileVisitResult.CONTINUE
        override def postVisitDirectory(dir: JPath, exc: IOException): FileVisitResult =
          JFiles.delete(dir)
          FileVisitResult.CONTINUE
      })
    catch
      case _: IOException => () // we don't care if something doesn't exist, that's the point

  override def hashCode(): Int =
    underlying.hashCode()

  override def equals(obj: Any): Boolean = obj match
    case otherDiskDirectory: DiskDirectory => underlying.equals(otherDiskDirectory.underlying)
    case _ => false

  private def entries[T <: FileSystemEntry](includeFiles: Boolean, includeDirs: Boolean): Iterable[T] =
    val result = mutable.ArrayBuffer.empty[FileSystemEntry]
    JFiles.walkFileTree(underlying, DiskDirectory.VisitOptions, 1, new SimpleFileVisitor[JPath] {
      override def preVisitDirectory(dir: JPath, attrs: BasicFileAttributes): FileVisitResult =
        if includeDirs && (dir `ne` underlying) then
          result.addOne(new DiskDirectory(dir, namespace))
        FileVisitResult.CONTINUE

      override def visitFile(file: JPath, attrs: BasicFileAttributes): FileVisitResult =
        if attrs.isDirectory then
          if includeDirs then result.addOne(new DiskDirectory(file, namespace)) // weird but needed with JRT
        else
          if includeFiles then result.addOne(new DiskFile(file, namespace))
        FileVisitResult.CONTINUE
    })
    result.asInstanceOf[Iterable[T]]