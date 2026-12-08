package dotty.tools.nio

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, InputStream, OutputStream, SequenceInputStream}
import java.nio.file.attribute.FileTime
import java.util.jar.*
import java.util.zip.*
import scala.annotation.tailrec
import scala.collection.mutable

// General implementation notes:
// - ZipEntry.getName is what we'd call its path, not just its filename
// - Paths within a ZIP end in '/' for directory entries and not for any other entry.
// - ZIP files _can_ contain entries for directories. but they don't have to, the existence of 'foo/bar.txt' implies the existence of 'foo/'.
// - While Java's ZipFile provides random access by name, there is no concept of "give me all the entries whose path starts with...".
//   We thus list all entries and cache them to avoid having to read a potentially large archive many times, as well as re-creating many instances of our Container/File types.
//   This also allows us to support modification, though we must know whether anything was modified so we don't re-write archives unnecessarily.

// Performance-wise, this is optimized for reading.

private object ZipContainer:
  // Paths within an archive are of the form path-to-archive!path/inside/archive, with / regardless of OS
  val containerToEntrySeparator = "!"
  val separator = "/"

  def open(file: File, version: String, compressionLevel: Int, manifest: Map[String, String]): FileContainer = file match
    case disk: DiskFile => new ZipContainer(disk.path, version, compressionLevel, manifest)
    case _ => throw new UnsupportedOperationException("Only on-disk archives are supported.")

  // Important: we do not want to create a JAR on disk until an entry is actually written (or later), see scala3 issue #27587
  def output(path: String, version: String, compressionLevel: Int, manifest: Map[String, String]): FileContainer =
    new ZipContainer(path, version, compressionLevel, manifest)

  private def openArchive(path: String, version: String, rootContainer: ZipEntryContainerBase): Option[ZipFile] =
    val jFile = new java.io.File(path)
    if jFile.isDirectory then
      throw new IllegalArgumentException(s"Cannot open an archive at '$path' as it is a directory.")
    // ZipFile refuses to open 0-length files, so we must only load it if there is a nonempty file
    // java.io.File::length() is documented to return 0 for nonexistent files
    if jFile.length() > 0 then
      val archive =
        if path.endsWith(".jar") then
          new JarFile(
            jFile,
            true, // default for `verify`
            ZipFile.OPEN_READ, // default for `mode`
            if version == "" then Runtime.version() else Runtime.Version.parse(version)
          )
        else
          new ZipFile(jFile)
      val stream = archive match
        case jar: JarFile => jar.versionedStream()
        case _ => archive.stream()
      stream.forEach(entry => if !entry.isDirectory && !entry.getName.startsWith("META-INF/") then rootContainer.addExistingFileEntry(entry, archive))
      Some(archive)
    else
      None

private final class ZipContainer private(val underlyingPath: String, version: String, compressionLevel: Int, manifest: Map[String, String]) extends ZipEntryContainerBase:
  val archive: Option[ZipFile] = ZipContainer.openArchive(underlyingPath, version, this: @unchecked)
  var modified: Boolean = false

  override def name: String =
    java.nio.file.Path.of(underlyingPath).getFileName.toString

  override def path: String =
    underlyingPath + ZipContainer.containerToEntrySeparator + ZipContainer.separator

  override def parent: FileContainer =
    FileContainer.getOrCreateOnDisk(java.nio.file.Path.of(underlyingPath).getParent.toString)

  override def enclosing: Option[File] =
    File.getOnDisk(underlyingPath)

  override def deleteRecursively(): Unit =
    archive.foreach(_.close())
    java.nio.file.Files.deleteIfExists(java.nio.file.Path.of(underlyingPath))

  override def close(): Boolean = {
    if modified then
      val outputManifest = archive match
        case Some(jf: JarFile) => Some(jf.getManifest)
        case Some(jf) => None
        case None if underlyingPath.endsWith(".jar") =>
          // https://docs.oracle.com/en/java/javase/21/docs/specs/jar/jar.html#jar-manifest
          // hints that Manifest-Version is mandatory and must be first
          val m = new Manifest()
          m.getMainAttributes.put(Attributes.Name.MANIFEST_VERSION, "1.0")
          Some(m)
        case None => None
      outputManifest match
        case Some(m) => manifest.foreach((k, v) => m.getMainAttributes.putValue(k, v))
        case None => assert(manifest.isEmpty, "Manifests can only be emitted for JARs")
      // We can't write to `underlying` since we also (most likely) need to read from it
      File.createThenReplaceOnDisk(underlyingPath) { newUnderlying =>
        val output = outputManifest match
          case Some(m) => new JarOutputStream(newUnderlying.output(), m)
          case None => new ZipOutputStream(newUnderlying.output())
        output.setLevel(compressionLevel)
        val crc = new CRC32()
        if compressionLevel == 0 then
          output.setMethod(ZipOutputStream.STORED)
        for f <- recursiveEntries.collect { case f: ZipEntryFile => f } do // No need to output directory entries
          if compressionLevel == 0 then
            val bytes = f.readBytes()
            // Java's ZIP API requires callers to set the size, compressed size, and CRC when using STORED
            f.entry.setSize(bytes.length)
            f.entry.setCompressedSize(bytes.length)
            crc.reset()
            crc.update(bytes)
            f.entry.setCrc(crc.getValue)
            output.putNextEntry(f.entry)
            output.write(bytes)
            output.closeEntry()
          else
            output.putNextEntry(f.entry)
            val in = f.input()
            try in.transferTo(output)
            finally in.close()
            output.closeEntry()
        output.close()
      }
    archive.foreach(_.close())
    modified
  }

  // For ZipEntryContainerBase
  override def container: ZipContainer = this
  override def pathInsideContainer: String = ""

private trait ZipEntryFileSystemEntry(container: ZipContainer) extends FileSystemEntry:
  def pathInsideContainer: String

  override def path: String =
    container.underlyingPath + ZipContainer.containerToEntrySeparator + pathInsideContainer // probably not worth caching?

  override def pathRelativeTo(other: FileContainer): String =
    if other == container then pathInsideContainer
    else super.pathRelativeTo(other)

  override def enclosing: Option[File] =
    container.enclosing

private trait ZipEntryContainerBase extends FileContainer:
  val subContainers = mutable.Map.empty[String, ZipEntryContainerBase] // keys do _not_ include the trailing '/'
  val subFiles = mutable.Map.empty[String, ZipEntryFile]

  // This trait cannot take a ZipContainer as parameter since ZipContainer itself implements it and `this` cannot be a trait argument
  def container: ZipContainer

  def pathInsideContainer: String

  override def entries: Iterable[FileSystemEntry] =
    subContainers.values ++ subFiles.values

  override def getFile(path: String, extension: String | Null = null, separator: Char = FileSystemEntry.separator): Option[File] =
    val fullPath = FileContainer.getPath(path, extension, separator)
    val sepIdx = fullPath.indexOf(FileSystemEntry.separator)
    if sepIdx == -1 then
      subFiles.get(fullPath)
    else
      val containerName = fullPath.substring(0, sepIdx)
      getContainer(containerName).flatMap(_.getFile(fullPath.substring(sepIdx + 1)))

  override def getContainer(path: String, separator: Char = FileSystemEntry.separator): Option[ZipEntryContainerBase] =
    val fullPath = FileContainer.getPath(path, null, separator)
    val sepIdx = fullPath.indexOf(FileSystemEntry.separator)
    if sepIdx == -1 then
      subContainers.get(fullPath)
    else
      val containerName = fullPath.substring(0, sepIdx)
      getContainer(containerName).flatMap(_.getContainer(fullPath.substring(sepIdx + 1)))

  override def getOrCreateFile(path: String, extension: String | Null = null, separator: Char = FileSystemEntry.separator): File =
    val fullPath = FileContainer.getPath(path, extension, separator)
    val sepIdx = fullPath.indexOf(FileSystemEntry.separator)
    if sepIdx == -1 then
      subFiles.get(fullPath) match
        case Some(f) => f
        case None =>
          container.modified = true
          val entryPath = pathInsideContainer + fullPath
          val entry =
            if container.underlyingPath.endsWith(".jar")
            then new JarEntry(entryPath)
            else new ZipEntry(entryPath)
          entry.setLastModifiedTime(FileTime.fromMillis(System.currentTimeMillis()))
          val result = new ZipEntryFile(
            name = fullPath,
            parent = this,
            container,
            entry,
            useEntryInput = false
          )
          subFiles(fullPath) = result
          result
    else
      val containerName = fullPath.substring(0, sepIdx)
      getOrCreateContainer(containerName).getOrCreateFile(fullPath.substring(sepIdx + 1))

  override def getOrCreateContainer(path: String, separator: Char = FileSystemEntry.separator): ZipEntryContainerBase =
    val fullPath = FileContainer.getPath(path, null, separator)
    val sepIdx = fullPath.indexOf(FileSystemEntry.separator)
    if sepIdx == -1 then
      subContainers.get(fullPath) match
        case Some(c) => c
        case None =>
          container.modified = true
          val result = new ZipEntryContainer(
            name = fullPath,
            parent = this,
            container
          )
          subContainers(fullPath) = result
          result
    else
      val containerName = fullPath.substring(0, sepIdx)
      val pathRest = fullPath.substring(sepIdx + 1)
      getOrCreateContainer(containerName).getOrCreateContainer(pathRest)

  def addExistingFileEntry(entry: ZipEntry, archive: ZipFile): Unit =
    addExistingFileEntry(entry.getName, entry, archive)

  @tailrec
  private def addExistingFileEntry(path: String, entry: ZipEntry, archive: ZipFile): Unit =
    val sepIdx = path.indexOf(FileSystemEntry.separator)
    if sepIdx == -1 then
      subFiles(path) = new ZipEntryFile(
        name = path,
        parent = this,
        container,
        entry,
        useEntryInput = true
      )
    else
      val containerName = path.substring(0, sepIdx)
      val pathRest = path.substring(sepIdx + 1)
      getOrCreateContainer(containerName).addExistingFileEntry(pathRest, entry, archive)

private final class ZipEntryContainer(override val name: String,
                                      override val parent: ZipEntryContainerBase,
                                      override val container: ZipContainer) extends ZipEntryFileSystemEntry(container), ZipEntryContainerBase:
  override def pathInsideContainer: String =
    parent.pathInsideContainer + name + ZipContainer.separator

  override def deleteRecursively(): Unit =
    container.modified = true
    parent.subContainers.remove(name)

private final class ZipEntryFile(override val name: String,
                                 override val parent: ZipEntryContainerBase,
                                 container: ZipContainer,
                                 val entry: ZipEntry,
                                 var useEntryInput: Boolean) extends File, ZipEntryFileSystemEntry(container):
  // most recent last
  private var inputs: List[() => InputStream] = Nil

  override def pathInsideContainer: String =
    entry.getName

  override def lastModifiedTime(): Long =
    entry.getLastModifiedTime.toMillis

  override def input(): InputStream = {
    val firstInput =
      if useEntryInput
      then container.archive.get.getInputStream(entry)
      else InputStream.nullInputStream()
    inputs.foldLeft(firstInput)((a, b) => new SequenceInputStream(a, b()))
  }

  override def output(append: Boolean = false): OutputStream = new ByteArrayOutputStream() {
    override def close(): Unit =
      container.modified = true
      val bytes = toByteArray
      entry.setLastModifiedTime(FileTime.fromMillis(System.currentTimeMillis()))
      val input = () => new ByteArrayInputStream(bytes)
      if append then
        inputs = inputs :+ input
      else
        inputs = List(input)
        useEntryInput = false
  }

  override def delete(): Unit =
    container.modified = true
    parent.subFiles.remove(name)
