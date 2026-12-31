package dotty.tools.nio

import java.util.zip.Deflater

object FileContainer:
  /** The default JAR version, for use with `getFromFile` */
  val DefaultJarVersion: String = ""
  /** The default compression level, for use with `getFromFile` */
  val DefaultCompressionLevel: Int = Deflater.DEFAULT_COMPRESSION

  /** Gets the current working directory on disk. */
  def workingDirectory(): FileContainer =
    DiskDirectory.workingDirectory()

  /** Gets a disk directory at the given path if it exists. */
  def getOnDisk(path: String): Option[FileContainer] =
    DiskDirectory.get(path)

  /** Gets or creates a disk directory at the given path on disk. */
  def getOrCreateOnDisk(path: String): FileContainer =
    DiskDirectory.getOrCreate(path)

  /** Like `getOnDisk`, but also tries `getFromFile` using the given path. */
  def getOnDiskIncludingFromFile(path: String, jarVersion: String, compressionLevel: Int, manifest: Map[String, String] = Map.empty): Option[FileContainer] =
    getOnDisk(path) match
      case Some(c) => Some(c)
      case None => File.getOnDisk(path) match
        case Some(f) => getFromFile(f, jarVersion, compressionLevel, manifest)
        case None => None

  /** Indicates whether `getFromFile` would succeed for the given file. */
  def canGetFromFile(file: File): Boolean =
    file.extension.isJar || file.extension.isZip

  /** If the given file is also a container, such as an archive, opens it as such and returns it, using the given JAR version if necessary. Otherwise, returns None. */
  def getFromFile(file: File, jarVersion: String, compressionLevel: Int, manifest: Map[String, String] = Map.empty): Option[FileContainer] =
    Option.when(canGetFromFile(file))(ZipContainer.open(file, jarVersion, compressionLevel, manifest))

  /**
   * Returns a FileContainer that will be saved at the given path on disk, even if that path does not yet refer to a file.
   * Fails if the path refers to an existing disk directory.
   */
  def outputArchiveFromPath(path: String, compressionLevel: Int, manifest: Map[String, String] = Map.empty): FileContainer =
    ZipContainer.output(path, compressionLevel, manifest)

  /** Creates a temporary file container on disk. */
  def createTemporaryOnDisk(nameHint: String): FileContainer =
    DiskDirectory.createTemporary(nameHint)

  /** Creates a new in-memory file container with the given name. Does not conflict with other in-memory containers with the same name. */
  def createInMemory(name: String): FileContainer =
    MemoryContainer.create(name)

  /** Gets the given path in the special JDK-only "jrt" file container, if available. */
  def getJavaJrt(path: String): Option[FileContainer] =
    JavaNioFileContainer.getJrt(path)

  /** Gets the given path in the special JDK-only "ct.sym" file container, if available. */
  def getJavaCtSym(path: String): Option[FileContainer] =
    JavaNioFileContainer.getCtSym(path)

  /** Utility for implementers. Gets the real path given path+ext+separator, avoiding unnecessary work and allocations if possible. */
  private[nio] def getPath(path: String, extension: String | Null, separator: Char): String =
    if separator == FileSystemEntry.separator then
      getPath(path, extension)
    else
      getPath(path.replace(separator, FileSystemEntry.separator), extension)

  /** Utility for implementers. Gets the real path given path+ext, avoiding unnecessary work and allocations if possible. */
  private[nio] def getPath(path: String, extension: String | Null): String =
    if extension == null then path
    else path + "." + extension

abstract class FileContainer extends FileSystemEntry:
  /** All file system entries directly contained by this container. */
  def entries: Iterable[FileSystemEntry]

  /** All files directly contained by this container. */
  def files: Iterable[File] =
    entries.collect { case f: File => f }

  /** All containers directly contained by this container. */
  def containers: Iterable[FileContainer] =
    entries.collect { case c: FileContainer => c }

  /** All file system entries recursively contained by this container, not including itself. */
  def recursiveEntries: Iterable[FileSystemEntry] =
    entries.flatMap {
      case c: FileContainer => Iterable.single(c) ++ c.recursiveEntries
      case e => Iterable.single(e)
    }

  /** All files recursively contained by this container. */
  def recursiveFiles: Iterable[File] =
    entries.flatMap {
      case c: FileContainer => c.recursiveFiles
      case f: File => Iterable.single(f)
    }

  /** All containers recursively contained by this container, not including itself. */
  def recursiveContainers: Iterable[FileContainer] =
    containers.flatMap(c => Iterable.single(c) ++ c.recursiveContainers)

  /** Gets the file in this container at the given path if it exists, optionally with the given extension and using the given path separator. */
  def getFile(path: String, extension: String | Null = null, separator: Char = FileSystemEntry.separator): Option[File]
  /** Gets the container in this container at the given path if it exists, optionally using the given path separator. */
  def getContainer(path: String, separator: Char = FileSystemEntry.separator): Option[FileContainer]

  /** Gets or creates a file in this container at the given path, optionally with the given extension and using the given path separator. */
  def getOrCreateFile(path: String, extension: String | Null = null, separator: Char = FileSystemEntry.separator): File
  /** Gets or creates a container in this container at the given path, optionally using the given path separator. */
  def getOrCreateContainer(path: String, separator: Char = FileSystemEntry.separator): FileContainer

  /** Copies all contents of this container to the given container, overwriting existing entries if necessary. */
  def copyRecursivelyTo(other: FileContainer): Unit =
    entries.foreach {
      case f: File =>
        val newFile = other.getOrCreateFile(f.name)
        f.copyTo(newFile)
      case c: FileContainer =>
        val newContainer = other.getOrCreateContainer(c.name)
        c.copyRecursivelyTo(newContainer)
    }

  /** Deletes this file container and its contents. This object must not be used after this method is called. */
  def deleteRecursively(): Unit

  /** Closes this file container if necessary, and returns true if it was. */
  def close(): Boolean =
    false
