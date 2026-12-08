package dotty.tools.nio

object FileSystemEntry:
  /** Separator between names in paths. */
  val separator: Char = java.io.File.separatorChar

abstract class FileSystemEntry:
  /** Name of this entry, including any extension and separating period if it's a file. */
  def name: String

  /** Full path of this entry. If the entry exists on disk, this path is usable as such. Unique across entries and file systems. */
  def path: String

  /** Parent of this entry. Root containers have themselves as parent. */
  def parent: FileContainer

  /** If this entry is enclosed in an archive, returns that archive. Otherwise, returns None. */
  def enclosing: Option[File]

  /** Path of this entry relative to the given file container, or full path if this entry is not within that file container. */
  def pathRelativeTo(other: FileContainer): String =
    val thisPath = path
    val otherPath = other.path
    if otherPath == "" then thisPath
    else if thisPath.startsWith(otherPath)
    then thisPath.substring(otherPath.length + 1)
    else thisPath

  /** Describes this file. Deliberately not `path` to catch misuse. */
  final override def toString: String =
    s"<file system entry at $path>"