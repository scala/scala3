package dotty.tools.nio

import java.nio.file.Path as JPath
import scala.annotation.stableNull

// The namespace is there to make sure paths are distinct across filesystems, e.g., JRT.
// We can't use `underlying.toUri` because that's illegal for JRT paths.
trait DiskEntry(underlying: JPath, namespace: String | Null) extends FileSystemEntry:
  @stableNull private var cachedName: String | Null = null
  override def name: String =
    if cachedName == null then
      cachedName = underlying.getFileName.toString
    cachedName

  override def path: String =
    if namespace == null then underlying.toString
    else namespace + underlying.toString

  override def parent: FileContainer =
    val underlyingParent = underlying.getParent
    if underlyingParent == null then
      if underlying.isAbsolute then this.asInstanceOf[FileContainer] // can only happen if `this` is itself the root
      else FileContainer.workingDirectory()
    else new DiskDirectory(underlyingParent, namespace)

  override def enclosing: Option[File] =
    None
