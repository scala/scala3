package dotty.tools.nio

import java.nio.file.Path as JPath

import scala.collection.mutable

object DiskLog:
  // Enable to answer the question "what I/O does the compiler do?".
  private inline val isEnabled = false

  // Enable to print a stack trace if any file or directory is opened more than once.
  private inline val isDuplicateOpenDetectionEnabled = false

  private val prefix = "Disk:"
  private val openedPaths = mutable.Map.empty[JPath, Throwable]

  inline def directoryOpen(inline path: JPath): Unit =
    inline if isEnabled then println(s"$prefix Directory open: '$path'")
    checkForDuplicateOpen(path, "directory")

  inline def fileOpen(inline path: JPath): Unit =
    inline if isEnabled then println(s"$prefix File open: '$path'")
    checkForDuplicateOpen(path, "file")

  inline def fileRead(inline path: JPath, inline forWhat: String): Unit =
    inline if isEnabled then println(s"$prefix File read ($forWhat): '$path'")

  inline def fileWrite(inline path: JPath, inline forWhat: String): Unit =
    inline if isEnabled then println(s"$prefix File write ($forWhat): '$path'")

  inline def fileAttributeRead(inline path: JPath, inline what: String): Unit =
    inline if isEnabled then println(s"$prefix File attribute read ($what): '$path'")

  inline def fileCopy(inline path: JPath, inline otherPath: JPath): Unit =
    inline if isEnabled then println(s"$prefix File copy: '$path' -> '$otherPath'")

  inline def fileDelete(inline path: JPath): Unit =
    inline if isEnabled then println(s"$prefix File delete: '$path'")

  private inline def checkForDuplicateOpen(inline path: JPath, inline what: String): Unit =
    inline if isDuplicateOpenDetectionEnabled then
      val ex = new RuntimeException()
      openedPaths.put(path, ex).foreach(existing =>
        println(s"$prefix Duplicate $what open: '$path'")
        ex.printStackTrace()
        println(s"$prefix Previous open:")
        existing.printStackTrace()
      )