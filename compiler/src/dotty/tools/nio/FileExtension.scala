package dotty.tools.nio

// Performance: the goal is to minimize allocations,
// most extensions get queried a small number of times.

/**
 * Represents a file extension, such as "scala" or "tasty".
 * Case-insensitive.
 * The file extension is always the last element after a period in a file name,
 * e.g., "file.test.scala" has the extension "scala".
 */
class FileExtension private[nio](name: String) extends AnyVal {
  /** Whether this is the `".betasty"` extension. */
  def isBetasty: Boolean = has(name, "betasty")
  /** Whether this is the  `".class"` extension. */
  def isClass: Boolean = has(name, "class")
  /** Whether this is the  `".java"` extension. */
  def isJava: Boolean = has(name, "java")
  /** Whether this is the  `".jar"` extension. */
  def isJar: Boolean = has(name, "jar")
  /** Whether this is the  `".scala"` extension. */
  def isScala: Boolean = has(name, "scala")
  /** Whether this is the  `".sc"` extension. */
  def isScalaScript: Boolean = has(name, "sc")
  /** Whether this is the `".semanticdb"` extension. */
  def isSemanticdb: Boolean = has(name, "semanticdb")
  /** Whether this is the  `".sig"` extension. */
  def isSig: Boolean = has(name, "sig")
  /** Whether this is the  `".tasty"` extension. */
  def isTasty: Boolean = has(name, "tasty")
  /** Whether this is the  `".zip"` extension. */
  def isZip: Boolean = has(name, "zip")

  private def has(str: String, ext: String): Boolean =
    val offset = str.length - ext.length
    if offset < 1 || str.charAt(offset - 1) != '.' then
      return false
    var i = 0
    while i < ext.length do
      val a = str.charAt(offset + i)
      val b = ext.charAt(i)
      if (a | 0x20) != (b | 0x20) then // case-insensitive
        return false
      i += 1
    true
}

object FileExtension {
  val empty: FileExtension =
    new FileExtension("")

  def fromPath(path: String): FileExtension =
    new FileExtension(path)
}
