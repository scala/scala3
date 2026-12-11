object Shading {
  /** Replace package names in package definitions, for shading.
   * It assumes the full package def is written on a single line.
   * It does not adapt the imports accordingly.
   * It does fix references in Scaladoc to avoid warnings.
   */
  def replacePackage(lines: List[String], oldPkg: String, newPkg: String): List[String] = {
    def recur(lines: List[String]): List[String] =
      lines match {
        case head :: tail =>
          if (head.startsWith("package ")) {
            val packageName = head.stripPrefix("package ").trim
            val newPackageName = if (packageName == oldPkg) newPkg else packageName
            s"package $newPackageName" :: recur(tail)
          } else if (head.contains("[[") && head.trim().startsWith("*")) {
            head.replace(oldPkg, newPkg) :: recur(tail)
          } else head :: recur(tail)
        case _ => lines
      }
    recur(lines)
  }

  /** Insert UnsafeNulls Import after package */
  def insertUnsafeNullsImport(lines: List[String]): List[String] =
    insertImportAfterPackages(lines, "import scala.language.unsafeNulls")

  /** Metals shared sources must stay compatible with Scala 2, so they still use `_` as a wildcard type. */
  def insertSourceVersionImport(lines: List[String]): List[String] =
    insertImportAfterPackages(lines, "import scala.language.`3.10`")

  private def insertImportAfterPackages(lines: List[String], importLine: String): List[String] = {
    def recur(ls: List[String], foundPackage: Boolean): List[String] = ls match {
      case l :: rest =>
        val lt = l.trim()
        val isPackageClause = lt.startsWith("package ") && !lt.startsWith("package object ")
        if (foundPackage) {
          if (!(lt.isEmpty || isPackageClause))
            importLine :: ls
          else l :: recur(rest, foundPackage)
        } else {
          if (isPackageClause) l +: recur(rest, true)
          else l :: recur(rest, foundPackage)
        }
      case _ => ls
    }
    recur(lines, false)
  }

  /** replace imports of `com.google.protobuf.*` with compiler implemented version */
  def replaceProtobuf(lines: List[String]): List[String] = {
    def recur(ls: List[String]): List[String] = ls match {
      case l :: rest =>
        val lt = l.trim()
        if (lt.isEmpty || lt.startsWith("package ") || lt.startsWith("import ")) {
          val newLine =
            if (lt.startsWith("import com.google.protobuf.")) {
              if (lt == "import com.google.protobuf.CodedInputStream") {
                "import dotty.tools.dotc.semanticdb.internal.SemanticdbInputStream as CodedInputStream"
              } else if (lt == "import com.google.protobuf.CodedOutputStream") {
                "import dotty.tools.dotc.semanticdb.internal.SemanticdbOutputStream as CodedOutputStream"
              } else {
                l
              }
            } else {
              l
            }
          newLine :: recur(rest)
        } else {
          ls // don't check rest of file
        }
      case _ => ls
    }
    recur(lines)
  }
}
