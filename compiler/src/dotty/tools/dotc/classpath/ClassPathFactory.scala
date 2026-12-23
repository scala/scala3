package dotty.tools.dotc.classpath

import dotty.tools.nio.*
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.interactive.LogicalSourcePath
import dotty.tools.dotc.interactive.LogicalPackage

import java.net.{URI, URISyntaxException}
import java.util.Locale
import java.util.jar.{Attributes, JarInputStream}

/**
 * Provides factory methods for classpath. When creating classpath instances for a given path,
 * it uses proper type of classpath depending on a types of particular files containing sources or classes.
 */
object ClassPathFactory:
  /* Optional cache for classpath containers obtained from files.
   * It allows us to reduce the memory use and parsing cost of JARs,
   * e.g., by the presentation compiler when there are a lot of projects having a lot of common dependencies. */
  private val cache = new FileCache[FileContainer](fc => fc.close())

  /**
   * Creators for sub classpaths which preserve this context.
   */
  def sourcesInPath(path: String, precomputedSourcePackages: Option[LogicalPackage])(using Context): List[ClassPath] =
    precomputedSourcePackages match
      // We also accept files in case of YlogicalPackageLoading
      case Some(rootPackage) if ctx.settings.YlogicalPackageLoading.value =>
        List(new LogicalSourcePath(path, rootPackage))
      case _ =>
        for
          entry <- ClassPath.expandPath(path, expandStar = false)
          root <- cachedContainer(entry)
        yield newSourcePath(root)

  def contentsOfDirsInPath(path: String)(using Context): List[ClassPath] =
    ClassPath.expandPath(path, expandStar = false)
      .flatMap(FileContainer.getOnDisk)
      .flatMap(_.entries)
      .flatMap(e => cachedContainer(e.path))
      .map(newClassPath)

  def classesInPath(path: String, expandStar: Boolean)(using Context): List[ClassPath] =
    val files: List[FileContainer] =
      for
        entry <- ClassPath.expandPath(path, expandStar)
        dir <- cachedContainer(entry)
      yield dir
    val expanded =
      if scala.util.Properties.propOrFalse("scala.expandjavacp") then
        for
          file <- files
          a <- expandManifestPath(file)
        yield
          newClassPath(a)
      else
        Seq.empty
    files.map(newClassPath) ++ expanded


  /** Expand manifest jar classpath entries: these are either urls, or paths
   *  relative to the location of the jar.
   */
  private def expandManifestPath(jarPath: FileContainer)(using Context): List[FileContainer] =
    def resolve(entry: String, baseDir: FileContainer): Option[FileContainer] =
      // Class-Path may only contain relative URLs, except for the 'file' scheme for compatibility reasons, per
      // https://docs.oracle.com/en/java/javase/17/docs/specs/jar/jar.html#class-path-attribute
      val uri =
        try new URI(entry)
        catch case _: URISyntaxException => return None
      if uri.getScheme == null then
        if uri.getPath.endsWith(".jar") then baseDir.getFile(uri.getPath).flatMap(f => cachedContainer(f.path))
        else baseDir.getContainer(uri.getPath)
      else if uri.getScheme.toLowerCase(Locale.ROOT) == "file" then
        cachedContainer(uri.getPath)
      else
        None

    jarPath.enclosing match
      case None => Nil
      case Some(enclosing) =>
        val baseDir = enclosing.parent
        val in = new JarInputStream(enclosing.input())
        val manifest =
          try Option(in.getManifest)
          finally in.close()
        manifest match
          case None => Nil
          case Some(m) =>
            val attrs = m.getMainAttributes.asInstanceOf[java.util.Map[Attributes.Name, String]]
            attrs.get(Attributes.Name.CLASS_PATH) match
              case cp: String if cp.trim().nonEmpty =>
                cp.split("\\s+").toList.flatMap(elem => resolve(elem, baseDir))
              case _ => Nil

  private def cachedContainer(path: String)(using Context): Option[FileContainer] =
    FileContainer.getOnDisk(path) match
      case Some(dir) =>
        Some(dir)
      case None =>
        File.getOnDisk(path) match
          case Some(f) if FileContainer.canGetFromFile(f) =>
            def create(f: File) =
              FileContainer.getFromFile(f, ctx.settings.javaOutputVersion.value, ctx.settings.XjarCompressionLevel.value).get
            if ctx.settings.YdisableFlatCpCaching.value then
              Some(create(f))
            else
              Some(cache.getOrUpdate(f, create))
          case _ =>
            None

  def newClassPath(root: FileContainer): ClassPath =
    new FileContainerClassPath(root, isForSources = false)

  def newSourcePath(root: FileContainer): ClassPath =
    new FileContainerClassPath(root, isForSources = true)