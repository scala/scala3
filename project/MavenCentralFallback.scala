package dotty.tools.sbtplugin

import java.io.File

/** Google's mirror of Maven Central, a fallback for when Maven Central rate-limits us (HTTP 429) or otherwise fails.
 *
 *  It lags Maven Central by up to a week, so it must only ever be asked after it, never instead of it.
 *
 *  sbt gets it from `project/repositories` (keep both in sync), via `.sbtopts`. This is for what sbt doesn't reach:
 *  the JVMs we fork (tests, coursier.jar), and the sbt instances that are not started in the root directory.
 *  Scala CLI gets it from `.scala-jvmopts` when run in the root directory.
 */
object MavenCentralFallback {
  val googleMirror = "https://maven-central.storage-download.googleapis.com/maven2"

  /** The default repositories of coursier, followed by the mirror, in the syntax of `coursier.repositories` */
  val coursierRepositories = s"ivy2Local|central|$googleMirror"

  /** The JVM options making the mirror a default repository of coursier, in the JVMs we fork */
  def javaOptions: Seq[String] = Seq(s"-Dcoursier.repositories=$coursierRepositories")

  /** The JVM options making the mirror a default repository of an sbt instance, and of the builds it loads */
  def sbtOptions(rootDirectory: File): Seq[String] =
    Seq(s"-Dsbt.repository.config=${new File(rootDirectory, "project/repositories").getAbsolutePath}")
}
