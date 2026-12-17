package dotty.tools.sbtplugin

import sbt.*
import sbt.Keys.*

import DependencyLockFile.{Artifacts, Problem}

/** Pins the artifacts the build depends on: `project/dependencies.lock` lists every artifact resolved by the
 *  projects of the build and by its sbt plugins, by its path in a Maven repository (which holds its version),
 *  with its SHA-1 and SHA-256 hashes.
 *
 *  We resolve from Maven Central, and from a mirror of it when it fails us (see `MavenCentralFallback`).
 *  The lock file is how we know that we get the same artifacts either way:
 *   - `dependencyLockCheck` checks the resolved artifacts against the lock file,
 *   - `dependencyLockVerify` checks the lock file against the SHA-1 checksums Maven Central publishes,
 *   - `dependencyLockWrite` writes the lock file, to run (then verify) when changing dependencies.
 *
 *  SHA-1 is the one checksum Maven Central publishes for every artifact, SHA-256 is the stronger pin.
 *
 *  The logic is in `DependencyLockFile`, these are the sbt tasks.
 */
object DependencyLock {
  val dependencyLockFile = settingKey[File]("The lock file of the artifacts the build depends on")
  val dependencyLockWrite = taskKey[Unit]("Write the lock file from the resolved artifacts")
  val dependencyLockCheck = taskKey[Unit]("Check the resolved artifacts against the lock file")
  val dependencyLockVerify = taskKey[Unit]("Check the lock file against the checksums published on Maven Central")

  /** The artifacts resolved by all the projects of the build and by its plugins */
  private def resolvedArtifacts: Def.Initialize[Task[Artifacts]] = Def.task {
    val projectReports = update.all(ScopeFilter(inAnyProject)).value
    val pluginReports = loadedBuild.value.units.values.toSeq.flatMap(_.unit.plugins.pluginData.report)
    val repositories = Seq(DependencyLockFile.mavenCentral, MavenCentralFallback.googleMirror)
    val files =
      for {
        report <- projectReports ++ pluginReports
        configuration <- report.configurations
        module <- configuration.modules
        (artifact, file) <- module.artifacts
      } yield {
        val id = module.module
        val path = DependencyLockFile.repositoryPath(
          repositories, artifact.url.map(_.toString), (id.organization, id.name, id.revision),
          artifact.name, artifact.classifier, artifact.extension)
        path.fold(error => throw new MessageOnlyException(error), identity) -> file
      }
    files.toMap.map { case (path, file) => path -> DependencyLockFile.hashes(IO.readBytes(file)) }
  }

  private def read(lockFile: File): Artifacts =
    DependencyLockFile.parse(IO.read(lockFile)).fold(error => throw new MessageOnlyException(s"$lockFile: $error"), identity)

  private def failOn(problems: Seq[Problem], lockFile: File): Unit =
    for (Problem(description, artifacts) <- problems.headOption)
      throw new MessageOnlyException(artifacts.mkString(s"$description (see `DependencyLock`, $lockFile):\n  ", "\n  ", ""))

  def settings: Seq[Setting[?]] = Seq(
    dependencyLockFile := (LocalRootProject / baseDirectory).value / "project" / "dependencies.lock",

    dependencyLockWrite := {
      val lockFile = dependencyLockFile.value
      val artifacts = resolvedArtifacts.value
      IO.write(lockFile, DependencyLockFile.format(artifacts))
      streams.value.log.info(s"Wrote the hashes of ${artifacts.size} artifacts to $lockFile")
    },

    dependencyLockCheck := {
      val lockFile = dependencyLockFile.value
      val resolved = resolvedArtifacts.value
      failOn(DependencyLockFile.check(read(lockFile), resolved), lockFile)
      streams.value.log.info(s"The ${resolved.size} artifacts we depend on have the hashes of $lockFile")
    },

    dependencyLockVerify := {
      val lockFile = dependencyLockFile.value
      val log = streams.value.log
      val locked = read(lockFile)
      val published = DependencyLockFile.publishedSha1(
        DependencyLockFile.mavenCentral,
        // the user agent we identify ourselves with to Maven Central on the CI (see `UserAgent`)
        userAgent = sys.props.get("sbt.http.agent"),
        retries = 5,
        retryDelayMillis = 60000,
        onRetry = log.warn(_)) _
      failOn(DependencyLockFile.verify(locked, published), lockFile)
      log.info(s"The ${locked.size} artifacts of $lockFile have the SHA-1 Maven Central publishes")
    },
  )
}
