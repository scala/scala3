package dotty.tools.sbtplugin

import java.util.concurrent.ConcurrentHashMap

import sbt.*
import sbt.Keys.*

import DependencyLockFile.{Artifacts, Hashes, Problem}

/** Pins the artifacts the build depends on: `project/dependencies.lock` lists every artifact resolved by the
 *  projects of the build and by its sbt plugins, by its path in a Maven repository (which holds its version),
 *  with its SHA-1 and SHA-256 hashes.
 *
 *  We resolve from Maven Central, and from a mirror of it when it fails us (see `MavenCentralFallback`).
 *  The lock file is how we know that we get the same artifacts either way:
 *   - whenever a project resolves its dependencies (`update`), and when the build is loaded for its plugins,
 *     the artifacts are checked against the hashes of the lock file,
 *   - `dependencyLockCheck` checks that the resolved artifacts are exactly the ones of the lock file,
 *   - `dependencyLockVerify` checks the lock file against the SHA-1 checksums Maven Central publishes,
 *   - `dependencyLockWrite` writes the lock file, to run (then verify) when changing dependencies.
 *
 *  SHA-1 is the one checksum Maven Central publishes for every artifact, SHA-256 is the stronger pin.
 *
 *  The logic is in `DependencyLockFile`, this is its sbt side.
 */
object DependencyLock extends AutoPlugin {
  override def trigger = allRequirements
  override def requires = plugins.JvmPlugin

  object autoImport {
    val dependencyLockFile = settingKey[File]("The lock file of the artifacts the build depends on")
    val dependencyLockWrite = taskKey[Unit]("Write the lock file from the resolved artifacts")
    val dependencyLockCheck = taskKey[Unit]("Check that the resolved artifacts are exactly the ones of the lock file")
    val dependencyLockVerify = taskKey[Unit]("Check the lock file against the checksums published on Maven Central")
  }
  import autoImport.*

  /** The files of the artifacts of `reports`, with their path in a Maven repository, or why they don't have one */
  private def artifactFiles(reports: Seq[UpdateReport]): Seq[(Either[String, String], File)] = {
    val repositories = Seq(DependencyLockFile.mavenCentral, MavenCentralFallback.googleMirror)
    for {
      report <- reports
      configuration <- report.configurations
      module <- configuration.modules
      (artifact, file) <- module.artifacts
    } yield {
      val id = module.module
      val path = DependencyLockFile.repositoryPath(
        repositories, artifact.url.map(_.toString), (id.organization, id.name, id.revision),
        artifact.name, artifact.classifier, artifact.extension)
      path -> file
    }
  }

  /** The hashes of the files we already hashed, as the projects of the build share most of their dependencies */
  private val hashesCache = new ConcurrentHashMap[(File, Long, Long), Hashes]

  private def hashes(file: File): Hashes =
    hashesCache.computeIfAbsent((file, file.lastModified, file.length), _ => DependencyLockFile.hashes(IO.readBytes(file)))

  /** The artifacts we already warned about, not to do it again for each project depending on them */
  private val warnedAbout = ConcurrentHashMap.newKeySet[String]

  private def pluginReports(structure: sbt.internal.BuildStructure): Seq[UpdateReport] =
    structure.units.values.toSeq.flatMap(_.unit.plugins.pluginData.report)

  /** The artifacts resolved by all the projects of the build and by its plugins */
  private def resolvedArtifacts: Def.Initialize[Task[Artifacts]] = Def.task {
    val reports = update.all(ScopeFilter(inAnyProject)).value ++ pluginReports(buildStructure.value)
    artifactFiles(reports)
      .map { case (path, file) => path.fold(error => throw new MessageOnlyException(error), identity) -> hashes(file) }
      .toMap
  }

  private def read(lockFile: File): Artifacts =
    DependencyLockFile.parse(IO.read(lockFile)).fold(error => throw new MessageOnlyException(s"$lockFile: $error"), identity)

  private def message(description: String, artifacts: Seq[String], lockFile: File): String =
    artifacts.mkString(s"$description (see `DependencyLock`, $lockFile):\n  ", "\n  ", "")

  private def failOn(problems: Seq[Problem], lockFile: File): Unit =
    for (Problem(description, artifacts) <- problems.headOption)
      throw new MessageOnlyException(message(description, artifacts, lockFile))

  /** Fails if artifacts of `reports` don't have the hashes of the lock file.
   *
   *  Artifacts which are not in the lock file are only warned about: they are the ones of a dependency
   *  which is being changed, until the lock file is updated. `dependencyLockCheck` fails on them, on the CI.
   */
  private def checkPinned(reports: Seq[UpdateReport], lockFile: File, log: Logger): Unit = {
    val locked = read(lockFile)
    val files = artifactFiles(reports)
    val resolved = files.collect { case (Right(path), file) => path -> file }.toMap
    val mismatches = DependencyLockFile.mismatches(locked, resolved.map { case (path, file) => path -> hashes(file) })
    if (mismatches.nonEmpty)
      throw new MessageOnlyException(
        message(DependencyLockFile.mismatchDescription, mismatches.map(path => s"$path (${resolved(path)})"), lockFile))
    val notLocked = DependencyLockFile.notLocked(locked, resolved.map { case (path, _) => path -> Hashes("", "") })
    val notPinned = (files.collect { case (Left(error), _) => error }.distinct.sorted ++ notLocked).filter(warnedAbout.add(_))
    if (notPinned.nonEmpty)
      log.warn(message("Artifacts whose hashes are not pinned, pin them with `sbt dependencyLockWrite`", notPinned, lockFile))
  }

  override def globalSettings: Seq[Setting[?]] = Seq(
    dependencyLockFile := (LocalRootProject / baseDirectory).value / "project" / "dependencies.lock",

    // The sbt plugins are resolved before the build is loaded, so they are checked right after
    onLoad := (Global / onLoad).value andThen { state =>
      val extracted = Project.extract(state)
      checkPinned(pluginReports(extracted.structure), extracted.get(dependencyLockFile), state.log)
      state
    },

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
      streams.value.log.info(s"The ${resolved.size} artifacts we depend on are the ones of $lockFile")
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

  override def projectSettings: Seq[Setting[?]] = Seq(
    // No artifact we resolve gets used without the hashes of the lock file, if it is pinned there
    update := {
      val report = update.value
      checkPinned(Seq(report), dependencyLockFile.value, streams.value.log)
      report
    },
  )
}
