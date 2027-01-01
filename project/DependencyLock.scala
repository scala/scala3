package dotty.tools.sbtplugin

import java.util.concurrent.ConcurrentHashMap

import org.eclipse.jgit.storage.file.FileRepositoryBuilder
import sbt.*
import sbt.Keys.*

import DependencyLockFile.{Artifacts, Hashes, Problem}

/** Pins the artifacts the build depends on: `project/dependencies.lock` lists every artifact resolved by the
 *  projects of the build and by its sbt plugins, by its path in a Maven repository (which holds its version),
 *  with its SHA-1 and SHA-256 hashes.
 *
 *  We resolve from Maven Central, and from a mirror of it when it fails us (see `MavenCentralFallback`).
 *  The lock file is how we know that we get the same artifacts either way:
 *   - whenever a project resolves its dependencies (`update`), it fails unless its artifacts are in the lock file,
 *     with its hashes (it only warns about the ones IDEs add which are not in the lock file),
 *   - when the build is loaded, it fails if the artifacts of its sbt plugins don't have the hashes of the lock file,
 *   - `dependencyLockCheck` checks that the resolved artifacts are exactly the ones of the lock file,
 *   - `dependencyLockVerify` checks the lock file against the SHA-1 checksums Maven Central publishes,
 *   - `dependencyLockWrite` writes the lock file, to run (then verify) when changing dependencies. It fails
 *     while the build has sbt plugins of a contributor's own setup, which it would pin.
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
    val dependencyLockExtraFile = settingKey[Option[File]](
      "The lock file of the other artifacts the build depends on when it is set up to depend on other ones, if it is")
    val dependencyLockWriteTask = taskKey[Unit]("Write the lock file from the resolved artifacts, use the `dependencyLockWrite` command instead")
    val dependencyLockCheck = taskKey[Unit]("Check that the resolved artifacts are exactly the ones of the lock file")
    val dependencyLockVerify = taskKey[Unit]("Check the lock file against the checksums published on Maven Central")
  }
  import autoImport.*

  /** The lock files of the build: the artifacts of `extra`, if any, are pinned on top of the ones of `main` */
  private final case class LockFiles(main: File, extra: Option[File]) {
    /** The one this build writes, checks and verifies: `main` is the business of the build with its usual dependencies */
    def own: File = extra.getOrElse(main)
    def readMain: Artifacts = read(main)
    def readOwn: Artifacts = read(own)
    def readAll: Artifacts = readMain ++ extra.fold[Artifacts](Map.empty)(read)
    override def toString = (main +: extra.toSeq).mkString(", ")
  }

  private def lockFiles: Def.Initialize[LockFiles] = Def.setting {
    LockFiles(dependencyLockFile.value, dependencyLockExtraFile.value)
  }

  private def read(lockFile: File): Artifacts =
    DependencyLockFile.parse(IO.read(lockFile)).fold(error => throw new MessageOnlyException(s"$lockFile: $error"), identity)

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

  /** The artifacts added by an IDE we already warned about, as most projects of the build have the same ones */
  private val warnedAddedByIde = ConcurrentHashMap.newKeySet[String]()

  /** Set while the `dependencyLockWrite` command runs, which resolves artifacts which are not in the lock file yet */
  private val writing = AttributeKey[Boolean]("dependencyLockWriting")

  private def pluginReports(structure: sbt.internal.BuildStructure): Seq[UpdateReport] =
    structure.units.values.toSeq.flatMap(_.unit.plugins.pluginData.report)

  /** The artifacts resolved by all the projects of the build and by its plugins */
  private def resolvedArtifacts: Def.Initialize[Task[Artifacts]] = Def.task {
    val reports = update.all(ScopeFilter(inAnyProject)).value ++ pluginReports(buildStructure.value)
    artifactFiles(reports)
      .map { case (path, file) => path.fold(error => throw new MessageOnlyException(error), identity) -> hashes(file) }
      .toMap
  }

  private def message(description: String, artifacts: Seq[String], files: LockFiles): String =
    artifacts.mkString(s"$description (see `DependencyLock`, $files):\n  ", "\n  ", "")

  private def failOn(problems: Seq[Problem], files: LockFiles): Unit =
    for (Problem(description, artifacts) <- problems.headOption)
      throw new MessageOnlyException(message(description, artifacts, files))

  /** Fails if artifacts of `reports` don't have the hashes of the lock files.
   *
   *  @return the artifacts which are not pinned: the ones which are not in the lock files, or can't be
   */
  private def checkHashes(reports: Seq[UpdateReport], lockFiles: LockFiles): Seq[String] = {
    val locked = lockFiles.readAll
    val files = artifactFiles(reports)
    val resolved = files.collect { case (Right(path), file) => path -> file }.toMap
    val mismatches = DependencyLockFile.mismatches(locked, resolved.map { case (path, file) => path -> hashes(file) })
    if (mismatches.nonEmpty)
      throw new MessageOnlyException(
        message(DependencyLockFile.mismatchDescription, mismatches.map(path => s"$path (${resolved(path)})"), lockFiles))
    files.collect { case (Left(error), _) => error }.distinct.sorted ++ (resolved.keySet -- locked.keySet).toSeq.sorted
  }

  private val notPinnedDescription = "Artifacts whose hashes are not pinned, pin them with `sbt dependencyLockWrite`"

  /** The sbt files which add the plugins of a contributor's own setup to the build, which the CI does not have,
   *  with where they come from: the global plugins, the files added with `--addPluginSbtFile` (as IDEs do),
   *  and the files of `project` which git does not track (e.g. `metals.sbt`, `local-plugins.sbt`).
   */
  private def ownSetupPluginFiles(state: State): Seq[String] = {
    val base = Project.extract(state).get(LocalRootProject / baseDirectory)
    val globalPlugins = BuildPaths.getGlobalPluginsDirectory(state, BuildPaths.getGlobalBase(state)) * "*.sbt"
    val addedPluginFiles = state.get(BasicKeys.extraMetaSbtFiles).toSeq.flatten
    globalPlugins.get.map(file => s"$file (global plugins: run sbt with -Dsbt.global.plugins=<an empty directory>)") ++
      addedPluginFiles.map(file => s"$file (added with --addPluginSbtFile, e.g. by an IDE)") ++
      untrackedByGit(base, (base / "project" * "*.sbt").get).map(file => s"$file (not tracked by git)")
  }

  /** The `files` which the git repository of `base` does not track */
  private def untrackedByGit(base: File, files: Seq[File]): Seq[File] = {
    val repository = new FileRepositoryBuilder().setMustExist(true).findGitDir(base).build()
    try {
      val index = repository.readDirCache()
      // canonical, as jgit gives the canonical work tree of a linked worktree
      val workTree = repository.getWorkTree.getCanonicalFile
      files.filter { file =>
        val path = IO.relativize(workTree, file.getCanonicalFile).map(_.replace(java.io.File.separatorChar, '/'))
        path.forall(index.findEntry(_) < 0)
      }
    } finally repository.close()
  }

  /** Writes the lock file. It is the one way to resolve artifacts which are not in the lock file. */
  private val writeCommand = Command.command("dependencyLockWrite") { state =>
    val extracted = Project.extract(state)
    val ownSetup = ownSetupPluginFiles(state)
    if (ownSetup.nonEmpty)
      throw new MessageOnlyException(message(
        "Not writing the lock file: it would pin sbt plugins of your own setup, which the CI does not have. " +
          "Run `dependencyLockWrite` without them",
        ownSetup, LockFiles(extracted.get(dependencyLockFile), extracted.get(dependencyLockExtraFile))))
    val written = extracted.runTask(Global / dependencyLockWriteTask, state.put(writing, true))._1
    written.remove(writing)
  }

  override def globalSettings: Seq[Setting[?]] = Seq(
    dependencyLockFile := (LocalRootProject / baseDirectory).value / "project" / "dependencies.lock",

    // The CI also tests the sbt bridge against compiler-interface 2.x, which is then resolved on top of the one
    // we build with (see `Dependencies.sbtCompilerInterface`)
    dependencyLockExtraFile := {
      if (sys.env.contains("SBT_COMPILER_INTERFACE_VERSION"))
        Some((LocalRootProject / baseDirectory).value / "project" / "dependencies-compiler-interface-2.lock")
      else None
    },

    // The sbt plugins are resolved, and loaded, before the build is, so they are checked right after.
    // The ones which are not in the lock file are only warned about: IDEs and contributors add their own
    // (see project/plugins.sbt). `dependencyLockCheck` fails on them, on the CI, so ours are all pinned.
    onLoad := (Global / onLoad).value andThen { state =>
      val extracted = Project.extract(state)
      val files = LockFiles(extracted.get(dependencyLockFile), extracted.get(dependencyLockExtraFile))
      val notPinned = checkHashes(pluginReports(extracted.structure), files)
      if (notPinned.nonEmpty)
        state.log.warn(message("Artifacts of sbt plugins whose hashes are not pinned", notPinned, files))
      state
    },

    commands += writeCommand,

    dependencyLockWriteTask := {
      val files = lockFiles.value
      val resolved = resolvedArtifacts.value
      // the artifacts of the main lock file are not repeated in the extra one
      val artifacts = if (files.extra.isEmpty) resolved else resolved -- files.readMain.keySet
      IO.write(files.own, DependencyLockFile.format(artifacts))
      streams.value.log.info(s"Wrote the hashes of ${artifacts.size} artifacts to ${files.own}")
    },

    dependencyLockCheck := {
      val files = lockFiles.value
      val resolved = resolvedArtifacts.value
      // the artifacts of the main lock file which this build doesn't resolve are not its business
      val locked = files.readOwn ++ files.readAll.filter { case (path, _) => resolved.contains(path) }
      failOn(DependencyLockFile.check(locked, resolved), files)
      streams.value.log.info(s"The ${resolved.size} artifacts we depend on are the ones of $files")
    },

    dependencyLockVerify := {
      val files = lockFiles.value
      val log = streams.value.log
      val locked = files.readOwn
      val published = DependencyLockFile.publishedSha1(
        DependencyLockFile.mavenCentral,
        // the user agent we identify ourselves with to Maven Central on the CI (see `UserAgent`)
        userAgent = sys.props.get("sbt.http.agent"),
        retries = 5,
        retryDelayMillis = 60000,
        onRetry = log.warn(_)) _
      failOn(DependencyLockFile.verify(locked, published), files)
      log.info(s"The ${locked.size} artifacts of ${files.own} have the SHA-1 Maven Central publishes")
    },
  )

  override def projectSettings: Seq[Setting[?]] = Seq(
    // No artifact we resolve gets used unless it is in the lock file, with its hashes.
    // The ones IDEs add to the projects are only warned about, like their sbt plugins: they can't be pinned, as
    // the CI does not have them. `dependencyLockCheck` fails on them.
    update := {
      val report = update.value
      val files = lockFiles.value
      val log = streams.value.log
      val (addedByIde, notPinned) = checkHashes(Seq(report), files).partition(DependencyLockFile.isAddedByIde)
      if (notPinned.nonEmpty && !state.value.get(writing).contains(true))
        throw new MessageOnlyException(message(notPinnedDescription, notPinned, files))
      val toWarn = addedByIde.filter(warnedAddedByIde.add(_))
      if (toWarn.nonEmpty)
        log.warn(message("Artifacts added by an IDE whose hashes are not pinned", toWarn, files))
      report
    },
  )
}
