package dotty.tools.sbtplugin

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.security.MessageDigest

import sbt.*
import sbt.Keys.*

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
 */
object DependencyLock {
  val dependencyLockFile = settingKey[File]("The lock file of the artifacts the build depends on")
  val dependencyLockWrite = taskKey[Unit]("Write the lock file from the resolved artifacts")
  val dependencyLockCheck = taskKey[Unit]("Check the resolved artifacts against the lock file")
  val dependencyLockVerify = taskKey[Unit]("Check the lock file against the checksums published on Maven Central")

  private val mavenCentral = "https://repo1.maven.org/maven2"

  /** The hashes of an artifact, as hexadecimal strings */
  private final case class Hashes(sha1: String, sha256: String)

  private val header =
    """# The artifacts the build and its sbt plugins depend on, with their hashes. See `DependencyLock`.
      |# Do not edit: generate it with `sbt dependencyLockWrite`, then run `sbt dependencyLockVerify`.
      |""".stripMargin

  /** The artifacts resolved by all the projects of the build and by its plugins, by their path in a Maven repository */
  private def resolvedArtifacts: Def.Initialize[Task[Map[String, File]]] = Def.task {
    val projectReports = update.all(ScopeFilter(inAnyProject)).value
    val pluginReports = loadedBuild.value.units.values.toSeq.flatMap(_.unit.plugins.pluginData.report)
    val artifacts =
      for {
        report <- projectReports ++ pluginReports
        configuration <- report.configurations
        module <- configuration.modules
        (artifact, file) <- module.artifacts
      } yield repositoryPath(module.module, artifact) -> file
    artifacts.toMap
  }

  private def repositoryPath(module: ModuleID, artifact: Artifact): String = {
    val repositories = Seq(mavenCentral, MavenCentralFallback.googleMirror)
    artifact.url.map(_.toString) match {
      case Some(url) =>
        repositories.collectFirst { case repository if url.startsWith(s"$repository/") => url.stripPrefix(s"$repository/") }
          .getOrElse(throw new MessageOnlyException(s"$url is not in Maven Central, its hash can't be pinned"))
      case None =>
        // not downloaded by the build: the Scala version of sbt, which its launcher provides
        val classifier = artifact.classifier.fold("")("-" + _)
        val directory = s"${module.organization.replace('.', '/')}/${module.name}/${module.revision}"
        s"$directory/${artifact.name}-${module.revision}$classifier.${artifact.extension}"
    }
  }

  private def hashes(file: File): Hashes = {
    val bytes = IO.readBytes(file)
    def hash(algorithm: String) = MessageDigest.getInstance(algorithm).digest(bytes).map("%02x".format(_)).mkString
    Hashes(hash("SHA-1"), hash("SHA-256"))
  }

  private def read(lockFile: File): Map[String, Hashes] =
    IO.readLines(lockFile).filterNot(line => line.isEmpty || line.startsWith("#")).map { line =>
      line.split(' ') match {
        case Array(path, sha1, sha256) if sha1.startsWith("sha1:") && sha256.startsWith("sha256:") =>
          path -> Hashes(sha1.stripPrefix("sha1:"), sha256.stripPrefix("sha256:"))
        case _ => throw new MessageOnlyException(s"Malformed line in $lockFile: $line")
      }
    }.toMap

  private def write(lockFile: File, artifacts: Map[String, Hashes]): Unit = {
    val lines = artifacts.toSeq.sortBy(_._1).map { case (path, Hashes(sha1, sha256)) => s"$path sha1:$sha1 sha256:$sha256" }
    IO.write(lockFile, header + lines.mkString("", "\n", "\n"))
  }

  /** The SHA-1 checksum Maven Central publishes for the artifact at `path` */
  private def publishedSha1(client: HttpClient, userAgent: Option[String], path: String, log: Logger): String = {
    val builder = HttpRequest.newBuilder(URI.create(s"$mavenCentral/$path.sha1"))
    userAgent.foreach(builder.header("User-Agent", _))
    val request = builder.build()
    def attempt(retries: Int): String = {
      val response = client.send(request, HttpResponse.BodyHandlers.ofString())
      response.statusCode match {
        // some checksum files hold more than the checksum (e.g. the file name)
        case 200 => response.body.trim.split("\\s+").head.toLowerCase
        case status if retries > 0 && (status == 429 || status >= 500) =>
          log.warn(s"HTTP $status for ${request.uri}, retrying in a minute")
          Thread.sleep(60000)
          attempt(retries - 1)
        case status => throw new MessageOnlyException(s"HTTP $status for ${request.uri}")
      }
    }
    attempt(retries = 5)
  }

  private def fail(lockFile: File, problem: String, paths: Iterable[String]): Nothing =
    throw new MessageOnlyException(paths.toSeq.sorted.mkString(s"$problem (see `DependencyLock`, $lockFile):\n  ", "\n  ", ""))

  def settings: Seq[Setting[?]] = Seq(
    dependencyLockFile := (LocalRootProject / baseDirectory).value / "project" / "dependencies.lock",

    dependencyLockWrite := {
      val lockFile = dependencyLockFile.value
      val artifacts = resolvedArtifacts.value
      write(lockFile, artifacts.map { case (path, file) => path -> hashes(file) })
      streams.value.log.info(s"Wrote the hashes of ${artifacts.size} artifacts to $lockFile")
    },

    dependencyLockCheck := {
      val lockFile = dependencyLockFile.value
      val locked = read(lockFile)
      val resolved = resolvedArtifacts.value
      val notLocked = resolved.keySet -- locked.keySet
      if (notLocked.nonEmpty)
        fail(lockFile, "Artifacts missing from the lock file, update it with `sbt dependencyLockWrite`", notLocked)
      val notResolved = locked.keySet -- resolved.keySet
      if (notResolved.nonEmpty)
        fail(lockFile, "Artifacts of the lock file we no longer depend on, update it with `sbt dependencyLockWrite`", notResolved)
      val mismatches = resolved.collect { case (path, file) if hashes(file) != locked(path) => s"$path ($file)" }
      if (mismatches.nonEmpty)
        fail(lockFile, "Artifacts whose hashes are not the ones of the lock file", mismatches)
      streams.value.log.info(s"The ${resolved.size} artifacts we depend on have the hashes of $lockFile")
    },

    dependencyLockVerify := {
      val lockFile = dependencyLockFile.value
      val log = streams.value.log
      val client = HttpClient.newHttpClient()
      // the user agent we identify ourselves with to Maven Central on the CI (see `UserAgent`)
      val userAgent = sys.props.get("sbt.http.agent")
      val locked = read(lockFile)
      val mismatches = locked.toSeq.sortBy(_._1).flatMap { case (path, Hashes(sha1, _)) =>
        val published = publishedSha1(client, userAgent, path, log)
        if (published == sha1) None else Some(s"$path (sha1:$sha1 in the lock file, sha1:$published on Maven Central)")
      }
      if (mismatches.nonEmpty)
        fail(lockFile, "Artifacts whose SHA-1 is not the one Maven Central publishes", mismatches)
      log.info(s"The ${locked.size} artifacts of $lockFile have the SHA-1 Maven Central publishes")
    },
  )
}
