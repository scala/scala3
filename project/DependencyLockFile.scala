package dotty.tools.sbtplugin

import java.io.IOException
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.security.MessageDigest

/** The logic of `DependencyLock`: the format of the lock file, and what is checked against it.
 *
 *  It does not depend on sbt, so that it can be tested on its own (see `project/scripts/dependencyLock.test.scala`).
 */
object DependencyLockFile {
  /** The hashes of an artifact, as hexadecimal strings */
  final case class Hashes(sha1: String, sha256: String)

  /** Artifacts, by their path in a Maven repository */
  type Artifacts = Map[String, Hashes]

  /** What is wrong with some artifacts, by their path */
  final case class Problem(description: String, artifacts: Seq[String])

  val mavenCentral = "https://repo1.maven.org/maven2"

  val header: String =
    """# The artifacts the build and its sbt plugins depend on, with their hashes. See `DependencyLock`.
      |# Do not edit: generate it with `sbt dependencyLockWrite`, then run `sbt dependencyLockVerify`.
      |""".stripMargin

  def hashes(bytes: Array[Byte]): Hashes = {
    def hash(algorithm: String) = MessageDigest.getInstance(algorithm).digest(bytes).map("%02x".format(_)).mkString
    Hashes(hash("SHA-1"), hash("SHA-256"))
  }

  /** The content of the lock file of `artifacts` */
  def format(artifacts: Artifacts): String = {
    val lines = artifacts.toSeq.sortBy(_._1).map { case (path, Hashes(sha1, sha256)) => s"$path sha1:$sha1 sha256:$sha256" }
    header + lines.map(_ + "\n").mkString
  }

  /** The artifacts of a lock file, or its first malformed line */
  def parse(content: String): Either[String, Artifacts] = {
    val entries = content.linesIterator.filterNot(line => line.isEmpty || line.startsWith("#")).toSeq.map { line =>
      line.split(' ') match {
        case Array(path, sha1, sha256) if sha1.startsWith("sha1:") && sha256.startsWith("sha256:") =>
          Right(path -> Hashes(sha1.stripPrefix("sha1:"), sha256.stripPrefix("sha256:")))
        case _ => Left(s"Malformed line: $line")
      }
    }
    entries.collectFirst { case Left(error) => error }.toLeft(entries.collect { case Right(entry) => entry }.toMap)
  }

  /** The path of an artifact in a Maven repository.
   *
   *  @param url          where the artifact was downloaded from, which has to be one of `repositories`.
   *                      None if it was not downloaded, then its path is the standard one of its `module`.
   *  @param module       the organization, name and revision of the module of the artifact
   */
  def repositoryPath(
      repositories: Seq[String],
      url: Option[String],
      module: (String, String, String),
      artifactName: String,
      classifier: Option[String],
      extension: String): Either[String, String] =
    url match {
      case Some(url) =>
        repositories.collectFirst { case repository if url.startsWith(s"$repository/") => url.stripPrefix(s"$repository/") }
          .toRight(s"$url is not in Maven Central, its hash can't be pinned")
      case None =>
        val (organization, name, revision) = module
        Right(s"${organization.replace('.', '/')}/$name/$revision/$artifactName-$revision${classifier.fold("")("-" + _)}.$extension")
    }

  /** The `resolved` artifacts which don't have the hashes of the lock file: they are not the pinned ones */
  def mismatches(locked: Artifacts, resolved: Artifacts): Seq[String] =
    resolved.collect { case (path, hashes) if locked.get(path).exists(_ != hashes) => path }.toSeq.sorted

  /** Whether the artifact at `path` is one IDEs add to the projects of the build, which the CI does not have:
   *  the SemanticDB plugins of javac and Scala 2 `sbt-metals` adds (see `project/metals.sbt`, which Metals generates).
   */
  def isAddedByIde(path: String): Boolean =
    path.startsWith("com/sourcegraph/semanticdb-javac/") || path.startsWith("org/scalameta/semanticdb-scalac_")

  val mismatchDescription = "Artifacts whose hashes are not the ones of the lock file"

  /** What differs between the `resolved` artifacts and the `locked` ones, if anything */
  def check(locked: Artifacts, resolved: Artifacts): Seq[Problem] = {
    def problem(description: String, artifacts: Seq[String]) =
      if (artifacts.isEmpty) None else Some(Problem(description, artifacts))
    Seq(
      problem("Artifacts missing from the lock file, update it with `sbt dependencyLockWrite`", (resolved.keySet -- locked.keySet).toSeq.sorted),
      problem("Artifacts of the lock file we no longer depend on, update it with `sbt dependencyLockWrite`",
        (locked.keySet -- resolved.keySet).toSeq.sorted),
      problem(mismatchDescription, mismatches(locked, resolved)),
    ).flatten
  }

  /** The `locked` artifacts whose SHA-1 is not the `published` one, if any */
  def verify(locked: Artifacts, published: String => String): Seq[Problem] = {
    val mismatches = locked.toSeq.sortBy(_._1).flatMap { case (path, Hashes(sha1, _)) =>
      val publishedSha1 = published(path)
      if (publishedSha1 == sha1) None else Some(s"$path (sha1:$sha1 in the lock file, sha1:$publishedSha1 in the repository)")
    }
    if (mismatches.isEmpty) Nil else Seq(Problem("Artifacts whose SHA-1 is not the published one", mismatches))
  }

  /** The checksum of a checksum file, which can hold more than it (e.g. the name of the file) */
  def parseChecksum(content: String): String = content.trim.split("\\s+").head.toLowerCase

  /** The SHA-1 checksum `repository` publishes for the artifact at `path`.
   *
   *  It is asked for again, after `retryDelayMillis`, when the repository rate-limits us or fails, up to `retries` times.
   */
  def publishedSha1(
      repository: String,
      userAgent: Option[String],
      retries: Int,
      retryDelayMillis: Long,
      onRetry: String => Unit)(path: String): String = {
    val builder = HttpRequest.newBuilder(URI.create(s"$repository/$path.sha1"))
    userAgent.foreach(builder.header("User-Agent", _))
    val request = builder.build()
    def attempt(retries: Int): String = {
      val response = HttpClient.newHttpClient().send(request, HttpResponse.BodyHandlers.ofString())
      response.statusCode match {
        case 200 => parseChecksum(response.body)
        case status if retries > 0 && (status == 429 || status >= 500) =>
          onRetry(s"HTTP $status for ${request.uri}, retrying")
          Thread.sleep(retryDelayMillis)
          attempt(retries - 1)
        case status => throw new IOException(s"HTTP $status for ${request.uri}")
      }
    }
    attempt(retries)
  }
}
