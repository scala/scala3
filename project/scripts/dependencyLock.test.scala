//> using file ../DependencyLockFile.scala
//> using dep org.scalameta::munit::1.3.4

import java.net.InetSocketAddress
import java.util.concurrent.atomic.AtomicInteger

import com.sun.net.httpserver.HttpServer

import dotty.tools.sbtplugin.DependencyLockFile
import dotty.tools.sbtplugin.DependencyLockFile.{Hashes, Problem}

class DependencyLockFileTest extends munit.FunSuite:

  val central = "https://repo1.maven.org/maven2"
  val mirror = "https://maven-central.storage-download.googleapis.com/maven2"

  val a = "org/a/a/1.0/a-1.0.jar"
  val b = "org/b/b/2.0/b-2.0.jar"
  val artifacts = Map(a -> Hashes("a1", "a256"), b -> Hashes("b1", "b256"))

  test("hashes of some bytes") {
    assertEquals(
      DependencyLockFile.hashes("abc".getBytes("UTF-8")),
      Hashes(
        "a9993e364706816aba3e25717850c26c9cd0d89d",
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
      )
    )
  }

  test("the lock file lists the artifacts in order, after its header") {
    assertEquals(
      DependencyLockFile.format(artifacts.toSeq.reverse.toMap),
      DependencyLockFile.header + s"$a sha1:a1 sha256:a256\n$b sha1:b1 sha256:b256\n"
    )
  }

  test("a lock file is parsed back to its artifacts") {
    assertEquals(DependencyLockFile.parse(DependencyLockFile.format(artifacts)), Right(artifacts))
    assertEquals(DependencyLockFile.parse(DependencyLockFile.format(Map.empty)), Right(Map.empty[String, Hashes]))
  }

  test("a malformed line of a lock file is an error") {
    for line <- Seq(s"$a sha1:a1", s"$a a1 a256", s"$a sha256:a256 sha1:a1", s"$a sha1:a1 sha256:a256 more") do
      assertEquals(DependencyLockFile.parse(s"$b sha1:b1 sha256:b256\n$line\n"), Left(s"Malformed line: $line"))
  }

  def repositoryPath(url: Option[String], classifier: Option[String] = None) =
    DependencyLockFile.repositoryPath(Seq(central, mirror), url, ("org.a", "a", "1.0"), "a", classifier, "jar")

  test("the path of an artifact is the same whichever repository it was downloaded from") {
    assertEquals(repositoryPath(Some(s"$central/$a")), Right(a))
    assertEquals(repositoryPath(Some(s"$mirror/$a")), Right(a))
  }

  test("only the SemanticDB plugins Metals adds are artifacts added by an IDE") {
    assert(DependencyLockFile.isAddedByIde("com/sourcegraph/semanticdb-javac/0.12.3/semanticdb-javac-0.12.3.jar"))
    assert(DependencyLockFile.isAddedByIde("org/scalameta/semanticdb-scalac_2.13.18/4.17.0/semanticdb-scalac_2.13.18-4.17.0.jar"))
    assert(!DependencyLockFile.isAddedByIde("com/sourcegraph/semanticdb-javac-other/1.0/semanticdb-javac-other-1.0.jar"))
    assert(!DependencyLockFile.isAddedByIde(a))
  }

  test("an artifact downloaded from another repository can't be pinned") {
    assert(repositoryPath(Some(s"https://example.org/maven2/$a")).isLeft)
    // not Maven Central, even though it starts like it
    assert(repositoryPath(Some(s"$central.example.org/$a")).isLeft)
  }

  test("the path of an artifact which was not downloaded is the one of its module") {
    assertEquals(repositoryPath(None), Right(a))
    assertEquals(repositoryPath(None, classifier = Some("jdk8")), Right("org/a/a/1.0/a-1.0-jdk8.jar"))
  }

  test("the resolved artifacts of the lock file pass the check") {
    assertEquals(DependencyLockFile.check(artifacts, artifacts), Nil)
  }

  test("a resolved artifact missing from the lock file fails the check") {
    val Seq(Problem(description, paths)) = DependencyLockFile.check(artifacts - b, artifacts): @unchecked
    assert(description.contains("missing from the lock file"), description)
    assertEquals(paths, Seq(b))
  }

  test("an artifact of the lock file which is not resolved fails the check") {
    val Seq(Problem(description, paths)) = DependencyLockFile.check(artifacts, artifacts - a): @unchecked
    assert(description.contains("no longer depend on"), description)
    assertEquals(paths, Seq(a))
  }

  test("a resolved artifact with another hash than in the lock file fails the check") {
    for hashes <- Seq(Hashes("a1", "other"), Hashes("other", "a256")) do
      val Seq(Problem(description, paths)) = DependencyLockFile.check(artifacts, artifacts + (a -> hashes)): @unchecked
      assert(description.contains("not the ones of the lock file"), description)
      assertEquals(paths, Seq(a))
  }

  test("all that differs from the lock file is reported") {
    val c = "org/c/c/3.0/c-3.0.jar"
    val resolved = Map(a -> Hashes("other", "a256"), c -> Hashes("c1", "c256"))
    assertEquals(DependencyLockFile.check(artifacts, resolved).map(_.artifacts), Seq(Seq(c), Seq(b), Seq(a)))
  }

  test("the resolved artifacts with other hashes than in the lock file are mismatches") {
    assertEquals(DependencyLockFile.mismatches(artifacts, artifacts), Nil)
    assertEquals(DependencyLockFile.mismatches(artifacts, artifacts + (a -> Hashes("a1", "other"))), Seq(a))
    assertEquals(DependencyLockFile.mismatches(artifacts, artifacts + (b -> Hashes("other", "b256"))), Seq(b))
  }

  test("a resolved artifact which is not in the lock file is not a mismatch") {
    assertEquals(DependencyLockFile.mismatches(artifacts - a, artifacts), Nil)
  }

  test("a lock file with the published SHA-1 checksums is verified") {
    assertEquals(DependencyLockFile.verify(artifacts, Map(a -> "a1", b -> "b1")), Nil)
  }

  test("a lock file with another SHA-1 than the published one is not verified") {
    val Seq(Problem(_, mismatches)) = DependencyLockFile.verify(artifacts, Map(a -> "a1", b -> "other")): @unchecked
    assertEquals(mismatches.length, 1)
    assert(mismatches.head.startsWith(b), mismatches.head)
  }

  test("the checksum of a checksum file") {
    val sha1 = "a9993e364706816aba3e25717850c26c9cd0d89d"
    for content <- Seq(sha1, s"$sha1\n", s"$sha1  a-1.0.jar\n", sha1.toUpperCase) do
      assertEquals(DependencyLockFile.parseChecksum(content), sha1)
  }

  /** Runs `body` with the URL of a repository answering requests with the `responses` (status and body),
   *  one after the other, and with the paths and user agents of the requests it got so far.
   */
  def withRepository[T](responses: (Int, String)*)(body: (String, () => Seq[(String, String)]) => T): T =
    val requests = java.util.concurrent.ConcurrentLinkedQueue[(String, String)]()
    val count = AtomicInteger()
    val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    server.createContext("/", exchange =>
      requests.add(exchange.getRequestURI.getPath -> exchange.getRequestHeaders.getFirst("User-Agent"))
      val (status, content) = responses(count.getAndIncrement() min (responses.length - 1))
      val bytes = content.getBytes("UTF-8")
      exchange.sendResponseHeaders(status, if bytes.isEmpty then -1 else bytes.length)
      if bytes.nonEmpty then exchange.getResponseBody.write(bytes)
      exchange.close()
    )
    server.start()
    try
      import scala.jdk.CollectionConverters.*
      body(s"http://127.0.0.1:${server.getAddress.getPort}/maven2", () => requests.asScala.toSeq)
    finally server.stop(0)

  def publishedSha1(repository: String, retries: Int = 2, onRetry: String => Unit = _ => ()) =
    DependencyLockFile.publishedSha1(repository, Some("test-agent"), retries, retryDelayMillis = 1, onRetry)(a)

  test("the published SHA-1 is the one of the checksum file of the artifact") {
    withRepository(200 -> "a1  a-1.0.jar\n"): (repository, requests) =>
      assertEquals(publishedSha1(repository), "a1")
      assertEquals(requests(), Seq(s"/maven2/$a.sha1" -> "test-agent"))
  }

  test("the published SHA-1 is asked for again when the repository rate-limits us or fails") {
    withRepository(429 -> "", 503 -> "", 200 -> "a1"): (repository, requests) =>
      var retries = 0
      assertEquals(publishedSha1(repository, onRetry = _ => retries += 1), "a1")
      assertEquals(retries, 2)
      assertEquals(requests().length, 3)
  }

  test("a repository which keeps rate-limiting us is an error") {
    withRepository(429 -> ""): (repository, requests) =>
      val error = intercept[java.io.IOException](publishedSha1(repository))
      assert(error.getMessage.contains("HTTP 429"), error.getMessage)
      assertEquals(requests().length, 3)
  }

  test("an artifact the repository doesn't have is an error, without asking again") {
    withRepository(404 -> ""): (repository, requests) =>
      val error = intercept[java.io.IOException](publishedSha1(repository))
      assert(error.getMessage.contains("HTTP 404"), error.getMessage)
      assertEquals(requests().length, 1)
  }

  test("the lock file of the build is well-formed") {
    val lockFile = java.nio.file.Path.of("project/dependencies.lock")
    assume(java.nio.file.Files.exists(lockFile), "not run from the root directory")
    val content = String(java.nio.file.Files.readAllBytes(lockFile), "UTF-8")
    val parsed = DependencyLockFile.parse(content)
    assert(parsed.isRight, parsed)
    assertEquals(DependencyLockFile.format(parsed.toOption.get), content)
  }
