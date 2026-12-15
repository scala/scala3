package dotty.tools.sbtplugin

/** The HTTP User-Agent used when fetching dependencies.
 *
 *  On the CI, `project/scripts/userAgent.inc.sh` sets it as system properties of the sbt JVM, so that Maven Central
 *  can identify our traffic instead of rate-limiting it (HTTP 429) as generic.
 *  See https://central.sonatype.org/faq/429-tooling-provider/#identify-your-tool-in-the-user-agent
 *
 *  System properties are not inherited by the JVMs we fork (tests, scripted, coursier.jar),
 *  so they need to be forwarded explicitly with `javaOptions`.
 */
object UserAgent {
  private val properties = Seq(
    // read by the sbt launcher, and by sbt for dependency resolution and publishing (used by scripted tests)
    "sbt.http.agent",
    // read by coursier
    "coursier.http.agent",
  )

  /** The JVM options setting the user agent, if it is set for the current JVM */
  def javaOptions: Seq[String] =
    for {
      prop <- properties
      value <- sys.props.get(prop)
    } yield s"-D$prop=$value"
}
