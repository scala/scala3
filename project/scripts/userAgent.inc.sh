# Identifies our traffic to Maven Central, which rate-limits (HTTP 429) generic user agents.
# See https://central.sonatype.org/faq/429-tooling-provider/#identify-your-tool-in-the-user-agent
#
# To be sourced before running sbt: defines USER_AGENT_OPTS, the sbt options setting the user agent,
# and exports SBT_HTTP_AGENT. Only on the CI: local runs keep the default user agents.
# The build forwards these properties to the JVMs it forks (see `UserAgent`).

USER_AGENT_OPTS=()
if [ -n "$CI" ]; then
  USER_AGENT="Scala3-Compiler (+https://github.com/scala/scala3; ci)"
  # The sbt version of the build in the current directory, which is not necessarily ours (e.g. in cmdTests)
  SBT_MAJOR_MINOR=$(sed -n 's/^sbt\.version *= *\([0-9]*\.[0-9]*\).*/\1/p' project/build.properties 2>/dev/null || true)
  SBT_USER_AGENT="$USER_AGENT sbt${SBT_MAJOR_MINOR:+/$SBT_MAJOR_MINOR} (+https://www.scala-sbt.org/)"
  # read by the sbt runner script when it downloads the sbt launcher
  export SBT_HTTP_AGENT="$SBT_USER_AGENT"
  USER_AGENT_OPTS+=(
    # read by the sbt launcher, and by sbt for dependency resolution (coursier and Ivy) and publishing
    "-Dsbt.http.agent=$SBT_USER_AGENT"
    # read by coursier in the JVMs forked by the build (e.g. vulpix and the REPL tests)
    "-Dcoursier.http.agent=$USER_AGENT Coursier"
  )
fi
