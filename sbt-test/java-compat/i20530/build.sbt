scalaVersion := sys.props("plugin.scalaVersion")

val check = taskKey[Unit]("Compile and run on JDK 25+")
check := Def.taskDyn {
  if (scala.util.Properties.isJavaAtLeast("25")) (Compile / run).toTask("")
  else Def.task(())
}.value
