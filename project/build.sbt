// Used by VersionUtil to get gitHash and commitDate
libraryDependencies += "org.eclipse.jgit" % "org.eclipse.jgit" % "7.3.0.202506031305-r"
libraryDependencies += "org.ow2.asm" % "asm" % "9.9"
libraryDependencies += "org.ow2.asm" % "asm-tree" % "9.9"

// Used for manipulating YAML files in sidebar generation script
libraryDependencies += "org.yaml" % "snakeyaml" % "2.4"

scalacOptions += "-Xsource:3"
