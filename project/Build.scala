import java.io.File
import java.nio.file._
import com.jsuereth.sbtpgp.PgpKeys
import sbt.Keys.*
import sbt.librarymanagement.Platform
import sbt.{ given, * }
import complete.DefaultParsers._
import com.typesafe.sbt.packager.Keys._
import com.typesafe.sbt.packager.MappingsHelper.directory
import com.typesafe.sbt.packager.universal.UniversalPlugin
import com.typesafe.sbt.packager.universal.UniversalPlugin.autoImport.Universal
import com.typesafe.sbt.packager.windows.WindowsPlugin
import com.typesafe.sbt.packager.windows.WindowsPlugin.autoImport.Windows
import com.typesafe.sbt.packager.debian.DebianPlugin
import com.typesafe.sbt.packager.debian.DebianPlugin.autoImport.Debian
import com.typesafe.sbt.packager.linux.LinuxPlugin.autoImport.Linux
import com.typesafe.sbt.packager.rpm.RpmPlugin
import com.typesafe.sbt.packager.rpm.RpmPlugin.autoImport.Rpm
import sbt.Package.ManifestAttributes
import sbt.PublishBinPlugin.autoImport._
import dotty.tools.sbtplugin._
import dotty.tools.sbtplugin.RepublishPlugin
import dotty.tools.sbtplugin.RepublishPlugin.autoImport._
import dotty.tools.sbtplugin.ScalaLibraryPlugin
import dotty.tools.sbtplugin.ScalaLibraryPlugin.autoImport._
import dotty.tools.sbtplugin.DottyJSPlugin

import sbt.ScriptedPlugin.autoImport._
import com.typesafe.tools.mima.plugin.MimaPlugin.autoImport._
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport._

import org.scalajs.linker.interface.ESVersion

import sbtbuildinfo.BuildInfoPlugin
import sbtbuildinfo.BuildInfoPlugin.autoImport._

import scala.xml.{Node => XmlNode, NodeSeq => XmlNodeSeq, _}
import scala.xml.transform.{RewriteRule, RuleTransformer}

import xsbti.{FileConverter, HashedVirtualFileRef, VirtualFileRef}

import sbt.Result.{Inc, Value}
import sbt.librarymanagement.License
import sbt.internal.Compiler
import sbt.dsl.LinterLevel.Ignore

import Constants._

object Build {
  import ScaladocConfigs._
  import Versions._

  // Run tests with filter through vulpix test suite
  val testCompilation = inputKey[Unit]("runs integration test with the supplied filter")

  // Used to compile files similar to ./bin/scalac script
  val scalac = inputKey[Unit]("run the compiler using the correct classpath, or the user supplied classpath")

  // Used to run binaries similar to ./bin/scala script
  val scala = inputKey[Unit]("run compiled binary using the correct classpath, or the user supplied classpath")

  val buildQuick = taskKey[Unit]("compile the compiler and REPL, write classpath to bin/.cp for use by bin/scalacQ, bin/scalaQ and bin/replQ")

  // Settings used to configure the test language server
  val ideTestsCompilerVersion = taskKey[String]("Compiler version to use in IDE tests")
  val ideTestsCompilerArguments = taskKey[Seq[String]]("Compiler arguments to use in IDE tests")
  val ideTestsDependencyClasspath = taskKey[Seq[File]]("Dependency classpath to use in IDE tests")
  val ideTestsScalaJSClasspath = taskKey[Seq[File]]("Scala.js dependency classpath to use in IDE tests")

  val fetchScalaJSSource = taskKey[File]("Fetch the sources of Scala.js")

  lazy val SourceDeps = config("sourcedeps")

  // Settings shared by the build (scoped in ThisBuild). Used in build.sbt
  lazy val thisBuildSettings = Def.settings(
    organization := dottyOrganization,
    organizationName := "LAMP/EPFL",
    organizationHomepage := Some(uri("http://lamp.epfl.ch")),

    // Note: bench/profiles/projects.yml should be updated accordingly.
    scalacOptions ++= Seq(
      "-feature",
      "-deprecation",
      "-unchecked",
      "-Werror",
      // temporary duplicate 'caps' while CC is developed?
      "-Wconf:msg=package scala contains object and package with same name:i",
      // Scaladoc and PC testcases contain deliberately weird code
      "-Wconf:src=scaladoc-testcases/.*:s",
      "-Wconf:src=presentation-compiler-testcases/.*:s",
      // FPs of the init checker
      "-Wconf:msg=The RHS of reassignment must be transitively initialized:i",
      "-Wconf:msg=Could not verify that the method argument is transitively initialized:i",
      "-Wconf:msg=may cause initialization errors:i",
      // Workaround for #25897
      "-Wconf:cat=deprecation&origin=scala\\.collection\\.Iterable\\.stringPrefix:s",
      //"-Wunused:all",
      //"-Wunused:params",
      "-encoding", "UTF8",
      "-language:implicitConversions",
      s"--java-output-version:${Versions.minimumJVMVersion}",
      "-Yexplicit-nulls",
      "-Wsafe-init",
      //"-Wunreasonable-catch",
    ),

    (Compile / compile / javacOptions) ++= Seq(
      "-Xlint:unchecked",
      "-Xlint:deprecation",
      "--release", Versions.minimumJVMVersion
    ),

    // Avoid various sbt craziness involving classloaders and parallelism
    run / fork := true,
    Test / fork := true,
    Test / parallelExecution := false,

    outputStrategy := Some(StdoutOutput),

    // See options at https://github.com/sbt/junit-interface.
    (Test / testOptions) += Tests.Argument(TestFrameworks.JUnit, "-a", "-s"),
  )

  // Settings shared globally (scoped in Global). Used in build.sbt
  lazy val globalSettings = Def.settings(
    onLoad := (Global / onLoad).value andThen { state =>
      def exists(submodule: String) = {
        val path = Paths.get(submodule)
        Files.exists(path) && {
          val fileStream = Files.list(path)
          try fileStream.iterator().hasNext
          finally fileStream.close()
        }
      }

      // Copy default configuration from .vscode-template/ unless configuration files already exist in .vscode/
      sbt.IO.copyDirectory(new File(".vscode-template/"), new File(".vscode/"), overwrite = false)

      state
    },

    // I find supershell more distracting than helpful
    useSuperShell := false,

    // Credentials to release to Sonatype
    credentials ++= (
      for {
        username <- sys.env.get("SONATYPE_USER")
        password <- sys.env.get("SONATYPE_PW")
      } yield Credentials("Sonatype Nexus Repository Manager", "central.sonatype.com", username, password)
    ).toList,
    PgpKeys.pgpPassphrase := sys.env.get("PGP_PW").map(_.toCharArray()),
    // BouncyCastle signs with the primary key by default, but CI has only the signing subkey
    PgpKeys.pgpSigningKey := sys.env.get("SCALA_PGP_FINGERPRINT").filter(_.nonEmpty),
    PgpKeys.useGpgPinentry := true,

    // Do not cut off the bottom of large stack traces (default is 1024)
    javaOptions ++= "-XX:MaxJavaStackTraceDepth=1000000" :: Nil,

    // Tests resolve dependencies with coursier, so they need to identify themselves to Maven Central too
    javaOptions ++= UserAgent.javaOptions,
    // ... and they fall back to a mirror of it
    javaOptions ++= MavenCentralFallback.javaOptions,

    // Keep the repositories we resolve from (see project/repositories) out of the POMs we publish
    pomIncludeRepository := (_ => false),

    excludeLintKeys ++= Set(
      // We set these settings in `commonSettings`, if a project
      // uses `commonSettings` but overrides `unmanagedSourceDirectories`,
      // sbt will complain if we don't exclude them here.
      Keys.scalaSource, Keys.javaSource
    ),
  )

  lazy val disableDocSetting =
      // This is a legacy settings, we should reevaluate generating javadocs
      Compile / doc / sources := Seq()

  lazy val commonSettings = publishSettings ++ Seq(
    (Compile / scalaSource)    := baseDirectory.value / "src",
    (Test / scalaSource)       := baseDirectory.value / "test",
    (Compile / javaSource)    := baseDirectory.value / "src",
    (Test / javaSource)       := baseDirectory.value / "test",
    (Compile / resourceDirectory)    := baseDirectory.value / "resources",
    (Test / resourceDirectory)       := baseDirectory.value / "test-resources",

    // Prevent sbt from rewriting our dependencies
    scalaModuleInfo ~= (_.map(_.withOverrideScalaVersion(false))),

    libraryDependencies += Dependencies.sbtJunitInterface % Test,

    // If someone puts a source file at the root (e.g., for manual testing),
    // don't pick it up as part of any project.
    sourcesInBase := false,

    // For compatibility with Java 9+ module system;
    // without Automatic-Module-Name, the module name is derived from the jar file which is invalid because of the _3 suffix.
    Compile / packageBin / packageOptions +=
      Package.ManifestAttributes(
        "Automatic-Module-Name" -> s"${dottyOrganization.replaceAll("-",".")}.${moduleName.value.replaceAll("-",".")}"
      ),
  )

  // Settings used for projects compiled only with Java
  lazy val commonJavaSettings = commonSettings ++ Seq(
    version := dottyVersion,
    scalaVersion := referenceVersion,
    // Do not append Scala versions to the generated artifacts
    crossPaths := false,
    // Do not depend on the Scala library
    autoScalaLibrary := false,
    disableDocSetting
  )

  // Settings used when compiling dotty (both non-bootstrapped and bootstrapped)
  lazy val commonDottySettings = commonSettings ++ Seq(
    // Manually set the standard library to use
    autoScalaLibrary := false,
    classpathOptions ~= (old =>
      old
        .withAutoBoot(false)      // no library on the compiler bootclasspath - we may need a more recent version
        .withFilterLibrary(false) // ...instead, we put it on the compiler classpath
    ),
  )

  private lazy val currentYear: String = java.util.Calendar.getInstance().get(java.util.Calendar.YEAR).toString

  // Common generator for properties files
  lazy val generatePropertiesFile = (fileName: String, contents: Def.Initialize[String]) => Def.task {
    val file = (Compile / resourceManaged).value / fileName
    val data = contents.value
    if (!(file.exists && IO.read(file) == data)) {
      IO.write(file, data)
    }
    Seq(file)
  }

  // Generate compiler.properties consumed by sbt
  lazy val generateCompilerProperties: Def.Initialize[Task[Seq[File]]] = {
    import java.util._
    import java.text._
    val dateFormat = new SimpleDateFormat("yyyyMMdd-HHmmss")
    dateFormat.setTimeZone(TimeZone.getTimeZone("GMT"))

    val fileName = "compiler.properties"
    val contents = Def.setting {
      s"""version.number=${version.value}
          |maven.version.number=${version.value}
          |git.hash=${VersionUtil.gitHash}
          |copyright.string=Copyright 2002-$currentYear, LAMP/EPFL
          |""".stripMargin
    }
    generatePropertiesFile(fileName, contents)
  }

  // Generate library.properties consumed by scala.util.Properties
  lazy val generateLibraryProperties: Def.Initialize[Task[Seq[File]]] = {
    val fileName = "library.properties"
    val contents = Def.setting {
      LibraryProperties.content(version.value, currentYear)
    }
    generatePropertiesFile(fileName, contents)
  }

  val enableBspAllProjects = sys.env.get("ENABLE_BSP_ALL_PROJECTS").map(_.toBoolean).getOrElse{
    val enableBspAllProjectsFile = file(".enable_bsp_all_projects")
    enableBspAllProjectsFile.exists()
  }

  // Creates a scalaInstance by fetching the compiler from Maven.
  // Used by non-bootstrapped projects that need a published compiler.
  def fetchedScalaInstanceSettings = Def.settings(
    // sbt adds all the projects to scala-tool config which breaks building the scalaInstance
    // as a workaround, we build it manually by only adding the compiler
    scalaInstance := {
      val lm = dependencyResolution.value
      val log = streams.value.log
      val ver = scalaVersion.value
      val retrieveDir = streams.value.cacheDirectory / "scala3-compiler" / ver
      val comp = lm.retrieve("org.scala-lang" % "scala3-compiler_3" %
        ver, scalaModuleInfo = None, retrieveDir, log)
        .fold(w => throw w.resolveException, identity)
      Compiler.makeScalaInstance(
        ver,
        Array.empty[File],
        comp.toSeq,
        Seq.empty[File],
        state.value,
        scalaInstanceTopLoader.value,
      )
    },
  )

  // Use the published org.scala-lang:scala3-sbt-bridge:%scalaVersion jar as the compiler bridge.
  //
  // sbt 1 fetched that jar (scalaCompilerBridgeBinaryJar), even when
  // `managedScalaInstance := false`, but sbt 2 (scalaCompilerBridgeBin) deesn't fetch it.
  // Instead, it reuses a jar that `update` already resolved.
  // However, that jar is missing from `update` in cases:
  //
  // - `managedScalaInstance := false` or
  // - in project `scala3-sbt-bridge-nonbootstrapped` sbt won't add jar to `update` if
  //   the jar we're resolving is the project itself's.
  def publishedCompilerBridgeBin = Def.settings(
    scalaCompilerBridgeBin := Def.uncached {
      given FileConverter = fileConverter.value
      val lm = dependencyResolution.value
      val log = streams.value.log
      val ver = scalaVersion.value
      val retrieveDir = streams.value.cacheDirectory / "scala3-sbt-bridge" / ver
      val comp = lm.retrieve("org.scala-lang" % "scala3-sbt-bridge" %
        ver, scalaModuleInfo = None, retrieveDir, log)
        .fold(w => throw w.resolveException, identity)
      Vector(comp(0).toFileRef)
    },
  )

  // Common scalaInstance settings for bootstrapped projects compiled with the non-bootstrapped compiler.
  lazy val bootstrappedScalaInstanceSettings = Def.settings(
    managedScalaInstance := false,
    scalaInstance := {
      given FileConverter = fileConverter.value
      val externalCompilerDeps = (`scala3-compiler-nonbootstrapped` / Compile / externalDependencyClasspath).value.map(_.toFile).toSet

      // IMPORTANT: We need to use actual jars to form the ScalaInstance and not
      // just directories containing classfiles because sbt maintains a cache of
      // compiler instances. This cache is invalidated based on timestamps
      // however this is only implemented on jars, directories are never
      // invalidated.
      val tastyCore = (`tasty-core-nonbootstrapped` / Compile / packageBin).value.toFile
      val scalaLibrary = (`scala-library-nonbootstrapped` / Compile / packageBin).value.toFile
      val scala3Interfaces = (`scala3-interfaces` / Compile / packageBin).value.toFile
      val scala3Compiler = (`scala3-compiler-nonbootstrapped` / Compile / packageBin).value.toFile

      Compiler.makeScalaInstance(
        dottyNonBootstrappedVersion,
        libraryJars     = Array(scalaLibrary),
        allCompilerJars = Seq(tastyCore, scala3Interfaces, scala3Compiler) ++ externalCompilerDeps,
        extraToolJars   = Seq.empty,
        state.value,
        scalaInstanceTopLoader.value
      )
    },
    scalaCompilerBridgeBin := Def.uncached {
      Vector((`scala3-sbt-bridge-nonbootstrapped` / Compile / packageBin).value)
    },
  ) ++ scaladocDerivedInstanceSettings

  // Setups up doc / scalaInstance to use in the bootstrapped projects instead of the default one
  lazy val scaladocDerivedInstanceSettings = Def.settings(
    // We cannot include scaladoc in the regular `scalaInstance` task because
    // it's a bootstrapped-only project, so we would run into a loop since we
    // need the output of that task to compile scaladoc. But we can include it
    // in the `scalaInstance` of the `doc` task which allows us to run
    // `scala3-library-bootstrapped/doc` for example.
    Compile / doc / scalaInstance := {
      given FileConverter = fileConverter.value
      val externalDeps = (LocalProject("scaladoc") / Compile / externalDependencyClasspath).value.map(_.toFile)
      val scalaDoc = (LocalProject("scaladoc") / Compile / packageBin).value.toFile
      val docJars = Array(scalaDoc) ++ externalDeps

      val base = scalaInstance.value
      val docScalaInstance = Compiler.makeScalaInstance(
        version = base.version,
        libraryJars = base.libraryJars,
        allCompilerJars = base.compilerJars.toSeq,
        extraToolJars = docJars.toSeq,
        state.value,
        scalaInstanceTopLoader.value
      )
      // assert that sbt reuses the same compiler class loader
      assert(docScalaInstance.loaderCompilerOnly == base.loaderCompilerOnly)
      docScalaInstance
    },
    Compile / doc / scalacOptions ++= ScaladocOptions.scalacOptionsDocSettings(),
    // `-siteroot` defaults to `./docs`, which sbt resolves against the repo root, so without
    // this every javadoc JAR would bundle the repo's static site (blog, reference, PDFs).
    Compile / doc / scalacOptions ++= Seq("-siteroot", (baseDirectory.value / "docs").getPath),
  )

  // Settings used when compiling dotty with a non-bootstrapped dotty
  lazy val commonBootstrappedSettings = commonDottySettings ++ Seq(
    bspEnabled := enableBspAllProjects,
    (Compile / unmanagedSourceDirectories) += baseDirectory.value / "src-bootstrapped",

    version := dottyVersion,
    scalaVersion := dottyNonBootstrappedVersion,

    scalaCompilerBridgeBin := Def.uncached {
      Vector((`scala3-sbt-bridge-nonbootstrapped` / Compile / packageBin).value)
    },

    // Use the same name as the non-bootstrapped projects for the artifacts.
    // Remove the `js` suffix because JS artifacts are published using their special crossVersion.
    // The order of the two `stripSuffix`es is important, so that
    // scala3-library-bootstrappedjs becomes scala3-library.
    moduleName ~= { _.stripSuffix("js").stripSuffix("-bootstrapped") },

    // sbt gets very unhappy if two projects use the same target
    // (since sbt 2 adds scala compiler version to default target dir,
    //  we don't need to override `target` though)
    target := rootOutputDirectory.value.resolve(Paths.get("bootstrap", name.value)).toFile,

    // Compile using the non-bootstrapped and non-published dotty
    managedScalaInstance := false,
    scalaInstance := {
      given FileConverter = fileConverter.value
      val externalCompilerDeps = (`scala3-compiler-nonbootstrapped` / Compile / externalDependencyClasspath).value.map(_.toFile).toSet

      // IMPORTANT: We need to use actual jars to form the ScalaInstance and not
      // just directories containing classfiles because sbt maintains a cache of
      // compiler instances. This cache is invalidated based on timestamps
      // however this is only implemented on jars, directories are never
      // invalidated.
      val tastyCore = (`tasty-core-nonbootstrapped` / Compile / packageBin).value.toFile
      val scala3Library = (`scala3-library-nonbootstrapped` / Compile / packageBin).value.toFile
      val scalaLibrary = (`scala-library-nonbootstrapped` / Compile / packageBin).value.toFile
      val scala3Interfaces = (`scala3-interfaces` / Compile / packageBin).value.toFile
      val scala3Compiler = (`scala3-compiler-nonbootstrapped` / Compile / packageBin).value.toFile

      val libraryJars = Array(scala3Library, scalaLibrary)
      val compilerJars = Seq(tastyCore, scala3Interfaces, scala3Compiler) ++ externalCompilerDeps

      Compiler.makeScalaInstance(
        scalaVersion.value,
        libraryJars = libraryJars,
        allCompilerJars = compilerJars,
        extraToolJars = Seq.empty,
        state.value,
        scalaInstanceTopLoader.value
      )
    },
  ) ++ scaladocDerivedInstanceSettings

  lazy val commonMiMaSettings = Def.settings(
    mimaPreviousArtifacts ++= {
      val thisProjectID = projectID.value
      val crossedName = thisProjectID.crossVersion match {
        case cv: Disabled => thisProjectID.name
        case cv: Binary => s"${thisProjectID.name}_${cv.prefix}3${cv.suffix}"
      }
      Set(
        thisProjectID.organization % crossedName % mimaPreviousVersion,
        thisProjectID.organization % crossedName % mimaPreviousLTSVersion,
      )
    },

    mimaCheckDirection := (CompatMode.value match {
      case CompatMode.BinaryCompatible          => "backward"
      case CompatMode.SourceAndBinaryCompatible => "both"
    }),

    mimaExcludeAnnotations += "scala.annotation.experimental",
  )

  lazy val `scala3-interfaces` = project.in(file("interfaces")).
    settings(commonJavaSettings).
    settings(commonMiMaSettings).
    settings(
      versionScheme := Some("semver-spec"),
      mimaForwardIssueFilters := MiMaFilters.Interfaces.ForwardsBreakingChanges,
      mimaBackwardIssueFilters := MiMaFilters.Interfaces.BackwardsBreakingChanges,
      customMimaReportBinaryIssues("MiMaFilters.Interfaces"),
    )

  // Copy from sbt2-compat
  // https://github.com/sbt/sbt2-compat/blob/5129ab5990e29107be86d1a29ba80fded667ada2/src/main/scala-3/sbtcompat/PluginCompat.scala#L72-L75
  private def parseArtifactStrAttribute(str: String): sbt.librarymanagement.Artifact =
    import sbt.librarymanagement.LibraryManagementCodec.ArtifactFormat
    import sjsonnew.support.scalajson.unsafe.*
    Converter.fromJsonUnsafe[sbt.librarymanagement.Artifact](Parser.parseUnsafe(str))

  /** Find an artifact with the given `name` in `classpath` */
  def findArtifact(classpath: Def.Classpath, name: String)(using conv: FileConverter): File =
    classpath
      .find { entry =>
        entry.get(artifactStr).map(parseArtifactStrAttribute).exists(_.name == name)
      }
      .map(_.toFile)
      .getOrElse(throw new MessageOnlyException(s"Artifact for $name not found in $classpath"))

  /** Like `findArtifact` but returns the absolute path of the entry as a string */
  def findArtifactPath(classpath: Def.Classpath, name: String)(using conv: FileConverter): String =
    findArtifact(classpath, name).getAbsolutePath

  def insertClasspathInArgs(args: List[String], cp: String): List[String] = {
    val (beforeCp, fromCp) = args.span(_ != "-classpath")
    val classpath = fromCp.drop(1).headOption.fold(cp)(_ + File.pathSeparator + cp)
    "-classpath" :: classpath :: beforeCp ::: fromCp.drop(2)
  }

  // ==============================================================================================
  // ================================= REUSABLE TASK DEFINITIONS ==================================
  // ==============================================================================================

  /** Build the `scalac` input task for an aggregate project.
   *
   *  @param compilerProject     the compiler project used to resolve the classpath and run the main class
   *  @param libraryProject      the Scala library project that provides the stdlib jar
   *  @param withCompilerDeps    additional classpath entries when `-with-compiler` is used;
   *                             an empty sequence means the flag is not supported.
   */
  def scalacTask(
    compilerProject: ProjectReference,
    libraryProject: ProjectReference,
    withCompilerDeps: Def.Initialize[Task[Seq[String]]]
  ): Def.Initialize[InputTask[Unit]] = Def.inputTaskDyn {
    given FileConverter = fileConverter.value
    val log = streams.value.log
    val stdlib = (libraryProject / Compile / packageBin).value.toFile.getAbsolutePath
    val args: List[String] = spaceDelimited("<arg>").parsed.toList
    val main = "dotty.tools.MainGenericCompiler"

    var extraClasspath = Seq(stdlib)

    if (args.contains("-decompile") && !args.contains("-classpath"))
      extraClasspath ++= Seq(".")

    val args1 = if (args.contains("-with-compiler")) {
      val deps = withCompilerDeps.value
      if (deps.isEmpty) {
        log.error("-with-compiler should only be used with a bootstrapped compiler")
        args
      } else {
        extraClasspath ++= deps
        args.filter(_ != "-with-compiler")
      }
    } else args

    val wrappedArgs = if (args1.contains("-print-tasty")) args1 else insertClasspathInArgs(args1, extraClasspath.mkString(File.pathSeparator))
    val fullArgs = main :: wrappedArgs.map("\""+ _ + "\"").map(_.replace("\\", "\\\\"))

    (compilerProject / Compile / runMain).toTask(fullArgs.mkString(" ", " ", "")).map(_ => ())
  }

  /** The extra classpath entries (the compiler and its dependencies) added when `-with-compiler`
   *  is passed to `scalac` or `scala`.
   *
   *  @param compilerProject  the compiler project providing the compiler jar and dependency classpath
   */
  def withCompilerClasspath(compilerProject: ProjectReference): Def.Initialize[Task[Seq[String]]] = Def.task {
    given FileConverter = fileConverter.value
    val externalDeps = (compilerProject / Runtime / externalDependencyClasspath).value
    val dottyCompiler = (compilerProject / Compile / packageBin).value.toFile.getAbsolutePath
    val dottyInterfaces = (`scala3-interfaces` / Compile / packageBin).value.toFile.getAbsolutePath
    val dottyStaging = (`scala3-staging` / Compile / packageBin).value.toFile.getAbsolutePath
    val dottyTastyInspector = (`scala3-tasty-inspector` / Compile / packageBin).value.toFile.getAbsolutePath
    val tastyCore = (`tasty-core-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath
    val asm =
      Seq("asm", "asm-util", "asm-commons", "asm-analysis", "asm-tree")
        .map(name => findArtifactPath(externalDeps, name))
    val compilerInterface = findArtifactPath(externalDeps, "compiler-interface")
    asm ++ Seq(dottyCompiler, dottyInterfaces, dottyStaging, dottyTastyInspector, tastyCore, compilerInterface)
  }

  /** Build the `scala` input task for an aggregate project.
   *
   *  @param compilerProject   the compiler project used to resolve the `-with-compiler` classpath
   *  @param libraryProject    the Scala library project that provides the stdlib jar
   *  @param withCompilerDeps  additional classpath entries added when `-with-compiler` is passed
   */
  def scalaTask(
    compilerProject: ProjectReference,
    libraryProject: ProjectReference,
    withCompilerDeps: Def.Initialize[Task[Seq[String]]]
  ): Def.Initialize[InputTask[Unit]] = Def.inputTask {
    given FileConverter = fileConverter.value
    val args: List[String] = spaceDelimited("<arg>").parsed.toList
    val scalaLib = (libraryProject / Compile / packageBin).value.toFile.getAbsolutePath
    def run(args: List[String]): Unit = {
      val fullArgs = insertClasspathInArgs(args, List(".", scalaLib).mkString(File.pathSeparator))
      Process.runProcess("java" :: fullArgs, wait = true, outputCallback = Some { reader =>
        // Without a callback, stdout is inherited from the sbt server's fd 1.
        // sbt 2's thin client only relays System.out, so copy the program output there.
        var line = reader.readLine()
        while line != null do
          System.out.println(line)
          line = reader.readLine()
      })
    }
    if (args.isEmpty) {
      println("Couldn't run `scala` without args. Use `repl` to run the repl or add args to run the dotty application")
    } else if (scalaLib == "") {
      println("Couldn't find scala-library on classpath, please run using script in bin dir instead")
    } else if (args.contains("-with-compiler")) {
      val args1 = args.filter(_ != "-with-compiler")
      run(insertClasspathInArgs(args1, withCompilerDeps.value.mkString(File.pathSeparator)))
    } else run(args)
  }

  /** Build the `testCompilation` input task for an aggregate project.
   *
   *  Note: the default test patterns differ between bootstrapped and non-bootstrapped.
   *  Non-bootstrapped unconditionally includes `dotty.tools.dotc.coverage.*`, while
   *  bootstrapped only runs coverage tests when `--coverage` is passed. Preserving
   *  this historical divergence to avoid changing test behaviour.
   *
   *  @param compilerProject  the compiler project on which `Test / testOnly` is invoked
   *  @param coverageFlag     whether the `--coverage` flag is supported. When `true` (bootstrapped),
   *                          coverage tests run only on `--coverage`; when `false` (non-bootstrapped),
   *                          they are always part of the default run.
   */
  def testCompilationTask(
    compilerProject: ProjectReference,
    coverageFlag: Boolean
  ): Def.Initialize[InputTask[Unit]] = Def.inputTaskDyn {
    val args = spaceDelimited("<arg>").parsed
    if (args.contains("--help")) {
      println(
        s"""
           |usage: testCompilation [--help] [--from-tasty] [--update-checkfiles] [--failed] [--enable-coverage-phase] [<filter>]
           |
           |By default runs tests in dotty.tools.dotc.*CompilationTests and dotty.tools.dotc.coverage.*,
           |excluding "slow" tests.
           |
           |  --help                show this message
           |  --from-tasty          runs tests in dotty.tools.dotc.FromTastyTests
           |  --update-checkfiles   override the checkfiles that did not match with the current output
           |  --failed              re-run only failed tests
           |  --enable-coverage-phase run coverage-enabled compilation tests with Scoverage instrumentation
           |  <filter>              substring of the path of the tests file
           |
         """.stripMargin
      )
      (compilerProject / Test / testOnly).toTask(" not.a.test").map(_ => ())
    }
    else {
      val updateCheckfile = args.contains("--update-checkfiles")
      val rerunFailed = args.contains("--failed")
      val fromTasty = args.contains("--from-tasty")
      val coverage = coverageFlag && args.contains("--coverage")
      val enableCoveragePhase = args.contains("--enable-coverage-phase")
      // Flags consumed here rather than passed through as a test-path filter. `--coverage` is only
      // recognised by the bootstrapped task; elsewhere it is left untouched and treated as a filter.
      val consumedFlags = Set("--update-checkfiles", "--from-tasty", "--failed", "--enable-coverage-phase") ++
        (if (coverageFlag) Set("--coverage") else Set.empty[String])
      val args1 = if (args.exists(consumedFlags)) args.filterNot(consumedFlags) else args
      val compilationTests = "dotty.tools.dotc.*CompilationTests"
      val test =
        if (fromTasty) "dotty.tools.dotc.FromTastyTests"
        else if (coverage) "dotty.tools.dotc.coverage.*"
        else if (coverageFlag) compilationTests
        else s"$compilationTests dotty.tools.dotc.coverage.*"
      val cmd = s" $test -- -Ddotty.tests.quick=TRUE " +
        (if (enableCoveragePhase) " --include-categories=dotty.CoverageCompilationTests" else "") +
        (if (updateCheckfile) " -Ddotty.tests.updateCheckfiles=TRUE" else "") +
        (if (rerunFailed) " -Ddotty.tests.rerunFailed=TRUE" else "") +
        (if (enableCoveragePhase) " -Ddotty.tests.instrumentCoverage=TRUE" else "") +
        (if (args1.nonEmpty) " -Ddotty.tests.filter=" + args1.mkString(" ") else "")
      (compilerProject / Test / testOnly).toTask(cmd).map(_ => ())
    }
  }

  // ==============================================================================================
  // ============================================ ROOT ============================================
  // ==============================================================================================

  // All projects, used to forward tasks like clean.
  lazy val allProjects: Seq[Project] = Seq(
    `scala3-interfaces`,
    `scala3-bootstrapped`,
    `scala3-compiler-nonbootstrapped`,
    `scala3-compiler-bootstrapped`,
    `scala3-sbt-bridge-nonbootstrapped`,
    `scala3-sbt-bridge-bootstrapped`,
    `scala-library-nonbootstrapped`,
    `scala-library-bootstrapped`,
    `scala3-library-nonbootstrapped`,
    `scala3-library-bootstrapped`,
    `scala-library-sjs`,
    `scala3-library-sjs`,
    `tasty-core-nonbootstrapped`,
    `tasty-core-bootstrapped`,
    `scala3-directives-parser-nonbootstrapped`,
    `scala3-directives-parser-bootstrapped`,
    `scala3-staging`,
    `scala3-tasty-inspector`,
    `scala3-repl`,
    `scala3-repl-nonbootstrapped`,
    `scala2-library`,
    scaladoc,
    `scaladoc-testcases`,
    `scaladoc-js-common`,
    `scaladoc-js-main`,
    `scaladoc-js-contributors`,
    `scala3-presentation-compiler`,
    `scala3-presentation-compiler-testcases`,
    sjsSandbox,
    sjsJUnitTests,
    sjsCompilerTests,
    `community-build`,
    dist,
    `dist-mac-x86_64`,
    `dist-mac-aarch64`,
    `dist-win-x86_64`,
    `dist-linux-x86_64`,
    `dist-linux-x86_64-deb`,
    `dist-linux-x86_64-rpm`,
    `dist-linux-aarch64`,
  )

  // ==============================================================================================
  // ================================= NON-BOOTSTRAPPED PROJECTS ==================================
  // ==============================================================================================

  lazy val `scala3-nonbootstrapped` = project.in(file("."))
    .aggregate(`scala3-interfaces`, `scala3-library-nonbootstrapped` , `scala-library-nonbootstrapped`,
      `tasty-core-nonbootstrapped`, `scala3-directives-parser-nonbootstrapped`, `scala3-compiler-nonbootstrapped`,
      `scala3-sbt-bridge-nonbootstrapped`, `scala3-repl-nonbootstrapped`)
    .settings(
      name          := "scala3-nonbootstrapped",
      moduleName    := "scala3-nonbootstrapped",
      version       := dottyNonBootstrappedVersion,
      // Nothing to be published by this project, it is only an aggregate
      Compile / publishArtifact := false,
      Test    / publishArtifact := false,
      // Nothing to be published by this project
      publish / skip := true,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala3-nonbootstrapped",
      // Clean all projects, not just the ones aggregated by this project
      clean / aggregate := false,
      clean := Def.uncached {
        streams.value.log.info("cleaning all projects")
        // Inspired from the Scala.js build:
        // https://github.com/scala-js/scala-js/blob/c4e7f43932551aabb573c925147e3841ac3ca4be/project/Build.scala#L1006
        clean.dependsOn(allProjects.map(_ / clean)*).value
      },
      scalac := scalacTask(
        compilerProject = `scala3-compiler-nonbootstrapped`,
        libraryProject = `scala-library-nonbootstrapped`,
        withCompilerDeps = Def.task(Seq.empty[String])
      ).evaluated,
      scala := scalaTask(
        compilerProject = `scala3-compiler-nonbootstrapped`,
        libraryProject = `scala-library-nonbootstrapped`,
        withCompilerDeps = withCompilerClasspath(`scala3-compiler-nonbootstrapped`)
      ).evaluated,
      buildQuick := Def.uncached {
        val _ = (`scala3-repl-nonbootstrapped` / Compile / compile).value
        given FileConverter = fileConverter.value
        val cp = (`scala3-repl-nonbootstrapped` / Compile / fullClasspath).value.map(f => f.toFile.getAbsolutePath).mkString(File.pathSeparator)
        IO.write(baseDirectory.value / "bin" / ".cp", cp)
        streams.value.log.info(s"Wrote classpath to bin/.cp — use bin/scalacQ, bin/scalaQ and bin/replQ")
      },
      testCompilation := testCompilationTask(
        compilerProject = `scala3-compiler-nonbootstrapped`,
        coverageFlag = false
      ).evaluated,
      bspEnabled := false,
    )

  /* Configuration of the org.scala-lang:scala3-sbt-bridge:*.**.**-nonbootstrapped project */
  lazy val `scala3-sbt-bridge-nonbootstrapped` = project.in(file("sbt-bridge"))
    .dependsOn(`scala3-compiler-nonbootstrapped`) // TODO: Would this actually evict the reference compiler in scala-tool?
    .settings(
      name          := "scala3-sbt-bridge-nonbootstrapped",
      moduleName    := "scala3-sbt-bridge",
      version       := dottyNonBootstrappedVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := referenceVersion, // nonbootstrapped artifacts are compiled with the reference compiler (already officially published)
      crossPaths    := false, // org.scala-lang:scala3-sbt-bridge doesn't have a crosspath
      autoScalaLibrary := false, // do not add a dependency to stdlib, we depend transitively on the stdlib from `scala3-compiler-nonbootstrapped`
      // Add the source directories for the sbt-bridge (non-bootstrapped)
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
      Compile / resourceDirectory := baseDirectory.value / "resources",
      // Add all the project's external dependencies
      libraryDependencies ++= Seq(
        (Dependencies.sbtZincApiInfo % Test).cross(CrossVersion.for3Use2_13),
        Dependencies.sbtJunitInterface % Test,
      ),
      // Exclude the transitive dependencies from `zinc-apiinfo` that causes issues at the moment
      excludeDependencies ++= Seq(
        "org.scala-lang" % "scala-reflect",
        "org.scala-lang" % "scala-compiler",
      ),
      // Packaging configuration of the stdlib
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := false,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      // non-bootstrapped stdlib is publishable (only locally)
      publish / skip := false,
      Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Raw,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala3-sbt-bridge-nonbootstrapped",
      fetchedScalaInstanceSettings,
      publishedCompilerBridgeBin,
      // sbt 2 errors on Test eviction; compiler-interface 2.x still uses zinc-apiinfo 1.12.1
      evictionErrorLevel := {
        if (Dependencies.sbtCompilerInterfaceVersion.startsWith("2.")) Level.Warn
        else Level.Error
      },
    )

  // ==============================================================================================
  // =================================== BOOTSTRAPPED PROJECTS ====================================
  // ==============================================================================================

  lazy val `scala3-bootstrapped` = project
    .enablePlugins(ScriptedPlugin)
    .aggregate(`scala3-interfaces`, `scala3-library-bootstrapped` , `scala-library-bootstrapped`,
      `tasty-core-bootstrapped`, `scala3-directives-parser-bootstrapped`, `scala3-compiler-bootstrapped`, `scala3-sbt-bridge-bootstrapped`,
      `scala3-staging`, `scala3-tasty-inspector`, `scala-library-sjs`, `scala3-library-sjs`,
      scaladoc, `scala3-repl`, `scala3-presentation-compiler`)
    .settings(
      name          := "scala3-bootstrapped",
      moduleName    := "scala3-bootstrapped",
      version       := dottyVersion,
      // Nothing to be published by this project, it is only an aggregate
      Compile / publishArtifact := false,
      Test    / publishArtifact := false,
      // Nothing to be published by this project
      publish / skip := true,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := (ThisBuild / baseDirectory).value / "target" / "scala3-bootstrapped",
      scalac := scalacTask(
        compilerProject = `scala3-compiler-bootstrapped`,
        libraryProject = `scala-library-bootstrapped`,
        withCompilerDeps = withCompilerClasspath(`scala3-compiler-bootstrapped`)
      ).evaluated,
      scala := scalaTask(
        compilerProject = `scala3-compiler-bootstrapped`,
        libraryProject = `scala-library-bootstrapped`,
        withCompilerDeps = withCompilerClasspath(`scala3-compiler-bootstrapped`)
      ).evaluated,
      testCompilation := testCompilationTask(
        compilerProject = `scala3-compiler-bootstrapped`,
        coverageFlag = true
      ).evaluated,
      // ================================ SBT SCRIPT TEST SETTINGS ================================
      sbtTestDirectory := (ThisBuild / baseDirectory).value / "sbt-test",

      // Run scripted test in sbt 1.x.
      // TODO: migrate sbt 2.x scripted tests.
      // On sbt 2, Zinc's stored analysis leaves compilations empty
      // (allCompilations / getAllCompilations stay 0 after a real compile),
      // so checkIterations and checkCompilations cannot read a count.
      //
      // We can't use scriptedSbt := "1.13.0", because it tries to resolve
      // scripted-sbt_3 1.13.0, which isn't available
      // (1.13.0 is published only for scripted-sbt_2.12).
      // https://github.com/sbt/sbt/blob/121bab88bb46f73c1103f811cc3dce3dfcf2c930/main/src/main/scala/sbt/ScriptedPlugin.scala#L76-L79
      // Here, we swap the sbt-launch (sbt-launcher for scripted test) to 1.x
      // and keep scripted-sbt to use 2.x.
      libraryDependencies ~= { deps =>
        deps.filterNot(d => d.organization == "org.scala-sbt" && d.name == "sbt-launch") :+
          "org.scala-sbt" % "sbt-launch" % Constants.scriptedTestSbtVersion % ScriptedLaunchConf
      },
      // The batch mode accidentally became the default with no way to disable
      // it in sbt 1.4 (https://github.com/sbt/sbt/issues/5913#issuecomment-716003195).
      // We enable it explicitly here to make it clear that we're using it.
      scriptedBatchExecution := true,
      scriptedLaunchOpts ++= Seq(
        s"-Dplugin.scalaVersion=${dottyVersion}",
        s"-Dplugin.scala2Version=${Versions.scala2Version}",
        s"-Dplugin.scalaJSVersion=${scalaJSVersion}",
      ) ++ UserAgent.javaOptions ++ MavenCentralFallback.sbtOptions((ThisBuild / baseDirectory).value),
      scriptedBufferLog := true,
      scripted := scripted.dependsOn(
        (`scala3-sbt-bridge-bootstrapped` / publishLocalBin),
        (`scala3-interfaces` / publishLocalBin),
        (`scala3-compiler-bootstrapped` / publishLocalBin),
        (`scala3-library-bootstrapped` / publishLocalBin),
        (`scala-library-bootstrapped` / publishLocalBin),
        (`scala-library-sjs` / publishLocalBin),
        (`scala3-library-sjs` / publishLocalBin),
        (`tasty-core-bootstrapped` / publishLocalBin),
        (`scala3-directives-parser-bootstrapped` / publishLocalBin),
        (`scala3-staging` / publishLocalBin),
        (`scala3-tasty-inspector` / publishLocalBin),
        (scaladoc / publishLocalBin),
        (`scala3-repl` / publishLocalBin),
        publishLocalBin,
      ).evaluated,
      bspEnabled := false,
    )

  /* Configuration of the org.scala-lang:scala3-sbt-bridge:*.**.**-bootstrapped project */
  lazy val `scala3-sbt-bridge-bootstrapped` = project.in(file("sbt-bridge"))
    .dependsOn(`scala3-compiler-bootstrapped`, `scala3-repl`) // TODO: Would this actually evict the reference compiler in scala-tool?
    .settings(publishSettings)
    .settings(
      name          := "scala3-sbt-bridge-bootstrapped",
      moduleName    := "scala3-sbt-bridge",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := false, // org.scala-lang:scala3-sbt-bridge doesn't have a crosspath
      autoScalaLibrary := false, // do not add a dependency to stdlib, we depend transitively on the stdlib from `scala3-compiler-nonbootstrapped`
      // Add the source directories for the sbt-bridge (boostrapped)
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
      Compile / unmanagedSourceDirectories += baseDirectory.value / "src-bootstrapped",
      Compile / resourceDirectory := baseDirectory.value / "resources",
      // Add all the project's external dependencies
      libraryDependencies ++= Seq(
        (Dependencies.sbtZincApiInfo % Test).cross(CrossVersion.for3Use2_13),
        Dependencies.sbtJunitInterface % Test,
        ),
      // Packaging configuration of `scala3-sbt-bridge`
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := true,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      // non-bootstrapped stdlib is publishable (only locally)
      publish / skip := false,
      Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Raw,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala3-sbt-bridge-bootstrapped",
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      bspEnabled := false,
      // sbt 2 errors on Test eviction; compiler-interface 2.x still uses zinc-apiinfo 1.12.1
      evictionErrorLevel := {
        if (Dependencies.sbtCompilerInterfaceVersion.startsWith("2.")) Level.Warn
        else Level.Error
      },
    )

  /* Configuration of the org.scala-lang:scala3-staging:*.**.**-bootstrapped project */
  lazy val `scala3-staging` = project.in(file("staging"))
    // We want the compiler to be present in the compiler classpath when compiling this project but not
    // when compiling a project that depends on scala3-staging (see sbt-test/sbt-dotty/quoted-example-project),
    // but we always need it to be present on the JVM classpath at runtime.
    .dependsOn(`scala3-compiler-bootstrapped` % "provided; compile->runtime; test->test")
    .dependsOn(`scala3-repl` % "provided; compile->runtime; test->test")
    .settings(publishSettings)
    .settings(
      name          := "scala3-staging",
      moduleName    := "scala3-staging",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := true, // org.scala-lang:scala3-staging has a crosspath
      autoScalaLibrary := false, // do not add a dependency to stdlib, we depend transitively on the stdlib from `scala3-compiler-bootstrapped`
      // Add the source directories for the sbt-bridge (boostrapped)
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
      Test    / unmanagedResourceDirectories := Seq(baseDirectory.value / "test-resources"),
      // Packaging configuration of `scala3-staging`
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := true,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      publish / skip := false,
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Raw,
      // scriptsDir needs staging/test-resources on a directory classpath.
      Test / exportJars := false,
      Test / javaOptions ++= Def.uncached {
        given FileConverter = fileConverter.value
        val externalDeps = (ThisProject / Runtime / externalDependencyClasspath).value
        Seq(
          s"-Ddotty.tests.classes.compilerInterface=${findArtifactPath(externalDeps, "compiler-interface")}",
          s"-Ddotty.tests.classes.dottyCompiler=${(`scala3-compiler-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.dottyInterfaces=${(`scala3-interfaces` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.dottyStaging=${(ThisProject / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.asm=${findArtifactPath(externalDeps, "asm")}",
          s"-Ddotty.tests.classes.scalaLibrary=${(`scala-library-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.tastyCore=${(`tasty-core-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
        )
      },
      bspEnabled := false,
    )

  lazy val `scala3-tasty-inspector` = project.in(file("tasty-inspector"))
    // We want the compiler to be present in the compiler classpath when compiling this project but not
    // when compiling a project that depends on scala3-tasty-inspector (see sbt-test/sbt-dotty/tasty-inspector-example-project),
    // but we always need it to be present on the JVM classpath at runtime.
    .dependsOn(`scala3-compiler-bootstrapped` % "provided; compile->runtime; test->test")
    .settings(publishSettings)
    .settings(
      name          := "scala3-tasty-inspector",
      moduleName    := "scala3-tasty-inspector",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := true, // org.scala-lang:scala3-tasty-inspector has a crosspath
      autoScalaLibrary := false, // do not add a dependency to stdlib, we depend transitively on the stdlib from `scala3-compiler-bootstrapped`
      // Add the source directories for the sbt-bridge (boostrapped)
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
      // Make sure that the produced artifacts have the minimum JVM version in the bytecode
      // Packaging configuration of `scala3-staging`
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := true,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      publish / skip := false,
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      bspEnabled := false,
    )

  /* Settings shared between the `scala3-repl` and `scala3-repl-nonbootstrapped` projects */
  lazy val replSettings = Def.settings(
    moduleName    := "scala3-repl",
    versionScheme := Some("semver-spec"),
    crossPaths    := true,
    // sbt shouldn't add the stdlib automatically, we depend on it transitively via the compiler project
    autoScalaLibrary := false,
    // Add the source directories of the REPL
    Compile / unmanagedSourceDirectories   := Seq(baseDirectory.value / "src"),
    Compile / unmanagedResourceDirectories := Seq(baseDirectory.value / "resources"),
    Test    / unmanagedSourceDirectories   := Seq(baseDirectory.value / "test"),
    Test    / unmanagedResourceDirectories := Seq(baseDirectory.value / "test-resources"),
    // The REPL only resolves from Maven Central by default, its tests fall back to a mirror of it.
    // `coursier.repositories` is of no use to it, and makes coursier read its user agent before the REPL sets its own.
    Test / javaOptions --= MavenCentralFallback.javaOptions,
    Test / javaOptions += s"-Ddotty.tests.repl.fallbackRepositories=${MavenCentralFallback.googleMirror}",
    // All the dependencies needed by the REPL
    libraryDependencies ++= Seq(
      Dependencies.jlineReader,
      Dependencies.jlineTerminal,
      Dependencies.jlineTerminalJni,
      Dependencies.sbtJunitInterface % Test,
      Dependencies.coursierInterface, // used by the REPL for dependency resolution
    ),
    run / fork := true,
    Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Raw,
    Compile / run := Def.uncached {
      //val classpath = s"-classpath ${(`scala-library-bootstrapped` / Compile / packageBin).value}"
      // TODO: We should use the val above instead of `-usejavacp` below. SBT crashes we we have a val and we call toTask
      // with it as a parameter. THIS IS NOT A LEGIT USE CASE OF THE `-usejavacp` FLAG.
      (Compile / run).toTask(" -usejavacp").value
    },
  )

  lazy val `scala3-repl` = project.in(file("repl"))
    .dependsOn(`scala3-compiler-bootstrapped` % "compile->compile;test->test", `scala3-directives-parser-bootstrapped`)
    .settings(publishSettings)
    .settings(replSettings)
    .settings(
      name          := "scala3-repl",
      version       := dottyVersion,
      scalaVersion  := dottyNonBootstrappedVersion,
      // Packaging configuration of `scala3-repl`
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := true,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      publish / skip := false,
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      // Needed for the JSR223 tests which are "run" tests
      Test / javaOptions += Def.uncached {
        given FileConverter = fileConverter.value
        s"-Ddotty.tests.classes.scalaLibrary=${(`scala-library-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}"
      },
      Test / javaOptions += s"-Ddotty.tests.scalaCliVersion=${Dependencies.scalaCliLauncherVersion}",
      excludeDependencies += "org.scala-lang" %% "scala3-library",
      excludeDependencies += "org.scala-lang" % "scala-library",
      bspEnabled := enableBspAllProjects,
    )

  lazy val `scala3-repl-nonbootstrapped` = project.in(file("repl"))
    .dependsOn(`scala3-compiler-nonbootstrapped` % "compile->compile;test->test", `scala3-directives-parser-nonbootstrapped`)
    .settings(replSettings)
    .settings(
      name          := "scala3-repl-nonbootstrapped",
      version       := dottyNonBootstrappedVersion,
      scalaVersion  := referenceVersion,
      Compile / mainClass := Some("dotty.tools.repl.Main"),
      publish / skip := true,
      target := target.value / "scala3-repl-nonbootstrapped",
      fetchedScalaInstanceSettings,
      Test / javaOptions += Def.uncached {
        given FileConverter = fileConverter.value
        s"-Ddotty.tests.classes.scalaLibrary=${(`scala-library-nonbootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}"
      },
      bspEnabled := true,
    )

  // ==============================================================================================
  // =================================== SCALA STANDARD LIBRARY ===================================
  // ==============================================================================================

  /* Scala 2 standard library used to patch Scala 3 artifacts */
  lazy val `scala2-library` = project.in(file("library"))
    .settings(
      name          := "scala2-library",
      moduleName    := "scala2-library",
      scalaVersion  := Versions.scala2Version,
      version       := scalaVersion.value,
      // Remove Scala 3 specific settings (and the unused params one, which is an issue that should be fixed in the 2.x stdlib)
      scalacOptions --= Seq(
        "--java-output-version:17",
        "-Yexplicit-nulls",
        "-Wsafe-init",
        "-Wunused:params"
      ),
      scalacOptions ++= Seq(
        "-release:17",
        s"-sourcepath:${(Compile / sourceDirectory).value}",
        "-opt:local", // Important: local optimization are fine, inlining is prohibited!
      ),
      target := target.value / "scala2-library",
      Compile / sourceDirectory := (Compile / Keys.target).value / "sources" / scalaVersion.value,
      Compile / sources := (Compile / sources).dependsOn(
        ScalaLibraryPlugin.fetchScala2LibrarySources(Compile / sourceDirectory)
      ).value,
      autoScalaLibrary := false, // do not add a dependency to stdlib
      publishArtifact := false,
      crossPaths := false,
    )

  /* Configuration of the org.scala-lang:scala-library:*.**.**-nonbootstrapped project */
  lazy val `scala-library-nonbootstrapped` = project.in(file("library"))
    .enablePlugins(ScalaLibraryPlugin)
    .settings(scalaLibrarySettings)
    .settings(
      name          := "scala-library-nonbootstrapped",
      moduleName    := "scala-library",
      version       := dottyNonBootstrappedVersion,
      // We mark the current library as "always" instead of "semver-spec" so that buildtools can
      // assume binary compatibility between 2.13.x and 3.x.y. If not set, build tools will, at least sbt,
      // will error by claiming that scala-library:2.13.x and 3.x.y are potentially binary incompatible.
      // Situation where we have 2.13.x and 3.x.y in the same dependency tree happens
      // because we allow cross-compilation.
      versionScheme := Some("always"),
      scalaVersion  := referenceVersion, // nonbootstrapped artifacts are compiled with the reference compiler (already officially published)
      crossPaths    := false, // org.scala-lang:scala-library doesn't have a crosspath
      autoScalaLibrary := false, // do not add a dependency to stdlib
      // Add the source directories for the stdlib (non-boostrapped)
      Compile / unmanagedSourceDirectories   := Seq(baseDirectory.value / "src"),
      Compile / unmanagedSourceDirectories   += baseDirectory.value / "src-non-bootstrapped",
      Compile / unmanagedResourceDirectories := Seq(baseDirectory.value / "resources"),
      Compile / compile / scalacOptions ++= Seq(
        "-opt",
        // Needed so that the library sources are visible when `dotty.tools.dotc.core.Definitions#init` is called
        "-sourcepath", (Compile / sourceDirectories).value.map(_.getCanonicalPath).distinct.mkString(File.pathSeparator),
      ),
      // Packaging configuration of the stdlib
      Compile / publishArtifact := true,
      Compile / packageDoc / publishArtifact := false,
      Test    / publishArtifact := false,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala-library-nonbootstrapped",
      // Add configuration for MiMa
      commonMiMaSettings,
      mimaForwardIssueFilters := MiMaFilters.ScalaLibrary.ForwardsBreakingChanges,
      mimaBackwardIssueFilters := MiMaFilters.ScalaLibrary.BackwardsBreakingChanges,
      mimaBinaryApi ++= MiMaFilters.ScalaLibrary.BinaryApiTracking,
      customMimaReportBinaryIssues("MiMaFilters.ScalaLibrary"),
      scala2LibraryClasspath := Def.uncached {
        given FileConverter = fileConverter.value
        Vector((`scala2-library` / Compile / packageBin).value.toFile)
      },
      // Generate library.properties, used by scala.util.Properties
      Compile / resourceGenerators += generateLibraryProperties.taskValue,
      Compile / mainClass := None,

      Test / unmanagedSourceDirectories   := Seq(baseDirectory.value / "test"),
      Test / unmanagedSourceDirectories   += baseDirectory.value / "test-nonbootstrapped",
      Test / unmanagedResourceDirectories := Seq(baseDirectory.value / "test-resources"),
      libraryDependencies ++= Seq(
        Dependencies.sbtJunitInterface % Test,
        Dependencies.scalaCheck % Test
      ),
      // We do not want to list any dependency for the stdlib
      pomPostProcess := { (node: XmlNode) =>
        new RuleTransformer(new RewriteRule {
          override def transform(node: XmlNode): XmlNodeSeq = node match {
            case e: Elem if e.label == "dependencies" => XmlNodeSeq.Empty
            case _ => node
          }
        }).transform(node).head
      },
    )

  /* Configuration of the org.scala-lang:scala3-library_3:*.**.**-nonbootstrapped project */
  lazy val `scala3-library-nonbootstrapped` = project.in(file("library"))
    .dependsOn(`scala-library-nonbootstrapped`)
    .settings(scala3LibrarySettings)
    .settings(
      name          := "scala3-library-nonbootstrapped",
      moduleName    := "scala3-library",
      version       := dottyNonBootstrappedVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := referenceVersion, // nonbootstrapped artifacts are compiled with the reference compiler (already officially published)
      crossPaths    := true, // org.scala-lang:scala3-library has a crosspath
      // Do not depend on the `org.scala-lang:scala3-library` automatically, we manually depend on `scala-library-nonbootstrapped`
      autoScalaLibrary := false,
      // Drop all the scala tools in this project, so we can never generate any bytecode, or documentation
      managedScalaInstance := false,
      fetchedScalaInstanceSettings,
      publishedCompilerBridgeBin,
      // This Project only has a dependency to `org.scala-lang:scala-library:*.**.**-nonbootstrapped`
      emptyPublishedJarSettings,  // Validate JAR is empty (only META-INF)
      // Packaging configuration of the stdlib
      Compile / publishArtifact := true,
      Compile / packageDoc / publishArtifact := false,
      Test    / publishArtifact := false,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala3-library-nonbootstrapped",
      Compile / mainClass := None,
    )

  /* Configuration of the org.scala-lang:scala-library:*.**.**-bootstrapped project */
  lazy val `scala-library-bootstrapped` = project.in(file("library"))
    .enablePlugins(ScalaLibraryPlugin)
    .settings(publishSettings)
    .settings(scalaLibrarySettings)
    .settings(
      name          := "scala-library-bootstrapped",
      moduleName    := "scala-library",
      version       := dottyVersion,
      // We mark the current library as "always" instead of "semver-spec" so that buildtools can
      // assume binary compatibility between 2.13.x and 3.x.y. If not set, build tools will, at least sbt,
      // will error by claiming that scala-library:2.13.x and 3.x.y are potentially binary incompatible.
      // Situation where we have 2.13.x and 3.x.y in the same dependency tree happens
      // because we allow cross-compilation.
      versionScheme := Some("always"),
      // sbt defaults to scala 2.12.x and metals will report issues as it doesn't consider the project a scala 3 project
      // (not the actual version we use to compile the project)
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := false, // org.scala-lang:scala-library doesn't have a crosspath
      autoScalaLibrary     := false, // DO NOT DEPEND ON THE STDLIB, IT IS THE STDLIB
      // Add the source directories for the stdlib (non-boostrapped)
      Compile / unmanagedSourceDirectories   := Seq(baseDirectory.value / "src"),
      Compile / unmanagedSourceDirectories   += baseDirectory.value / "src-bootstrapped",
      Compile / unmanagedResourceDirectories := Seq(baseDirectory.value / "resources"),
      Compile / compile / scalacOptions ++= Seq(
        "-opt", "-opt-inline:**,!java.**",
        // Needed so that the library sources are visible when `dotty.tools.dotc.core.Definitions#init` is called
        "-sourcepath", (Compile / sourceDirectories).value.map(_.getCanonicalPath).distinct.mkString(File.pathSeparator),
      ),
      // Packaging configuration of the stdlib
      Compile / publishArtifact := true,
      Test    / publishArtifact := false,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala-library-bootstrapped",
      // Configure the nonbootstrapped compiler
      bootstrappedScalaInstanceSettings,
      // Add configuration for MiMa
      commonMiMaSettings,
      mimaForwardIssueFilters := MiMaFilters.ScalaLibrary.ForwardsBreakingChanges,
      mimaBackwardIssueFilters := MiMaFilters.ScalaLibrary.BackwardsBreakingChanges,
      mimaBinaryApi ++= MiMaFilters.ScalaLibrary.BinaryApiTracking,
      customMimaReportBinaryIssues("MiMaFilters.ScalaLibrary"),
      scala2LibraryClasspath := Def.uncached {
        given FileConverter = fileConverter.value
        Vector((`scala2-library` / Compile / packageBin).value.toFile)
      },
      // Generate Scala 3 runtime properties overlay
      Compile / resourceGenerators += generateLibraryProperties.taskValue,
      bspEnabled := enableBspAllProjects,
      Compile / mainClass := None,
      Test / unmanagedSourceDirectories   := Seq(baseDirectory.value / "test"),
      Test / unmanagedSourceDirectories   += baseDirectory.value / "test-bootstrapped",
      Test / unmanagedResourceDirectories := Seq(baseDirectory.value / "test-resources"),
      libraryDependencies ++= Seq(
        Dependencies.sbtJunitInterface % Test,
        Dependencies.scalaCheck % Test
      ),
      // We do not want to list any dependency for the stdlib
      pomPostProcess := { (node: XmlNode) =>
        new RuleTransformer(new RewriteRule {
          override def transform(node: XmlNode): XmlNodeSeq = node match {
            case e: Elem if e.label == "dependencies" => XmlNodeSeq.Empty
            case _ => node
          }
        }).transform(node).head
      },
    )

  /* Configuration of the org.scala-lang:scala3-library_3:*.**.**-bootstrapped project */
  lazy val `scala3-library-bootstrapped` = project.in(file("library"))
    .dependsOn(`scala-library-bootstrapped`)
    .settings(publishSettings)
    .settings(scala3LibrarySettings)
    .settings(
      name          := "scala3-library-bootstrapped",
      moduleName    := "scala3-library",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      // sbt defaults to scala 2.12.x and metals will report issues as it doesn't consider the project a scala 3 project
      // (not the actual version we use to compile the project)
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := true, // org.scala-lang:scala3-library has a crosspath
      // Do not depend on the `org.scala-lang:scala3-library` automatically, we manually depend on `scala-library-bootstrapped`
      autoScalaLibrary := false,
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      // This Project only has a dependency to `org.scala-lang:scala-library:*.**.**-bootstrapped`
      emptyPublishedJarSettings,  // Validate JAR is empty (only META-INF)
      // Packaging configuration of the stdlib
      Compile / publishArtifact := true,
      Test    / publishArtifact := false,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala3-library-bootstrapped",
      bspEnabled := enableBspAllProjects,
      Compile / mainClass := None,
    )

  /* Configuration of the org.scala-js:scalajs-scalalib_2.13:*.**.**-bootstrapped project */
  lazy val `scala-library-sjs` = project.in(file("library-js"))
    // We add a dependency to the JVM library to have the classfile available
    // (as they are not part of this artifact)
    .dependsOn(`scala3-library-bootstrapped`)
    .enablePlugins(ScalaLibraryPlugin, DottyJSPlugin)
    .settings(publishSettings)
    .settings(
      name          := "scala-library-sjs",
      organization  := "org.scala-js",
      // This is very tricky here since this is a Scala 3 project, but to be able to smoothly
      // migrate the ecosystem, we need to be able to evict the Scala 2 library from the classpath.
      // The problem is that the Scala 2 library for Scala.js has a _2.13 in the module's name, so we need
      // to release Scala 3 for Scala.js with the same _2.13 instead of the _3.
      // Yes, I know, this is weird and feels wrong.
      moduleName    := "scalajs-scalalib_2.13",
      version       := dottyVersion,
      // We mark the current library as "always" instead of "semver-spec" so that buildtools can
      // assume binary compatibility between 2.13.x and 3.x.y. If not set, build tools will, at least sbt,
      // will error by claiming that scalajs-scalalib_2.13:2.13.x and 3.x.y are potentially binary incompatible.
      // Situation where we have 2.13.x and 3.x.y in the same dependency tree happens
      // because we allow cross-compilation.
      versionScheme := Some("always"),
      crossPaths    := false,
      crossVersion  := CrossVersion.disabled,
      // sbt defaults to scala 2.12.x and metals will report issues as it doesn't consider the project a scala 3 project
      // (not the actual version we use to compile the project)
      scalaVersion  := dottyNonBootstrappedVersion,
      // Add the source directories for the stdlib (non-bootstrapped)
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
      Compile / unmanagedSourceDirectories ++=
        (`scala-library-bootstrapped` / Compile / unmanagedSourceDirectories).value,
      // Configure the source maps to point to GitHub for releases
      Compile / compile / scalacOptions ++= {
        if (isRelease) {
          val baseURI = (LocalRootProject / baseDirectory).value.toURI
          val dottyVersion = version.value
          Seq(s"-scalajs-mapSourceURI:$baseURI->$dottyGithubRawUserContentUrl/$dottyVersion/")
        } else {
          Nil
        }
      },
      Compile / compile / scalacOptions += "-Wconf:any:s",
      // Packaging configuration of the stdlib
      Compile / publishArtifact := true,
      Test    / publishArtifact := false,
      // Take into account the source files from the `library` folder
      // but give the priority to the files in `library-js` that override files in `library`
      Compile / sources := {
        val files = (Compile / sources).value
        val overwrittenSources =
          (files ++ Seq(
              baseDirectory.value / "src" / "scala" / "runtime" / "BoxesRunTime.java",
              baseDirectory.value / "src" / "scala" / "math" / "ScalaNumber.java",
          ))
          .flatMap(_.relativeTo(baseDirectory.value / "src")).toSet

        files.filterNot(file =>
          file.relativeTo((`scala-library-bootstrapped` / baseDirectory).value / "src")
            .exists(overwrittenSources.contains))

      },
      // Drop all the tasty files and the classfiles when packaging bu the scalajs exclusive classes
      // More info here: https://github.com/scala-js/scala-js/issues/5217
      Compile / packageBin / mappings := {
        (Compile / packageBin / mappings).value.filter(file =>
          file._2.endsWith(".sjsir")
          || file._2.endsWith("UnitOps.tasty")         || file._2.endsWith("UnitOps.class") || file._2.endsWith("UnitOps$.class")
          || file._2.endsWith("AnonFunctionXXL.tasty") || file._2.endsWith("AnonFunctionXXL.class"))
      },
      libraryDependencies += (Dependencies.scalaJsLibrary % Provided).cross(CrossVersion.for3Use2_13).platform(Platform.jvm),
      libraryDependencies += (Dependencies.scalaJsJavalib),
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala-library",
      autoScalaLibrary := false,
      // Configure the nonbootstrapped compiler
      bootstrappedScalaInstanceSettings,
      // Disable documentation generation for this project, it results in errors when compiling code snippets
      // It was also empty before, see https://repo1.maven.org/maven2/org/scala-js/scalajs-scalalib_2.13/2.13.18+1.20.2/ javadoc artifacts
      Compile / doc / sources := Seq.empty,
      // See https://stackoverflow.com/a/51416386
      pomPostProcess := { (node: XmlNode) =>
        new RuleTransformer(new RewriteRule {
          override def transform(node: XmlNode): XmlNodeSeq = node match {
            case e: Elem if e.label == "dependency" && e.child.exists(child => child.label == "artifactId" && child.text == "scalajs-library_2.13") =>
              XmlNodeSeq.Empty
            case _ => node
        }
      }).transform(node).head
      },
      // Add configuration for MiMa
      commonMiMaSettings,
      mimaForwardIssueFilters := MiMaFilters.ScalaLibrarySJS.ForwardsBreakingChanges,
      mimaBackwardIssueFilters := MiMaFilters.ScalaLibrarySJS.BackwardsBreakingChanges,
      customMimaReportBinaryIssues("MiMaFilters.ScalaLibrarySJS"),
      scala2LibraryClasspath := Def.uncached(ScalaLibraryPlugin.fetchScalaJsScalaLibrary.value),
      bspEnabled := false,
      Compile / mainClass := None,
    )

  /* Configuration of the org.scala-lang:scala3-library_sjs1_3:*.**.**-bootstrapped project */
  lazy val `scala3-library-sjs` = project.in(file("library-js"))
    .dependsOn(`scala-library-sjs`)
    .settings(publishSettings)
    .settings(scala3LibrarySettings)
    .settings(
      name          := "scala3-library-sjs",
      moduleName    := "scala3-library_sjs1",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      // sbt defaults to scala 2.12.x and metals will report issues as it doesn't consider the project a scala 3 project
      // (not the actual version we use to compile the project)
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := true, // org.scala-lang:scala3-library_sjs1 has a crosspath
      // Do not depend on the `org.scala-lang:scala3-library` automatically, we manually depend on `scala-library-bootstrapped`
      autoScalaLibrary := false,
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      // This Project only has a dependency to `org.scala-js:scalajs-scalalib:*.**.**-bootstrapped`
      emptyPublishedJarSettings,  // Validate JAR is empty (only META-INF)
      // Packaging configuration of the stdlib
      Compile / publishArtifact := true,
      Test    / publishArtifact := false,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala3-library",
      bspEnabled := false,
      Compile / mainClass := None,
    )

  // ==============================================================================================
  // ===================================== TASTY CORE LIBRARY =====================================
  // ==============================================================================================

  /* Configuration of the org.scala-lang:tasty-core_3:*.**.**-nonbootstrapped project */
  lazy val `tasty-core-nonbootstrapped` = project.in(file("tasty"))
    .dependsOn(`scala3-library-nonbootstrapped`)
    .settings(commonMiMaSettings)
    .settings(
      name          := "tasty-core-nonbootstrapped",
      moduleName    := "tasty-core",
      version       := dottyNonBootstrappedVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := referenceVersion, // nonbootstrapped artifacts are compiled with the reference compiler (already officially published)
      crossPaths    := true, // org.scala-lang:tasty-core has a crosspath
      // sbt shouldn't add stdlib automatically, we depend on `scala3-library-nonbootstrapped`
      autoScalaLibrary := false,
      // Add the source directories for the stdlib (non-boostrapped)
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
      Compile / unmanagedSourceDirectories += baseDirectory.value / "src-non-bootstrapped",
      // Add all the project's external dependencies
      libraryDependencies ++= Seq(
        Dependencies.sbtJunitInterface % Test,
      ),
      // Packaging configuration of the stdlib
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := false,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      // Do not allow to publish this project for now
      publish / skip := false,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "tasty-core-nonbootstrapped",
      fetchedScalaInstanceSettings,
      // Add configuration of the test
      Test / envVars ++= Def.uncached(Map(
        "EXPECTED_TASTY_VERSION" -> expectedTastyVersion,
      )),
      mimaForwardIssueFilters := MiMaFilters.TastyCore.ForwardsBreakingChanges,
      mimaBackwardIssueFilters := MiMaFilters.TastyCore.BackwardsBreakingChanges,
      customMimaReportBinaryIssues("MiMaFilters.TastyCore"),
    )

  /* Configuration of the org.scala-lang:tasty-core_3:*.**.**-bootstrapped project */
  lazy val `tasty-core-bootstrapped` = project.in(file("tasty"))
    .dependsOn(`scala3-library-bootstrapped`)
    .settings(publishSettings)
    .settings(commonMiMaSettings)
    .settings(
      name          := "tasty-core-bootstrapped",
      moduleName    := "tasty-core",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := true, // org.scala-lang:tasty-core has a crosspath
      // sbt shouldn't add stdlib automatically, we depend on `scala3-library-nonbootstrapped`
      autoScalaLibrary := false,
      // Add the source directories for the stdlib (non-boostrapped)
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
      Compile / unmanagedSourceDirectories += baseDirectory.value / "src-bootstrapped",
      // Add all the project's external dependencies
      libraryDependencies ++= Seq(
        Dependencies.sbtJunitInterface % Test,
      ),
      // Packaging configuration of the stdlib
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := true,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      // Do not allow to publish this project for now
      publish / skip := false,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "tasty-core-bootstrapped",
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      // Add configuration of the test
      Test / envVars ++= Def.uncached(Map(
        "EXPECTED_TASTY_VERSION" -> expectedTastyVersion,
      )),
      mimaForwardIssueFilters := MiMaFilters.TastyCore.ForwardsBreakingChanges,
      mimaBackwardIssueFilters := MiMaFilters.TastyCore.BackwardsBreakingChanges,
      customMimaReportBinaryIssues("MiMaFilters.TastyCore"),
      bspEnabled := false,
    )

  /* Configuration of the org.scala-lang:scala3-directives-parser_3:*.**.**-nonbootstrapped project */
  lazy val `scala3-directives-parser-nonbootstrapped` = project.in(file("directives-parser"))
    .dependsOn(`scala3-library-nonbootstrapped`)
    .settings(
      name          := "scala3-directives-parser",
      moduleName    := "scala3-directives-parser",
      version       := dottyNonBootstrappedVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := referenceVersion,
      crossPaths    := true,
      autoScalaLibrary := false,
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src" / "main" / "scala"),
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "src" / "test" / "scala"),
      libraryDependencies ++= Seq(
        Dependencies.sbtJunitInterface % Test,
      ),
      publish / skip := true,
      target := target.value / "scala3-directives-parser-nonbootstrapped",
      Compile / compile / scalacOptions += "-Wunused:all",
      fetchedScalaInstanceSettings,
      bspEnabled := true,
    )

  /* Configuration of the org.scala-lang:scala3-directives-parser_3:*.**.**-bootstrapped project */
  lazy val `scala3-directives-parser-bootstrapped` = project.in(file("directives-parser"))
    .dependsOn(`scala3-library-bootstrapped`)
    .settings(publishSettings)
    .settings(
      name          := "scala3-directives-parser",
      moduleName    := "scala3-directives-parser",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := true,
      autoScalaLibrary := false,
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src" / "main" / "scala"),
      Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "src" / "test" / "scala"),
      libraryDependencies ++= Seq(
        Dependencies.sbtJunitInterface % Test,
      ),
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := true,
      Compile / packageSrc / publishArtifact := true,
      Test    / publishArtifact := false,
      publish / skip := false,
      target := target.value / "scala3-directives-parser",
      Compile / compile / scalacOptions += "-Wunused:all",
      bootstrappedScalaInstanceSettings,
      bspEnabled := enableBspAllProjects,
    )

  // ==============================================================================================
  // ======================================= SCALA COMPILER =======================================
  // ==============================================================================================

  /* Configuration of the org.scala-lang:scala3-compiler_3:*.**.**-nonbootstrapped project */
  lazy val `scala3-compiler-nonbootstrapped` = project.in(file("compiler"))
    .dependsOn(`scala3-interfaces`, `tasty-core-nonbootstrapped`, `scala3-library-nonbootstrapped`, `scala3-directives-parser-nonbootstrapped` % Test)
    .settings(
      name          := "scala3-compiler-nonbootstrapped",
      moduleName    := "scala3-compiler",
      version       := dottyNonBootstrappedVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := referenceVersion, // nonbootstrapped artifacts are compiled with the reference compiler (already officially published)
      crossPaths    := true, // org.scala-lang:scala3-compiler has a crosspath
      // sbt shouldn't add stdlib automatically, we depend on `scala3-library-nonbootstrapped`
      autoScalaLibrary := false,
      // Add the source directories for the compiler (non-boostrapped)
      Compile / unmanagedSourceDirectories   := Seq(baseDirectory.value / "src"),
      Compile / unmanagedSourceDirectories   += baseDirectory.value / "src-non-bootstrapped",
      Compile / unmanagedResourceDirectories += baseDirectory.value / "resources",
      // Add the test directories for the compiler (non-bootstrapped)
      Test / unmanagedSourceDirectories   := Seq(baseDirectory.value / "test"),
      Test / unmanagedResourceDirectories += baseDirectory.value / "test-resources",
      // All the dependencies needed by the compiler
      libraryDependencies ++= Seq(
        Dependencies.sbtJunitInterface % Test,
        Dependencies.asmUtil,
        Dependencies.asmCommons,
        Dependencies.sbtCompilerInterface,
        (Dependencies.coursier % Test).cross(CrossVersion.for3Use2_13),
        Dependencies.scalaReflect % Test,
      ),
      // Specify the default entry point of the compiler
      Compile / mainClass := Some("dotty.tools.dotc.Main"),
      // Add entry's to the MANIFEST
      packageOptions += ManifestAttributes(("Git-Hash", VersionUtil.gitHash)), // Used by the REPL
      // Packaging configuration of the stdlib
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := false,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      // Do not allow to publish this project for now
      publish / skip := false,
      Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Raw,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala3-compiler-nonbootstrapped",
      // Generate compiler.properties, used by sbt
      Compile / resourceGenerators += generateCompilerProperties.taskValue,
      // sbt adds all the projects to scala-tool config which breaks building the scalaInstance
      // as a workaround, I build it manually by only adding the compiler
      managedScalaInstance := false,
      fetchedScalaInstanceSettings,
      publishedCompilerBridgeBin,
      /* Add the sources of scalajs-ir.
       * To guarantee that dotty can bootstrap without depending on a version
       * of scalajs-ir built with a different Scala compiler, we add its
       * sources instead of depending on the binaries.
       */
      ivyConfigurations += SourceDeps.hide,
      transitiveClassifiers := Seq("sources"),
      libraryDependencies += Dependencies.scalaJsIr % "sourcedeps",
      // Silence `using` clause warnings in the scalajs-ir sources
      Compile / compile / scalacOptions +=
        "-Wconf:src=scalajs-ir-src/.*&msg=Implicit parameters should be provided with a `using` clause:s",
      // Silence `= _` warnings in the scalajs-ir sources
      Compile / compile / scalacOptions +=
        "-Wconf:src=scalajs-ir-src/.*&msg=uninitialized` instead:s",
      // Silence AnyRefMap deprecation warnings in the scalajs-ir sources
      Compile / compile / scalacOptions +=
        "-Wconf:src=scalajs-ir-src/.*&msg=object AnyRefMap in package scala\\.collection\\.mutable is deprecated:s",
      Compile / compile / scalacOptions +=
        "-Wunreasonable-catch",
      Compile / sourceGenerators += Def.task {
        val s = streams.value
        val cacheDir = s.cacheDirectory
        val trgDir = (Compile / sourceManaged).value / "scalajs-ir-src"

        val report = updateClassifiers.value
        val scalaJSIRSourcesJar = report.select(
            configuration = configurationFilter("sourcedeps"),
            module = (_: ModuleID).name.startsWith("scalajs-ir_"),
            artifact = artifactFilter(`type` = "src")).headOption.getOrElse {
          sys.error(s"Could not fetch scalajs-ir sources")
        }

        FileFunction.cached(cacheDir / s"fetchScalaJSIRSource",
            FilesInfo.lastModified, FilesInfo.exists) { dependencies =>
          s.log.info(s"Unpacking scalajs-ir sources to $trgDir...")
          if (trgDir.exists)
            IO.delete(trgDir)
          IO.createDirectory(trgDir)
          IO.unzip(scalaJSIRSourcesJar, trgDir)

          val sjsSources = (trgDir ** "*.scala").get().toSet
          sjsSources.foreach(f => {
            val lines = IO.readLines(f)
            val linesWithPackage = Shading.replacePackage(lines, "org.scalajs.ir", "dotty.tools.sjs.ir")
            IO.writeLines(f, linesWithPackage)
          })
          sjsSources
        } (Set(scalaJSIRSourcesJar)).toSeq
      }.taskValue,
      // Configuration of the test suite
      Compile / run / forkOptions := Def.uncached((Compile / run / forkOptions).value
        .withWorkingDirectory((ThisBuild / baseDirectory).value)),
      Test / forkOptions := Def.uncached((Test / forkOptions).value
        .withWorkingDirectory((ThisBuild / baseDirectory).value)),
      Test / test := (Test / testOnly).toTask(" -- --exclude-categories=dotty.VulpixMetaTests").value,
      Test / testOptions += Tests.Argument(
        TestFrameworks.JUnit,
        "--run-listener=dotty.tools.ContextEscapeDetector", "--exclude-categories=dotty.BootstrappedOnlyTests",
      ),
      Test / javaOptions ++= Def.uncached {
        given FileConverter = fileConverter.value
        val log = streams.value.log
        val managedSrcDir = {
          // Populate the directory
          (Compile / managedSources).value

          (Compile / sourceManaged).value
        }
        val externalDeps = (ThisProject / Runtime / externalDependencyClasspath).value
        Seq(
          s"-Ddotty.tests.classes.dottyInterfaces=${(`scala3-interfaces` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.dottyCompiler=${(ThisProject / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.tastyCore=${(`tasty-core-nonbootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.compilerInterface=${findArtifactPath(externalDeps, "compiler-interface")}",
          s"-Ddotty.tests.classes.scalaLibrary=${(`scala-library-nonbootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.asm=${findArtifactPath(externalDeps, "asm")}",
        )
      },
    )

  /* Configuration of the org.scala-lang:scala3-compiler_3:*.**.**-bootstrapped project */
  lazy val `scala3-compiler-bootstrapped` = project.in(file("compiler"))
    .dependsOn(`scala3-interfaces`, `tasty-core-bootstrapped`, `scala3-library-bootstrapped`, `scala3-directives-parser-bootstrapped` % Test)
    .settings(publishSettings)
    .settings(
      name          := "scala3-compiler-bootstrapped",
      moduleName    := "scala3-compiler",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := true, // org.scala-lang:scala3-compiler has a crosspath
      // sbt shouldn't add stdlib automatically, we depend on `scala3-library-bootstrapped`
      autoScalaLibrary := false,
      // Add the source directories for the compiler (bootstrapped)
      Compile / unmanagedSourceDirectories   := Seq(baseDirectory.value / "src"),
      Compile / unmanagedSourceDirectories   += baseDirectory.value / "src-bootstrapped",
      Compile / unmanagedResourceDirectories += baseDirectory.value / "resources",
      // Add the test directories for the compiler (bootstrapped)
      Test / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
      Test / unmanagedResourceDirectories += baseDirectory.value / "test-resources",
      // All the dependencies needed by the compiler
      libraryDependencies ++= Seq(
        Dependencies.asmUtil,
        Dependencies.asmCommons,
        Dependencies.sbtCompilerInterface,
        Dependencies.sbtJunitInterface % Test,
        (Dependencies.coursier % Test).cross(CrossVersion.for3Use2_13),
        Dependencies.scalaReflect % Test,
      ),
      // Specify the default entry point of the compiler
      Compile / mainClass := Some("dotty.tools.dotc.Main"),
      // Add entry's to the MANIFEST
      packageOptions += ManifestAttributes(("Git-Hash", VersionUtil.gitHash)), // Used by the REPL
      // Packaging configuration of the stdlib
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := true,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      // Do not allow to publish this project for now
      publish / skip := false,
      Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Raw,
      // scriptsDir loads compiler/test-resources via ClassLoader.getResource and needs a directory.
      Test / exportJars := false,
      // Project specific target folder. sbt doesn't like having two projects using the same target folder
      target := target.value / "scala3-compiler-bootstrapped",
      // Generate compiler.properties, used by sbt
      Compile / resourceGenerators += generateCompilerProperties.taskValue,
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      // Optimize the compiler, but only inline its own code,
      // since it may be used with a different standard library than it was compiled with.
      Compile / compile / scalacOptions ++= Seq("-opt", "-opt-inline:dotty.**"),
      /* Add the sources of scalajs-ir.
       * To guarantee that dotty can bootstrap without depending on a version
       * of scalajs-ir built with a different Scala compiler, we add its
       * sources instead of depending on the binaries.
       */
      ivyConfigurations += SourceDeps.hide,
      transitiveClassifiers := Seq("sources"),
      libraryDependencies += Dependencies.scalaJsIr % "sourcedeps",
      // Silence `using` clause warnings in the scalajs-ir sources
      Compile / compile / scalacOptions +=
        "-Wconf:src=scalajs-ir-src/.*&msg=Implicit parameters should be provided with a `using` clause:s",
      // Silence `= _` warnings in the scalajs-ir sources
      Compile / compile / scalacOptions +=
        "-Wconf:src=scalajs-ir-src/.*&msg=uninitialized` instead:s",
      // Silence AnyRefMap deprecation warnings in the scalajs-ir sources
      Compile / compile / scalacOptions +=
        "-Wconf:src=scalajs-ir-src/.*&msg=object AnyRefMap in package scala\\.collection\\.mutable is deprecated:s",
      // Silence old import syntax warnings (`_` and `=>`) in the scalajs-ir sources
      Compile / compile / scalacOptions +=
        "-Wconf:src=scalajs-ir-src/.*&id=E237:s,src=scalajs-ir-src/.*&id=E238:s",
      Compile / sourceGenerators += Def.task {
        val s = streams.value
        val cacheDir = s.cacheDirectory
        val trgDir = (Compile / sourceManaged).value / "scalajs-ir-src"

        val report = updateClassifiers.value
        val scalaJSIRSourcesJar = report.select(
            configuration = configurationFilter("sourcedeps"),
            module = (_: ModuleID).name.startsWith("scalajs-ir_"),
            artifact = artifactFilter(`type` = "src")).headOption.getOrElse {
          sys.error(s"Could not fetch scalajs-ir sources")
        }

        FileFunction.cached(cacheDir / s"fetchScalaJSIRSource",
            FilesInfo.lastModified, FilesInfo.exists) { dependencies =>
          s.log.info(s"Unpacking scalajs-ir sources to $trgDir...")
          if (trgDir.exists)
            IO.delete(trgDir)
          IO.createDirectory(trgDir)
          IO.unzip(scalaJSIRSourcesJar, trgDir)

          val sjsSources = (trgDir ** "*.scala").get().toSet
          sjsSources.foreach(f => {
            val lines = IO.readLines(f)
            val linesWithPackage = Shading.replacePackage(lines, "org.scalajs.ir", "dotty.tools.sjs.ir")
            IO.writeLines(f, linesWithPackage)
          })
          sjsSources
        } (Set(scalaJSIRSourcesJar)).toSeq
      }.taskValue,
      Compile / run / forkOptions := Def.uncached((Compile / run / forkOptions).value
        .withWorkingDirectory((ThisBuild / baseDirectory).value)),
      // Configuration of the test suite
      Test / forkOptions := Def.uncached((Test / forkOptions).value
        .withWorkingDirectory((ThisBuild / baseDirectory).value)),
      Test / test := (Test / testOnly).toTask(" -- --exclude-categories=dotty.VulpixMetaTests").value,
      Test / testOptions += Tests.Argument(
        TestFrameworks.JUnit,
        "--run-listener=dotty.tools.ContextEscapeDetector",
      ),
      Test / javaOptions ++= Def.uncached {
        given FileConverter = fileConverter.value
        val log = streams.value.log
        val managedSrcDir = {
          // Populate the directory
          (Compile / managedSources).value

          (Compile / sourceManaged).value
        }
        val externalDeps = (ThisProject / Runtime / externalDependencyClasspath).value
        Seq(
          s"-Ddotty.tests.classes.dottyInterfaces=${(`scala3-interfaces` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.dottyCompiler=${(ThisProject / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.tastyCore=${(`tasty-core-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.compilerInterface=${findArtifactPath(externalDeps, "compiler-interface")}",
          s"-Ddotty.tests.classes.scalaLibrary=${(`scala-library-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.scalaJSScalalib=${(`scala-library-sjs` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.asm=${findArtifactPath(externalDeps, "asm")}",
          s"-Ddotty.tests.classes.dottyStaging=${(LocalProject("scala3-staging") / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.dottyTastyInspector=${(LocalProject("scala3-tasty-inspector") / Compile / packageBin).value.toFile.getAbsolutePath}",
        )
      },
      bspEnabled := enableBspAllProjects,
    )

  // ==============================================================================================
  // ========================================== SCALADOC ==========================================
  // ==============================================================================================
  val SourceLinksIntegrationTest = config("sourceLinksIntegrationTest").extend(Test)

  /* Configuration of the org.scala-lang:scaladoc_3:*.**.**-bootstrapped project */
  lazy val scaladoc = project.in(file("scaladoc"))
    .dependsOn(`scala3-compiler-bootstrapped`, `scala3-tasty-inspector`)
    .settings(publishSettings)
    .settings(
      name          := "scaladoc",
      moduleName    := "scaladoc",
      version       := dottyVersion,
      versionScheme := Some("semver-spec"),
      scalaVersion  := dottyNonBootstrappedVersion,
      crossPaths    := true, // org.scala-lang:scaladoc has a crosspath
      // sbt shouldn't add stdlib automatically, we depend on `scala3-library-nonbootstrapped`
      autoScalaLibrary := false,
      Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
      Test / unmanagedResourceDirectories += baseDirectory.value / "test-resources",
      Compile / resourceDirectory := baseDirectory.value / "resources",
      // Add all the necessary resource generators
      Compile / resourceGenerators ++= Seq(
        generateStaticAssetsTask.taskValue,
        bundleCSS.taskValue
      ),
      Test / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
      // All the dependencies needed by the doctool
      libraryDependencies ++= Dependencies.liqpDependencyOverrides ++ Dependencies.flexmarkDeps ++ Seq(
        Dependencies.liqp,
        Dependencies.jsoup, // Needed to process .html files for static site
        Dependencies.jacksonDataformatYaml,
        Dependencies.sbtJunitInterface % Test,
      ),
      Compile / scalacOptions += "-experimental",
      // Packaging configuration of the stdlib
      Compile / packageBin / publishArtifact := true,
      Compile / packageDoc / publishArtifact := true,
      Compile / packageSrc / publishArtifact := true,
      // Only publish compilation artifacts, no test artifacts
      Test    / publishArtifact := false,
      // Do not allow to publish this project for now
      publish / skip := false,
      // Main class configuration
      Compile / mainClass := Some("dotty.tools.scaladoc.Main"),
      run / baseDirectory := (ThisBuild / baseDirectory).value,
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Raw,
      Test / exportJars := false,
      bspEnabled := enableBspAllProjects,
    )
    // Build information configuration
    .settings(
      Compile / buildInfoKeys := Seq(BuildInfoKey(version)),
      Compile / buildInfoPackage := "dotty.tools.scaladoc",
      Test / buildInfoPackage := "dotty.tools.scaladoc.test",
      Test / buildInfoKeys := Seq(
        BuildInfoKey(Test / Build.testcasesOutputDir),
        BuildInfoKey(Test / Build.testcasesSourceRoot),
        BuildInfoKey(Build.testDocumentationRoot),
      ),
      BuildInfoPlugin.buildInfoScopedSettings(Compile),
      BuildInfoPlugin.buildInfoScopedSettings(Test),
      BuildInfoPlugin.buildInfoDefaultSettings,
    )
    // Test configuration
    .settings(
      Test / test := (Test / test).dependsOn(`scaladoc-testcases` / Compile / compile).evaluated,
      Test / testcasesOutputDir := Def.uncached((`scaladoc-testcases` / Compile / products).value.map(_.getAbsolutePath)),
      Test / testcasesSourceRoot := ((`scaladoc-testcases` / baseDirectory).value / "src").getAbsolutePath,
      testDocumentationRoot := (baseDirectory.value / "test-documentations").getAbsolutePath,
    )
    // Test configuration for source links integration test
    .configs(SourceLinksIntegrationTest)
    .settings(
      inConfig(SourceLinksIntegrationTest)(Defaults.testSettings),
      SourceLinksIntegrationTest / scalaSource := baseDirectory.value / "test-source-links",
      SourceLinksIntegrationTest / test := ((SourceLinksIntegrationTest / test).dependsOn(generateScalaDocumentation.toTask(""))).evaluated,
    )
      // Documentation generation tasks
    .settings(
      generateSelfDocumentation := Def.uncached(Def.taskDyn {
        generateDocumentation(Scaladoc)
      }.value),

      generateScalaDocumentation := Def.inputTaskDyn {
        val majorVersion = (`scala-library-bootstrapped` / scalaBinaryVersion).value
        // It would be the easiest to create a temp directory and apply patches there, but this task would be used frequently during development
        // If we'd build using copy the emitted warnings would point developers to copies instead of original sources. Any fixes made in there would be lost.
        // Instead let's apply revertable patches to the files as part snapshot doc generation process
        val docs = file("docs")
        val sourcePatches = Seq(
          ScaladocGeneration.sidebarSourcePatch(docs),
          ScaladocGeneration.nightlyVersionNoteSourcePatch(docs)
        )
        // Use taskDyn with .result to ensure patches are always reverted, even if generation fails
        Def.taskDyn {
          val log = streams.value.log
          log.info(s"Generating snapshot scaladoc, applying patches to ${sourcePatches.map(_.file)}")
          sourcePatches.foreach(_.apply())

          Def.task {
            val docResult = generateDocumentation(Scala3).result.value
            log.info(s"Generated snapshot scaladoc, reverting changes made to ${sourcePatches.map(_.file)}")
            sourcePatches.foreach(_.revert())

            docResult match {
              case Inc(inc) =>
                throw inc.directCause.getOrElse(new RuntimeException("Documentation generation failed", inc))
              case Value(_) =>
                val dest = file(ScaladocConfigs0.scala3Output)
                IO.write(dest / "versions" / "latest-nightly-base", majorVersion)
                // This file is used by GitHub Pages when the page is available in a custom domain
                IO.write(dest / "CNAME", "nightly.scala-lang.org")
            }
          }
        }
      }.evaluated,

      generateStableScala3Documentation := Def.inputTaskDyn {
        val extraArgs = spaceDelimited("<version>").parsed
        val version = baseVersion
        // In the early days of scaladoc there was a practice to precompile artifacts of Scala 3 and generate docs using different version of scaladoc
        // It's no longer needed after its stablisation.
        // Allow to use explcit version check to detect using incorrect revision during release process
        extraArgs.headOption.foreach { explicitVersion =>
          assert(
            explicitVersion == version,
            s"Version of the build ($version) does not match the explicit verion ($explicitVersion)"
          )
        }

        val docs = IO.createTemporaryDirectory
        IO.copyDirectory(file("docs"), docs)
        IO.delete(docs / "_blog")

        val config = Def.task {
          ScaladocConfigs0.StableDoc(Scala3.value, version, docs.getAbsolutePath)
        }
        generateDocumentation(config)
      }.evaluated,

      generateTestcasesDocumentation := Def.uncached(Def.taskDyn {
        generateDocumentation(Testcases)
      }.value),

      // Generate the Scala 3 reference documentation (published at https://docs.scala-lang.org/scala3/reference)
      generateReferenceDocumentation := Def.inputTaskDyn {
        val shouldRegenerateExpectedLinks = (Space ~> literal("--no-regenerate-expected-links")).?.parsed.isEmpty

        val _ = generateStaticAssetsTask.value

        // Move all the source files to a temporary directory and apply some changes specific to the reference documentation
        val docs = IO.createTemporaryDirectory

        ScaladocGeneration.prepareReferenceDocumentationDir(docs)

        val languageReferenceConfig = Def.task {
          ScaladocConfigs0.Reference(docs, Scala3.value)
        }

        val generateDocs = generateDocumentation(languageReferenceConfig)

        val expectedLinksRegeneration = Def.task {
          if (shouldRegenerateExpectedLinks) {
            val command = ScaladocGeneration.expectedLinksRegenerationCommand()
            import _root_.scala.sys.process._
            command.mkString(" ").!
          }
        }

        expectedLinksRegeneration.dependsOn(generateDocs)
      }.evaluated,

      checkReferenceSnippets := Def.inputTaskDyn {
        val selected = (Space ~> NotSpace).*.parsed
        val docsRoot = file("docs").getAbsoluteFile
        val referenceRoot = docsRoot / "_docs" / "reference"
        val requested =
          if (selected.nonEmpty) selected
          else ScaladocConfigs0.referenceSnippetRelativeRoots

        val tempRoot = IO.createTemporaryDirectory
        val tempDocsRoot = tempRoot / "_docs" / "reference"
        val tempLayoutsRoot = tempRoot / "_layouts"
        val outputDir = IO.createTemporaryDirectory.getAbsolutePath

        // TODO #23743: once Scaladoc supports snippet checking without full page rendering,
        // replace this lightweight static-site copy workaround with that native path.

        def resolveSelected(pathArg: String): File = {
          val normalized = pathArg.stripPrefix("/")
          val candidates = Seq(
            file(pathArg).getAbsoluteFile,
            (docsRoot / normalized).getAbsoluteFile,
            (referenceRoot / normalized).getAbsoluteFile
          )
          candidates.find(_.exists).getOrElse {
            sys.error(
              s"Unable to find reference docs path '$pathArg'. " +
              s"Try a path under docs/_docs/reference/, for example experimental/capture-checking/overview.md"
            )
          }
        }

        def copySelected(src: File): Unit =
          IO.relativize(docsRoot, src).fold {
            sys.error(s"Selected path $src is not under ${docsRoot.getAbsolutePath}")
          } { relative =>
            val dest = tempRoot / relative
            if (src.isDirectory)
              IO.copyDirectory(src, dest)
            else {
              IO.createDirectory(dest.getParentFile)
              IO.copyFile(src, dest)
            }
          }

        Def.taskDyn {
          val log = streams.value.log
          log.info(s"Checking reference snippets for: ${requested.mkString(", ")}")

          IO.copyDirectory(docsRoot / "_layouts", tempLayoutsRoot)
          requested.map(resolveSelected).foreach(copySelected)

          val config = Def.task {
            ScaladocConfigs0.ReferenceSnippets(Scala3.value, outputDir, tempRoot.getAbsolutePath)
          }

          generateDocumentation(config)
        }
      }.evaluated,

    )

  lazy val `scala3-presentation-compiler` = project.in(file("presentation-compiler"))
    .settings(commonBootstrappedSettings)
    .dependsOn(`scala3-compiler-bootstrapped` % "compile->compile;test->test", `scala3-library-bootstrapped`, `scala3-presentation-compiler-testcases` % "test->test")
    .settings(presentationCompilerSettings)
    .settings(scala3PresentationCompilerBuildInfo)

  def scala3PresentationCompilerBuildInfo =
    Seq(
      ideTestsDependencyClasspath := Def.uncached {
        val testCasesLib = (`scala3-presentation-compiler-testcases` / Compile / classDirectory).value
        val dottyLib = (`scala-library-bootstrapped` / Compile / classDirectory).value
        testCasesLib :: dottyLib :: Nil
      },
      ideTestsScalaJSClasspath := Def.uncached {
        given FileConverter = fileConverter.value
        val externalJSCommonDeps = (`scaladoc-js-common`  / Compile / externalDependencyClasspath).value
        val scalaJSCommonDom = findArtifact(externalJSCommonDeps, "scalajs-dom_sjs1_3")
        val externalJSDeps = (`scala-library-sjs` / Compile / externalDependencyClasspath).value
        val scalaJSLibrary = findArtifact(externalJSDeps, "scalajs-library_2.13")
        val scalaJSJavalib = findArtifact(externalJSDeps, "scalajs-javalib")
        val scalaJSScalalib = (`scala-library-sjs` / Compile / packageBin).value.toFile
        scalaJSLibrary :: scalaJSJavalib :: scalaJSScalalib :: scalaJSCommonDom :: Nil
      },
      Compile / buildInfoPackage := "dotty.tools.pc.buildinfo",
      Compile / buildInfoKeys := Seq(BuildInfoKey(version)),
      Test / buildInfoPackage := "dotty.tools.pc.tests.buildinfo",
      Test / buildInfoKeys := Seq(
        BuildInfoKey(scalaVersion),
        BuildInfoKey(ideTestsDependencyClasspath),
        BuildInfoKey(ideTestsScalaJSClasspath)
      )
    ) ++ BuildInfoPlugin.buildInfoScopedSettings(Compile) ++
      BuildInfoPlugin.buildInfoScopedSettings(Test) ++
      BuildInfoPlugin.buildInfoDefaultSettings

  lazy val presentationCompilerSettings = {
    Seq(
      libraryDependencies ++= Seq(
        Dependencies.lz4,
        Dependencies.coursierInterface,
        Dependencies.mtagsInterfaces,
        Dependencies.guava,
      ),
      libraryDependencies += (Dependencies.mtagsShared % SourceDeps),
      ivyConfigurations += SourceDeps.hide,
      transitiveClassifiers := Seq("sources"),
      publishLocal := publishLocal.dependsOn( // It is best to publish all together. It is not rare to make changes in both compiler / presentation compiler and it can get misaligned
        `scala3-compiler-bootstrapped` / publishLocal,
        `scala3-library-bootstrapped` / publishLocal,
        `scala-library-bootstrapped` / publishLocal,
      ).value,
      // Silence warnings in metals shared code, which must be compatible with Scala 2
      Compile / compile / scalacOptions += "-Wconf:src=.*/scala/meta/internal/.*:s",
      Compile / compile / scalacOptions += "-Wunused:all",
      Compile / sourceGenerators += Def.task {
        val s = streams.value
        val cacheDir = s.cacheDirectory
        val targetDir = (Compile/sourceManaged).value / "mtags-shared"

        val report = updateClassifiers.value
        val mtagsSharedSourceJar = report.select(
          configuration = configurationFilter("sourcedeps"),
          module = (_: ModuleID).name.startsWith("mtags-shared_"),
          artifact = artifactFilter(`type` = "src")).headOption.getOrElse {
            sys.error(s"Could not fetch mtags-shared sources")

          }
        FileFunction.cached(cacheDir / s"fetchMtagsSharedSource",
            FilesInfo.lastModified, FilesInfo.exists) { dependencies =>
          s.log.info(s"Unpacking mtags-shared sources to $targetDir...")
          if (targetDir.exists)
            IO.delete(targetDir)
          IO.createDirectory(targetDir)
          IO.unzip(mtagsSharedSourceJar, targetDir)

          val mtagsSharedSources = (targetDir ** "*.scala").get().toSet
          mtagsSharedSources.foreach(f => {
            val lines = IO.readLines(f)
            val substitutions = (Shading.replaceProtobuf(_)) andThen (Shading.insertUnsafeNullsImport(_))
            IO.writeLines(f, substitutions(lines))
          })
          mtagsSharedSources
        } (Set(mtagsSharedSourceJar)).toSeq
      }.taskValue,
      bspEnabled := enableBspAllProjects,
    )
  }

  lazy val `scala3-presentation-compiler-testcases` = project.in(file("presentation-compiler-testcases"))
    .dependsOn(`scala3-compiler-bootstrapped`)
    .settings(
      commonBootstrappedSettings,
      bspEnabled := enableBspAllProjects,
      // Compile these fixtures with a sourceroot pointing at their own `src`
      // dir, so the source path baked into TASTy (SOURCEFILEattr) is relative
      // to `src` (e.g. `tests/macros/Foo.scala`) and does NOT resolve from the
      // test working directory (the repo root). This makes the module behave
      // like a real distributed dependency: available as TASTy only, with no
      // source on disk. `SourceFile.content()` is then empty for these symbols,
      // matching what the presentation compiler sees for classpath deps.
      Compile / scalacOptions ++= Seq(
        "-sourceroot", ((Compile / scalaSource).value).getAbsolutePath
      ),
    )

  /** Common settings for sjsSandbox and sjsJUnitTests */
  lazy val regularScalaJSProjectSettings: Seq[Setting[?]] = Def.settings(
    version       := dottyVersion,
    scalaVersion  := referenceVersion,
    crossPaths    := true,
    autoScalaLibrary := false, // do not add a dependency to stdlib, we depend on it with dependsOn
    // Add the source directories
    Compile / unmanagedSourceDirectories := Seq(baseDirectory.value / "src"),
    Test    / unmanagedSourceDirectories := Seq(baseDirectory.value / "test"),
    // Don't publish
    publish / skip := false,
    // Configure to use the non-bootstrapped compiler
    bootstrappedScalaInstanceSettings,
  )

  /** A sandbox to play with the Scala.js back-end of dotty.
   *
   *  This sandbox is compiled with dotty with support for Scala.js. It can be
   *  used like any regular Scala.js project. In particular, `fastOptJS` will
   *  produce a .js file, and `run` will run the JavaScript code with a JS VM.
   *
   *  Simply running `dotty/run -scalajs` without this sandbox is not very
   *  useful, as that would not provide the linker and JS runners.
   */
  lazy val sjsSandbox = project.in(file("sandbox/scalajs")).
    enablePlugins(DottyJSPlugin).
    dependsOn(`scala-library-sjs`).
    settings(
      regularScalaJSProjectSettings,
      // Required to run Scala.js tests.
      Test / fork := false,

      scalaJSUseMainModuleInitializer := true,
      bspEnabled := false,
    )

  /** Scala.js test suite.
   *
   *  This project downloads the sources of the upstream Scala.js test suite,
   *  and tests them with the dotty Scala.js back-end. Currently, only a very
   *  small fraction of the upstream test suite is actually compiled and run.
   *  It will grow in the future, as more stuff is confirmed to be supported.
   */
  lazy val sjsJUnitTests = project.in(file("tests/sjs-junit")).
    enablePlugins(DottyJSPlugin).
    dependsOn(`scala-library-sjs`).
    settings(
      regularScalaJSProjectSettings,
      bspEnabled := false,
      scalacOptions --= Seq("-Werror", "-deprecation", "-Yexplicit-nulls"),
      // The fetched Scala.js test suite (pinned to v$scalaJSVersion) still uses
      // the `with` type operator, which is an error since 3.10. Compile these
      // sources under 3.9, where it is only a (non-fatal) warning. 3.9 and 3.10
      // are otherwise identical in enabled language features.
      scalacOptions += "-source:3.9",

      // Required to run Scala.js tests.
      Test / fork := false,

      fetchScalaJSSource / sourceDirectory := target.value / s"scala-js-src-$scalaJSVersion",

      fetchScalaJSSource := Def.uncached {
        import org.eclipse.jgit.api._
        import org.eclipse.jgit.lib._

        val s = streams.value
        val ver = scalaJSVersion
        val trgDir = (fetchScalaJSSource / sourceDirectory).value

        if (!trgDir.exists) {
          s.log.info(s"Fetching Scala.js source version $ver")
          IO.createDirectory(trgDir)
          new CloneCommand()
            .setDirectory(trgDir)
            .setURI("https://github.com/scala-js/scala-js.git")
            .setBranch(s"v$ver")
            .call()
        }

        // Checkout proper ref. We do this anyway so we fail if something is wrong
        val git = Git.open(trgDir)
        s.log.info(s"Checking out Scala.js source version $ver")
        git.getRepository().getConfig().setEnum("core", null, "autocrlf", CoreConfig.AutoCRLF.FALSE)
        git.checkout().setName(s"v$ver").call()

        trgDir
      },

      // We need JUnit in the Compile configuration
      libraryDependencies +=
        Dependencies.scalaJsJunitTestRuntime.cross(CrossVersion.for3Use2_13).platform(Platform.jvm),

      (Compile / sourceGenerators) += Def.task {
        import org.scalajs.linker.interface.CheckedBehavior

        val stage = scalaJSStage.value

        val linkerConfig = stage match {
          case FastOptStage => (Compile / fastOptJS / scalaJSLinkerConfig).value
          case FullOptStage => (Compile / fullOptJS / scalaJSLinkerConfig).value
        }

        val moduleKind = linkerConfig.moduleKind
        val sems = linkerConfig.semantics

        ConstantHolderGenerator.generate(
            (Compile / sourceManaged).value,
            "org.scalajs.testsuite.utils.BuildInfo",
            "scalaVersion" -> scalaVersion.value,
            "hasSourceMaps" -> false, //DottyJSPlugin.wantSourceMaps.value,
            "isNoModule" -> (moduleKind == ModuleKind.NoModule),
            "isESModule" -> (moduleKind == ModuleKind.ESModule),
            "isCommonJSModule" -> (moduleKind == ModuleKind.CommonJSModule),
            "isWasmModule" -> (moduleKind == ModuleKind.WasmModule),
            "usesClosureCompiler" -> linkerConfig.closureCompiler,
            "hasMinifiedNames" -> (linkerConfig.closureCompiler || linkerConfig.minify),
            "compliantAsInstanceOfs" -> (sems.asInstanceOfs == CheckedBehavior.Compliant),
            "compliantArrayIndexOutOfBounds" -> (sems.arrayIndexOutOfBounds == CheckedBehavior.Compliant),
            "compliantArrayStores" -> (sems.arrayStores == CheckedBehavior.Compliant),
            "compliantNegativeArraySizes" -> (sems.negativeArraySizes == CheckedBehavior.Compliant),
            "compliantNullPointers" -> (sems.nullPointers == CheckedBehavior.Compliant),
            "compliantStringIndexOutOfBounds" -> (sems.stringIndexOutOfBounds == CheckedBehavior.Compliant),
            "compliantModuleInit" -> (sems.moduleInit == CheckedBehavior.Compliant),
            "productionMode" -> sems.productionMode,
            "esVersion" -> linkerConfig.esFeatures.esVersion.edition,
            "useECMAScript2015Semantics" -> linkerConfig.esFeatures.useECMAScript2015Semantics,
            "isWebAssembly" -> linkerConfig.esFeatures.useWebAssembly,
            "hasWasmCustomDescriptors" -> linkerConfig.wasmFeatures.experimentalUseCustomDescriptors,
        )
      }.taskValue,

      (Test / scalacOptions) += "-scalajs-genStaticForwardersForNonTopLevelObjects",

      scalaJSLinkerConfig ~= { _.withSemantics(build.TestSuiteLinkerOptions.semantics) },
      (Test / scalaJSModuleInitializers) ++= build.TestSuiteLinkerOptions.moduleInitializers,

      // Perform Ycheck after the Scala.js-specific transformation phases
      scalacOptions += "-Ycheck:prepjsinterop,explicitJSClasses,addLocalJSFakeNews",

      Test / jsEnvInput := Def.uncached {
        val resourceDir = fetchScalaJSSource.value / "test-suite/js/src/test/resources"
        val f = (resourceDir / "NonNativeJSTypeTestNatives.js").toPath
        org.scalajs.jsenv.Input.Script(f) +: (Test / jsEnvInput).value
      },

      Test / unmanagedSourceDirectories ++= {
        val linkerConfig = scalaJSStage.value match {
          case FastOptStage => (Test / fastLinkJS / scalaJSLinkerConfig).value
          case FullOptStage => (Test / fullLinkJS / scalaJSLinkerConfig).value
        }

        val isWasmNoJS = linkerConfig.moduleKind == ModuleKind.WasmModule
        val isWebAssembly = isWasmNoJS || linkerConfig.esFeatures.useWebAssembly

        val b = List.newBuilder[File]

        b += baseDirectory.value / "shared/test"

        if (!isWasmNoJS) {
          b += baseDirectory.value / "js/test"

          if (linkerConfig.moduleKind != ModuleKind.NoModule && !linkerConfig.closureCompiler && !isWebAssembly)
            b += baseDirectory.value / "js/test-require-multi-modules"

          if (linkerConfig.esFeatures.esVersion >= ESVersion.ES2017)
            b += baseDirectory.value / "js/test-require-async-await"
        }

        b.result()
      },

      (Compile / managedSources) ++= {
        val dir = fetchScalaJSSource.value
        (
          (dir / "test-suite/js/src/main/scala" ** (("*.scala": FileFilter)
            -- "Typechecking*.scala" // defines a Scala 2 macro
            )).get()

          ++ (dir / "junit-async/js/src/main/scala" ** "*.scala").get()
        )
      },

      // A first excludelist of tests for those that do not compile or do not link
      (Test / managedSources) ++= {
        val dir = fetchScalaJSSource.value / "test-suite"

        val linkerConfig = scalaJSStage.value match {
          case FastOptStage => (Test / fastLinkJS / scalaJSLinkerConfig).value
          case FullOptStage => (Test / fullLinkJS / scalaJSLinkerConfig).value
        }

        val moduleKind = linkerConfig.moduleKind
        val hasModules = moduleKind != ModuleKind.NoModule
        val hasAsyncAwait = linkerConfig.esFeatures.esVersion >= ESVersion.ES2017
        val isWasmNoJS = moduleKind == ModuleKind.WasmModule
        val isWebAssembly = isWasmNoJS || linkerConfig.esFeatures.useWebAssembly

        def conditionally(cond: Boolean, subdir: String): Seq[File] =
          if (!cond) Nil
          else (dir / subdir ** "*.scala").get()

        val sharedTests0: Seq[File] = (
          (dir / "shared/src/test/scala" ** (("*.scala": FileFilter)
            -- "ReflectiveCallTest.scala" // uses many forms of structural calls that are not allowed in Scala 3 anymore
            -- "UTF16Test.scala" // refutable pattern match
            -- "CharsetTest.scala" // bogus @tailrec that Scala 2 ignores but Scala 3 flags as an error
            -- "ClassDiffersOnlyInCaseTest.scala" // looks like the Scala 3 compiler itself does not deal with that
            )).get()

          ++ (dir / "js-wasm/src/test/" ** "*.scala").get()
        )

        val sharedTests: Seq[File] = if (!isWasmNoJS) {
          sharedTests0
        } else {
          // Not yet supported on WasmModule
          sharedTests0.filterNot { f =>
            f.getName() == "URITest.scala" ||
              f.getPath().replace('\\', '/').contains("/javalib/util/regex/")
          }
        }

        def jsTests: Seq[File] = (
          (dir / "js/src/test/scala" ** (("*.scala": FileFilter)
            -- "StackTraceTest.scala" // would require `npm install source-map-support`
            -- "UnionTypeTest.scala" // requires the Scala 2 macro defined in Typechecking*.scala
            -- "OptimizerTest.scala" // something crashes the optimizer, TODO investigate
            -- "TypedArrayConversionTest.scala" // #24321
            )).get()

          ++ (dir / "js/src/test/require-new-target" ** "*.scala").get()
          ++ (dir / "js/src/test/require-sam" ** "*.scala").get()
          ++ (dir / "js/src/test/scala-new-collections" ** "*.scala").get()

          ++ conditionally(!hasModules, "js/src/test/require-no-modules")
          ++ conditionally(hasModules, "js/src/test/require-modules")
          ++ conditionally(hasModules && !linkerConfig.closureCompiler && !isWebAssembly, "js/src/test/require-multi-modules")
          ++ conditionally(moduleKind == ModuleKind.ESModule, "js/src/test/require-dynamic-import")
          ++ conditionally(moduleKind == ModuleKind.ESModule, "js/src/test/require-esmodule")

          ++ conditionally(hasAsyncAwait, "js/src/test/require-async-await")
          ++ conditionally(hasAsyncAwait && isWebAssembly, "js/src/test/require-orphan-await")
        )

        if (isWasmNoJS) {
          sharedTests
        } else {
          sharedTests ++ jsTests
        }
      },

      /* For some reason, in Scala 3, the implementation of IterableDefaultTest
       * resolves to `scala.collection.ArrayOps.ArrayIterator`, whose `next()`
       * method is not compliant when called past the last element on Scala.js.
       * It relies on catching an `ArrayIndexOutOfBoundsException`.
       * We have to ignore it here.
       */
      Test / testOptions := Seq(Tests.Filter(_ != "org.scalajs.testsuite.javalib.lang.IterableDefaultTest")),

      Test / managedResources ++= {
        val testDir = fetchScalaJSSource.value / "test-suite/js/src/test"

        val common = (testDir / "resources" ** "*.js").get()

        val moduleSpecific = scalaJSLinkerConfig.value.moduleKind match {
          case ModuleKind.NoModule       => Nil
          case ModuleKind.CommonJSModule => (testDir / "resources-commonjs" ** "*.js").get()
          case ModuleKind.ESModule       => (testDir / "resources-esmodule" ** "*.js").get()
          case ModuleKind.WasmModule     => Nil
        }

        common ++ moduleSpecific
      },

      /* sbt 2 does not run `copyResources` from `compile` (sbt 1.x did though), which
       * copies `resources` directory files to class directory (`test-classes`).
       * ModuleTest expects `.js` files in `test-classes`, we need to run `copyResrouces`
       * before running tests so that we copy files to `test-classes`.
       */
      Test / loadedTestFrameworks := Def.uncached {
        (Test / loadedTestFrameworks).dependsOn(Test / copyResources).value
      },
    )

  lazy val sjsWasmInteropTests: Project = project.in(file("tests/wasm-interop-tests"))
    .enablePlugins(DottyJSPlugin)
    .dependsOn(`scala-library-sjs`)
    .settings(
      regularScalaJSProjectSettings,

      bspEnabled := false,

      scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.WasmModule)),

      Test / jsEnv := Def.uncached {
        import org.scalajs.jsenv.nodejs.NodeJSEnv

        val helperModulesDir = target.value / "helpers-modules"

        val storageTypesAndTheirModuleBytes: List[(String, Array[Byte])] = List(
          "i8" -> build.WasmGCArrayAccessModules.i8ArrayModuleBytes,
          "i16" -> build.WasmGCArrayAccessModules.i16ArrayModuleBytes,
          "i32" -> build.WasmGCArrayAccessModules.i32ArrayModuleBytes,
          "i64" -> build.WasmGCArrayAccessModules.i64ArrayModuleBytes,
          "f32" -> build.WasmGCArrayAccessModules.f32ArrayModuleBytes,
          "f64" -> build.WasmGCArrayAccessModules.f64ArrayModuleBytes,
        )

        for ((storageType, moduleBytes) <- storageTypesAndTheirModuleBytes) {
          val f = helperModulesDir / s"${storageType}ArrayAccess.wasm"
          IO.write(f, moduleBytes)
        }

        val linkerOutput = (Compile / fastLinkJSOutput).value
        val config = NodeJSEnv.Config()
          .withEnv(Map(
            "SCALAJS_LINKER_OUTPUT" -> linkerOutput.toString(),
            "HELPER_MODULES_DIR" -> helperModulesDir.toString(),
          ))
        new NodeJSEnv(config)
      },

      Test / jsEnvInput := Def.uncached {
        val resourceDir = (Test / resourceDirectory).value
        val f = (resourceDir / "runtests.mjs").toPath
        org.scalajs.jsenv.Input.ESModule(f) :: Nil
      },

      // let me run Test/run
      Test / fork := false,
      Test / scalaJSUseMainModuleInitializer := true,
    )

  lazy val sjsCompilerTests = project.in(file("sjs-compiler-tests")).
    dependsOn(`scala3-compiler-bootstrapped` % "test->test").
    settings(
      (Compile / scalaSource)    := baseDirectory.value / "src",
      (Test / scalaSource)       := baseDirectory.value / "test",
      (Compile / javaSource)    := baseDirectory.value / "src",
      (Test / javaSource)       := baseDirectory.value / "test",
      (Compile / resourceDirectory)    := baseDirectory.value / "resources",
      (Test / resourceDirectory)       := baseDirectory.value / "test-resources",
      scalaVersion := (`scala3-compiler-bootstrapped` / scalaVersion).value,
      libraryDependencies ++= Seq(
        (Dependencies.scalaJsLinker % Test).cross(CrossVersion.for3Use2_13),
        (Dependencies.scalaJsEnvNodeJs % Test).cross(CrossVersion.for3Use2_13),
      ),

      // Change the baseDirectory when running the tests
      Test / baseDirectory := baseDirectory.value.getParentFile,

      javaOptions ++= (`scala3-compiler-bootstrapped` / javaOptions).value,
      javaOptions ++= Def.uncached {
        given FileConverter = fileConverter.value
        val externalJSDeps = (`scala-library-sjs` / Compile / externalDependencyClasspath).value

        val managedSrcDir = {
          // Populate the directory
          (`scala3-compiler-bootstrapped` / Compile / managedSources).value

          (`scala3-compiler-bootstrapped` / Compile / sourceManaged).value
        }

        val externalDeps = (`scala3-compiler-bootstrapped` / Runtime / externalDependencyClasspath).value

        Seq(
          s"-Ddotty.tests.classes.dottyInterfaces=${(`scala3-interfaces` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.dottyCompiler=${(`scala3-compiler-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.tastyCore=${(`tasty-core-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.compilerInterface=${findArtifactPath(externalDeps, "compiler-interface")}",
          s"-Ddotty.tests.classes.scalaLibrary=${(`scala-library-bootstrapped` / Compile / packageBin).value.toFile.getAbsolutePath}",
          s"-Ddotty.tests.classes.asm=${findArtifactPath(externalDeps, "asm")}",
          "-Ddotty.tests.classes.scalaJSScalalib=" + (`scala-library-sjs` / Compile / packageBin).value.toFile.getAbsolutePath,
          "-Ddotty.tests.classes.scalaJSJavalib=" + findArtifactPath(externalJSDeps, "scalajs-javalib"),
          "-Ddotty.tests.classes.scalaJSLibrary=" + findArtifactPath(externalJSDeps, "scalajs-library_2.13"),
        )
      },
      // Configure to use the non-bootstrapped compiler
      bootstrappedScalaInstanceSettings,
      Test / forkOptions := Def.uncached((Test / forkOptions).value.withWorkingDirectory((ThisBuild / baseDirectory).value)),
      bspEnabled := false,
    )

  //lazy val `scala3-bench` = project.in(file("bench")).asDottyBench(NonBootstrapped)
  //lazy val `scala3-bench-bootstrapped` = project.in(file("bench")).asDottyBench(Bootstrapped)
  //lazy val `scala3-bench-run` = project.in(file("bench-run")).asDottyBench(Bootstrapped)

  /*lazy val `scala3-bench-micro` = project.in(file("bench-micro"))
    .asDottyBench(Bootstrapped)
    .settings(Jmh / run / mainClass := Some("org.openjdk.jmh.Main"))*/

  val testcasesOutputDir = taskKey[Seq[String]]("Root directory where tests classes are generated")
  val testcasesSourceRoot = taskKey[String]("Root directory where tests sources are generated")
  val testDocumentationRoot = taskKey[String]("Root directory where tests documentation are stored")
  val generateSelfDocumentation = taskKey[Unit]("Generate example documentation")
  val generateTestcasesDocumentation  = taskKey[Unit]("Generate documentation for testcases, useful for debugging tests")

  // Published on https://nightly.scala-lang.org/ by nightly builds
  // Contains additional internal/contributing docs
  val generateScalaDocumentation = inputKey[Unit]("Generate documentation for snapshot release")

  // Published on https://docs.scala-lang.org/api/all.html
  val generateStableScala3Documentation  = inputKey[Unit]("Generate documentation for stable release")

  // Published on https://docs.scala-lang.org/scala3/reference/
  // Does not produce API docs, contains additional redirects for improved stablity
  val generateReferenceDocumentation = inputKey[Unit]("Generate language reference documentation for Scala 3")
  val checkReferenceSnippets = inputKey[Unit]("Snippet-check selected reference pages without generating the full reference site")

  lazy val `scaladoc-testcases` = project.in(file("scaladoc-testcases")).
    dependsOn(`scala3-compiler-bootstrapped`).
    settings(commonBootstrappedSettings)


  /**
   * Collection of projects building targets for scaladoc, these are:
   * - common - common module for javascript
   * - main - main target for default scaladoc producing html webpage
   * - contributors - not related project to any of forementioned modules. Used for presenting contributors for static site.
   *                   Made as an indepented project to be scaladoc-agnostic.
   */
  lazy val `scaladoc-js-common` = project.in(file("scaladoc-js/common")).
    enablePlugins(DottyJSPlugin).
    dependsOn(`scala3-library-sjs`).
    settings(
      commonBootstrappedSettings,
      libraryDependencies += ("org.scala-js" %% "scalajs-dom" % Dependencies.scalaJsDomVersion))

  lazy val `scaladoc-js-main` = project.in(file("scaladoc-js/main")).
    enablePlugins(DottyJSPlugin).
    dependsOn(`scaladoc-js-common`).
    settings(
      commonBootstrappedSettings,
      scalaJSUseMainModuleInitializer := true,
      Test / fork := false,
      scalacOptions -= "-Yexplicit-nulls",
    )

  lazy val `scaladoc-js-contributors` = project.in(file("scaladoc-js/contributors")).
    enablePlugins(DottyJSPlugin).
    dependsOn(`scaladoc-js-common`).
    settings(
      commonBootstrappedSettings,
      Test / fork := false,
      scalaJSUseMainModuleInitializer := true,
      libraryDependencies += ("org.scala-js" %% "scalajs-dom" % Dependencies.scalaJsDomVersion)
    )

  def generateDocumentation(configTask: Def.Initialize[Task[Array[String]]]) =
    Def.taskDyn {
      val config = configTask.value
      val command = config.map(s => if (s.isEmpty || s.contains(" ")) s""""$s"""" else s).mkString(" ", " ", "")
      Def.task {
        (Compile / run).toTask(command).value
      }
    }

  def generateStaticAssetsTask = Def.task {
    DocumentationWebsite.generateStaticAssets(
      (`scaladoc-js-contributors` / Compile / fullOptJS).value.data,
      (`scaladoc-js-main` / Compile / fullOptJS).value.data,
      (`scaladoc-js-contributors` / Compile / baseDirectory).value / "css",
      (`scaladoc-js-common` / Compile / baseDirectory).value / "css",
      (Compile / resourceManaged).value,
    )
  }

  def bundleCSS = Def.task {
    val unmanagedResources = (Compile / resourceDirectory).value
    def createBundle(dir: File): Seq[File] = {
      val (dirs, files) = IO.listFiles(dir).toList.partition(_.isDirectory)
      val targetDir = (Compile / resourceManaged).value.toPath.resolve(unmanagedResources.toPath.relativize(dir.toPath)).toFile
      val bundleFile = targetDir / "bundle.css"
      if (bundleFile.exists) bundleFile.delete()
      files.foreach(file => IO.append(bundleFile, IO.readBytes(file)))
      bundleFile :: dirs.flatMap(createBundle)
    }

    val cssThemePath = unmanagedResources / "dotty_res" / "styles" / "theme"

    createBundle(cssThemePath)
  }


  val prepareCommunityBuild = taskKey[Unit]("Publish local the compiler and the sbt plugin. Also store the versions of the published local artefacts in two files, community-build/{scala3-bootstrapped.version,sbt-injected-plugins}.")

  lazy val `community-build` = project.in(file("community-build"))
    .settings(commonSettings)
    .settings(
      scalaVersion := referenceVersion,
      prepareCommunityBuild := Def.uncached {
        (`scala3-sbt-bridge-bootstrapped` / publishLocalBin).value
        (`scala3-interfaces` / publishLocalBin).value
        (`tasty-core-bootstrapped` / publishLocalBin).value
        (`scala3-library-bootstrapped` / publishLocalBin).value
        (`scala-library-bootstrapped` / publishLocalBin).value
        (`scala3-tasty-inspector` / publishLocalBin).value
        (scaladoc / publishLocalBin).value
        (`scala3-repl` / publishLocalBin).value
        (`scala3-directives-parser-bootstrapped` / publishLocalBin).value
        (`scala3-compiler-bootstrapped` / publishLocalBin).value
        (`scala-library-sjs` / publishLocalBin).value
        (`scala3-library-sjs` / publishLocalBin).value
        val pluginText =
          s"""addSbtPlugin("org.scala-js" % "sbt-scalajs" % "$scalaJSVersion")"""
        IO.write(baseDirectory.value / "sbt-injected-plugins", pluginText)
        IO.write(baseDirectory.value / "scala3-bootstrapped.version", dottyVersion)
      },
      (Test / testOptions) += Tests.Argument(
        TestFrameworks.JUnit,
        "--include-categories=dotty.communitybuild.TestCategory",
        "--run-listener=dotty.communitybuild.FailureSummarizer",
      ),
      Compile/run := (Compile/run).dependsOn(prepareCommunityBuild).evaluated,
      Test / testOnly := ((Test / testOnly).dependsOn(prepareCommunityBuild)).evaluated,
      Test / test     := ((Test / test).dependsOn(prepareCommunityBuild)).evaluated,
      scalacOptions -= "-Yexplicit-nulls",
      javaOptions ++= Def.uncached {
        // Propagate the ivy cache directory setting to the tests, which will
        // then propagate it further to the sbt instances they will spawn.
        val sbtProps = Option(System.getProperty("sbt.ivy.home")) match {
          case Some(ivyHome) =>
            Seq(s"-Dsbt.ivy.home=$ivyHome")
          case _ =>
            Seq()
        }
        // Likewise for the fallback to a mirror of Maven Central
        sbtProps ++ MavenCentralFallback.sbtOptions((ThisBuild / baseDirectory).value)
      }
    )

  lazy val publishSettings = Seq(
    publishMavenStyle := true,
    isSnapshot := version.value.contains("SNAPSHOT"),
    publishTo := {
      if (sys.env.get("NEWNIGHTLY").contains("yes")) {
        Some(sys.env("MAVEN_REPOSITORY_REALM") at sys.env("MAVEN_REPOSITORY_URL"))
      } else if (isSnapshot.value) {
        Some("central-snapshots" at "https://central.sonatype.com/repository/maven-snapshots/")
      } else
        localStaging.value
    },
    credentials ++= (
      if (sys.env.get("NEWNIGHTLY").contains("yes")) {
        for {
          username <- sys.env.get("MAVEN_REPOSITORY_USER")
          token <- sys.env.get("MAVEN_REPOSITORY_TOKEN")
        } yield Credentials(sys.env("MAVEN_REPOSITORY_REALM"), sys.env("MAVEN_REPOSITORY_HOST"), username, token)
      }
      else
        // The old build credentials are configured differently
        None
    ).toList,
    publishConfiguration ~= (_.withOverwrite(true)),
    publishLocalConfiguration ~= (_.withOverwrite(true)),
    projectID ~= {id =>
      val line = "info.scala.versionLine" -> versionLine
      id.withExtraAttributes(id.extraAttributes + line)
    },
    Test / publishArtifact := false,
    homepage := Some(uri(homepageUrl)),
    licenses += License("Apache-2.0", uri("https://www.apache.org/licenses/LICENSE-2.0")),
    scmInfo := Some(ScmInfo(uri(dottyGithubUrl), "scm:git:git@github.com:scala/scala3.git")),
    developers := List(
      Developer(
        id = "scala",
        name = "The Scala Team",
        email = "security@scala-lang.org",
        url = uri(homepageUrl)
      )
    ),
  )

  lazy val commonDistSettings = Seq(
    publishArtifact := false,
    republishRepo := target.value / "republish",
    Universal / packageName := packageName.value,
    // ========
    Universal / stage := Def.uncached((Universal / stage).dependsOn(republish).value),
    Universal / packageBin := Def.uncached((Universal / packageBin).dependsOn(republish).value),
    Universal / packageZipTarball := Def.uncached(Def.task {
      given FileConverter = fileConverter.value
      val archiveFile = (Universal / packageZipTarball).dependsOn(republish).value
      val file = archiveFile.toFile
      val renamedFile = file.getParentFile / file.getName.replaceAll("\\.tgz$", ".tar.gz")
      IO.move(file, renamedFile)
      renamedFile.toFileRef
    }.value),
    // ========
    Universal / mappings ++= Def.uncached(Def.task {
      given FileConverter = fileConverter.value
      directory(dist.base / "bin").map { case (f, p) => f.toFileRef -> p }
    }.value),
    Universal / mappings ++= Def.uncached(Def.task {
      given FileConverter = fileConverter.value
      directory(republishRepo.value / "maven2").map { case (f, p) => f.toFileRef -> p }
    }.value),
    Universal / mappings ++= Def.uncached(Def.task {
      given FileConverter = fileConverter.value
      directory(republishRepo.value / "lib").map { case (f, p) => f.toFileRef -> p }
    }.value),
    Universal / mappings ++= Def.uncached(Def.task {
      given FileConverter = fileConverter.value
      directory(republishRepo.value / "libexec").map { case (f, p) => f.toFileRef -> p }
    }.value),
    Universal / mappings += Def.uncached(Def.task {
      given FileConverter = fileConverter.value
      (republishRepo.value / "VERSION").toFileRef -> "VERSION"
    }.value),
    // ========
    republishCommandLibs += ("scala" -> List("scala3-interfaces", "scala3-compiler", "scala3-library", "scala-library", "tasty-core", "scala3-repl")),
    republishCommandLibs += ("with_compiler" -> List("scala3-staging", "scala3-tasty-inspector", "scala3-repl", "^!scala3-interfaces", "^!scala3-compiler", "^!scala3-library", "^!scala-library", "^!tasty-core")),
    republishCommandLibs += ("scaladoc" -> List("scala3-interfaces", "scala3-compiler", "scala3-library", "scala-library", "tasty-core", "scala3-tasty-inspector", "scaladoc")),
  )

  lazy val dist = project.asDist
    .settings(packageName := "scala3-" + dottyVersion)
    .settings(
      republishLibexecDir := baseDirectory.value / "libexec",
      republishCoursier +=
        ("coursier.jar" -> s"https://github.com/coursier/coursier/releases/download/v${Dependencies.coursierJarVersion}/coursier.jar"),
      republishLaunchers +=
        ("scala-cli.jar" -> s"https://github.com/VirtusLab/scala-cli/releases/download/v${Dependencies.scalaCliLauncherVersion}/scala-cli.jar"),
    )

  lazy val `dist-mac-x86_64` = project.in(file("dist/mac-x86_64")).asDist
    .settings(packageName := (dist / packageName).value + "-x86_64-apple-darwin")
    .settings(
      republishLibexecDir := (dist / republishLibexecDir).value,
      republishLibexecOverrides += (dist / baseDirectory).value / "libexec-native-overrides",
      republishFetchCoursier := Def.uncached((dist / republishFetchCoursier).value),
      republishLaunchers +=
        ("scala-cli" -> s"gz+https://github.com/VirtusLab/scala-cli/releases/download/v${Dependencies.scalaCliLauncherVersion}/scala-cli-x86_64-apple-darwin.gz")
    )

  lazy val `dist-mac-aarch64` = project.in(file("dist/mac-aarch64")).asDist
    .settings(packageName := (dist / packageName).value + "-aarch64-apple-darwin")
    .settings(
      republishLibexecDir := (dist / republishLibexecDir).value,
      republishLibexecOverrides += (dist / baseDirectory).value / "libexec-native-overrides",
      republishFetchCoursier := Def.uncached((dist / republishFetchCoursier).value),
      republishLaunchers +=
        ("scala-cli" -> s"gz+https://github.com/VirtusLab/scala-cli/releases/download/v${Dependencies.scalaCliLauncherVersion}/scala-cli-aarch64-apple-darwin.gz")
    )

  lazy val `dist-win-x86_64` = project.in(file("dist/win-x86_64")).asDist
    .enablePlugins(WindowsPlugin) // TO GENERATE THE `.msi` installer
    .settings(packageName := (dist / packageName).value + "-x86_64-pc-win32")
    .settings(
      republishLibexecDir := (dist / republishLibexecDir).value,
      republishLibexecOverrides += (dist / baseDirectory).value / "libexec-native-overrides",
      republishFetchCoursier := Def.uncached((dist / republishFetchCoursier).value),
      republishLaunchers +=
        ("scala-cli.exe" -> s"zip+https://github.com/VirtusLab/scala-cli/releases/download/v${Dependencies.scalaCliLauncherVersion}/scala-cli-x86_64-pc-win32.zip!/scala-cli.exe")
    )
    .settings(
      Windows / name := "scala",
      // Windows/packageName feeds the WiX core-feature id: WindowsPlugin truncates
      // the sanitized id to its last 38 chars, and with the default long name
      // (e.g. scala3-3.10.0-RC1-x86_64-pc-win32) the truncation can leave an id
      // starting with a digit, which WiX rejects (error CNDL0014). A short stable
      // name keeps the id legal and version-independent.
      Windows / packageName := "scala3",
      // Windows/version is used to create ProductInfo - it requires a version without any -RC suffixes
      // If not explicitly overridden it would try to use `dottyVersion` assigned to `dist-win-x86_64/version`
      Windows / version    := developedVersion,
      Windows / mappings   := (Universal / mappings).value,
      Windows / packageBin := Def.uncached((Windows / packageBin).dependsOn(republish).value),
      Windows / wixFiles   := Def.uncached((Windows / wixFiles).dependsOn(republish).value),
      // Additional information: https://wixtoolset.org/docs/schema/wxs/package/
      maintainer := "The Scala Programming Language",                             // The displayed maintainer of the package
      packageSummary := s"Scala $dottyVersion",                                   // The displayed name of the package
      packageDescription := """Installer for the Scala Programming Language""",   // The displayed description of the package
      wixProductId := "*",                                                        // Unique ID for each generated MSI; will change for each generated msi
      wixProductUpgradeId := "3E5A1A82-CA67-4353-94FE-5BDD400AF66B",              // Unique ID to identify the package; used to manage the upgrades
      wixProductLicense := Some(dist.base / "LICENSE.rtf")                        // Link to the LICENSE to show during the installation (keep in sync with ../LICENSE)
    )

  lazy val `dist-linux-x86_64` = project.in(file("dist/linux-x86_64")).asDist
    .settings(packageName := (dist / packageName).value + "-x86_64-pc-linux")
    .settings(
      republishLibexecDir := (dist / republishLibexecDir).value,
      republishLibexecOverrides += (dist / baseDirectory).value / "libexec-native-overrides",
      republishFetchCoursier := Def.uncached((dist / republishFetchCoursier).value),
      republishLaunchers +=
        ("scala-cli" -> s"gz+https://github.com/VirtusLab/scala-cli/releases/download/v${Dependencies.scalaCliLauncherVersion}/scala-cli-x86_64-pc-linux.gz")
    )

  lazy val `dist-linux-x86_64-deb` = project.in(file("dist/linux-x86_64-deb")).asDist
    .enablePlugins(DebianPlugin) // TO GENERATE THE `.deb` package
    .settings(packageName := (dist / packageName).value + "-x86_64-pc-linux")
    .settings(
      republishLibexecDir := (dist / republishLibexecDir).value,
      republishLibexecOverrides += (dist / baseDirectory).value / "libexec-native-overrides",
      republishFetchCoursier := Def.uncached((dist / republishFetchCoursier).value),
      republishLaunchers +=
        ("scala-cli" -> s"gz+https://github.com/VirtusLab/scala-cli/releases/download/v${Dependencies.scalaCliLauncherVersion}/scala-cli-x86_64-pc-linux.gz")
    )
    .settings(
      Linux / packageName := "scala3",
      Debian / name       := "scala3",
      // Debian version ordering:
      //   `-` is used for "debian revision", which we're not using, so we replace it
      //   `~` sorts BEFORE empty string (so x.y.z~RC is older than x.y.z)
      //   `+` is just an ordinary character, so we use it instead of `-` when we're not using `~`
      // For reference: https://www.debian.org/doc/debian-policy/ch-controlfields.html#version
      Debian / version := version.value
        .replaceFirst("-RC", "~RC").replaceFirst("-bin-", "~bin-").replace("-", "+"),
      Debian / packageArchitecture := "amd64",
      // java17-runtime-headless - virtual package, satisfied by any existing java 17+ package
      // If it's not available, we try openjdk-17-jre-headless and then openjdk-21-jre-headless (for systems without openjdk 17, e.g. Debian 13 Trixie)
      debianPackageDependencies := Seq("java17-runtime-headless | openjdk-17-jre-headless | openjdk-21-jre-headless"),
      maintainer         := "The Scala Programming Language",
      packageSummary     := s"Scala $dottyVersion",
      packageDescription := "The Scala Programming Language",
      // Emit a fixed-name `scala.deb` so CI can reference it without a glob
      // Debian packaging doesn't seem to respect `artifactPath`
      Debian / packageBin := Def.uncached {
        given FileConverter = fileConverter.value
        val built = (Debian / packageBin).dependsOn(republish).value.toFile
        val fixed = built.getParentFile / "scala.deb"
        IO.copyFile(built, fixed)
        fixed.toFileRef
      },
    )

  lazy val `dist-linux-x86_64-rpm` = project.in(file("dist/linux-x86_64-rpm")).asDist
    .enablePlugins(RpmPlugin) // TO GENERATE THE `.rpm` package
    .settings(packageName := (dist / packageName).value + "-x86_64-pc-linux")
    .settings(
      republishLibexecDir := (dist / republishLibexecDir).value,
      republishLibexecOverrides += (dist / baseDirectory).value / "libexec-native-overrides",
      republishFetchCoursier := Def.uncached((dist / republishFetchCoursier).value),
      republishLaunchers +=
        ("scala-cli" -> s"gz+https://github.com/VirtusLab/scala-cli/releases/download/v${Dependencies.scalaCliLauncherVersion}/scala-cli-x86_64-pc-linux.gz")
    )
    .settings(
      Linux / packageName := "scala3",
      // No `Rpm / name := "scala3"` here unlike debian - the name is derived from packageName
      // RPM version ordering (very similar to Debian):
      //   `-` is used for RPM release/revision, which is set automatically, so we replace it
      //   `~` sorts BEFORE empty string (so x.y.z~RC is older than x.y.z)
      //   `+` is just an ordinary character, so we use it instead of `-` when we're not using `~`
      // For reference: https://rpm.org/docs/6.0.x/man/rpm-version.7
      Rpm / version := version.value
        .replaceFirst("-RC", "~RC").replaceFirst("-bin-", "~bin-").replace("-", "+"),
      Rpm / packageArchitecture := "x86_64",
      rpmVendor  := "The Scala Programming Language",
      rpmLicense := Some("Apache-2.0"),
      rpmAutoreq  := "no",
      rpmAutoprov := "no",
      // `java-headless` for Fedora/RHEL/CentOS, `java-17-headless` for openSUSE
      rpmRequirements := Seq("(java-headless >= 1:17 or java-17-headless)"),
      maintainer         := "The Scala Programming Language",
      packageSummary     := s"Scala $dottyVersion",
      packageDescription := "The Scala Programming Language",
      // Emit a fixed-name `scala.rpm` so CI can reference it without a glob
      Rpm / packageBin / artifactPath := Def.uncached {
        given FileConverter = fileConverter.value
        ((Rpm / target).value / "scala.rpm").toFileRef
      },
      Rpm / packageBin := Def.uncached((Rpm / packageBin).dependsOn(republish).value),
    )

  lazy val `dist-linux-aarch64` = project.in(file("dist/linux-aarch64")).asDist
    .settings(packageName := (dist / packageName).value + "-aarch64-pc-linux")
    .settings(
      republishLibexecDir := (dist / republishLibexecDir).value,
      republishLibexecOverrides += (dist / baseDirectory).value / "libexec-native-overrides",
      republishFetchCoursier := Def.uncached((dist / republishFetchCoursier).value),
      republishLaunchers +=
        ("scala-cli" -> s"gz+https://github.com/VirtusLab/scala-cli/releases/download/v${Dependencies.scalaCliLauncherVersion}/scala-cli-aarch64-pc-linux.gz")
    )

  private def customMimaReportBinaryIssues(issueFilterLocation: String) = mimaReportBinaryIssues := {
    mimaReportBinaryIssues.result.value match {
      case Inc(inc: Incomplete) =>
        streams.value.log.error(s"\nFilters in $issueFilterLocation are used in this check.\n ")
        throw inc
      case Value(v) => v
    }
  }

  implicit class ProjectDefinitions(val project: Project) extends AnyVal {

    def asDist: Project = project
      .enablePlugins(UniversalPlugin, RepublishPlugin)
      .settings(commonBootstrappedSettings)
      .settings(commonDistSettings)
      .dependsOn(
        `scala-library-bootstrapped`,
        `scala3-compiler-bootstrapped`,
        `scala3-interfaces`,
        `scala3-library-bootstrapped`,
        `scala3-repl`,
        `scala3-sbt-bridge-bootstrapped`, // for scala-cli
        `scala3-staging`,
        `scala3-tasty-inspector`,
        `scala3-directives-parser-bootstrapped`,
        scaladoc,
        `tasty-core-bootstrapped`,
      )
      .settings(
        target := baseDirectory.value / "target" // override setting in commonBootstrappedSettings
      )

  }

  /** Helper to validate JAR contents */
  private def validateJarIsEmpty(ref: HashedVirtualFileRef, conv: FileConverter): HashedVirtualFileRef = {
    val jar = conv.toPath(ref).toFile
    val jarFile = new java.util.jar.JarFile(jar)
    try {
      import _root_.scala.jdk.CollectionConverters._
      val nonMetaInfEntries = jarFile.entries().asScala
        .map(_.getName)
        .filterNot(name => name.startsWith("META-INF/") || name == "META-INF")
        .toList

      if (nonMetaInfEntries.nonEmpty) {
        val entriesList = nonMetaInfEntries.take(10).mkString("\n  - ", "\n  - ", "")
        val truncated = if (nonMetaInfEntries.size > 10) s"\n  ... and ${nonMetaInfEntries.size - 10} more" else ""
        sys.error(
          s"""JAR ${jar.getName} should only contain META-INF entries but found ${nonMetaInfEntries.size} other entries:$entriesList$truncated
             |
             |This artifact is intended to be an empty placeholder that only declares dependencies.
             |If you need to add content, please verify this is intentional.""".stripMargin
        )
      }
    } finally jarFile.close()
    ref
  }

  private def automaticModuleNameAttribute(name: String) =
    ManifestAttributes("Automatic-Module-Name" -> name)

  lazy val scala3LibrarySettings = Def.settings(
    Compile / packageBin / packageOptions +=
      automaticModuleNameAttribute(
        s"${dottyOrganization.replaceAll("-", ".")}.${moduleName.value.replaceAll("-", ".")}"
      )
  )

  lazy val scalaLibrarySettings = Def.settings(
    Compile / packageBin / packageOptions +=
      automaticModuleNameAttribute("scala.library")
  )

  /** Settings for projects that should produce empty JARs (only META-INF allowed).
   *  These are dependency placeholder projects like scala3-library-bootstrapped and scala3-library-sjs.
   *  Validates: .jar, -sources.jar, and -javadoc.jar
   */
  lazy val emptyPublishedJarSettings = Def.settings(
    Compile / sources := Seq(),
    Compile / resources := Seq(),
    Test / sources := Seq(),
    Test / resources := Seq(),
    Compile / packageBin := Def.uncached {
      validateJarIsEmpty((Compile / packageBin).value, fileConverter.value)
    },
    Compile / packageSrc := Def.uncached {
      validateJarIsEmpty((Compile / packageSrc).value, fileConverter.value)
    },
    Compile / packageDoc := Def.uncached {
      validateJarIsEmpty((Compile / packageDoc).value, fileConverter.value)
    },
  )
}

object ScaladocConfigs {
  import Build._

  lazy val DefaultGenerationSettings = Def.task {
    ScaladocConfigs0.DefaultGenerationSettings(version.value)
  }

  lazy val Scaladoc = Def.task {
    ScaladocConfigs0.Scaladoc(
      version.value,
      (Compile / classDirectory).value
    )
  }

  lazy val Testcases = Def.task {
    val tastyRoots = (Test / Build.testcasesOutputDir).value
    ScaladocConfigs0.Testcases(version.value, tastyRoots)
  }

  lazy val Scala3 = Def.task {
    ScaladocConfigs0.Scala3(
      version.value,
      (ThisBuild/baseDirectory).value.toPath,
      (`scala-library-bootstrapped` / baseDirectory).value.toPath,
      (`scala-library-bootstrapped` / Compile / products).value.map(_.getAbsolutePath)
    )
  }

}
