import org.scalajs.linker.interface.Report

import scala.sys.process._
import scala.util.Try

ThisBuild / scalaVersion         := "2.13.17"
ThisBuild / description          := "Salesforce Apex static analysis toolkit"
ThisBuild / organization         := "io.github.apex-dev-tools"
ThisBuild / organizationHomepage := Some(url("https://github.com/apex-dev-tools/apex-ls"))
ThisBuild / homepage             := Some(url("https://github.com/apex-dev-tools/apex-ls"))
ThisBuild / licenses := List(
  "BSD-3-Clause" -> url("https://opensource.org/licenses/BSD-3-Clause")
)
ThisBuild / developers := List(
  Developer(
    "apexdevtools",
    "Apex Dev Tools Team",
    "apexdevtools@gmail.com",
    url("https://github.com/apex-dev-tools")
  )
)
ThisBuild / versionScheme          := Some("strict")
ThisBuild / resolvers += Resolver.mavenLocal
ThisBuild / resolvers += Resolver.sonatypeCentralSnapshots

lazy val build      = taskKey[File]("Build artifacts")
lazy val pack       = inputKey[Unit]("Publish specific local version")
lazy val npmInstall = taskKey[Unit]("Install Node modules for Scala.js tasks")
lazy val batchDistributionTest = taskKey[Unit]("Test the packaged JVM batch dispatcher")
lazy val Dev        = config("dev") extend Compile

// Don't publish root
publish / skip := true

// Limit to sequential test for both cross projects
Global / concurrentRestrictions += Tags.limit(Tags.Test, 1)

lazy val apexls = crossProject(JSPlatform, JVMPlatform)
  .in(file("."))
  .configs(Dev)
  .settings(
    name := "apex-ls",
    scalacOptions += "-deprecation",
    libraryDependencies ++= Seq(
      "io.github.apex-dev-tools" %%% "outline-parser"                         % "2.2.0",
      "com.github.nawforce"      %%% "scala-json-rpc"                         % "1.1.0",
      "com.github.nawforce"      %%% "scala-json-rpc-upickle-json-serializer" % "1.1.0",
      "com.lihaoyi"              %%% "upickle"                                % "1.2.0",
      "com.lihaoyi"              %%% "mainargs"                               % "0.5.4",
      "org.scalatest"            %%% "scalatest"                              % "3.2.0"    % Test,
      "org.scalacheck"           %%% "scalacheck"                             % "1.18.1"   % Test,
      "org.scalatestplus"        %%% "scalacheck-1-18"                        % "3.2.19.0" % Test
    )
  )
  .jvmSettings(
    javacOptions ++= Seq("--release", "8"),
    scalacOptions ++= Seq("-release", "8"),
    build := buildJVM.value,
    batchDistributionTest := testBatchDistribution(
      build.value,
      crossTarget.value,
      streams.value.log
    ),
    Test / fork := true,
    Test / javaOptions ++= enableNativeAccessForJdk24Plus.value,
    libraryDependencies ++= Seq(
      "org.scala-lang.modules"  %% "scala-xml"                      % "1.3.0",
      "org.scala-lang.modules"  %% "scala-parallel-collections"     % "1.0.0",
      "org.scala-js"            %% "scalajs-stubs"                  % "1.0.0",
      "io.github.apex-dev-tools" % "apex-parser"                    % "6.0.0-beta.1",
      "io.github.apex-dev-tools" % "vf-parser"                      % "2.0.0",
      "io.github.apex-dev-tools" % "sobject-types"                  % "68.0.0",
      "io.github.apex-dev-tools" % "standard-types"                 % "68.0.0",
      "io.methvin"              %% "directory-watcher-better-files" % "0.18.0",
      "com.github.nawforce"      % "uber-apex-jorje"                % "1.0.0" % Test,
      "com.google.jimfs"         % "jimfs"                          % "1.1"   % Test
    ),
    packageOptions += Package.ManifestAttributes(
      "Class-Path" -> (Compile / dependencyClasspath).value.files.map(_.getName.trim).mkString(" "),
      "Implementation-Build" -> java.time.Instant.now().toEpochMilli.toString
    )
  )
  .jsSettings(
    build                    := buildJs(Compile / fullLinkJS).value,
    Dev / build              := buildJs(Compile / fastLinkJS).value,
    Test / parallelExecution := false,
    npmInstall               := syncNodeModules.value,
    Test / test              := (Test / test).dependsOn(npmInstall).value,
    Test / testOnly          := (Test / testOnly).dependsOn(npmInstall).evaluated,
    Test / testQuick         := (Test / testQuick).dependsOn(npmInstall).evaluated,
    libraryDependencies ++= Seq("net.exoego" %%% "scala-js-nodejs-v14" % "0.12.0"),
    scalaJSUseMainModuleInitializer := false,
    scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) }
  )

lazy val buildJVM = Def.task {
  val targetDir = crossTarget.value
  val targetJar = (Compile / Keys.`package`).value

  // Delete extra jars from target dir
  IO.delete((targetDir * "*.jar").get().filterNot(_.equals(targetJar)))

  // Copy jar deps to target for easier testing
  val files = (Compile / dependencyClasspath).value.files map { f =>
    f -> targetDir / f.getName
  }
  IO.copy(files, CopyOptions().withOverwrite(true))

  targetJar
}

def buildJs(jsTask: TaskKey[Attributed[Report]]): Def.Initialize[Task[File]] = Def.task {
  // Depends on scalaJS fast/full linker output
  jsTask.value

  val targetDir  = crossTarget.value
  val targetFile = (jsTask / scalaJSLinkerOutputDirectory).value / "main.js"
  val npmDir     = baseDirectory.value / "npm"

  IO.createDirectory(npmDir / "lib")
  IO.copyFile(targetFile, npmDir / "lib/apex-ls.js")

  syncNodeModules.value

  targetFile
}

def testBatchDistribution(targetJar: File, targetDir: File, log: Logger): Unit = {
  val javaName = if (scala.util.Properties.isWin) "java.exe" else "java"
  val javaExecutable = file(sys.props("java.home")) / "bin" / javaName
  IO.withTemporaryDirectory { temporaryDirectory =>
    val workspace = temporaryDirectory / "workspace with spaces"
    IO.createDirectory(workspace)
    IO.write(
      workspace / "sfdx-project.json",
      """{"packageDirectories":[{"path":".","default":true}],"namespace":""}"""
    )
    val commands = Seq(
      "ping"              -> "{}",
      "dependency-report" -> "{\"nodes\":[]}",
      "dependency-counts" -> "{\"counts\":[]}",
      "dependency-bombs"  -> "{\"bombs\":[]}",
      "test-classes"      -> "{\"testClasses\":[]}"
    )
    commands.foreach { case (batchCommand, result) =>
      val stdout = new StringBuilder
      val stderr = new StringBuilder
      val command = Seq(
        javaExecutable.getAbsolutePath,
        "-cp",
        (targetDir / "*").getAbsolutePath,
        "io.github.apexdevtools.apexls.Batch",
        batchCommand,
        "--workspace",
        workspace.getAbsolutePath,
        "--no-cache"
      ) ++ (if (batchCommand == "test-classes") Seq("--mode", "all") else Seq.empty)
      val logger = ProcessLogger(stdout append _ append '\n', stderr append _ append '\n')
      val status = Process(command) ! logger
      val expected =
        s"""{"protocolVersion":1,"command":"$batchCommand","ok":true,"result":$result,"error":null}"""
      if (status != 0 || stdout.toString.trim != expected) {
        sys.error(
          s"Packaged batch dispatcher failed (status $status, jar $targetJar): " +
            s"stdout=${stdout.toString.trim}, stderr=${stderr.toString.trim}"
        )
      }
    }
  }
  log.info("Packaged JVM batch commands passed wildcard-classpath execution")
}

def syncNodeModules: Def.Initialize[Task[Unit]] = Def.task {
  val log        = streams.value.log
  val npmDir     = baseDirectory.value / "npm"
  val targetDir  = crossTarget.value
  val lockFile   = npmDir / "package-lock.json"
  val nodeDir    = npmDir / "node_modules"
  val exec       = run(log)(_, _)
  val needInstall =
    !nodeDir.exists() || (lockFile.exists() && lockFile.lastModified() > nodeDir.lastModified())

  if (needInstall) {
    exec("npm ci", npmDir)
  }

  val packageJson = npmDir / "package.json"
  if (packageJson.exists()) {
    IO.copyFile(packageJson, targetDir / "package.json")
  }
  if (lockFile.exists()) {
    IO.copyFile(lockFile, targetDir / "package-lock.json")
  }

  IO.delete(targetDir / "node_modules")
  if (nodeDir.exists()) {
    IO.copyDirectory(nodeDir, targetDir / "node_modules", CopyOptions().withOverwrite(true))
  } else {
    log.warn("npm node_modules directory not found after installation")
  }
}

// Command to do a local release under a specific version
// Defaults to last reachable tag (ignoring current commit) or 0.0.0
// e.g. sbt "pack 1.2.3-SNAPSHOT" / sbt pack
pack := {
  import sbt.complete.Parsers.spaceDelimited
  val args: Seq[String] = spaceDelimited("<arg>").parsed
  val v                 = args.headOption.getOrElse(previousStableVersion.value.getOrElse("0.0.0"))

  val newState =
    Project.extract(state.value).appendWithoutSession(Seq(ThisBuild / version := v), state.value)
  val proj = Project.extract(newState)

  proj.runTask(apexls.jvm / publishLocal, newState)
  proj.runTask(apexls.js / publishLocal, newState)
}

// Run a command and log to provided logger
def run(log: ProcessLogger)(cmd: String, cwd: File): Unit = {
  val shell: Seq[String] =
    if (sys.props("os.name").contains("Windows")) Seq("cmd", "/c") else Seq("bash", "-c")
  val exitCode = Process(shell :+ cmd, cwd) ! log
  if (exitCode > 0) {
    log.err(s"Process exited with non-zero exit code: $exitCode")
    sys.exit(exitCode)
  }
}

def enableNativeAccessForJdk24Plus: Def.Initialize[Seq[String]] = Def.setting {
  sys.props
    .get("java.specification.version")
    .flatMap(javaMajorVersion)
    .filter(_ >= 24)
    .fold(Seq.empty[String])(_ => Seq("--enable-native-access=ALL-UNNAMED"))
}

def javaMajorVersion(version: String): Option[Int] = {
  val parts = version.split("[._-]")
  parts.headOption.flatMap {
    case "1" => parts.lift(1).flatMap(part => Try(part.toInt).toOption)
    case part => Try(part.toInt).toOption
  }
}
