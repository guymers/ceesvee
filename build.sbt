import com.typesafe.tools.mima.core.*
import sbt.librarymanagement.ModuleFilter
import xsbti.HashedVirtualFileRef

// format: off

val catsVersion = "2.13.0"
val fs2Version = "3.16.0"
val zioVersion = "2.1.27"

organization := "io.github.guymers"
homepage := Some(uri("https://github.com/guymers/ceesvee"))
licenses := List(License.MIT)
developers := List(
  Developer("guymers", "Sam Guymer", "@guymers", uri("https://github.com/guymers"))
)
ThisBuild / scmInfo := Some(ScmInfo(uri("https://github.com/guymers/ceesvee"), "git@github.com:guymers/ceesvee.git"))

scalaVersion := "3.3.9"
versionScheme := Some("pvp")

// need to stay on an LTS version (key referenced by name so the sbt-updates plugin doesn't need to be enabled)
SettingKey[ModuleFilter]("dependencyUpdatesFilter") := moduleFilter() - moduleFilter(organization = "org.scala-lang", name = "scala3-library")
Global / excludeLintKeys += SettingKey[ModuleFilter]("dependencyUpdatesFilter")

scalacOptions ++= Seq(
  "-deprecation",
  "-encoding", "UTF-8",
  "-explain",
  "-explain-types",
  "-feature",
  "-release", "21",
  "-source:future",
  "-unchecked",
  "-Wconf:name=PatternMatchExhaustivity:error",
  "-Wnonunit-statement",
  "-Wunused:all",
  "-Wvalue-discard",
)

// Maven Central requires a javadoc jar for each published module. Publish an empty jar instead of
// the ~2.1 MB of scaladoc per release: this saves upload quota and IDEs take scaladoc from the
// sources jar anyway.
Compile / packageDoc / mappings := Seq.empty

Compile / console / scalacOptions ~= filterScalacConsoleOpts
Test / console / scalacOptions ~= filterScalacConsoleOpts

def filterScalacConsoleOpts(options: Seq[String]) = {
  options.filterNot { opt =>
    opt == "-Xfatal-warnings" || opt.startsWith("-Xlint") || opt.startsWith("-W")
  }
}

lazy val wartremoverSettings = Seq(
  Compile / compile / wartremoverErrors := Warts.all,
  Compile / compile / wartremoverErrors --= Seq(
    Wart.Any,
    Wart.Equals,
    Wart.FinalCaseClass,
    Wart.ImplicitParameter,
    Wart.Nothing,
  ),
  Test / compile / wartremoverErrors := Seq(
    Wart.NonUnitStatements,
    Wart.Null,
    Wart.Return,
  ),
)

lazy val zioTestSettings = Seq(
  libraryDependencies ++= Seq(
    "dev.zio" %% "zio-test" % zioVersion % Test,
    "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
  ),
)

def proj(name: String, dir: Option[String]) =
  Project(name, file(dir.map(d => s"$d/$name").getOrElse(name)))
    .settings(moduleName := s"ceesvee-$name")
    .settings(wartremoverSettings)

def module(name: String) = proj(name, Some("modules"))
  .settings(zioTestSettings)
  .settings(
    mimaPreviousArtifacts := previousStableVersion.value.map(organization.value %% moduleName.value % _).toSet,
  )

lazy val ceesvee = project.in(file("."))
  .settings(wartremoverSettings)
  .settings(publish / skip := true)
  .aggregate(
    core, fs2, zio,
    benchmark,
  )
  .disablePlugins(MimaPlugin)

lazy val core = module("core")
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core" % catsVersion % Optional,
      "org.typelevel" %% "cats-laws" % catsVersion % Test,
      "org.typelevel" %% "discipline-munit" % "2.0.0" % Test,
    ),
    mimaBinaryIssueFilters ++= Seq(
      // sealed traits changed from `override val toString` to `override def toString`; no external subclasses can exist
      ProblemFilters.exclude[DirectMissingMethodProblem](
        "ceesvee.CsvRecordDecoder#Errors#Error.$init$(ceesvee.CsvRecordDecoder#Errors#Error)Unit",
      ),
      ProblemFilters.exclude[DirectMissingMethodProblem](
        "ceesvee.CsvRecordDecoder#Errors#Field.$init$(ceesvee.CsvRecordDecoder#Errors#Field)Unit",
      ),
    ),
  )

lazy val fs2 = module("fs2")
  .settings(
    libraryDependencies ++= Seq(
      "co.fs2" %% "fs2-core" % fs2Version,
      "dev.zio" %% "zio-interop-cats" % "23.1.0.15" % Test,
    ),
  )
  .dependsOn(core % "compile->compile;test->test")

lazy val zio = module("zio")
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio" % zioVersion,
      "dev.zio" %% "zio-streams" % zioVersion,
    ),
  )
  .dependsOn(core % "compile->compile;test->test")

lazy val benchmark = proj("benchmark", None)
  .settings(publish / skip := true)
  .settings(
    libraryDependencies ++= Seq(
      "com.univocity" % "univocity-parsers" % "2.9.1",
      "com.github.tototoshi" %% "scala-csv" % "2.0.0",
    ),
  )
  .dependsOn(core)
  .enablePlugins(JmhPlugin)
  .disablePlugins(MimaPlugin, WartRemover)

Global / excludeLintKeys += benchmark / Compile / compile / wartremoverErrors

lazy val testDataResourceDirectory = settingKey[File]("Directory for downloaded real-world test data files")
lazy val testDataResources = taskKey[Seq[HashedVirtualFileRef]]("Downloaded real-world test data files")

ThisBuild / testDataResourceDirectory := rootOutputDirectory.value.resolve("test-data-resources").toFile

ThisBuild / testDataResources := Def.cachedTask {
  val converter = fileConverter.value
  val s = streams.value

  val dir = (ThisBuild / testDataResourceDirectory).value
  val files = TestFiles.Csv.toSeq.map { case (f, (url, hash)) =>
    val file = dir / "csv" / f
    TestFiles.download(s.log, file, url, hash)
    file
  } ++ TestFiles.Tsv.map { case (f, (url, hash)) =>
    val file = dir / "tsv" / f
    TestFiles.download(s.log, file, url, hash)
    file
  }

  files.map { file =>
    val vf = converter.toVirtualFile(file.toPath)
    Def.declareOutput(vf)
    vf: HashedVirtualFileRef
  }
}.value

lazy val tests = proj("tests", None)
  .settings(publish / skip := true)
  .settings(zioTestSettings)
  .settings(
    libraryDependencies ++= Seq(
      "co.fs2" %% "fs2-io" % fs2Version % Test,
    ),
    Test / resourceGenerators += Def.task {
      val converter = fileConverter.value
      (ThisBuild / testDataResources).value.map(vf => converter.toPath(vf).toFile)
    }.taskValue,
    Test / managedResourceDirectories := Seq((ThisBuild / testDataResourceDirectory).value),
  )
  .dependsOn(core, fs2, zio)
  .disablePlugins(MimaPlugin)
