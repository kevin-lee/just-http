import ProjectInfo._
import kevinlee.sbt.SbtCommon.crossVersionProps
import just.semver.SemVer
import SemVer.{Major, Minor}

ThisBuild / scalaVersion := props.ProjectScalaVersion
ThisBuild / version := props.ProjectVersion
ThisBuild / organization := props.Org
ThisBuild / developers := List(
  Developer("kevin-lee", "Kevin Lee", "kevin.code@kevinlee.io", url("https://github.com/kevin-lee"))
)
ThisBuild / homepage := Some(url("https://github.com/kevin-lee/just-http"))
ThisBuild / scmInfo :=
  Some(
    ScmInfo(
      url("https://github.com/kevin-lee/just-http"),
      "git@github.com:kevin-lee/just-http.git"
    )
  )

lazy val justHttp = (project in file("."))
  .settings(
    name := props.ProjectName,
    description := "Just HTTP Client for Scala",
    crossScalaVersions := props.CrossScalaVersions,
    licenses += License.MIT,
    console / initialCommands := """import kevinlee.http._"""

    /* Coveralls { */
    ,
    coverageHighlighting := (CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((2, 10)) =>
        false
      case _ =>
        true
    })
    /* } Coveralls */
  )
  .aggregate(core, jdk)

lazy val core = module("core")
  .settings(
    libraryDependencies ++= (
      if (scalaVersion.value.startsWith("3"))
        List.empty
      else
        List(libs.newtype)
    ) ++ libs.extras
  )

lazy val jdk = module("jdk")
  .settings(
    libraryDependencies ++=
      libs.effectieCore ++
        libs.effectieCe2.map(_ % Test) ++
        List(
          libs.extrasTestingToolsEffectie
        )
  )
  .dependsOn(core % props.IncludeTest)

lazy val props = new {

  private val GitHubRepo = findRepoOrgAndName

  val Org      = GitHubRepo.fold("kevin-lee")(_.orgToString)
  val RepoName = GitHubRepo.fold("just-http")(_.nameToString)

  val ProjectName = RepoName

  val ProjectVersion = "0.1.0-SNAPSHOT"

  val ProjectScalaVersion = "2.13.16"

  val CrossScalaVersions: Seq[String] = Seq("2.12.18", ProjectScalaVersion)

  val HedgehogVersion = "0.13.0"

  val NewtypeVersion = "0.4.4"

  val CatsVersion = "2.13.0"

  val ArgonautVersion = "6.3.11"

  val CirceVersion = "0.14.15"

  val EffectieVersion = "2.3.0"

  val ExtrasVersion = "0.50.1"

  val Refined4s = "1.14.1"

  final val IncludeTest = "compile->compile;test->test"
}

lazy val libs = new {

  val hedgehog = List(
    "qa.hedgehog" %% "hedgehog-core"   % props.HedgehogVersion % Test,
    "qa.hedgehog" %% "hedgehog-runner" % props.HedgehogVersion % Test,
    "qa.hedgehog" %% "hedgehog-sbt"    % props.HedgehogVersion % Test
  )

  lazy val newtype = "io.estatico" %% "newtype" % props.NewtypeVersion

  lazy val cats = "org.typelevel" %% "cats-core" % props.CatsVersion

//  lazy val argonaut: ModuleID = "io.argonaut" %% "argonaut" % props.ArgonautVersion

  lazy val circeCore: ModuleID    = "io.circe" %% "circe-core"    % props.CirceVersion
  lazy val circeGeneric: ModuleID = "io.circe" %% "circe-generic" % props.CirceVersion
  lazy val circeParser: ModuleID  = "io.circe" %% "circe-parser"  % props.CirceVersion

  lazy val extrasCirce = "io.kevinlee" %% "extras-circe" % props.ExtrasVersion

  lazy val effectieCore = List(
    "io.kevinlee" %% "effectie-core"   % props.EffectieVersion,
    "io.kevinlee" %% "effectie-syntax" % props.EffectieVersion,
  )

  lazy val effectieCe2 = List(
    "io.kevinlee" %% "effectie-cats-effect2" % props.EffectieVersion
  )

  lazy val extras = List(
    "io.kevinlee" %% "extras-render"    % props.ExtrasVersion,
    "io.kevinlee" %% "extras-cats"      % props.ExtrasVersion,
    "io.kevinlee" %% "extras-type-info" % props.ExtrasVersion
  )

  lazy val refined4sCore         = "io.kevinlee" %% "refined4s-core"          % props.Refined4s
  lazy val refined4sCats         = "io.kevinlee" %% "refined4s-cats"          % props.Refined4s
  lazy val refined4sExtrasRender = "io.kevinlee" %% "refined4s-extras-render" % props.Refined4s

  lazy val extrasTestingToolsEffectie = "io.kevinlee" %% "extras-testing-tools-effectie" % props.ExtrasVersion % Test

}

def prefixName(name: String): String =
  if (name.isEmpty) name else s"${props.ProjectName}-$name"

def module(projectName: String): Project = {
  val prefixedName = prefixName(projectName)
  Project(projectName, file(s"modules/$prefixedName"))
    .settings(
      name := prefixedName
    )
    .settings(
      scalacOptions ++= {
        val scalaSemVer = SemVer.parseUnsafe(scalaVersion.value)
        (scalaSemVer.major, scalaSemVer.minor) match {
          case (SemVer.Major(3), _) =>
            Seq.empty
          case (SemVer.Major(2), SemVer.Minor(mn)) if mn > 12 =>
            Seq("-Ymacro-annotations")
          case (SemVer.Major(2), _) =>
            Seq.empty
          case (_, _) =>
            Seq.empty
        }
      },
      libraryDependencies ++=
        List(libs.cats) ++
          libs.hedgehog ++
//          List(libs.argonaut % Test)
          List(libs.circeCore, libs.circeGeneric, libs.circeParser, libs.extrasCirce).map(_ % Test),
      libraryDependencies := crossVersionProps(Seq.empty, SemVer.parseUnsafe(scalaVersion.value)) {
        case (Major(2), Minor(10), _) =>
          libraryDependencies
            .value
            .filter(module => module.organization != "com.olegpy" && module.name != "better-monadic-for")
        case _ =>
          libraryDependencies.value
      },
      dependencyOverrides ++=
        crossVersionProps(Seq.empty, SemVer.parseUnsafe(scalaVersion.value)) {
          case (Major(2), Minor(10), _) =>
            Seq(
              "org.wartremover" %% "wartremover" % "2.3.7",
//              "io.argonaut"     %% "argonaut"    % "6.2.2" % Test
            ) ++ List(libs.circeCore, libs.circeGeneric, libs.circeParser).map(_ % Test)
          case x =>
            Seq.empty
        },
      Compile / unmanagedSourceDirectories ++= {
        val sharedSourceDir = baseDirectory.value / "src/main"
        if (scalaVersion.value.startsWith("2.12") || scalaVersion.value.startsWith("2.13"))
          Seq(sharedSourceDir / "scala-2.12_2.13")
        else
          Seq.empty
      },
//      Test / unmanagedSourceDirectories ++= {
//        val sharedSourceDir = baseDirectory.value / "src" / "test"
//        if (
//          scalaVersion.value.startsWith("2.12")
//        )
//          Seq(sharedSourceDir / "2.12")
//        else
//          Seq.empty
//      },
      fork := true,
      Compile / compile / wartremoverErrors ++= commonWarts,
      Test / compile / wartremoverErrors ++= commonWarts,
    )
}
