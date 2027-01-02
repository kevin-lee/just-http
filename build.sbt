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
        List(
          libs.refined4sCore,
          libs.refined4SRefinedCompatScala3,
        )
      else
        List(
          libs.newtype,
          libs.refined4SRefinedCompatScala2,
        )
    ) ++ libs.extras
  )

lazy val jdk = module("jdk")
  .settings(
    libraryDependencies ++=
      libs.effectieCore ++
        libs.effectieCe2.map(_ % Test) ++
        List(
          libs.icu4j,
          libs.extrasTestingToolsEffectie,
        )
  )
  .dependsOn(core % props.IncludeTest)

def prefixName(name: String): String =
  if (name.isEmpty) name else s"${props.ProjectName}-$name"

def module(projectName: String): Project = {
  val prefixedName = prefixName(projectName)
  Project(projectName, file(s"modules/$prefixedName"))
    .settings(
      name := prefixedName,
      crossScalaVersions := props.CrossScalaVersions,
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
      // The constructors of URL are deprecated since Java 20. @nowarn does not work here, because it is an error
      // with an older Java, where it is unused. WartRemover still reports each use of these constructors.
      scalacOptions += "-Wconf:msg=constructor URL in class URL is deprecated:s",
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
