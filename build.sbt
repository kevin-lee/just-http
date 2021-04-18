import ProjectInfo._
import kevinlee.sbt.SbtCommon.crossVersionProps
import just.semver.SemVer
import SemVer.{Major, Minor}

val ProjectScalaVersion: String = "2.13.5"
val CrossScalaVersions: Seq[String] = Seq("2.10.7", "2.11.12", "2.12.13", ProjectScalaVersion)

val hedgehogVersion4Scala2_10 = "7bd29241fababd9a3e954fd38083ed280fc9e4e8"
val hedgehogVersion = "0.6.5"
val hedgehogRepo: MavenRepository =
  "bintray-scala-hedgehog" at "https://dl.bintray.com/hedgehogqa/scala-hedgehog"

def hedgehogLibs(version: String): Seq[ModuleID] = Seq(
    "qa.hedgehog" %% "hedgehog-core" % version % Test
  , "qa.hedgehog" %% "hedgehog-runner" % version % Test
  , "qa.hedgehog" %% "hedgehog-sbt" % version % Test
)

val justFp: ModuleID = "io.kevinlee" %% "just-fp-core" % "1.4.0"

val argonaut: ModuleID = "io.argonaut" %% "argonaut" % "6.2.3"

ThisBuild / scalaVersion     := ProjectScalaVersion
ThisBuild / version          := ProjectVersion
ThisBuild / organization     := "io.kevinlee"
ThisBuild / developers   := List(
    Developer("Kevin-Lee", "Kevin Lee", "kevin.code@kevinlee.io", url("https://github.com/Kevin-Lee"))
  )
ThisBuild / homepage := Some(url("https://github.com/Kevin-Lee/just-http"))
ThisBuild / scmInfo :=
  Some(ScmInfo(
    url("https://github.com/Kevin-Lee/just-http")
  , "git@github.com:Kevin-Lee/just-http.git"
  ))

lazy val justHttp = (project in file("."))
  .settings(
    name := "just-http"
  , description  := "Just HTTP Client for Scala"
  , crossScalaVersions := CrossScalaVersions
  , addCompilerPlugin("com.olegpy" %% "better-monadic-for" % "0.3.1")
  , reporterConfig := reporterConfig.value
    .withColumnNumbers(true)
    .withSourcePathColor(scala.Console.MAGENTA + scala.Console.UNDERLINED)
  , resolvers ++= Seq(hedgehogRepo)
  , libraryDependencies ++= (SemVer.parseUnsafe(scalaVersion.value) match {
      case SemVer(SemVer.Major(2), SemVer.Minor(10), _, _, _) =>
        hedgehogLibs(hedgehogVersion4Scala2_10)
      case _ =>
        hedgehogLibs(hedgehogVersion)
    }) ++ Seq(justFp, argonaut % Test)
  , libraryDependencies := crossVersionProps(Seq.empty, SemVer.parseUnsafe(scalaVersion.value)) {
      case (Major(2), Minor(10), _) =>
        libraryDependencies.value.filter(
          module => module.organization != "com.olegpy" && module.name != "better-monadic-for"
        )
      case _ =>
        libraryDependencies.value
    }
  , dependencyOverrides ++=
      crossVersionProps(Seq.empty, SemVer.parseUnsafe(scalaVersion.value)) {
        case (Major(2), Minor(10), _) =>
          Seq(
              "org.wartremover" %% "wartremover" % "2.3.7"
            , "io.argonaut" %% "argonaut" % "6.2.2" % Test
            )
        case x =>
          Seq.empty
      }
  , Compile / unmanagedSourceDirectories ++= {
      val sharedSourceDir = (ThisBuild / baseDirectory).value / "src/main"
      if (scalaVersion.value.startsWith("2.10") || scalaVersion.value.startsWith("2.11"))
        Seq(sharedSourceDir / "scala-2.10_2.11")
      else if (scalaVersion.value.startsWith("2.12") || scalaVersion.value.startsWith("2.13"))
        Seq(sharedSourceDir / "scala-2.12_2.13")
      else
        Seq()
    }
  , Test / unmanagedSourceDirectories ++= {
      val sharedSourceDir = (ThisBuild / baseDirectory).value / "src" / "test"
      if (scalaVersion.value.startsWith("2.10") ||
          scalaVersion.value.startsWith("2.11") ||
          scalaVersion.value.startsWith("2.12"))
        Seq(sharedSourceDir / "scala-2.10_2.12")
      else
        Seq()
    }
  , fork := true
  , Compile / compile / wartremoverErrors ++= commonWarts
  , Test / compile / wartremoverErrors ++= commonWarts
  , testFrameworks ++= Seq(TestFramework("hedgehog.sbt.Framework"))

  /* Bintray { */
  , bintrayPackageLabels := Seq("Scala", "HTTP", "HTTP Client")
  , bintrayVcsUrl := Some("""git@github.com:Kevin-Lee/just-http.git""")
  , licenses += ("MIT", url("http://opensource.org/licenses/MIT"))
  /* } Bintray */

  , console / initialCommands := """import kevinlee.http._"""

  /* Coveralls { */
  , coverageHighlighting := (CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((2, 10)) =>
        false
      case _ =>
        true
    })
  /* } Coveralls */

  )

