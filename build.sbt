import ProjectInfo._
import kevinlee.sbt.SbtCommon.crossVersionProps
import kevinlee.semver.{Major, Minor, SemanticVersion}
import org.scoverage.coveralls.Imports.CoverallsKeys._

ThisBuild / scalaVersion     := ProjectScalaVersion
ThisBuild / version          := ProjectVersion
ThisBuild / organization     := "kevinlee"

lazy val root = (project in file("."))
  .settings(
    name := "just-http"
  , description  := "Just HTTP Client for Scala"
  , developers   := List(
    Developer("Kevin-Lee", "Kevin Lee", "kevin.code@kevinlee.io", url("https://github.com/Kevin-Lee"))
  )
  , crossScalaVersions := CrossScalaVersions
  , fork := true
  , scalacOptions :=
    crossVersionProps(Seq.empty, SemanticVersion.parseUnsafe(scalaVersion.value)) {
      case (Major(2), Minor(12)) =>
        scalacOptions.value ++ commonScalacOptions
      case (Major(2), Minor(11)) =>
        (scalacOptions.value ++ commonScalacOptions).filter(_ != "-Ywarn-unused-import")
      case _ =>
        (scalacOptions.value ++ commonScalacOptions)
          .filter(option =>
            option != "-Ywarn-unused-import" && option != "-Ywarn-numeric-widen"
          )
    }.distinct
  , wartremoverErrors in (Compile, compile) ++= commonWarts
  , wartremoverErrors in (Test, compile) ++= commonWarts
  , resolvers ++= Seq(Deps.hedgehogRepo, Deps.kevinsRepo)
  , libraryDependencies ++= Deps.hedgehogLibs ++ Seq(Deps.justFp)
  , dependencyOverrides ++= crossVersionProps(Seq.empty[ModuleID], SemanticVersion.parseUnsafe(scalaVersion.value)) {
      case (Major(2), Minor(10)) =>
        Seq("org.wartremover" %% "wartremover" % "2.3.7")
      case x =>
        Seq.empty
    }
  , testFrameworks ++= Seq(TestFramework("hedgehog.sbt.Framework"))

  /* GitHub Release { */
  , gitTagFrom := "master"
  /* } GitHub Release */

  /* Bintray { */
  , bintrayPackageLabels := Seq("Scala", "HTTP", "HTTP Client")
  , bintrayVcsUrl := Some("""git@github.com:Kevin-Lee/just-http.git""")
  , licenses += ("MIT", url("http://opensource.org/licenses/MIT"))
  /* } Bintray */

  , initialCommands in console := """import kevinlee.http._"""

  /* Coveralls { */
  , coverageHighlighting := (CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((2, 10)) =>
        false
      case _ =>
        true
    })
  , coverallsTokenFile := Option(s"""${Path.userHome.absolutePath}/.coveralls-credentials""")
  /* } Coveralls */

  )

