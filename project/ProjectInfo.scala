import sbt.*
import devoops.DevOopsGitHubPlugin.autoImport.*
import kevinlee.sbt.SbtCommon.crossVersionProps
import just.semver.SemVer
import SemVer.{Major, Minor}

import wartremover.WartRemover.autoImport.{Wart, Warts}

/** @author Kevin Lee
  * @since 2018-05-21
  */
object ProjectInfo {

  val commonWarts: Seq[wartremover.Wart] =
    Warts.allBut(
      Wart.DefaultArguments,
      Wart.Overloading,
      Wart.Any,
      Wart.Nothing,
      Wart.NonUnitStatements,
      Wart.ImplicitConversion,
      Wart.ImplicitParameter,
      Wart.TripleQuestionMark,
    )

  object props {

    private val GitHubRepo = findRepoOrgAndName

    val Org      = GitHubRepo.fold("kevin-lee")(_.orgToString)
    val RepoName = GitHubRepo.fold("just-http")(_.nameToString)

    val ProjectName = RepoName

    val ProjectVersion = "0.1.0-SNAPSHOT"

    val ProjectScalaVersion = "3.9.0"

    val CrossScalaVersions: Seq[String] = Seq(ProjectScalaVersion, "2.13.18", "2.12.20")

    val HedgehogVersion = "0.16.0"

    val NewtypeVersion = "0.4.4"

    val CatsVersion = "2.13.0"

    val ArgonautVersion = "6.3.11"

    val CirceVersion = "0.14.17"

    val EffectieVersion = "2.5.0"

    val ExtrasVersion = "0.57.0"

    val Refined4s = "1.21.0"

    val Icu4jVersion = "79.1"

    final val IncludeTest = "compile->compile;test->test"
  }

  object libs {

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

    lazy val refined4SRefinedCompatScala2 = "io.kevinlee" %% "refined4s-refined-compat-scala2" % props.Refined4s
    lazy val refined4SRefinedCompatScala3 = "io.kevinlee" %% "refined4s-refined-compat-scala3" % props.Refined4s

    lazy val icu4j = "com.ibm.icu" % "icu4j" % props.Icu4jVersion

    lazy val extrasTestingToolsEffectie = "io.kevinlee" %% "extras-testing-tools-effectie" % props.ExtrasVersion % Test

  }
}
