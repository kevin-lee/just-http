import sbt._

object Deps {

  val hedgehogVersion = "6dba7c9ba065e423000e9aa2b6981ce3d70b74cb"
  val hedgehogRepo: MavenRepository =
    "bintray-scala-hedgehog" at "https://dl.bintray.com/hedgehogqa/scala-hedgehog"

  val hedgehogLibs: Seq[ModuleID] = Seq(
      "hedgehog" %% "hedgehog-core" % hedgehogVersion % Test
    , "hedgehog" %% "hedgehog-runner" % hedgehogVersion % Test
    , "hedgehog" %% "hedgehog-sbt" % hedgehogVersion % Test
    )

  val kevinsRepo: Resolver = "Just Repo" at "https://dl.bintray.com/kevinlee/maven"

  val justFp: ModuleID = "kevinlee" %% "just-fp" % "1.3.1"

  val argonaut: ModuleID = "io.argonaut" %% "argonaut" % "6.2.3"

  val wartRemover: ModuleID = "org.wartremover" % "sbt-wartremover" % "2.2.1"

  val scoverage: ModuleID = "org.scoverage" % "sbt-scoverage" % "1.5.1"

}
