logLevel := sbt.Level.Warn

addSbtPlugin("org.wartremover"   % "sbt-wartremover" % "3.4.0")
addSbtPlugin("org.scoverage"     % "sbt-scoverage"   % "2.4.4")

val DevOopsVersion = "3.5.0"
addSbtPlugin("io.kevinlee" % "sbt-devoops-scala"     % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-github"   % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-sbt-extra" % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-starter"   % DevOopsVersion)
