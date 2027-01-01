logLevel := sbt.Level.Warn

addSbtPlugin("org.wartremover"   % "sbt-wartremover" % "3.6.1")
addSbtPlugin("org.scoverage"     % "sbt-scoverage"   % "2.4.5")

val DevOopsVersion = "3.9.1"
addSbtPlugin("io.kevinlee" % "sbt-devoops-scala"     % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-github"   % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-sbt-extra" % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-starter"   % DevOopsVersion)
