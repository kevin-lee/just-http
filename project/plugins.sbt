logLevel := sbt.Level.Warn

addSbtPlugin("org.wartremover"   % "sbt-wartremover" % "3.4.0")
addSbtPlugin("org.scoverage"     % "sbt-scoverage"   % "2.0.8")

val DevOopsVersion = "3.3.2"
addSbtPlugin("io.kevinlee" % "sbt-devoops-scala"     % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-github"   % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-sbt-extra" % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-starter"   % DevOopsVersion)
