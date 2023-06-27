logLevel := sbt.Level.Warn

addSbtPlugin("org.foundweekends" % "sbt-bintray"     % "0.5.5")
addSbtPlugin("org.wartremover"   % "sbt-wartremover" % "2.4.2")
addSbtPlugin("org.scoverage"     % "sbt-scoverage"   % "1.6.0")
addSbtPlugin("org.scoverage"     % "sbt-coveralls"   % "1.2.7")

val DevOopsVersion = "2.24.0"
addSbtPlugin("io.kevinlee" % "sbt-devoops-scala"     % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-sbt-extra" % DevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-starter"   % DevOopsVersion)
