addSbtPlugin("com.timushev.sbt" % "sbt-updates" % "0.7.1")
addSbtPlugin("com.github.sbt" % "sbt-jmh" % "0.4.9")
addSbtPlugin("org.scalameta" % "sbt-scalafmt" % "2.6.2")
addSbtPlugin("org.scoverage" % "sbt-scoverage" % "2.4.5")
addSbtPlugin("io.stryker-mutator" % "sbt-stryker4s" % "1.1.2")

libraryDependencies += "org.scalameta" %% "scalameta" % "4.17.4"
Compile / unmanagedSourceDirectories += baseDirectory.value / "specialize"
