val onlyPackage = sys.env.get("ONLY_PACKAGE")
def isOtherYear(file: File) = onlyPackage.exists { only =>
  val dir = file.getParentFile.getName
  dir.startsWith("year") && dir != only
}
def isUnusedLibTest(file: File) =
  onlyPackage.exists(_ != "lib") && file.getPath.contains("/src/test/scala/org/lemon/advent/lib/")
val skipOtherYears = Seq(
  unmanagedSources ~= (_.filterNot(isOtherYear)),
  unmanagedResources / excludeFilter ~= (_ || new SimpleFileFilter(isOtherYear)),
)

lazy val advent = (project in file("."))
  .enablePlugins(JmhPlugin)
  .settings(
    scalaVersion := "3.10.1",
    scalacOptions ++= Seq("-language:implicitConversions"),
    // scalacOptions ++= Seq("-rewrite", "-source:future-migration"),
    Compile / run / mainClass := Some("org.lemon.advent.setup"),
    Compile / sourceGenerators += Def.task {
      val root = (Compile / scalaSource).value
      val lib = (root / "org" / "lemon" / "advent" / "lib" ** "*.scala").get()
      specialize.generate(root, lib, (Compile / sourceManaged).value)
    }.taskValue,
    libraryDependencies += "org.scala-lang.modules" %% "scala-parallel-collections" % "1.3.0",
    libraryDependencies += "com.softwaremill.sttp.client4" %% "core" % "4.2.0",
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-core" % "0.14.17",
      "io.circe" %% "circe-generic" % "0.14.17",
      "io.circe" %% "circe-parser" % "0.14.17"
    ),
    libraryDependencies += "com.google.ortools" % "ortools-java" % "9.15.6755",
    libraryDependencies += "org.scalacheck" %% "scalacheck" % "1.20.0" % Test,
    libraryDependencies += "org.scalatestplus" %% "scalacheck-1-19" % "3.2.20.0" % Test,
    libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.20" % Test,
    Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-oDF"),
    Test / parallelExecution := false,
    Test / logBuffered := false,
    coverageExcludedPackages := "org\\.lemon\\.advent\\.(?!lib(\\.|$)).*;org\\.lemon\\.advent\\.lib\\.Bench",
    strykerMutate := Seq("src/main/scala/org/lemon/advent/lib/**/*.scala", "!**/lib/bench.scala"),
    strykerTestFilter := Seq("org.lemon.advent.lib.*"),
    strykerExcludedMutations := Seq("StringLiteral"),
    strykerConcurrency := 2,
  )
  .settings(inConfig(Compile)(skipOtherYears), inConfig(Test)(skipOtherYears))
  .settings(Test / unmanagedSources ~= (_.filterNot(isUnusedLibTest)))

addCommandAlias("libCoverage", "; coverage; testOnly org.lemon.advent.lib.*; coverageReport; coverageOff")
addCommandAlias("libStryker", """; set Test / javaOptions += "-Xmx1g"; stryker; session clear-all""")
