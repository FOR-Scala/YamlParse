ThisBuild / scalaVersion  := "3.10.1"
ThisBuild / organization  := "cua.li.ti"
ThisBuild / description   := "YAML 1.2.2 processor for Scala 3 with FastParse 3"
ThisBuild / version       := "0.3.0"
ThisBuild / versionScheme := Some("early-semver")
ThisBuild / homepage      := Some(uri("https://github.com/FOR-Scala/YamlParse"))
ThisBuild / licenses      := Seq("MIT" -> uri("https://opensource.org/licenses/MIT"))
ThisBuild / scmInfo := Some(
  ScmInfo(
    uri("https://github.com/FOR-Scala/YamlParse"),
    "scm:https://github.com/FOR-Scala/YamlParse.git"
  )
)
ThisBuild / developers := List(
  Developer("Alain-Bearez", "Alain FAGOT BÉAREZ", "", uri("https://github.com/FOR-Scala"))
)
ThisBuild / publishTo := Some("GitHub Package Registry" at "https://maven.pkg.github.com/for-scala/YamlParse")
ThisBuild / credentials ++= {
  sys.env.get("GITHUB_TOKEN")
    .fold(Nil) {
      token =>
        Seq(
          Credentials(
            "GitHub Package Registry",
            "maven.pkg.github.com",
            sys.env.get("GITHUB_ACTOR").get, // will fail loud when not set
            token,
          )
        )
    }
}

lazy val testDependencies = Seq(
      "org.scalameta" %% "munit"       % "1.3.6" % Test,
      // Reference YAML parsers used only by the performance comparison.
      "org.yaml"       % "snakeyaml"   % "2.7"   % Test,
      "org.virtuslab" %% "scala-yaml"  % "0.3.3" % Test,
      "io.kaitai"     %% "kaitai-yaml" % "0.1"   % Test
)

lazy val root = (project in file("."))
  .settings(
    name := "YamlParse",
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "fastparse" % "3.1.1"
    ) ++ testDependencies,
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked",
      // FastParse 3.1.1's P(...) macro inlines the now-deprecated
      // Predef.ArrowAssoc under Scala 3.10; that warning is not from our code.
      "-Wconf:msg=ArrowAssoc:s"
    ),
    Compile / packageDoc / publishArtifact := true,
    Compile / packageSrc / publishArtifact := true
  )
