import sbtcrossproject.CrossPlugin.autoImport.*
import scalanativecrossproject.ScalaNativeCrossPlugin.autoImport.*

ThisBuild / name          := "YamlParse"
ThisBuild / description   := "YAML 1.2.2 processor for Scala 3 with FastParse 3"
ThisBuild / version       := "0.6.0"
ThisBuild / organization  := "cua.li.ti"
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
  "org.scalameta" %% "munit" % "1.3.6" % Test
)

// Reference YAML parsers used only by the performance comparison, which is JVM-only.
lazy val jvmTestDependencies = Seq(
  "org.yaml"       % "snakeyaml"   % "2.7"   % Test,
  "org.virtuslab" %% "scala-yaml"  % "0.3.3" % Test,
  "io.kaitai"     %% "kaitai-yaml" % "0.1"   % Test
)

lazy val yamlparse = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("."))
  .settings(
    scalaVersion := "3.10.1",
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
    publishMavenStyle := true,
    pomIncludeRepository := { _ => false },
    Compile / packageDoc / publishArtifact := true,
    Compile / packageSrc / publishArtifact := true
  )
  .jvmSettings(
    libraryDependencies ++= jvmTestDependencies
  )
  .jsSettings(
    libraryDependencies ++= Seq(
      // java.time is not part of the Scala.js standard library.
      "io.github.cquiroz" %% "scala-java-time"      % "2.6.0",
      "io.github.cquiroz" %% "scala-java-time-tzdb" % "2.6.0"
    )
  )
  .nativeSettings(
    libraryDependencies ++= Seq(
      // java.time is not part of the Scala Native standard library.
      "io.github.cquiroz" %% "scala-java-time"      % "2.6.0",
      "io.github.cquiroz" %% "scala-java-time-tzdb" % "2.6.0"
    )
  )

lazy val yamlparseJVM = yamlparse.jvm
lazy val yamlparseJS  = yamlparse.js
lazy val yamlparseNative = yamlparse.native

lazy val root = (project in file("."))
  .aggregate(yamlparseJVM, yamlparseJS, yamlparseNative)
  .settings(
    publish / skip := true
  )
