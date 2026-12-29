// emitsh v1. The compatibility floor is Scala 3.3 LTS (NFR-1); every suite also runs on a current Scala 3.
val scalaLts     = "3.3.9"
val scalaCurrent = "3.9.0"

ThisBuild / scalaVersion       := scalaLts
ThisBuild / crossScalaVersions := Seq(scalaLts, scalaCurrent)
ThisBuild / organization     := "ai.prodeveloper"
ThisBuild / organizationName := "Pawel Panasewicz"
ThisBuild / startYear        := Some(2026)
ThisBuild / licenses         := List("Apache-2.0" -> uri("https://www.apache.org/licenses/LICENSE-2.0"))
ThisBuild / version      := "0.1.0-SNAPSHOT"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-Wunused:all")

/** The AST, the DSL and the compiler. The Scala standard library is its only dependency (NFR-1). */
lazy val emitshCore = (project in file("emitsh-core"))
  .settings(name := "emitsh-core", Compile / scalacOptions += "-Werror")

/** Test helpers for core and for downstream users. It brings no test framework with it. */
lazy val emitshTest = (project in file("emitsh-test"))
  .dependsOn(emitshCore)
  .settings(name := "emitsh-test", Compile / scalacOptions += "-Werror")

/** Core's own suites. They use emitsh-test, which depends on core, so they cannot live inside core:
  * sbt refuses the cycle.
  */
lazy val emitshCoreTests = (project in file("emitsh-core-tests"))
  .dependsOn(emitshCore, emitshTest)
  .settings(
    name           := "emitsh-core-tests",
    publish / skip := true,
    Test / scalacOptions += "-Werror",
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % "3.2.20" % Test,
      // The real compiler, for errors that only its later phases report (VR-1).
      "org.scala-lang" %% "scala3-compiler" % scalaVersion.value % Test,
    ),
  )

/** Benchmark 1. Its script is committed beside its source, for people to read, and a test compares the two. */
lazy val benchmarkLauncher = (project in file("examples/benchmark-launcher"))
  .dependsOn(emitshCore, emitshTest % Test)
  .settings(
    name           := "benchmark-launcher",
    publish / skip := true,
    scalacOptions += "-Werror",
    libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.20" % Test,
    Test / unmanagedResourceDirectories += baseDirectory.value / "generated",
  )

lazy val root = (project in file("."))
  .aggregate(emitshCore, emitshTest, emitshCoreTests, benchmarkLauncher)
  .settings(name := "emitsh", publish / skip := true)
