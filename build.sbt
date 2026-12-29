// emitsh v1. The compatibility floor is Scala 3.3 LTS (NFR-1); every suite also runs on a current Scala 3.
val scalaLts     = "3.3.9"
val scalaCurrent = "3.9.0"

ThisBuild / scalaVersion       := scalaLts
ThisBuild / crossScalaVersions := Seq(scalaLts, scalaCurrent)
ThisBuild / organization       := "ai.prodeveloper"
ThisBuild / organizationName   := "Pawel Panasewicz"
ThisBuild / startYear          := Some(2026)
ThisBuild / licenses           := List("Apache-2.0" -> uri("https://www.apache.org/licenses/LICENSE-2.0"))
ThisBuild / homepage           := Some(uri("https://github.com/prodeveloper-ai/emitsh"))
ThisBuild / scmInfo            := Some(
  ScmInfo(uri("https://github.com/prodeveloper-ai/emitsh"), "scm:git:https://github.com/prodeveloper-ai/emitsh.git")
)
ThisBuild / developers := List(
  Developer(
    id = "prodeveloper-ai",
    name = "Pawel Panasewicz",
    email = "",
    url = uri("https://github.com/prodeveloper-ai")
  )
)
// Before 1.0 a new minor version may break its users, a new patch version may not.
ThisBuild / versionScheme := Some("early-semver")
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-Wunused:all")

// sbt-dynver takes the version from the last tag such as v0.1.0. Tags without that form, such as m1, are no versions. Any
// other commit gives a snapshot: 0.1.0+3-1a2b3c4d-SNAPSHOT, or 0.0.0+3-1a2b3c4d-SNAPSHOT before the first release.
ThisBuild / dynverSonatypeSnapshots := true

/** What the two published modules have in common. */
val published = Seq(
  // Both Scala versions would publish an artifact of the same name, and Scala 3.3 cannot read what a newer Scala has made.
  publish / skip := scalaVersion.value != scalaLts,
  Compile / packageBin / mappings ++= {
    val root = (LocalRootProject / baseDirectory).value.toPath
    Seq("LICENSE", "NOTICE").map(name => fileConverter.value.toVirtualFile(root.resolve(name)) -> s"META-INF/$name")
  },
)

val scalatest = "org.scalatest" %% "scalatest" % "3.2.20" % Test

/** The AST, the DSL and the compiler. The Scala standard library is its only dependency (NFR-1). */
lazy val emitshCore = (project in file("emitsh-core"))
  .settings(
    published,
    name        := "emitsh-core",
    description := "A statically typed Scala 3 DSL that generates portable, standalone shell scripts",
    scalacOptions += "-Werror",
    libraryDependencies ++= Seq(
      scalatest,
      // The real compiler, for errors that only its later phases report (VR-1).
      "org.scala-lang" %% "scala3-compiler" % scalaVersion.value % Test,
    ),
  )

/** Test helpers for core and for downstream users. It brings no test framework with it.
  *
  * Its suites are also those of core that need the helpers, to check errors or to run scripts: sbt refuses a dependency
  * of core's tests on this module, because this module depends on core.
  */
lazy val emitshTest = (project in file("emitsh-test"))
  .dependsOn(emitshCore)
  .settings(
    published,
    name        := "emitsh-test",
    description := "Helpers to test scripts written with emitsh, in Scala and in real shells",
    scalacOptions += "-Werror",
    libraryDependencies += scalatest,
  )

/** Benchmark 1. Its script is committed beside its source, for people to read, and a test compares the two. */
lazy val benchmarkLauncher = (project in file("examples/benchmark-launcher"))
  .dependsOn(emitshCore, emitshTest % Test)
  .settings(
    name           := "benchmark-launcher",
    publish / skip := true,
    scalacOptions += "-Werror",
    libraryDependencies += scalatest,
    Test / unmanagedResourceDirectories += baseDirectory.value / "generated",
  )

/** Benchmark 2. Its script is committed too. */
lazy val benchmarkFlagsConfig = (project in file("examples/benchmark-flags-config"))
  .dependsOn(emitshCore, emitshTest % Test)
  .settings(
    name           := "benchmark-flags-config",
    publish / skip := true,
    scalacOptions += "-Werror",
    libraryDependencies += scalatest,
    Test / unmanagedResourceDirectories += baseDirectory.value / "generated",
  )

/** Benchmark 3, for Bash. Its script is committed too. */
lazy val benchmarkBash32 = (project in file("examples/benchmark-bash32"))
  .dependsOn(emitshCore, emitshTest % Test)
  .settings(
    name           := "benchmark-bash32",
    publish / skip := true,
    scalacOptions += "-Werror",
    libraryDependencies += scalatest,
    Test / unmanagedResourceDirectories += baseDirectory.value / "generated",
  )

/** Benchmark 4: two libraries for POSIX shells, and scripts for POSIX shells and for Bash that use both. */
lazy val demoLibs = (project in file("examples/demo-libs"))
  .dependsOn(emitshCore, emitshTest % Test)
  .settings(
    name           := "demo-libs",
    publish / skip := true,
    scalacOptions += "-Werror",
    libraryDependencies += scalatest,
    Test / unmanagedResourceDirectories += baseDirectory.value / "generated",
  )

/** Benchmark 5: a script that takes the place of an old one. The tests run the old scripts as well. */
lazy val benchmarkInterop = (project in file("examples/benchmark-interop"))
  .dependsOn(emitshCore, emitshTest % Test)
  .settings(
    name           := "benchmark-interop",
    publish / skip := true,
    scalacOptions += "-Werror",
    libraryDependencies += scalatest,
    Test / unmanagedResourceDirectories ++= Seq("generated", "legacy").map(baseDirectory.value / _),
  )

/** Measures compile times, for ci/compile-times.sh. It runs in a JVM of its own and calls the compiler itself. */
lazy val compileTimes = (project in file("ci/compile-times"))
  .settings(
    name           := "compile-times",
    publish / skip := true,
    scalacOptions += "-Werror",
    libraryDependencies += "org.scala-lang" %% "scala3-compiler" % scalaVersion.value,
    run / fork          := true,
    run / baseDirectory := (LocalRootProject / baseDirectory).value,
    run / javaOptions += (emitshCore / Compile / scalacOptions).value.mkString("-Dscalac.options=", " ", ""),
  )

lazy val root = (project in file("."))
  .aggregate(
    emitshCore,
    emitshTest,
    benchmarkLauncher,
    benchmarkFlagsConfig,
    benchmarkBash32,
    demoLibs,
    benchmarkInterop,
    compileTimes,
  )
  .settings(
    name           := "emitsh",
    publish / skip := true,
    // They belong to no project, because scala-cli runs them, and are formatted with this one.
    Compile / scalafmt / unmanagedSources ++= Seq("Greet.scala", "Logs.scala")
      .map(baseDirectory.value / "examples/single-file" / _),
  )
