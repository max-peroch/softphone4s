ThisBuild / scalaVersion := "3.9.0"
ThisBuild / organization := "io.github.max-peroch"
ThisBuild / homepage   := Some(uri("https://github.com/max-peroch/softphone4s"))
ThisBuild / licenses   := List(License.Apache2)
ThisBuild / developers := List(
  Developer(
    "max-peroch",
    "Maxime Perocheau",
    "max.peroch@hotmail.fr",
    uri("https://perocheau.com")
  )
)
ThisBuild / scalafmtOnCompile := true
ThisBuild / scalacOptions     := Seq(
  "-Wunused:all",
  "-Werror"
)

import Dependencies._
import org.scalajs.jsenv.nodejs.NodeJSEnv

// The published modules are checked, in binary compatibility, against the
// version released before the one being built (`mimaReportBinaryIssues`).
lazy val againstLastRelease = Seq(
  mimaPreviousArtifacts := previousStableVersion.value
    .map(version => organization.value %% moduleName.value % version)
    .toSet
)

// The library is built for the JVM and for Scala.js on Node. What is shared is
// in softphone4s/shared; what needs the platform (crypto, DNS, TLS, sockets) is
// in softphone4s/jvm and softphone4s/js.
lazy val softphone4s = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("softphone4s"))
  .settings(
    name := "softphone4s",
    // Many suites bind real sockets on fixed ports, and the ports of one are
    // another's. They run one after the other.
    Test / parallelExecution := false,
    libraryDependencies ++= Seq(
      munit,
      munitCatsEffect,
      munitScalaCheck,
      catsEffectTestkit,
      catsEffect,
      fs2Core,
      fs2Io,
      fs2DataXml,
      sound4s,
      log4catsCore,
      log4catsTesting
    )
  )
  .jvmSettings(
    againstLastRelease,
    scalacOptions ++= Seq("-release", "17"),
    libraryDependencies += dnsjava
  )
  .jsSettings(
    // Not published until it is whole: see ARCHITECTURE.md
    publish / skip := true,
    Test / jsEnv   := Def.uncached(new NodeJSEnv()),
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))
  )

// The sources of the shared tree that softphone4s-native compiles: the files of
// `packages` (the first directory under `root`) and the `files` named, and the
// sources that are not under `root` at all.
def nativeSources(
    all: Seq[File],
    root: File,
    packages: Set[String],
    files: Set[String],
    except: Set[String] = Set.empty
): Seq[File] = {
  val base = root.getCanonicalFile.toPath
  all.filter { file =>
    val path = file.getCanonicalFile.toPath
    !path.startsWith(base) || {
      val relative = base.relativize(path)
      !except.contains(relative.toString) && (
        packages.contains(relative.getName(0).toString) ||
          files.contains(relative.toString)
      )
    }
  }
}

// The library on Scala Native, as a trial. The sources are the shared ones of
// `softphone4s`; what needs the platform (crypto, the route, DNS, TLS) is in
// softphone4s-native. It is not published and not in the root, and it needs the
// s2n-tls library to link (see ARCHITECTURE.md and the `native` job of CI).
lazy val softphone4sNative = project
  .in(file("softphone4s-native"))
  .enablePlugins(ScalaNativePlugin)
  .settings(
    name           := "softphone4s-native",
    publish / skip := true,
    Compile / unmanagedSourceDirectories +=
      baseDirectory.value / ".." / "softphone4s" / "shared" / "src" / "main" / "scala",
    Test / unmanagedSourceDirectories +=
      baseDirectory.value / ".." / "softphone4s" / "shared" / "src" / "test" / "scala",
    // All of the shared sources: what needs the platform is in softphone4s-native.
    // All of the shared tests that the platform can run: none of the TLS ones.
    Test / unmanagedSources := (Test / unmanagedSources).value.filterNot {
      file =>
        val name = file.getName
        name.startsWith("Tls")
    },
    libraryDependencies ++= Seq(
      sound4s,
      catsEffect,
      fs2Core,
      fs2Io,
      log4catsCore,
      log4catsTesting,
      fs2DataXml,
      munit,
      munitCatsEffect,
      munitScalaCheck,
      catsEffectTestkit
    )
  )

// Reads the settings of the library with pureconfig, which is for the JVM only.
lazy val softphone4sPureconfig = project
  .in(file("softphone4s-pureconfig"))
  .dependsOn(softphone4s.jvm % "compile->compile;test->test")
  .settings(
    name := "softphone4s-pureconfig",
    scalacOptions ++= Seq("-release", "17"),
    libraryDependencies ++= Seq(
      pureconfigCore,
      pureconfigGeneric,
      munit,
      munitCatsEffect
    )
  )

lazy val softphone4sOtel4s = project
  .in(file("softphone4s-otel4s"))
  .dependsOn(softphone4s.jvm)
  .settings(
    againstLastRelease,
    name := "softphone4s-otel4s",
    scalacOptions ++= Seq("-release", "17"),
    libraryDependencies ++= Seq(
      otel4sCoreTrace,
      otel4sCoreMetrics,
      opentelemetryApi,
      munit,
      munitCatsEffect,
      otel4sOteljavaTestkit
    )
  )

// Opus, through libopus; needs --enable-native-access=ALL-UNNAMED and libopus
lazy val softphone4sOpus = project
  .in(file("softphone4s-opus"))
  .dependsOn(softphone4s.jvm)
  .settings(
    name := "softphone4s-opus",
    libraryDependencies ++= Seq(munit, munitCatsEffect, catsEffectTestkit),
    // Forked, with native access allowed. The tests that need libopus use the
    // system one, or the path in softphone4s-opus/.opus-library
    Test / fork := true,
    Test / javaOptions ++= Seq("--enable-native-access=ALL-UNNAMED")
  )

// Interop tests against real servers in Docker. Not part of the root, so that
// `sbt testFull` does not need Docker: sbt softphone4sInterop/test
lazy val softphone4sInterop = project
  .in(file("softphone4s-interop"))
  .dependsOn(softphone4s.jvm)
  .settings(
    name           := "softphone4s-interop",
    publish / skip := true,
    // Each suite starts its own Asterisk, and one at a time is plenty.
    Test / parallelExecution := false,
    libraryDependencies ++= Seq(munit, munitCatsEffect)
  )

// JMH benchmarks: sbt "softphone4sBench/Jmh/run"
lazy val softphone4sBench = project
  .in(file("softphone4s-bench"))
  .enablePlugins(JmhPlugin)
  .dependsOn(softphone4s.jvm)
  .settings(
    name           := "softphone4s-bench",
    publish / skip := true,
    // The load and soak tests are programs, run in a JVM of their own
    run / fork := true,
    run / javaOptions ++= Seq("-Xmx2g"),
    run / connectInput := true
  )

lazy val softphone4sDemo = project
  .in(file("softphone4s-demo"))
  .dependsOn(softphone4s.jvm, softphone4sOtel4s, softphone4sPureconfig)
  .settings(
    name               := "softphone4s-demo",
    mainClass          := Some("OutboundCallDemo"),
    run / fork         := true,
    run / connectInput := true,
    publish / skip     := true,
    libraryDependencies ++= Seq(
      sound4s,
      scribe,
      scribeSlf4j,
      log4catsSlf4j,
      pureconfigCore,
      otel4sOteljava,
      otel4sOteljavaContextStorage,
      opentelemetryExporterOtlp
    ),
    javaOptions ++= Seq(
      "--sun-misc-unsafe-memory-access=allow",
      "-Dcats.effect.trackFiberContext=true",
      "-Dotel.service.name=demo",
      "-Dotel.exporter.otlp.endpoint=http://localhost:4317",
      "-Dotel.metrics.exporter=none",
      "-Dotel.logs.exporter=none"
    )
  )

// The modules that are built, tested and published together. The interop tests
// need Docker and are run on their own.
lazy val root = (project in file("."))
  .aggregate(
    softphone4s.jvm,
    softphone4s.js,
    softphone4sPureconfig,
    softphone4sOtel4s,
    softphone4sOpus,
    softphone4sBench,
    softphone4sDemo
  )
  .settings(
    name           := "softphone4s-root",
    publish / skip := true
  )
