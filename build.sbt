ThisBuild / scalaVersion := "3.10.1"
// JitPack exports JITPACK=true, GROUP and VERSION; only such a build overrides the coordinates.
val onJitPack = sys.env.get("JITPACK").contains("true")

def jitpackSetting(name: String, localDefault: String): String =
  if (onJitPack) sys.env.getOrElse(name, sys.error(s"JitPack build needs the $name environment variable"))
  else localDefault

ThisBuild / organization := jitpackSetting("GROUP", "dev.usabarashi")

lazy val quintConnect4s = (project in file("."))
  .settings(
    name           := "quint-connect-4s",
    version        := jitpackSetting("VERSION", "0.1.0-SNAPSHOT"),
    description    := "Model-based testing that connects Quint specifications with Scala implementations;" +
      " a port of quint-connect (Apache-2.0, Copyright Informal Systems Inc.)",
    licenses       := Seq("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0.txt")),
    Compile / packageBin / mappings += baseDirectory.value / "LICENSE" -> "META-INF/LICENSE",
    Compile / packageSrc / mappings += baseDirectory.value / "LICENSE" -> "META-INF/LICENSE",
    scalacOptions ++= Seq("-deprecation", "-feature"),
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.6" % Test,
    // The tictactoe example lives outside `src/` and is compiled as a test source
    Test / unmanagedSourceDirectories += baseDirectory.value / "examples",
    Test / fork := false
  )
