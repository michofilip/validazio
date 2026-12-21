ThisBuild / version := "0.3.1-SNAPSHOT"

ThisBuild / scalaVersion := "3.8.3"

val zioVersion        = "2.1.28"
val zioPreludeVersion = "1.0.0-RC49"

val dependencies = Seq[ModuleID](
  "dev.zio" %% "zio"          % zioVersion,
  "dev.zio" %% "zio-test"     % zioVersion % Test,
  "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
  "dev.zio" %% "zio-prelude"  % zioPreludeVersion,
)

lazy val root = (project in file("."))
  .settings(
    name           := "validazio-root",
    publish / skip := true,
  )
  .aggregate(core, examples)

lazy val core = project.settings(
  name := "validazio",
  libraryDependencies ++= dependencies,
)

lazy val examples = project
  .settings(
    publish / skip := true,
    libraryDependencies ++= dependencies,
  )
  .dependsOn(core)
