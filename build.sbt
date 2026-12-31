ThisBuild / version := "0.4.8"

ThisBuild / scalaVersion := "3.9.0"

val zioVersion        = "2.1.28"
val zioPreludeVersion = "1.0.0-RC49"

val dependencies = Seq[ModuleID](
  "dev.zio" %% "zio"          % zioVersion,
  "dev.zio" %% "zio-test"     % zioVersion % Test,
  "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
  "dev.zio" %% "zio-prelude"  % zioPreludeVersion,
)

lazy val root = rootProject
  .settings(
    name           := "validazio-root",
    publish / skip := true,
  )
  .aggregate(core, examples)

lazy val core = project.settings(
  name        := "validazio",
  organization := "io.github.michofilip",
  description := "A Scala library for validating values and models, with composable validators and ZIO integration.",
  homepage    := Some(uri("https://github.com/michofilip/validazio")),
  scmInfo     := Some(
    ScmInfo(
      uri("https://github.com/michofilip/validazio"),
      "scm:git:git@github.com:michofilip/validazio.git",
      Some("scm:git:git@github.com:michofilip/validazio.git"),
    ),
  ),
  licenses := Seq("MIT" -> uri("https://opensource.org/licenses/MIT")),
  libraryDependencies ++= dependencies,
)

lazy val examples = project
  .settings(
    publish / skip := true,
    libraryDependencies ++= dependencies,
  )
  .dependsOn(core)
