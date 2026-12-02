ThisBuild / organization := "local.workshop"
ThisBuild / version      := "0.2.5"
ThisBuild / scalaVersion := "2.13.18"

ThisBuild / homepage := Some(url("https://github.com/miueon/workshop-scalafix-rules"))
ThisBuild / scmInfo := Some(
  ScmInfo(
    url("https://github.com/miueon/workshop-scalafix-rules"),
    "scm:git:https://github.com/miueon/workshop-scalafix-rules.git"
  )
)

ThisBuild / publishTo := Some(
  "GitHub Packages" at "https://maven.pkg.github.com/miueon/workshop-scalafix-rules"
)

ThisBuild / credentials ++= {
  for {
    actor <- sys.env.get("GITHUB_ACTOR").toSeq
    token <- sys.env.get("GITHUB_TOKEN").toSeq
  } yield Credentials(
    "GitHub Package Registry",
    "maven.pkg.github.com",
    actor,
    token
  )
}

name := "workshop-scalafix-rules"

ThisBuild / scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  // Scalafix still exposes rule-facing scala.meta APIs that are deprecated
  // upstream. Keep the rule artifact warning-clean without muting feature/unchecked.
  "-Wconf:cat=deprecation:silent"
)

// MUST match every consumer's sbt-scalafix version. scripts/check-version-parity.sh lets each
// consumer enforce this without coupling this standalone project to consumer repository paths.
// These rules are compiled here and loaded by consumer Scalafix runtimes, so a version
// skew is a binary-compatibility bug, not a resolution conflict: the rule jar keeps call sites
// into whatever scalameta scalafix-core pulled at compile time, and the runtime supplies a
// different one. The typical symptom is a NoSuchMethodError deep inside a rule.
val scalafixVersion = "0.14.7"

libraryDependencies ++= Seq(
  "ch.epfl.scala" %% "scalafix-core" % scalafixVersion,
  "org.scalameta" %% "munit"         % "1.0.2" % Test
)
