# workshop-scalafix-rules

Standalone semantic Scalafix rules shared by Scala projects. Rule implementations live here; each consumer keeps its own `.scalafix.conf` so policy, severity, and exclusions remain project-local.

The Scalafmt baseline is vendored in `.scalafmt.shared.conf`; this project does not depend on configuration files from any consumer repository.

## Local publication

```bash
just test
just publish-local
```

Releases published through `just publish-local` are immutable. Before publishing changed rule code, bump `ThisBuild / version` in `build.sbt`; the wrapper refuses to overwrite a coordinate already present under `~/.ivy2/local`. Direct `sbt publishLocal` bypasses this guard and is unsupported.

## Consumer setup

The Scalafix runtime and rule artifact must use the same Scalafix version.

```scala
// project/plugins.sbt
addSbtPlugin("ch.epfl.scala" % "sbt-scalafix" % "0.14.7")
```

```scala
// build.sbt
ThisBuild / semanticdbEnabled := true
ThisBuild / semanticdbVersion := scalafixSemanticdb.revision
ThisBuild / scalafixDependencies +=
  "local.workshop" % "workshop-scalafix-rules_2.13" % "0.1.0"
```

Before running Scalafix, a consumer can verify runtime compatibility:

```bash
../workshop-scalafix-rules/scripts/check-version-parity.sh .
```

After publishing a new artifact version, update the consumer coordinate and stop its warm sbt server once before validation.
