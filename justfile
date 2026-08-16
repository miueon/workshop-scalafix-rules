set shell := ["bash", "-euo", "pipefail", "-c"]

sbt := "sbt -batch -Dsbt.supershell=false -Dsbt.log.noformat=true"

default:
  @just --list

# Compile the rule artifact
compile:
  {{sbt}} compile

# Run all rule regression tests
test:
  {{sbt}} test

# Format sources and build definitions
fmt:
  {{sbt}} scalafmtAll

# Check formatting and run tests
lint:
  {{sbt}} "scalafmtCheckAll; test"

# Verify runtime and artifact versions against one or more consumer project roots
check-consumers +consumers:
  scripts/check-version-parity.sh {{consumers}}

# Publish one immutable release to ~/.ivy2/local; bump build.sbt's version before republishing
publish-local: test
  scripts/publish-local.sh

# Remove local build output
clean:
  {{sbt}} clean
