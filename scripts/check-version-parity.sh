#!/usr/bin/env bash
set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
project_dir=$(cd -- "$script_dir/.." && pwd)

if (( $# == 0 )); then
  printf 'Usage: %s <consumer-project-root> [...]\n' "$0" >&2
  exit 2
fi

read_exactly_one() {
  local file=$1
  local expression=$2
  local label=$3
  local matches
  local count

  if [[ ! -f $file ]]; then
    printf 'Missing %s file: %s\n' "$label" "$file" >&2
    exit 1
  fi

  matches=$(sed -nE "$expression" "$file")
  if [[ -z $matches ]]; then
    count=0
  else
    count=$(printf '%s\n' "$matches" | wc -l | tr -d ' ')
  fi
  if (( count != 1 )); then
    printf 'Expected exactly one %s version in %s, found %d\n' \
      "$label" "$file" "$count" >&2
    exit 1
  fi

  printf '%s\n' "$matches"
}

rule_build="$project_dir/build.sbt"
rule_version=$(read_exactly_one \
  "$rule_build" \
  's/^[[:space:]]*val scalafixVersion[[:space:]]*=[[:space:]]*"([^"]+)"[[:space:]]*$/\1/p' \
  'scalafix-core')
artifact_version=$(read_exactly_one \
  "$rule_build" \
  's/^[[:space:]]*ThisBuild[[:space:]]*\/[[:space:]]*version[[:space:]]*:=[[:space:]]*"([^"]+)"[[:space:]]*$/\1/p' \
  'rule artifact')

for consumer in "$@"; do
  plugins="$consumer/project/plugins.sbt"
  consumer_build="$consumer/build.sbt"
  plugin_version=$(read_exactly_one \
    "$plugins" \
    's/^.*"sbt-scalafix"[[:space:]]*%[[:space:]]*"([^"]+)".*$/\1/p' \
    'sbt-scalafix')
  consumer_artifact_version=$(read_exactly_one \
    "$consumer_build" \
    's/^.*"workshop-scalafix-rules_2\.13"[[:space:]]*%[[:space:]]*"([^"]+)".*$/\1/p' \
    'workshop-scalafix-rules artifact')

  if [[ $plugin_version != "$rule_version" ]]; then
    printf 'Scalafix version mismatch: %s uses %s, but %s uses %s\n' \
      "$plugins" "$plugin_version" "$rule_build" "$rule_version" >&2
    exit 1
  fi

  if [[ $consumer_artifact_version != "$artifact_version" ]]; then
    printf 'Rule artifact version mismatch: %s uses %s, but %s publishes %s\n' \
      "$consumer_build" "$consumer_artifact_version" "$rule_build" "$artifact_version" >&2
    exit 1
  fi
done

printf 'Scalafix versions match: runtime=%s artifact=%s (%d consumer(s))\n' \
  "$rule_version" "$artifact_version" "$#"
