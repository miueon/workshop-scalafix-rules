#!/usr/bin/env bash
set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
project_dir=$(cd -- "$script_dir/.." && pwd)
build="$project_dir/build.sbt"

read_setting() {
  local key=$1
  local value
  value=$(sed -nE "s/^[[:space:]]*ThisBuild[[:space:]]*\/[[:space:]]*$key[[:space:]]*:=[[:space:]]*\"([^\"]+)\"[[:space:]]*$/\\1/p" "$build")
  if [[ -z $value || $value == *$'\n'* ]]; then
    printf 'Expected exactly one literal ThisBuild / %s setting in %s\n' "$key" "$build" >&2
    exit 1
  fi
  printf '%s\n' "$value"
}

organization=$(read_setting organization)
version=$(read_setting version)
scala_version=$(read_setting scalaVersion)
scala_binary=${scala_version%.*}
artifact="workshop-scalafix-rules_${scala_binary}"
ivy_release="$HOME/.ivy2/local/$organization/$artifact/$version"

if [[ -e $ivy_release ]]; then
  printf 'Refusing to overwrite immutable local release %s:%s:%s at %s\n' \
    "$organization" "$artifact" "$version" "$ivy_release" >&2
  printf 'Bump ThisBuild / version in %s before publishing changed rules.\n' "$build" >&2
  exit 1
fi

cd "$project_dir"
sbt -batch -Dsbt.supershell=false -Dsbt.log.noformat=true publishLocal
