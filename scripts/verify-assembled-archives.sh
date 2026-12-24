#!/usr/bin/env bash
set -euo pipefail

# Verifies all 8 assembled JLink archives (kinetic-merge and kinetic-merge-tool across
# linux-x86_64, osx-aarch_64, windows-x86_64, and osx-x86_64) for non-emptiness,
# embedded JAVA_VERSION major match, dependency JAR presence, launcher files, and
# POSIX executable permissions.
#
# Usage:
#   scripts/verify-assembled-archives.sh \
#     --assemble-dir <dir> \
#     --version <project-version> \
#     --primary-jdk <major> \
#     --macos-intel-jdk <major>

usage() {
  sed -n '9,15p' "$0" >&2
  exit 2
}

assemble_dir=""
project_version=""
primary_jdk=""
macos_intel_jdk=""

while [[ $# -gt 0 ]]; do
  case "$1" in
    --assemble-dir)    assemble_dir="$2"; shift 2 ;;
    --version)         project_version="$2"; shift 2 ;;
    --primary-jdk)     primary_jdk="$2"; shift 2 ;;
    --macos-intel-jdk) macos_intel_jdk="$2"; shift 2 ;;
    -h|--help)         usage ;;
    *)                 echo "Unknown option: $1" >&2; usage ;;
  esac
done

[[ -n "$assemble_dir" && -n "$project_version" && -n "$primary_jdk" && -n "$macos_intel_jdk" ]] || usage

verify_archive() {
  local app="$1"
  local platform="$2"
  local expected_jdk="$3"
  local zip_path="${assemble_dir}/${app}/jlink/${app}-${project_version}-${platform}.zip"

  if [[ ! -s "$zip_path" ]]; then
    echo "FAIL: Missing or empty archive: $zip_path" >&2
    exit 1
  fi

  local java_ver
  java_ver="$(unzip -p "$zip_path" '*/release' | awk -F'"' '/^JAVA_VERSION=/{print $2}')"
  if [[ "$java_ver" != "${expected_jdk}" && "$java_ver" != "${expected_jdk}."* ]]; then
    echo "FAIL: ${zip_path} embeds JAVA_VERSION='${java_ver}', expected major '${expected_jdk}'" >&2
    exit 1
  fi

  local listing
  listing="$(zipinfo -l "$zip_path")"

  printf '%s\n' "$listing" | grep -q "jars/kinetic-merge-core_3\.jar$" || {
    echo "FAIL: Missing jars/kinetic-merge-core_3.jar in $zip_path" >&2
    exit 1
  }

  if [[ "$platform" == windows-* ]]; then
    printf '%s\n' "$listing" | grep -q "bin/${app}\.bat$" || {
      echo "FAIL: Missing bin/${app}.bat in $zip_path" >&2
      exit 1
    }
    printf '%s\n' "$listing" | grep -q "bin/java\.exe$" || {
      echo "FAIL: Missing bin/java.exe in $zip_path" >&2
      exit 1
    }
  else
    printf '%s\n' "$listing" | grep -Eq "^-rwx.*bin/${app}$" || {
      echo "FAIL: Missing executable bin/${app} in $zip_path" >&2
      exit 1
    }
    printf '%s\n' "$listing" | grep -Eq "^-rwx.*bin/java$" || {
      echo "FAIL: Missing executable bin/java in $zip_path" >&2
      exit 1
    }
  fi

  echo "  OK: ${app}-${project_version}-${platform}.zip (JAVA_VERSION=${java_ver})"
}

for app in kinetic-merge kinetic-merge-tool; do
  verify_archive "$app" linux-x86_64 "$primary_jdk"
  verify_archive "$app" osx-aarch_64 "$primary_jdk"
  verify_archive "$app" windows-x86_64 "$primary_jdk"
  verify_archive "$app" osx-x86_64 "$macos_intel_jdk"
done
