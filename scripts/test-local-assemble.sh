#!/usr/bin/env bash
set -euo pipefail

# Locally tests the full cross-platform JReleaser JLink assembly pipeline without
# touching Sonatype, GitHub Releases, Homebrew, or Scoop.
#
# Works cleanly from both regular clones and linked Git worktrees by staging a
# standalone Git repository under --work-dir.
#
# Usage:
#   scripts/test-local-assemble.sh [options]
#
# Options:
#   --primary-jdk <major>      JDK major version for linux-x86_64, osx-aarch_64,
#                              windows-x86_64 (default: 27)
#   --macos-intel-jdk <major>  Pinned JDK major version for osx-x86_64 (default: 27)
#   --version <ver>            Synthetic project version (default: 0.0.0-local-test)
#   --skip-sbt                 Reuse already-staged JARs under */target/stagedJarsForJReleaser
#   --offline                  Use cached Corretto JDKs under --cache-dir without network access
#   --cache-dir <dir>          Corretto JDK cache dir (default: $TMPDIR/kinetic-merge-corretto-cache)
#   --work-dir <dir>           Scratch directory (default: $TMPDIR/kinetic-merge-local-assemble)

usage() {
  sed -n '9,21p' "$0" >&2
  exit 2
}

script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo_root="$(cd "$script_dir/.." && pwd)"

primary_jdk="27"
macos_intel_jdk="27"
project_version="0.0.0-local-test"
skip_sbt="false"
offline="false"
cache_dir="${TMPDIR:-/tmp}/kinetic-merge-corretto-cache"
work_dir="${TMPDIR:-/tmp}/kinetic-merge-local-assemble"

while [[ $# -gt 0 ]]; do
  case "$1" in
    --primary-jdk)     primary_jdk="$2"; shift 2 ;;
    --macos-intel-jdk) macos_intel_jdk="$2"; shift 2 ;;
    --version)         project_version="$2"; shift 2 ;;
    --skip-sbt)        skip_sbt="true"; shift ;;
    --offline)         offline="true"; shift ;;
    --cache-dir)       cache_dir="$2"; shift 2 ;;
    --work-dir)        work_dir="$2"; shift 2 ;;
    -h|--help)         usage ;;
    *)                 echo "Unknown option: $1" >&2; usage ;;
  esac
done

detect_host_platform() {
  local os arch
  os="$(uname -s)"
  arch="$(uname -m)"
  case "$os" in
    Linux)  os="linux" ;;
    Darwin) os="osx" ;;
    *)      echo "Unsupported host OS: $os" >&2; exit 1 ;;
  esac
  case "$arch" in
    x86_64|amd64)  arch="x86_64" ;;
    arm64|aarch64) arch="aarch_64" ;;
    *)             echo "Unsupported host arch: $arch" >&2; exit 1 ;;
  esac
  printf '%s-%s\n' "$os" "$arch"
}

if ! command -v jreleaser >/dev/null 2>&1; then
  echo "Error: 'jreleaser' CLI not found on PATH." >&2
  exit 1
fi

echo "=== Configuration ==="
echo "  Repo root:        $repo_root"
echo "  Primary JDK:      $primary_jdk (linux-x86_64, osx-aarch_64, windows-x86_64)"
echo "  macOS Intel JDK:  $macos_intel_jdk (osx-x86_64)"
echo "  Project version:  $project_version"
echo "  JDK cache dir:    $cache_dir"
echo "  Scratch work dir: $work_dir"

if [[ "$skip_sbt" != "true" ]]; then
  echo ""
  echo "=== 1. Staging CLI application JARs via sbt ==="
  (
    cd "$repo_root"
    sbt "; gitCliApplication/stagedJarsForJReleaserDirectory ; toolCliApplication/stagedJarsForJReleaserDirectory"
  )
fi

git_cli_jars="$repo_root/git-cli-application/target/stagedJarsForJReleaser"
tool_cli_jars="$repo_root/tool-cli-application/target/stagedJarsForJReleaser"
if [[ ! -f "$git_cli_jars/kinetic-merge_3.jar" || ! -f "$tool_cli_jars/kinetic-merge-tool_3.jar" ]]; then
  echo "Error: staged JARs not found. Run without --skip-sbt first." >&2
  exit 1
fi

echo ""
echo "=== 2. Preparing standalone scratch repository for JReleaser ==="
rm -rf "$work_dir"
mkdir -p \
  "$work_dir/git-cli-application/target" \
  "$work_dir/tool-cli-application/target"
cp "$repo_root/jreleaser.yml" "$work_dir/jreleaser.yml"
# Copy rather than symlink stagedJarsForJReleaser: JReleaser's glob walker does not traverse symlinked directories.
cp -R "$git_cli_jars" "$work_dir/git-cli-application/target/stagedJarsForJReleaser"
cp -R "$tool_cli_jars" "$work_dir/tool-cli-application/target/stagedJarsForJReleaser"

git -C "$work_dir" init -q
git -C "$work_dir" remote add origin https://github.com/sageserpent-open/kineticMerge.git
git -C "$work_dir" add jreleaser.yml
git -C "$work_dir" -c user.name="Local Assembly Test" -c user.email="test@example.com" commit -q -m "Local assembly test fixture"

echo ""
echo "=== 3. Fetching Corretto target and host JDKs ==="
fetch_args=(--cache-dir "$cache_dir")
if [[ "$offline" == "true" ]]; then
  fetch_args+=(--offline)
fi

"$script_dir/fetch-target-jdks.sh" \
  "${fetch_args[@]}" \
  --dest-dir "$work_dir/out/target-jdks" \
  "linux-x86_64=${primary_jdk}" \
  "osx-aarch_64=${primary_jdk}" \
  "windows-x86_64=${primary_jdk}" \
  "osx-x86_64=${macos_intel_jdk}"

"$script_dir/fetch-target-jdks.sh" \
  "${fetch_args[@]}" \
  --dest-dir "$work_dir/out/host-jdks" \
  "primary:host=${primary_jdk}" \
  "macos-intel:host=${macos_intel_jdk}"

echo ""
echo "=== 4. Pass 1: Assembling primary platforms (JDK ${primary_jdk}) ==="
JAVA_HOME="$work_dir/out/host-jdks/primary" \
JRELEASER_PROJECT_VERSION="$project_version" \
jreleaser assemble \
  --basedir "$work_dir" \
  --config-file "$work_dir/jreleaser.yml" \
  --select-platform linux-x86_64 \
  --select-platform osx-aarch_64 \
  --select-platform windows-x86_64

echo ""
echo "=== 5. Pass 2: Assembling macOS Intel platform (JDK ${macos_intel_jdk}) ==="
JAVA_HOME="$work_dir/out/host-jdks/macos-intel" \
JRELEASER_PROJECT_VERSION="$project_version" \
jreleaser assemble \
  --basedir "$work_dir" \
  --config-file "$work_dir/jreleaser.yml" \
  --select-platform osx-x86_64

echo ""
echo "=== 6. Verifying all 8 assembled archives (contents, permissions, embedded JDK versions) ==="
"$script_dir/verify-assembled-archives.sh" \
  --assemble-dir "$work_dir/out/jreleaser/assemble" \
  --version "$project_version" \
  --primary-jdk "$primary_jdk" \
  --macos-intel-jdk "$macos_intel_jdk"

echo ""
echo "=== 7. Smoke-testing executable bundles natively on this host ==="
host_platform="$(detect_host_platform)"

"$script_dir/smoke-test-unix-bundles.sh" \
  --assemble-dir "$work_dir/out/jreleaser/assemble" \
  --version "$project_version" \
  --platform "$host_platform" \
  --work-dir "$work_dir/smoke-${host_platform}"

if [[ "$host_platform" == "osx-aarch_64" ]] && arch -x86_64 /usr/bin/true >/dev/null 2>&1; then
  "$script_dir/smoke-test-unix-bundles.sh" \
    --assemble-dir "$work_dir/out/jreleaser/assemble" \
    --version "$project_version" \
    --platform "osx-x86_64" \
    --work-dir "$work_dir/smoke-osx-x86_64" \
    --rosetta
fi

echo ""
echo "=== 8. Validating post-assembly packaging (without out/target-jdks, matching uploadExecutables) ==="
rm -rf "$work_dir/out/target-jdks"

JAVA_HOME="$work_dir/out/host-jdks/primary" \
JRELEASER_PROJECT_VERSION="$project_version" \
JRELEASER_GITHUB_TOKEN="dummy-local-token" \
jreleaser config --full \
  --basedir "$work_dir" \
  --config-file "$work_dir/jreleaser.yml" >/dev/null

JAVA_HOME="$work_dir/out/host-jdks/primary" \
JRELEASER_PROJECT_VERSION="$project_version" \
JRELEASER_GITHUB_TOKEN="dummy-local-token" \
jreleaser checksum \
  --basedir "$work_dir" \
  --config-file "$work_dir/jreleaser.yml"

JAVA_HOME="$work_dir/out/host-jdks/primary" \
JRELEASER_PROJECT_VERSION="$project_version" \
JRELEASER_GITHUB_TOKEN="dummy-local-token" \
jreleaser prepare \
  --basedir "$work_dir" \
  --config-file "$work_dir/jreleaser.yml"

JAVA_HOME="$work_dir/out/host-jdks/primary" \
JRELEASER_PROJECT_VERSION="$project_version" \
JRELEASER_GITHUB_TOKEN="dummy-local-token" \
jreleaser package \
  --basedir "$work_dir" \
  --config-file "$work_dir/jreleaser.yml"

echo ""
echo "=== SUCCESS ==="
echo "All 8 JLink zips assembled, verified, smoke-tested, and packaged (Brew/Scoop) cleanly."
echo "Inspect outputs under: $work_dir/out/jreleaser/"
