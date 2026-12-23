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
#   --macos-intel-jdk <major>  Pinned JDK major version for osx-x86_64 (default: 26)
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
macos_intel_jdk="26"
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
verify_archive() {
  local app="$1"
  local platform="$2"
  local expected_jdk="$3"
  local zip_path="$work_dir/out/jreleaser/assemble/${app}/jlink/${app}-${project_version}-${platform}.zip"

  if [[ ! -s "$zip_path" ]]; then
    echo "FAIL: Missing or empty archive: $zip_path" >&2
    exit 1
  fi

  local release_info java_ver
  release_info="$(unzip -p "$zip_path" "*/release")"
  java_ver="$(printf '%s\n' "$release_info" | awk -F'"' '/^JAVA_VERSION=/{print $2}')"
  if [[ "$java_ver" != "${expected_jdk}" && "$java_ver" != "${expected_jdk}."* ]]; then
    echo "FAIL: ${zip_path} embeds JAVA_VERSION='${java_ver}', expected major '${expected_jdk}'" >&2
    exit 1
  fi

  local listing
  listing="$(zipinfo -l "$zip_path")"

  printf '%s\n' "$listing" | grep -q "jars/kinetic-merge-core_3\.jar$" || { echo "FAIL: Missing jars/kinetic-merge-core_3.jar in $zip_path" >&2; exit 1; }

  if [[ "$platform" == windows-* ]]; then
    printf '%s\n' "$listing" | grep -q "bin/${app}\.bat$" || { echo "FAIL: Missing bin/${app}.bat in $zip_path" >&2; exit 1; }
    printf '%s\n' "$listing" | grep -q "bin/java\.exe$" || { echo "FAIL: Missing bin/java.exe in $zip_path" >&2; exit 1; }
  else
    printf '%s\n' "$listing" | grep -Eq "^-rwx.*bin/${app}$" || { echo "FAIL: Missing executable bin/${app} in $zip_path" >&2; exit 1; }
    printf '%s\n' "$listing" | grep -Eq "^-rwx.*bin/java$" || { echo "FAIL: Missing executable bin/java in $zip_path" >&2; exit 1; }
  fi

  echo "  OK: ${app}-${project_version}-${platform}.zip (JAVA_VERSION=${java_ver})"
}

for app in kinetic-merge kinetic-merge-tool; do
  verify_archive "$app" linux-x86_64 "$primary_jdk"
  verify_archive "$app" osx-aarch_64 "$primary_jdk"
  verify_archive "$app" windows-x86_64 "$primary_jdk"
  verify_archive "$app" osx-x86_64 "$macos_intel_jdk"
done

echo ""
echo "=== 7. Smoke-testing executable bundles natively on this host ==="
host_platform="$(detect_host_platform)"

smoke_test_platform() {
  local platform="$1"
  local runner_prefix="${2:-}"
  local smoke_dir="$work_dir/smoke-${platform}"
  rm -rf "$smoke_dir"
  mkdir -p "$smoke_dir"

  unzip -q "$work_dir/out/jreleaser/assemble/kinetic-merge/jlink/kinetic-merge-${project_version}-${platform}.zip" -d "$smoke_dir"
  unzip -q "$work_dir/out/jreleaser/assemble/kinetic-merge-tool/jlink/kinetic-merge-tool-${project_version}-${platform}.zip" -d "$smoke_dir"

  local git_bin="$smoke_dir/kinetic-merge-${project_version}-${platform}/bin/kinetic-merge"
  local tool_bin="$smoke_dir/kinetic-merge-tool-${project_version}-${platform}/bin/kinetic-merge-tool"

  echo "  Running ${platform} binaries (with JAVA_HOME unset)..."
  if [[ -n "$runner_prefix" ]]; then
    env -u JAVA_HOME $runner_prefix "$git_bin" --version
    env -u JAVA_HOME $runner_prefix "$tool_bin" --version
  else
    env -u JAVA_HOME "$git_bin" --version
    env -u JAVA_HOME "$tool_bin" --version
  fi

  local merge_dir="$smoke_dir/merge-fixture"
  mkdir -p "$merge_dir/base" "$merge_dir/left" "$merge_dir/right"
  printf 'alpha\nbeta\ngamma\n' > "$merge_dir/base/sample.txt"
  printf 'alpha-left\nbeta\ngamma\n' > "$merge_dir/left/sample.txt"
  printf 'alpha\nbeta\ngamma-right\n' > "$merge_dir/right/sample.txt"

  local stderr_file="$smoke_dir/stderr.log"
  if [[ -n "$runner_prefix" ]]; then
    env -u JAVA_HOME $runner_prefix "$tool_bin" --no-progress "$merge_dir/base" "$merge_dir/left" "$merge_dir/right" 2>"$stderr_file"
  else
    env -u JAVA_HOME "$tool_bin" --no-progress "$merge_dir/base" "$merge_dir/left" "$merge_dir/right" 2>"$stderr_file"
  fi
  if grep -q "sun.misc.Unsafe" "$stderr_file"; then
    echo "FAIL: Unexpected sun.misc.Unsafe warning on stderr:" >&2
    cat "$stderr_file" >&2
    exit 1
  fi
  grep -q "alpha-left" "$merge_dir/left/sample.txt" && grep -q "gamma-right" "$merge_dir/left/sample.txt" || {
    echo "FAIL: Unexpected merged content in $merge_dir/left/sample.txt" >&2
    cat "$merge_dir/left/sample.txt" >&2
    exit 1
  }
  echo "  OK: ${platform} smoke test passed!"
}

smoke_test_platform "$host_platform"
if [[ "$host_platform" == "osx-aarch_64" ]] && arch -x86_64 /usr/bin/true >/dev/null 2>&1; then
  smoke_test_platform "osx-x86_64" "arch -x86_64"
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
