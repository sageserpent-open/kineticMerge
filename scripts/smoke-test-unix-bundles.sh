#!/usr/bin/env bash
set -euo pipefail

# Unpacks and smoke-tests Unix JLink bundles (kinetic-merge and kinetic-merge-tool)
# with JAVA_HOME unset, verifying --version, a 3-way merge via kinetic-merge-tool,
# merged output contents, and absence of sun.misc.Unsafe warnings on stderr.
#
# Usage:
#   scripts/smoke-test-unix-bundles.sh \
#     --assemble-dir <dir> \
#     --version <project-version> \
#     --platform <platform> \
#     --work-dir <dir> \
#     [--rosetta]

usage() {
  sed -n '9,16p' "$0" >&2
  exit 2
}

assemble_dir=""
project_version=""
platform=""
work_dir=""
rosetta="false"

while [[ $# -gt 0 ]]; do
  case "$1" in
    --assemble-dir) assemble_dir="$2"; shift 2 ;;
    --version)      project_version="$2"; shift 2 ;;
    --platform)     platform="$2"; shift 2 ;;
    --work-dir)     work_dir="$2"; shift 2 ;;
    --rosetta)      rosetta="true"; shift ;;
    -h|--help)      usage ;;
    *)              echo "Unknown option: $1" >&2; usage ;;
  esac
done

[[ -n "$assemble_dir" && -n "$project_version" && -n "$platform" && -n "$work_dir" ]] || usage

run_cmd() {
  if [[ "$rosetta" == "true" ]]; then
    env -u JAVA_HOME arch -x86_64 "$@"
  else
    env -u JAVA_HOME "$@"
  fi
}

rm -rf "$work_dir"
mkdir -p "$work_dir"

unzip -q "${assemble_dir}/kinetic-merge/jlink/kinetic-merge-${project_version}-${platform}.zip" -d "$work_dir"
unzip -q "${assemble_dir}/kinetic-merge-tool/jlink/kinetic-merge-tool-${project_version}-${platform}.zip" -d "$work_dir"

git_bin="${work_dir}/kinetic-merge-${project_version}-${platform}/bin/kinetic-merge"
tool_bin="${work_dir}/kinetic-merge-tool-${project_version}-${platform}/bin/kinetic-merge-tool"

if [[ "$rosetta" == "true" ]]; then
  echo "  Running ${platform} binaries (with JAVA_HOME unset, via Rosetta 2)..."
else
  echo "  Running ${platform} binaries (with JAVA_HOME unset)..."
fi
run_cmd "$git_bin" --version
run_cmd "$tool_bin" --version

merge_dir="${work_dir}/merge-fixture"
mkdir -p "$merge_dir/base" "$merge_dir/left" "$merge_dir/right"
printf 'alpha\nbeta\ngamma\n' > "$merge_dir/base/sample.txt"
printf 'alpha-left\nbeta\ngamma\n' > "$merge_dir/left/sample.txt"
printf 'alpha\nbeta\ngamma-right\n' > "$merge_dir/right/sample.txt"

stderr_file="${work_dir}/stderr.log"
run_cmd "$tool_bin" --no-progress "$merge_dir/base" "$merge_dir/left" "$merge_dir/right" 2>"$stderr_file"

if grep -q "sun.misc.Unsafe" "$stderr_file"; then
  echo "FAIL: Unexpected sun.misc.Unsafe warning on stderr:" >&2
  cat "$stderr_file" >&2
  exit 1
fi

if ! (grep -q "alpha-left" "$merge_dir/left/sample.txt" && grep -q "gamma-right" "$merge_dir/left/sample.txt"); then
  echo "FAIL: Unexpected merged content in $merge_dir/left/sample.txt" >&2
  cat "$merge_dir/left/sample.txt" >&2
  exit 1
fi

echo "  OK: ${platform} smoke test passed!"
