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

check_no_unsafe_warning() {
  if grep -q "sun.misc.Unsafe" "$stderr_file"; then
    echo "FAIL: Unexpected sun.misc.Unsafe warning on stderr:" >&2
    cat "$stderr_file" >&2
    exit 1
  fi
}

# --- 2. kinetic-merge Git CLI clean merge with rename/code-motion and executable mode ---
clean_repo="${work_dir}/git-clean-fixture"
mkdir -p "$clean_repo/sub"
git -C "$clean_repo" -c init.defaultBranch=main init -q
git -C "$clean_repo" config user.name "Smoke Test"
git -C "$clean_repo" config user.email "smoke@example.com"

printf 'alpha one two\nbeta three four\ngamma five six\ndelta seven eight\nepsilon nine ten\nzeta eleven twelve\n' > "$clean_repo/sub/sample.txt"
printf 'function computeWidget alpha bravo charlie\nstep delta echo foxtrot golf hotel\nreturn india juliet kilo lima mike\n' > "$clean_repo/helper.txt"
git -C "$clean_repo" add sub/sample.txt helper.txt
git -C "$clean_repo" commit -q -m "Base commit"

git -C "$clean_repo" checkout -q -b feature
printf 'alpha one two\nbeta three four\ngamma five six\ndelta seven eight\nepsilon nine ten\nzeta-feature eleven twelve\n' > "$clean_repo/sub/sample.txt"
git -C "$clean_repo" mv helper.txt sub/helper-renamed.txt
printf '#!/bin/sh\necho generated\n' > "$clean_repo/sub/run.sh"
chmod +x "$clean_repo/sub/run.sh"
git -C "$clean_repo" add sub/sample.txt sub/run.sh
git -C "$clean_repo" commit -q -m "Feature edits, rename, and executable script"

git -C "$clean_repo" checkout -q main
printf 'alpha-main one two\nbeta three four\ngamma five six\ndelta seven eight\nepsilon nine ten\nzeta eleven twelve\n' > "$clean_repo/sub/sample.txt"
printf 'function computeWidget alpha bravo charlie\nstep delta echo foxtrot golf hotel updated-on-main\nreturn india juliet kilo lima mike\n' > "$clean_repo/helper.txt"
git -C "$clean_repo" add sub/sample.txt helper.txt
git -C "$clean_repo" commit -q -m "Main edits"

(cd "$clean_repo" && run_cmd "$git_bin" --no-progress --no-diagram feature) 2>"$stderr_file"
check_no_unsafe_warning

if [[ -n "$(git -C "$clean_repo" status --porcelain)" ]]; then
  echo "FAIL: Expected clean git status after clean merge:" >&2
  git -C "$clean_repo" status --porcelain >&2
  exit 1
fi

if ! (grep -q "alpha-main one two" "$clean_repo/sub/sample.txt" && grep -q "zeta-feature eleven twelve" "$clean_repo/sub/sample.txt"); then
  echo "FAIL: Unexpected sub/sample.txt after clean merge:" >&2
  cat "$clean_repo/sub/sample.txt" >&2
  exit 1
fi

if [[ -e "$clean_repo/helper.txt" || ! -f "$clean_repo/sub/helper-renamed.txt" ]] || ! grep -q "updated-on-main" "$clean_repo/sub/helper-renamed.txt"; then
  echo "FAIL: Expected helper.txt renamed to sub/helper-renamed.txt with migrated edit" >&2
  exit 1
fi

if [[ ! -x "$clean_repo/sub/run.sh" ]]; then
  echo "FAIL: Expected executable bit preserved on sub/run.sh" >&2
  ls -l "$clean_repo/sub/run.sh" >&2
  exit 1
fi

# --- 3. kinetic-merge Git CLI conflicted merge ---
conflict_repo="${work_dir}/git-conflict-fixture"
mkdir -p "$conflict_repo"
git -C "$conflict_repo" -c init.defaultBranch=main init -q
git -C "$conflict_repo" config user.name "Smoke Test"
git -C "$conflict_repo" config user.email "smoke@example.com"

printf 'header alpha bravo charlie\ncontext delta echo foxtrot\ntarget golf hotel india\nmiddle juliet kilo lima\nfooter mike november oscar\n' > "$conflict_repo/conflict.txt"
git -C "$conflict_repo" add conflict.txt
git -C "$conflict_repo" commit -q -m "Base conflict file"

git -C "$conflict_repo" checkout -q -b other
printf 'header alpha bravo charlie\ncontext delta echo foxtrot\notherchange papa quebec romeo\nmiddle juliet kilo lima\nfooter mike november oscar\n' > "$conflict_repo/conflict.txt"
git -C "$conflict_repo" add conflict.txt
git -C "$conflict_repo" commit -q -m "Other conflicting edit"

git -C "$conflict_repo" checkout -q main
printf 'header alpha bravo charlie\ncontext delta echo foxtrot\nourschange sierra tango uniform\nmiddle juliet kilo lima\nfooter mike november oscar\n' > "$conflict_repo/conflict.txt"
git -C "$conflict_repo" add conflict.txt
git -C "$conflict_repo" commit -q -m "Main conflicting edit"

set +e
(cd "$conflict_repo" && run_cmd "$git_bin" --no-progress --no-diagram other) 2>"$stderr_file"
conflict_rc=$?
set -e
check_no_unsafe_warning

if [[ "$conflict_rc" -ne 1 ]]; then
  echo "FAIL: Expected exit code 1 for conflicted merge, got $conflict_rc" >&2
  cat "$stderr_file" >&2
  exit 1
fi

if ! (grep -q '^<<<<<<<' "$conflict_repo/conflict.txt" && grep -q '^|||||||' "$conflict_repo/conflict.txt" && grep -q '^>>>>>>>' "$conflict_repo/conflict.txt"); then
  echo "FAIL: Expected diff3 conflict markers in conflict.txt:" >&2
  cat "$conflict_repo/conflict.txt" >&2
  exit 1
fi

if [[ "$(head -n 1 "$conflict_repo/conflict.txt")" != "header alpha bravo charlie" || "$(tail -n 1 "$conflict_repo/conflict.txt")" != "footer mike november oscar" ]]; then
  echo "FAIL: Expected minimal conflict hunk with header/footer outside markers:" >&2
  cat "$conflict_repo/conflict.txt" >&2
  exit 1
fi

if compgen -G "$conflict_repo/.merge_file_*" >/dev/null; then
  echo "FAIL: Leftover .merge_file_* temp files found in $conflict_repo" >&2
  ls -la "$conflict_repo" >&2
  exit 1
fi

if ! git -C "$conflict_repo" status --porcelain | grep -q '^UU conflict\.txt$'; then
  echo "FAIL: Expected 'UU conflict.txt' in git status:" >&2
  git -C "$conflict_repo" status --porcelain >&2
  exit 1
fi

git -C "$conflict_repo" merge --abort

echo "  OK: ${platform} smoke test passed!"
