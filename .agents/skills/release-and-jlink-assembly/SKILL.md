---
name: release-and-jlink-assembly
description: >-
  Cross-assemble Kinetic Merge JLink bundles, validate jreleaser.yml and Homebrew/Scoop
  packaging locally or via GitHub Actions without touching Sonatype, and upgrade Corretto
  JDK versions. Use when modifying release workflows, jreleaser.yml, scripts/*-assemble* /
  fetch-target-jdks.sh, or testing JDK upgrades.
---

# Kinetic Merge Release & JLink Cross-Assembly Runbook

Use this workflow when changing JLink packaging, upgrading Corretto JDK versions, or debugging
GitHub release workflows without triggering Sonatype publication.

## 1. Pipeline & JDK Architecture Invariants

- **Release ordering**: `gha-scala-library-release-workflow` creates the Maven Central release,
  Git tag, and GitHub release notes first; `.github/workflows/reusable-assemble.yaml` then
  cross-assembles all four platform JLink bundles on `ubuntu-latest` and runs the multi-OS
  smoke-test gate; finally `uploadExecutables` attaches the zip assets and publishes to
  Homebrew/Scoop.
- **Preserve GitHub release notes in `jreleaser.yml`**: Keep `release.github.overwrite: false`
  (with `update.enabled: true` and `sections: [ASSETS]`), plus both `changelog.enabled: false`
  and `releaseNotes.enabled: false`. Setting `overwrite: true` deletes/recreates the release
  and wipes release notes; omitting `changelog.enabled` defaults it back to `true`.
- **Two-pass JDK split**:
  - Primary targets (`linux-x86_64`, `osx-aarch_64`, `windows-x86_64`) float to the latest
    Corretto JDK (`primary_jdk_version` — non-LTS is fine because JLink embeds a private JVM).
  - Legacy macOS Intel (`osx-x86_64`) stays pinned on Corretto JDK **27** (the final JDK
    supporting macOS Intel).
  - OpenJDK `jlink` requires host `jlink` major version == target `java.base` major version
    and a `jmods/` directory inside each target JDK (JEP 493 guard in
    `scripts/fetch-target-jdks.sh`).
- **Keep verification/smoke tests shared**: Reuse `scripts/verify-assembled-archives.sh` and
  `scripts/smoke-test-unix-bundles.sh` across both `reusable-assemble.yaml` (checked out via
  `sparse-checkout: scripts` in the Unix smoke-test job) and `scripts/test-local-assemble.sh`.
  Do not duplicate these shell checks inline in workflow YAML.
- **Branch preview releases & Sonatype rate limits**: `gha-scala-library-release-workflow`
  automatically generates preview release names when triggered from a non-`main` branch—do
  not hand-edit `version.sbt` for branch previews. Because Sonatype enforces rate-limit
  lockouts on repeated preview publications, prefer `scripts/test-local-assemble.sh` or
  `test-assemble.yaml` when iterating frequently.

## 2. Local Zero-Sonatype Verification

Run the end-to-end local harness (safe from both regular clones and linked Git worktrees):

```bash
scripts/test-local-assemble.sh
```

Useful flags for fast iteration and JDK upgrade testing:
- `--skip-sbt` — reuse already-staged JARs under `*/target/stagedJarsForJReleaser`.
- `--offline` — reuse Corretto JDKs already cached in `/tmp/kinetic-merge-corretto-cache`.
- `--primary-jdk <N> --macos-intel-jdk <M>` — test a future JDK bump or split-version matrix
  (e.g. `--primary-jdk 28 --macos-intel-jdk 27`) before changing workflow defaults.

### Direct `jreleaser` CLI Gotchas

When invoking `jreleaser` manually outside `scripts/test-local-assemble.sh`:
1. **Linked worktrees**: JReleaser's embedded JGit cannot open a linked worktree's `.git`
   file, and `config --full` requires an `origin` remote plus `JRELEASER_PROJECT_VERSION` and
   `JRELEASER_GITHUB_TOKEN`. Stage a standalone `/tmp` Git repo with a dummy `origin` remote.
2. **Pass `--config-file` with `--basedir`**: `--basedir /tmp/...` alone still reads
   `jreleaser.yml` from the current working directory unless `--config-file` is set explicitly.
3. **Copy, do not symlink, `stagedJarsForJReleaser`**: JReleaser's `jars:` glob walker does
   not traverse symlinked directories (leaving only `mainJar` in the zip and failing at runtime
   with `NoClassDefFoundError`). Always `cp -R` staged JAR directories into scratch repos.
4. **Two-pass `assemble --select-platform`**: Running `jreleaser assemble --select-platform ...`
   twice into the same `out/jreleaser` directory validates only the selected platform's
   `targetJdkPattern` entries and preserves zips from earlier passes. Downstream `config`,
   `checksum`, `prepare`, `package`, and `full-release` do not require `out/target-jdks/` to
   exist once all 8 zips are in `out/jreleaser/assemble/`.

## 3. Zero-Sonatype GitHub Actions Verification

- **Manual test run (after workflow is on `main`)**:
  ```bash
  gh workflow run test-assemble.yaml --repo sageserpent-open/kineticMerge \
    --ref <branch> \
    -f primary_jdk_version=27 -f macos_intel_jdk_version=27
  ```
- **Brand-new workflow files**: `gh workflow run` (`workflow_dispatch`) returns HTTP 404 until
  the workflow file exists on `main`. Open a PR touching packaging/workflow/script files so
  `test-assemble.yaml` runs via its `pull_request` trigger (`paths: jreleaser.yml, build.sbt,
  scripts/**, .github/workflows/{release,reusable-assemble,test-assemble}.yaml`).
- **Smoke-test coverage**: `reusable-assemble.yaml` runs bare `ubuntu-latest`, `macos-latest`
  (native `osx-aarch_64` + `osx-x86_64` via Rosetta 2 `arch -x86_64`), and `windows-latest`
  runners with `JAVA_HOME` unset and no JDK installed, verifying `--version`, a 3-way
  `kinetic-merge-tool` merge, merged file content, and absence of `sun.misc.Unsafe` stderr
  warnings.
