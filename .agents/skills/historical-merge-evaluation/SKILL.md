---
name: historical-merge-evaluation
description: >-
  Replay Kinetic Merge against historical two-parent merge commits from
  real-world repositories (including Kinetic Merge itself as a dogfood
  exercise) to test code-motion handling, search for converging moves, and
  uncover real-world edge cases. Use when evaluating a Kinetic Merge build
  against external or dogfood repository histories.
---

# Kinetic Merge Historical Merge Evaluation

Use this runbook to evaluate a Kinetic Merge build against historical two-parent merge commits from real-world repositories (and Kinetic Merge itself as a dogfood exercise) using [replay_merges.py](./scripts/replay_merges.py).

> **DANGER — NEVER run `replay` against the session workspace (`.`).**
> `replay` executes `git merge --abort`, `git reset --hard`, and `git clean -fdxq` before every commit and will clobber uncommitted changes and branches. Always clone the target repository into an isolated scratch directory under `/tmp/km-eval-<name>` — even when dogfooding Kinetic Merge itself (`git clone . /tmp/km-eval-kineticmerge`). `replay_merges.py` enforces this programmatically and exits with code `2` if pointed at the active workspace or outside `/tmp`.

## Evaluation Repository Table

Add any repository with genuine two-parent merge history as a new row (repositories using squash-only or rebase-only workflows yield very few two-parent merges):

| Repository | Name (`--name`) | Clone Source | Scratch Clone Path | Language / Code-Motion Profile | Recommended `--limit` | `--max-files` | Notes |
|---|---|---|---|---|---:|---:|---|
| **Kinetic Merge (dogfood)** | `kineticmerge` | `.` *(local workspace — instant & offline)* | `/tmp/km-eval-kineticmerge` | Scala 3; heavy refactoring, intra/inter-file code motion | `1000` | `60` | Always clone `.` into `/tmp` — never target the session workspace |
| **`git/git`** | `git` | `https://github.com/git/git.git` | `/tmp/km-eval-git` | C / Tcl / Shell; rich 2-parent topic-branch merges, helper extractions, `gitk`/`git-gui` refactors | `2500` | `60` | High merge density; integration merges touching `>60` files are skipped |
| **`django/django`** | `django` | `https://github.com/django/django.git` | `/tmp/km-eval-django` | Python / HTML / Docs; method reordering, class refactors, PR/backport merges | `2000` | `60` | Mostly linear `main`; walks all ~591 2-parent merges in history |

## 1. Stage Runtime JARs Once

Stage Kinetic Merge's runtime JARs once before replaying so each merge commit invokes `java -cp` directly (~0.3s JVM startup) without per-commit `sbt` overhead:

```bash
sbt "; project gitCliApplication ; stagedJarsForJReleaserDirectory"
```

This populates `git-cli-application/target/stagedJarsForJReleaser/`, which `replay_merges.py` auto-resolves by default (override with `--staged-jars` if needed).

## 2. Clone Target Repository into `/tmp`

Pick a row from the table above and clone into its isolated scratch path:

- **External repository** (`--single-branch --no-tags` fetches full default-branch merge history, including all merged topic-branch parents and merge bases, without unrelated tags):
  ```bash
  rm -rf /tmp/km-eval-<name>
  git clone --single-branch --no-tags <clone-source> /tmp/km-eval-<name>
  ```
- **Dogfood (Kinetic Merge itself)** — instant and offline:
  ```bash
  rm -rf /tmp/km-eval-kineticmerge
  git clone . /tmp/km-eval-kineticmerge
  ```

## 3. Scan for Code-Motion Candidates (Pure Git, Sandbox-Safe)

Run `scan` to rank interacting two-parent merge commits and write `<out-dir>/<name>-candidates.csv`:

```bash
python3 .agents/skills/historical-merge-evaluation/scripts/replay_merges.py scan \
  --repo /tmp/km-eval-<name> \
  --name <name> \
  --limit <limit> \
  --max-files <max-files> \
  --out-dir <out-dir>
```

How `scan` selects and prioritizes candidates:
- **Separate per-side diffs (`$base..$p1` and `$base..$p2`)**: Never use 3-argument `git diff $base $p1 $p2` — that triggers Git's combined-diff mode (`diff --cc` of `$base` against `$p1` and `$p2`) and breaks `--color-moved`.
- **Unambiguous `--color-moved` ANSI colors**: Overrides `color.diff.frag=normal` and sets `oldMoved=magenta` (`\x1b[35m`) / `newMoved=cyan` (`\x1b[36m`) alongside `--no-ext-diff`, avoiding false positives from default cyan `@@` hunk headers (`\x1b[36m`).
- **Overlapping merges only**: Requires non-empty `files_p1 ∩ files_p2` (under `--no-renames`, this captures both intra-file overlap and inter-file rename/split-vs-edit) and `|files_p1 ∪ files_p2| ≤ --max-files`.
- **Priority tiers** (paired with in-memory `git merge-tree --write-tree` baseline check):
  - `A_two_sided_moves`: Both sides have moved blocks or renames (prime candidates for converging moves and complex two-sided motion).
  - `B_git_conflict_with_moves`: `git merge-tree` conflicts and at least one side has moved blocks or renames.
  - `C_move_vs_edit`: One side has moved blocks or renames while the other modifies overlapping files.

## 4. Replay Top Candidates Through Kinetic Merge

Run `replay` against the staged JARs (writes `<out-dir>/<name>-results.csv` and detailed logs under `<out-dir>/<name>-logs/` for notable commits):

```bash
python3 .agents/skills/historical-merge-evaluation/scripts/replay_merges.py replay \
  --repo /tmp/km-eval-<name> \
  --name <name> \
  --out-dir <out-dir> \
  --max-runs 40 \
  --max-tier-a 20 \
  --max-tier-b 15 \
  --timeout 120
```

Outcome classification details:
- **`--no-commit` exit code `1`**: `gitCliApplication.Main` always exits with code `1` under `--no-commit` (even on clean merges), so `replay_merges.py` classifies outcomes from stdout:
  - `CLEAN`: `"Successful merge, leaving merged changes in the index for review..."`
  - `CONVERGENCE_ONLY`: `"Converging moves found, handing over for manual resolution..."`
  - `CONFLICT_AND_CONVERGENCE`: `"Merge conflicts and converging moves found, handing over for manual resolution..."`
  - `CONFLICT_ONLY`: `"Merge conflicts found, handing over for manual resolution..."`
- **Errors & timeouts**: Exit code `3` is a handled `ERROR` (`-Dlogback-root-level=ERROR` captures stack traces without `INFO` spam); `124` is `TIMEOUT`; anything else is `CRASH`.
- **Baselines & move counts**: Each commit is compared against both the historical merge commit `$sha` (`diff_files_vs_truth`) and in-memory `git merge-tree` (`diff_files_vs_git`), and `--report` output is parsed to count Kinetic Merge's own detected moves (`Single`, `Divergent`, `Ambiguous`).

## 5. Inspect Highlights & Clean Up

Inspect `<out-dir>/<name>-results.csv` and `<out-dir>/<name>-logs/*.log` for:
1. **Convergences** (`CONVERGENCE_ONLY`, `CONFLICT_AND_CONVERGENCE`, or `convergence_hunks > 0` for `{{{{{{{` markers).
2. **Errors, crashes, or timeouts** (distinguish real Kinetic Merge bugs from expected unsupported Git features such as submodules, mode conflicts, or symlinks).
3. **Clean resolutions & conflict-hunk reductions** on merges where `git merge-tree` conflicted (note: verify `conflict_hunks` isn't counting literal `<<<<<<<` test fixtures in clean merges with `diff_files_vs_truth == 0`).
4. **Clean-merge discrepancies** where `git merge-tree` succeeded cleanly and `diff_files_vs_git > 0` — compare both working-tree (`git diff --no-ext-diff $sha`) and staged index (`git diff --no-ext-diff --cached $sha`) to distinguish content vs file-mode differences, and check `num_bases > 1` for criss-cross merges.

When finished, delete all temporary `/tmp/km-eval-*` clones and confirm the session workspace is clean:

```bash
rm -rf /tmp/km-eval-<name>
git status
```
