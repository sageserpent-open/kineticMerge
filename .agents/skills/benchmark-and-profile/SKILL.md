---
name: benchmark-and-profile
description: >-
  Run Kinetic Merge manual benchmarks,
  verify merge-output parity against a baseline, and capture/analyze JDK Flight Recorder (JFR)
  CPU and allocation profiles. Use when measuring performance, investigating bottlenecks in
  MatchAnalysis or SectionedCodeExtension, or validating optimization steps.
---

# Kinetic Merge Benchmarking & Profiling Runbook

Use this workflow when measuring performance changes or diagnosing CPU/allocation bottlenecks.

## 1. Prepare an Isolated Scratch Clone

Never run benchmark merges inside the session workspace. Clone from the local repository (fast, works offline):

```bash
rm -rf /tmp/kinetic-merge-benchmark-scratch
git clone . /tmp/kinetic-merge-benchmark-scratch
```

Commit pairs:
- **Heavyweight (`MatchAnalysis` focus)**:
  - `OURS=0a3231cc854f22aea157d53de8cc0e2b9ac42d44`
  - `THEIRS=593f830b03ee00d39baf778f7a900389896a93c4`
- **Tricky (`SectionedCodeExtension.merge` focus)**:
  - `OURS=6e0b6821fa8fe53465c3355793b61ac425a10c1a`
  - `THEIRS=55fef2f785334b7bf99fc592dd101a462cbb2c6d`

Reset the scratch repo before every run (aborting any in-progress merge and removing untracked files):

```bash
git -C /tmp/kinetic-merge-benchmark-scratch merge --abort 2>/dev/null || git -C /tmp/kinetic-merge-benchmark-scratch reset --hard
git -C /tmp/kinetic-merge-benchmark-scratch clean -fd
git -C /tmp/kinetic-merge-benchmark-scratch checkout $OURS
```

## 2. Run Clean Timed Benchmarks

Always pass a literal `baseDirectory` and explicitly clear `javaOptions` (the persistent `sbt` server retains prior
`set` overrides and does not see per-command shell env vars):

```bash
sbt "; project gitCliApplication ; set Compile / run / fork := true ; set Compile / run / javaOptions := Nil ; set Compile / run / baseDirectory := file(\"/tmp/kinetic-merge-benchmark-scratch\") ; run --no-progress --no-commit $THEIRS"
```

- Both conflicted merges and clean `--no-commit` merges exit with code `1` from the `sbt` runner—this is expected.
  Check the final console message (`"Successful merge, leaving merged changes in the index for review..."` vs
  `"Merge conflicts found, handing over for manual resolution..."`) to distinguish outcomes.
- Extract key phase timings from console output:
  - `Match analysis - all sure-fire matches found working down from size:`
  - `Match analysis - all tiny matches found working down from size:`
  - `Meta-match analysis - all sure-fire matches found working down from size:`
  - `Match analysis - number of matches reconciled to eliminate overlaps:` / `subsumption:`
  - `Files merged:`
  - `Post-alignment merge processing:`
- Check host load (`uptime`) and compare **untouched phases** (`Match analysis`, `Post-alignment merge processing`)
  alongside the target phase before drawing conclusions from a timing delta—background CPU contention slows all phases
  proportionally and can masquerade as a code regression.
- **Benchmarking a baseline branch from a linked worktree**: If the baseline branch (e.g. `main`) is already checked
  out in another worktree, `git checkout <baseline>` fails. Temporarily detach with `git checkout --detach <baseline>`
  for the baseline runs, then switch back with `git checkout <feature-branch>`.

## 3. Capture & Verify Merge-Output Parity

After running the baseline build, snapshot the scratch repo outcome. Always pass `--no-ext-diff` (user gitconfig may
configure an external diff driver such as `difft` that is unavailable or non-standard) and capture **both**
unstaged/conflicted diffs (`diff --no-ext-diff`) and staged diffs (`diff --no-ext-diff --cached`)—clean `--no-commit`
merges stage all changes in the index, so plain `git diff` is empty:

```bash
git -C /tmp/kinetic-merge-benchmark-scratch status --porcelain > /tmp/baseline-status.txt
git -C /tmp/kinetic-merge-benchmark-scratch diff --no-ext-diff > /tmp/baseline-diff.txt
git -C /tmp/kinetic-merge-benchmark-scratch diff --no-ext-diff --cached > /tmp/baseline-cached-diff.txt
```

After each optimization step, confirm identical merge output:

```bash
diff -u /tmp/baseline-status.txt <(git -C /tmp/kinetic-merge-benchmark-scratch status --porcelain)
diff -u /tmp/baseline-diff.txt <(git -C /tmp/kinetic-merge-benchmark-scratch diff --no-ext-diff)
diff -u /tmp/baseline-cached-diff.txt <(git -C /tmp/kinetic-merge-benchmark-scratch diff --no-ext-diff --cached)
```

For conflicted benchmarks (e.g., Tricky's `Main.scala`), `git diff --no-ext-diff` shows a combined unmerged diff; also
copy the conflicted working-tree file(s) before resetting so you can inspect conflict-marker counts
(`grep -c '^<<<<<<<'`) and plain `diff -u` between baseline and candidate conflict hunks directly.

## 4. Profile with JDK Flight Recorder (JFR)

Do **not** use JFR runs for official timings (~10–15% overhead). Record a dedicated profile:

```bash
rm -f /tmp/profile.jfr
sbt "; project gitCliApplication ; set Compile / run / fork := true ; set Compile / run / javaOptions := Seq(\"-XX:StartFlightRecording=filename=/tmp/profile.jfr,settings=profile\") ; set Compile / run / baseDirectory := file(\"/tmp/kinetic-merge-benchmark-scratch\") ; run --no-progress --no-commit $THEIRS"
```

Immediately reset `Compile / run / javaOptions := Nil` on the next clean run.

### Analyze JFR Correctly

Use the JDK's `jfr` binary (`$(/usr/libexec/java_home)/bin/jfr`):

1. Quick overview (hot methods, allocations, GC, CPU utilization):
   ```bash
   JFR="$(/usr/libexec/java_home)/bin/jfr"
   $JFR view --width 160 hot-methods /tmp/profile.jfr
   $JFR view --width 160 allocation-by-class /tmp/profile.jfr
   $JFR view --width 160 allocation-by-site /tmp/profile.jfr
   $JFR view --width 160 cpu-load /tmp/profile.jfr
   ```
2. **Full call-tree breakdown (critical `--stack-depth 64` flag!)**:
   `jfr print` defaults to `--stack-depth 5`, which hides outer `MatchAnalysis` callers. Always pass `--stack-depth 64`,
   note that JDK 26's `settings=profile` records allocations as `jdk.ObjectAllocationSample` (with field `weight`)
   rather than `jdk.ObjectAllocationInNewTLAB`/`jdk.ObjectAllocationOutsideTLAB`, and separate the main sequential thread
   (`io-compute-*`) from parallel worker threads (`scala-execution-context-global-*`) to identify wall-clock Amdahl
   bottlenecks:
   ```bash
   "$(/usr/libexec/java_home)/bin/jfr" print --stack-depth 64 --json --events jdk.ExecutionSample /tmp/profile.jfr | python3 -c "
   import sys, json
   from collections import Counter
   events = json.load(sys.stdin)['recording']['events']
   for label, pred in [('MAIN', lambda n: n.startswith('io-compute')), ('PAR', lambda n: 'scala-execution-context' in n)]:
       evts = [e for e in events if pred(e['values'].get('sampledThread', {}).get('javaName', ''))]
       incl = Counter()
       for e in evts:
           st = e['values'].get('stackTrace')
           if not st: continue
           for k in {f['method']['type']['name'].split('/')[-1] + '.' + f['method']['name'] for f in st['frames']}:
               incl[k] += 1
       print(f'=== {label} ({len(evts)} samples) ===')
       for k, v in incl.most_common(25):
           print(f'  {v:5d} ({100*v/max(1,len(evts)):5.1f}%) {k}')
   "
   ```

## 5. Step-by-Step Optimization Discipline

- Apply independent optimizations one at a time in separate commits.
- Revert any speculative optimization that regresses timings or adds complexity without a measurable win; inspect JFR
  `hot-methods` and `allocation-by-site` for hidden Scala stdlib boxing (e.g., `Array.fill` vs `java.util.Arrays.fill`).
- When refactoring hot loops with Scala 3 `opaque type`s or `inline` helpers, inspect the compiled bytecode with
  `javap -c -p` under `target/out/jvm/scala-3.9.0/kinetic-merge-core/classes/` to verify:
  1. **Zero primitive boxing** (`boxTo*` / `unboxTo*`) in the hot method.
  2. **Method bytecode size `< 8,000` bytes**: HotSpot C2 skips compilation of methods exceeding `HugeMethodLimit`
     (`8,000` bytes by default, `DontCompileHugeMethods`), silently falling back to the interpreter (which caused a 2.7×
     regression when an `inline` helper expanded the LCS DP lambda to `12,576` bytes). Keep repeated non-trivial helpers
     non-`inline` so C2 compiles the hot loop and inlines them at JIT time instead.
- After each step: run targeted tests (`sbt "; project coreLibrary ; testOnly *SectionedCodeExtensionTest*"`), verify
  benchmark timing and merge-output parity, format modified files with subproject-scoped `scalafmtOnly`, and commit.
- Clean up `/tmp/kinetic-merge-benchmark-scratch` and `/tmp/profile.jfr` when finished.
