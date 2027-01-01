---
name: coverage-and-mutation-testing
description: >-
  Run sbt scoverage coverage analysis and sbt stryker4s mutation testing on
  Kinetic Merge PR changes, working around sbt 2 coverage persistence,
  Scala 3.9.0 / dotty-cps-async instrumentation blind spots, and Stryker4s
  CPU-contention false timeouts. Use when performing test-diligence passes on
  modified production files.
---

# Kinetic Merge Coverage & Mutation Testing Runbook

Use this workflow when auditing statement/branch coverage (`sbt scoverage`) and mutation resilience (`sbt stryker4s`) for a pull request or feature branch.

## 1. Running `sbt scoverage` Cleanly Under sbt 2

### Single-session requirement

In sbt 2, `coverage` does **not** survive cleanly across separate CLI invocations: starting a subsequent `sbt` command without `coverage` restores un-instrumented bytecode from sbt 2's disk cache and wipes `scoverage-data/`.

Run all targeted suites and `coverageReport` tasks in **one** `sbt` invocation starting with `coverage` and ending with `project root ; coverageOff`:

```bash
sbt "; project root ; clean ; coverage ; project coreLibrary ; testOnly *MergeResultTest* *MergeTest* *MergeAlgebraTest* *MoveAwareMergeAlgebraTest* *ResolutionTest* *SectionedCodeExtensionTest* *TokenTest* *SectionedCodeTest* ; project gitCliApplication ; testOnly *MainTest* ; coverageReport ; project toolCliApplication ; testOnly *MainTest* ; coverageReport ; project coreLibrary ; coverageReport ; project root ; coverageOff"
```

- Run `project coreLibrary ; coverageReport` **last** so `coreLibrary`'s report captures combined coverage from both unit tests and CLI integration tests (scoverage bakes `coreLibrary`'s measurement directory into its instrumented classes).
- Always run `sbt "; project root ; clean"` afterwards so scoverage instrumentation is cleared before running `stryker4s`.
- Under sbt 2, generated XML reports live at:
  - `target/out/jvm/scala-3.9.0/kinetic-merge-core/classes/scoverage-report/scoverage.xml`
  - `target/out/jvm/scala-3.9.0/kinetic-merge/classes/scoverage-report/scoverage.xml`
  - `target/out/jvm/scala-3.9.0/kinetic-merge-tool/classes/scoverage-report/scoverage.xml`

## 2. Scoverage Compiler Blind Spots in Kinetic Merge

Never trust `100%` or `0 uncovered` on PR lines from `scoverage.xml` without first checking compiler warnings and the instrumented line spans:

1. **Scala 3.9.0 `InstrumentCoverage` 3,000-AST-node limit**:
   Scala 3.9.0 skips coverage instrumentation (emitting only a compiler warning: `Skipping coverage instrumentation for large method body ... exceeds threshold 3000`) for large method bodies, leaving them with **zero** statements in `scoverage.xml`. Methods known to exceed this limit include:
   - `SectionedCodeExtension.merge` (~14,820 nodes) and `longestCommonSubsequenceOf` (~5,622 nodes)
   - `gitCliApplication.Main.{mergeInputsOf, indexUpdates}` (~3,329 and ~13,094 nodes)
   - `merge.mergeUsing` (~14,614 nodes)
   - `MatchAnalysis.emptyInternalInContextOf`
   - `CodeMotionDiagram.{renderFlow, renderColumns, renderStrips, renderBoxes}` and `CodeMotionSummary.from`
2. **`dotty-cps-async` (`reify { ... }`) blocks in CLI `Main.scala` files**:
   Macro-transformed `reify { ... }` workflow bodies in `gitCliApplication/Main.scala` and `toolCliApplication/Main.scala` are not attributed back to user source lines by `InstrumentCoverage`, leaving most of those files uninstrumented in `scoverage.xml`.

Pair `scoverage` with `stryker4s` to cover both blind spots: Stryker4s mutates Scalameta ASTs *before* `dotty-cps-async` expansion and Scala 3's `InstrumentCoverage` phase.

## 3. Running `sbt stryker4s` Safely and Accurately

### Recommended `stryker4s.conf` settings

`stryker4s.conf` is tracked in Git. Temporarily configure it for each target subproject/file (or small group of files) and **always** restore it via `git checkout -- stryker4s.conf` when finished:

```hocon
stryker4s {
  mutate: [
    "src/main/scala/com/sageserpent/kineticmerge/core/MergeResult.scala"
  ]
  test-filter: [
    "com.sageserpent.kineticmerge.core.MergeResultTest",
    "com.sageserpent.kineticmerge.core.MergeTest",
    "com.sageserpent.kineticmerge.core.MergeAlgebraTest",
    "com.sageserpent.kineticmerge.core.MoveAwareMergeAlgebraTest",
    "com.sageserpent.kineticmerge.core.ResolutionTest",
    "com.sageserpent.kineticmerge.core.SectionedCodeExtensionTest"
  ]
  concurrency: 3
  timeout: 60000
  timeout-factor: 5.0
  reporters: ["console", "json"]
  scala-dialect: "scala3"
}
```

Run scoped to the owning subproject:

```bash
sbt "; project coreLibrary ; stryker"
# or:
sbt "; project toolCliApplication ; stryker"
```

Copy `<subproject>/target/stryker4s-report/<timestamp>/report.json` to a scratch directory after each run so subsequent runs do not obscure earlier results.

### Critical pitfalls to avoid

- **CPU-contention false timeouts**: Stryker4s's default `concurrency` (`(cores / 4) + 1`, e.g., 5 on a 16-core host) paired with `timeout: 5000` and `timeout-factor: 1.5` causes severe **false `Timeout`s** (which Stryker4s counts as *detected*!) on fast parallel test suites such as `SectionedCodeExtensionTest` and `toolCliApplication/MainTest`. A solo baseline completes in ~7s (setting a ~16s timeout), after which 5 concurrent JVMs running parallel Scala collections saturate CPU and push normal test runs over 16s. Setting `concurrency: 3`, `timeout: 60000`, and `timeout-factor: 5.0` eliminates false timeouts. Always inspect `Timeout` counts in `report.json` — a `Timeout` on a log `StringLiteral` is a dead giveaway of CPU contention.
- **Never include `SectionedCodeTest` in `test-filter`**: `SectionedCodeTest` runs fixed-time-budget Americium tests (~10–12 minutes per run), which would hang for hours per file under mutation testing.
- **Class-level test granularity (`gitCliApplication/Main.scala`)**: `sbt-jupiter-interface` runs tests at class granularity (visible in `report.json`'s `coveredBy` arrays). Because `gitCliApplication/MainTest` takes ~6–8 minutes per run and `gitCliApplication/Main.scala` is ~3.4k lines (~300+ covered mutants), full-file Stryker4s on `gitCliApplication/Main.scala` takes ~4–10 hours. Instead, audit `gitCliApplication/Main.scala`'s PR hunks directly against `gitCliApplication/MainTest.scala` and cross-reference findings from `toolCliApplication/Main.scala` (whose `MainTest` runs in ~7–13s).
- **Static mutants and Scala 3 `end` markers**:
  - `val` initializers on objects/givens (e.g., `Token.convergenceFormat.convergenceFooter`) are marked `Ignored` (`static: true`) by Stryker4s — verify they are covered by direct assertions rather than treating them as gaps.
  - Scala 3 optional `end` markers can occasionally trigger misaligned end-marker compilation errors on mutated code (as happened historically on `SectionsSeen.scala`); do not silently remove `end` markers from tracked production code purely for a diligence pass.

## 4. Scoping and Classifying PR Diligence Findings

- **Isolate PR lines accurately**: For files touched only by the PR, extract `HEAD` line numbers from `git diff --no-ext-diff -U0 <base>..HEAD -- <file>`. When a file was also modified by stacked/merged PRs, map `<base>..<pr-tip>` hunks forward through `<pr-tip>..HEAD` unified-0 diffs rather than relying on raw `git blame` alone (which attributes lines that were modified and later reverted/reformatted).
- **Filter noise before reporting**:
  - Exclude unreachable `require` / `throw AssertionError(...)` invariant guards, log-only string literals or `logger.debug` guards, and environmental CLI failure paths (e.g., Git missing, filesystem I/O errors).
  - Read source context for every remaining `Survived` and `NoCoverage` mutant, explicitly separating **actionable test gaps** from **equivalent mutants** (e.g., fast-path shortcuts like `if !hasConvergences then this`).
