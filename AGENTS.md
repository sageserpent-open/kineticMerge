# Project: kineticMerge

# Orientation

The project is split into three subprojects:

1. A core library.
2. A CLI application that works with a Git repository.
3. A tool CLI application that works with directory trees.

Before exploring Scala source files or proposing architectural changes, **read the relevant design documents in
`documents/designNotes/` first** so you do not rediscover existing abstractions:

- `jobDescription.md` / `problemSpace.md` — Core merge goals, code motion rules, and edge cases.
- `componentBreakdown.md` — High-level architecture across the three subprojects (`core-library`,
  `git-cli-application`, `tool-cli-application`).
- `sectionedCode.md` — Match discovery, fingerprinting, meta-matching, overlap/subsumption reconciliation, and file
  sectioning.
- `parallelMatchesAndBlocks.md` — Grouping matches across base/left/right and forming blocks.
- `approximateLCS.md` — The LCS matching algorithm and threshold parameters.
- `codeMotion.md` — How moved, split, and concatenated code blocks are migrated during a merge.

## Stack & Build Tool

- Language: Scala 3 (inspect `build.sbt` first for exact Scala version, compiler flags, and library dependencies).
- Build tool: `sbt`.
- From moment to moment, run targeted compilation or single test suites rather than full test runs to keep feedback
  fast:
    - Compile: `sbt "; project root ; Test/compile"`
    - Single test: `sbt "; project coreLibrary ; testOnly *TestName*"`
- **Persistent `sbt` server gotchas**:
    - `sbt` retains the active subproject and ad-hoc `set` overrides across invocations. Always prefix commands with an
      explicit project (e.g., `sbt "; project coreLibrary ; testOnly *SectionedCodeExtensionTest*"` or
      `sbt "; project root ; test"`), and reset `Compile / run / javaOptions := Nil` after any profiling run.
    - The persistent server does not pick up per-command shell environment variables via `sys.env(...)`; pass literal
      paths in `set` expressions instead.
    - To format only modified files without touching unrelated code, run `scalafmtOnly` scoped to each subproject using
      paths relative to that subproject, e.g.:
      `sbt "; project coreLibrary ; Compile / scalafmtOnly src/main/scala/com/sageserpent/kineticmerge/core/MatchAnalysis.scala"`
    - **sbt 2 + JDK 24+ cached JUnit XML restore limit**: `.jvmopts` sets `-Djdk.xml.maxGeneralEntitySizeLimit=0` and
      `-Djdk.xml.totalEntitySizeLimit=0` for the sbt server JVM so `JUnitXmlTestsListener.markCached` does not fail with
      `JAXP00010003` when restoring large cached Americium JUnit XML reports (e.g. `RollingHashTest.xml`). If an older
      persistent sbt server was started without these flags, run `sbt shutdown` once so it restarts with `.jvmopts`.
    - **sbt 2 `export fullClasspath` format**: In sbt 2, `export fullClasspath` prints `List(${OUT}/...)` rather than a
      runnable classpath string. To invoke the CLI directly with `java -cp` (e.g., for testing terminal TTY output
      outside `sbt run`), stage JARs via `sbt "; project gitCliApplication ; stagedJarsForJReleaserDirectory"` and run
      against `<stagedJarsForJReleaser>/*`.
- Some of the heavyweight property-based tests are run on a fixed time budget: these take several minutes to run, and
  optimising the code results in more test cases being run, rather than shorter test durations! `SectionedCodeTest` has
  several of these, so be careful there.
- `SectionedCodeExtensionTest` is fairly quick to run, and exercises quite a lot of the codebase, so it makes a good
  first choice for moment to moment validation.
    - When writing synthetic token fixtures for `SectionedCodeExtensionTest`, keep stationary blocks strictly larger
      (in token count) than moved blocks so the LCS does not flip which side moves, use completely disjoint tokens
      (including avoiding shared punctuation like `,`) on lines intended to conflict so `withTinyMatches` does not align
      and collapse them, and compare token sequences with `Token.equality` when asserting content-only equivalence on
      `MergedWithConflicts` (or exact `==` when verifying whitespace-sensitive outcomes). If a test needs two adjacent
      unmatched spans in `base` to split into distinct `Section`s without moving content, place the second span in a
      separate unchanged helper file of size `minimumMatchSize` with no surrounding padding that would subsume it.
      Note that `Token.text` includes trailing whitespace (`WithTrailingWhitespace`, so trim when matching bare token
      strings), and `verifyAbsenceOfContent` expects single-side deletions (key present, empty content) whereas
      coincidental two-side deletions omit the path from `mergeResultsByPath` altogether.
    - `ExpectyFlavouredAssert.assert(...)` fails to type-check when a path-dependent `LazyZip2`/`LazyZip3` expression
      (e.g. ``(a `lazyZip` b).map(...)``) is passed directly inside `assert(...)`; bind the result to a `val` first.
    - `sbt-jupiter-interface` ignores `-- --include-method=...` on `testOnly` and runs the entire test class (be aware
      when targeting large suites like `MainTest`).
    - Prefer Americium `Trials` (`@TestFactory` + `dynamicTests`, combining exhaustive `Trials.api.choose(...)` over hot
      ranges with `Trials.api.integers(...)` sampling via `Trials.api.alternate(...)`) over hand-rolled `for` loops inside
      a single `@Test` so test cases stay isolated and shrinkable, and separate unrelated assertions into distinct test
      methods.
    - In `MainTest`, `com.sageserpent.americium.junit5.*` shadows `java` (prefix Java references with `_root_.java.*`),
      guard POSIX permission setup/assertions (`os.perms`) with `isPosixFileSystem`, and pass explicit smaller thresholds
      (e.g., `minimumMatchSize = 4, minimumMoveSize = 4, minimumAmbiguousMatchSize = 4`) when writing compact synthetic
      move/convergence fixtures since `ApplicationRequest.default` sets `minimumMoveSize = 7` and
      `minimumAmbiguousMatchSize = 10`.
- Releases are done on GitHub, using GitHub workflows that invoke
  both https://github.com/guardian/gha-scala-library-release-workflow and JReleaser.
    - Keep `release.github.overwrite: false` (with `update.enabled: true`, `sections: [ASSETS]`,
      `changelog.enabled: false`, and `releaseNotes.enabled: false`) in `jreleaser.yml` so JReleaser updates assets
      without wiping release notes created by `gha-scala-library-release-workflow`.
    - For JLink cross-assembly invariants (two-pass Corretto JDK split with `osx-x86_64` pinned at JDK 27), local
      testing (`scripts/test-local-assemble.sh`), and zero-Sonatype CI testing (`test-assemble.yaml`), load the
      `release-and-jlink-assembly` skill under `.agents/skills/release-and-jlink-assembly/SKILL.md`.
- For running the Tricky and Heavyweight manual benchmarks, merge-output parity checks, and JFR profiling, load the
  `benchmark-and-profile` skill under `.agents/skills/benchmark-and-profile/SKILL.md` (**never** run benchmark merges
  directly in the session workspace — always clone `.` into `/tmp/kinetic-merge-benchmark-scratch`).
- For evaluating a Kinetic Merge build against historical two-parent merge commits across real-world and dogfood
  repositories (`git/git`, `django/django`, and Kinetic Merge itself) in isolated `/tmp/km-eval-*` clones, load the
  `historical-merge-evaluation` skill under `.agents/skills/historical-merge-evaluation/SKILL.md`.
- For running `sbt scoverage` and `sbt stryker4s` diligence passes on PR changes (working around sbt 2 coverage
  persistence, Scala 3.9.0 / `dotty-cps-async` instrumentation blind spots, and Stryker4s CPU-contention false
  timeouts), load the `coverage-and-mutation-testing` skill under
  `.agents/skills/coverage-and-mutation-testing/SKILL.md`.

## Coding Conventions

- Write idiomatic, functional Scala; prefer immutable data structures (`Vector`, `List`, `Map`) and pure functions.
- Prefer Scala's 2-way / 3-way `lazyZip` (as in `MatchAnalysis.scala` and `Resolution.scala`) over index tabulation or
  intermediate tuple `zip` when mapping equal-length `IndexedSeq`s directly to `IndexedSeq`, and prefer Cats `Ior`
  over paired `Option`s plus a runtime `require` when at least one value must be present.
- To attach a side-channel observation to an existing `MergeAlgebra`, extend `MergeAlgebra.NoOp` and compose via
  `lhs.product(rhs)` rather than hand-writing forwarding boilerplate, and keep algebras uniform in `Item` (confining
  `Section[Element]`-to-`Element` unpacking to `Resolution.expandSection`, where `Section` positional identity is still
  available).
- Keep the core merge preference rules in `merge.scala` untouched unless strictly unavoidable (they encode hard-won
  property-test invariants, including greedy edit coalescing), and keep `MoveExplorationMergeResult.conflict` forwarding
  directly to `mergeAlgebra.conflict` so origin-side suppression and conflict fixups stay concentrated in
  `MoveAwareMergeAlgebra`.
- In `SectionedCodeExtension.merge`, keep splice anchor sets partitioned by side (`anchorsOnLeft`/`anchorsOnRight`,
  `moveDestinationAnchorsOnLeft`/`Right`, `oppositeSideAnchorsOnLeft`/`Right`) rather than filtering cross-side pools
  inside per-side scanners, and keep divergent moves out of anchor-based boundary stopping (`codeMotionAcrossAFileRename`
  relies on surrounding inter-file splices scanning across divergent move destinations).
- In `MatchAnalysis`, keep pairwise matches non-knockout during sure-fire and small-fry discovery and retain
  `reconcileSubsumingMatches`: together they solve three coupled problems — carving embedded `AllSides` matches out of
  larger pairwise matches on single-side-edited files, letting larger pairwise matches suppress coincidental cross-file
  `AllSides` matches that would otherwise punch unmatched holes in `BaseAndLeft`/`BaseAndRight` runs, and discovering
  1-to-2+ duplicate copies (`issue144BugReproduction`). Keep `withTinyMatches` split into `AllSidesOnly` (reusing
  existing `AllSides`-only knockouts so larger pairwise matches do not blind tiny `AllSides` matches) followed by
  `PairwiseOnly` (with existing pairwise and newly found tiny `AllSides` knocked out), and keep `SectionedCode.of`'s
  `discoverParallelMatchesFrom` fixpoint committing retained parallel matches while reinstating only orphaned `AllSides`
  sections. Keep `emitPairwiseSubsumedAllSidesPacked` (allowing offset-aligned `AllSides` matches inside enclosing
  `BaseAndLeft`/`BaseAndRight`/`LeftAndRight` outlines to evade `minimumAmbiguousMatchSize` while capped at
  `ambiguousMatchesThreshold`) paired with Stage 1 meta-match corroboration in `parallelMatchesOnly` (discarding
  ambiguous `< minimumAmbiguousMatchSize` singletons outside `>= 2`-section parallel runs, since
  `metaMatchConfiguration` uses `minimumAmbiguousMatchSize = 1`). Do not remove `AllSides` knockouts from
  `FingerprintedInclusions` or replace `withBoundarySplitDuplicateAllSidesMatches` /
  `withAbuttingDuplicatePairwiseMatches` with unconstrained 2-side `AllSides`-splits-`AllSides` fragmentation (#571):
  `AllSides` knockouts are required both for Heavyweight performance and to stop boilerplate in unrelated new/edited
  files from cannibalizing clean matched files.
- Reuse `Match.size` (`extension [Element](aMatch: Match[Section[Element]]) def size: Int` on `object Match`) rather
  than defining local match-sizing helpers; prefer `Set.intersect` over `.filter(otherSet.contains)`; and name
  `@tailrec` helpers by what they do (e.g. `insertSplices`, `substituteThroughSections`) rather than stressing
  iteration/fixpoint mechanics or incidental implementation details.
- Use `scala.collection.decorators.mapDecorator`'s `mergeByKey` for one-shot two-way map joins, not inside `foldLeft`
  accumulators: `mergeByKey` is `O(|lhs| + |rhs|)` per step and allocates an intermediate map, turning incremental map
  merges over many files/groups into `O(N²)` (prefer `rhs.foldLeft(lhs)` instead).
- In `CodeMotionSummary` / `CodeMotionDiagram`, project `MoveDestinationsReport` directly onto
  `SectionedCode.parallelMatchesGroupIdsByMatch` (not `SectionedCode.Block`, which eliminates nested blocks), keep
  user-facing terminology consistent with Kinetic Merge's match-centric CLI (`token`/`tokens` and `matches` in prose and
  legends; `<N>t` and `<N>m` in compact badges, not `tok`/`secs`/`<N>x`; `"same destination"` in `flow`/`columns`/`boxes`
  and `"colliding ↳"` in `strips`, avoiding `"converged"`/`"converging"`), keep all `flow` mini-bar glyphs within the
  Unicode Block Elements block (`U+2580–U+259F`: `░`, `▌`, `▐`, `█`, `▄`, `▖`, `▗`) to prevent cross-block font-fallback
  drift, keep `strips`'s background-coloured `stripPillPalette` separate from `boxes`'s foreground `chipPalette`, leave
  the non-moving opposing side blank (` `) in `strips` (reserving `=` for genuinely stationary groups and `·` for edits),
  use the group-ID legend (`[id] move group (colour = group)`) in `boxes` and `strips` rather than side-colour legends,
  and align `flow` destination mini-bars horizontally across prefixed (`ours:`/`theirs:`) and unprefixed rows.
- Keep trailing-newline / `characterOffset == 0` line-boundary calculations encapsulated inside
  `MappedContentSourcesOfTokens.LineInformation` (`inclusiveEndLineFor`, `lineRangeFor`, `lineCount`) rather than
  duplicating `TextPosition` adjustments in outer helpers.
- In `gitCliApplication.Main`, do not synthesize working-tree files or POSIX file modes directly via `os.write.over`,
  `os.perms`, or `java.nio.file`: record resolved blobs and modes in the Git index first (`update-index --index-info`),
  then materialize working-tree files via `checkoutFileFromIndex` (`git checkout-index --force [--stage=N] -- <relPath>`).
  For conflicted merges, materialize stages 1/3 via `withCheckedOutStageTemporaryFile`
  (`git checkout-index --stage=<N> --temp -- <relPath>` with `IO.guarantee` cleanup) and run `git merge-file --diff3`
  in place so all three inputs pass through Git's `core.autocrlf` / `.gitattributes` filters identically (mixing
  `checkout-index` CRLF output with raw `os.temp` LF blobs turns single-line conflicts into whole-file conflicts on
  Windows). Pass `"--", path relativeTo workingDirectory` (forward slashes via `os.RelPath`) to Git plumbing commands
  rather than absolute `os.Path`s, and keep every `os.proc(...)` call inside lazy `IO { ... }` (never bare/eager in a
  `Workflow`-returning helper) so `.guarantee` cleanup and `.labelExceptionWith` error handling always run.
- By all means use monadic workflows and augment this with abstractions from the Cats library, but be sparing regarding
  use of `IO` - this has been confined to the `Main` classes so far, where exceptions and logging are unavoidable.
- 'Direct-style' syntax is used for `IO`-based workflows to make giant workflows easier to read and less daunting to
  people coming from an imperative programming background, but stick with conventional monad workflow syntax for things
  like `Option`, `Either`, collections etc.
- Include explicit return types on all public methods and values.
- Match existing formatting, naming, and package structure in the repository. Do use the Scalafmt tool to perform
  reformatting when changes are made; there is a configuration file `.scalafmt.conf` in the project root for this.
  Refrain from reformatting code that is otherwise untouched.

## Agent Workflow

- Before editing files, read the relevant source files and tests to understand existing abstractions.
- It's OK to break up work into incremental commits, as long as these represent chunks of activity that make sense in
  isolation - eg, adding a new test, or refactoring some existing code as a preliminary step to following work. It's OK
  to have a test break in a commit if the intent is to fix it up as soon as possible in a following commit - this is
  handy for providing a backstop in a complex piece of work. This also allows proof of "red-green-refactor" over a
  series of commits.
- Include a Git `Assisted-by: <AGENT_NAME>:<MODEL_VERSION>` trailer on every commit you create (for example,
  `Assisted-by: Antigravity-CLI:gemini-4-neon`). Do **not** use `Co-authored-by:` for AI assistance. When running under
  Antigravity, the workspace `PreInvocation` hook in `.agents/hooks.json` automatically tracks the active agent surface
  and orchestrating model (including mid-session model switches) and injects the exact `Assisted-by:` trailer to use.
- Before rewriting branch history (e.g., rebasing or amending existing commits), create a local backup branch pointing
  at the current `HEAD` (e.g., `git branch backup/<branch>-pre-<change> HEAD`), verify tree parity after the rewrite,
  update the remote with `git push --force-with-lease` (never bare `--force`), and leave the backup branch in place for
  the user to tidy up.
- When opening a pull request or posting PR/issue comments and review replies with `gh`, pass
  `--repo sageserpent-open/kineticMerge` explicitly (no default `gh` repo is configured on local clones), structure PR
  bodies with an introductory summary, benchmark timings where relevant, and a commit-by-commit walkthrough aligned with
  the branch commits, and identify the acting agent in the PR body or comment using the same
  `<AGENT_NAME>:<MODEL_VERSION>` convention as the `Assisted-by:` commit trailer (e.g.,
  `Antigravity-CLI:gemini-4-neon-high`) so agent-authored messages are clearly distinguished from the repo owner's.
- When applying multiple independent performance optimizations, implement, commit, and benchmark them step-by-step
  rather than in one big-bang change so each optimization's individual timing impact is clearly measured.
- When an approach is superseded by a better design or a spike proves a tempting simplification is a dead end, preserve
  the alternative on GitHub (via a closed PR or pushed `spike/*` branch) and cross-reference its commit SHA (written
  **bare without backticks** so GitHub auto-links it as a commit reference and retains it against garbage collection)
  and benchmark/quality findings in a tracking GitHub issue rather than cluttering `main` with implement-and-revert
  commits.
- Work isn't finished until:
    1. It is fully verified with `sbt "; project root ; test"`.
    2. The manual benchmark has been run (see `.agents/skills/benchmark-and-profile/SKILL.md`).
    3. Any major design changes have been recorded in directory `documents/designNotes` (when adding Excalidraw SVG
       diagrams under `documents/designNotes/diagrams/`, match the existing Virgil font `<defs>` and styling, and
       visually inspect rendered previews via `qlmanage -t -s 1600 -o /tmp ...` before committing).

## Logs from Kinetic Merge

- Set the root logging level via the Java system property: `logback-root-level`, eg:
  `JAVA_OPTS=-Dlogback-root-level=INFO kinetic-merge --no-progress ....` when running from a shell.
- **Test logs in `sbt`**: `core-library/src/test/resources/logback-test.xml` uses `logback-test-root-level` (not
  `logback-root-level`), and `build.sbt` sets both `Test / javaOptions += "-Dlogback-test-root-level=OFF"` and
  `Test / logLevel := Level.Error`. To see logs from a targeted test, override both while keeping `-Xmx8G`, then run
  `reload` afterwards so the persistent `sbt` server restores `build.sbt` defaults:
  `sbt "; project coreLibrary ; set Test / logLevel := Level.Info ; set Test / javaOptions := Seq(\"-Dlogback-test-root-level=INFO\", \"-Xmx8G\") ; testOnly ..."`
- The initial match discovery performed by `MatchesAndTheirSections.withAllMatchesOfAtLeastTheSureFireWindowSize`
  can lead to exceptionally verbose logs for realistic merges such as the benchmark merge; this is mostly down to
  ambiguous matches being rejected. Don't waste context ploughing through the entire log - search with a regular
  expression of the form "Search for matches whose size is no less than: \d+ has terminated; results are:" in order to
  skip past big spans of match discovery - there may be one, two or three discovery phases to get past.
- To get past the move exploration merge log outputs, look for "Move evaluation:", what follows this is the final global merge
  processing pipeline.
- Use the command line option `--no-progress` to prevent the progress bar from interfering with log output: in theory
  redirection of the output should disable the progress bar anyway, but this makes sure.
