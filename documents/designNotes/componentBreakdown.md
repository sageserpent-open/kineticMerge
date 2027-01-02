# Component Breakdown #

Kinetic Merge is structured into three SBT subprojects:

1. `coreLibrary` (published artifact `kinetic-merge-core`): Contains the Git-agnostic core data structures, algorithms,
   match analysis, block construction, LCS, and code motion merge algebras under package
   `com.sageserpent.kineticmerge.core`.
2. `gitCliApplication` (executable `kinetic-merge`): Contains the CLI application integrating with Git repositories
   under package `com.sageserpent.kineticmerge.gitCliApplication`.
3. `toolCliApplication` (executable `kinetic-merge-tool`): Contains the CLI application operating on arbitrary
   directories under package `com.sageserpent.kineticmerge.toolCliApplication`.

---

## 1. CLI Applications

Both `gitCliApplication` and `toolCliApplication` provide command-line entry points using `scopt` for argument parsing
and implement direct-style monadic workflows via `dotty-cps-async`.

### Monadic Workflows (`Workflow`)

The CLI layers encapsulate effectful, potentially failing operations inside a monad transformer stack:

```scala
type Workflow[Payload] = EitherT[WorkflowLogWriter, String @@ Tags.ErrorMessage, Payload]
type WorkflowLogWriter[Payload] = WriterT[IO, WorkflowLog, Payload]
```

Operations execute on Cats Effect `IO`, accumulating log messages in `WorkflowLog` and capturing failures as tagged
error messages. Direct-style syntax is enabled via `dotty-cps-async`:

- Asynchronous expressions are wrapped in `reify { ... }`.
- Monadic effects are evaluated and extracted within `reify` using `.reflect`.
- A dedicated non-recursive `CpsPureMonadInstanceContext[Workflow]` given instance drives the transformation safely
  without runtime recursion loops.

### `gitCliApplication.Main`

- Entry point for the `kinetic-merge` executable.
- Verifies that Git is installed and that the working directory is clean.
- Resolves the commit SHAs for the merge base, our branch (`HEAD`), and their branch.
- Inspects repository changes (`Main.Change`, `Main.MergeInput`) to classify files into additions, modifications, and
  deletions.
- Maps Git blob contents into `Sources` instances.
- Drives `SectionedCode.of` and `SectionedCodeExtension.merge`.
- Translates the resulting `MergeResult` instances back into Git index entries (stages 1, 2, and 3 for conflicts) and
  working tree files with conflict markers, or creates a merge commit if clean.
- Supports `--no-commit`, `--no-ff`, `--no-progress`, `--no-diagram`, `--diagram-style`, and `--report`.

### `toolCliApplication.Main`

- Entry point for the `kinetic-merge-tool` executable.
- Operates on three directories: `baseDirectory` (common ancestor), `ourDirectory` (left), and `theirDirectory` (right).
- Reads raw files directly from disk into `Sources` instances.
- Executes `SectionedCode.of` and `SectionedCodeExtension.merge`.
- Writes merged outputs directly back to the target directory, emitting conflict markers or staging clean files.
- Supports `--quiet`, `--no-progress`, `--no-diagram`, `--diagram-style`, and `--report`.

---

## 2. Core Library (`com.sageserpent.kineticmerge.core`)

The core library is fully generic over `Path` and `Element`, allowing unit and property-based tests to exercise
algorithms using lightweight simple types, while production applications use `Path` (Git CLI), `RelPath` (Tool CLI) and
`Token` (both).

### `Token` & `Resolution`

- `Token` represents a discrete token of source content (word, number, structural delimiter, contiguous operator-style
  punctuation run such as `+=`, `::`, `//`, `/*`, `*/`, or string literal).
- Folds trailing whitespace into the token as a suffix, while leading line indentation and wrapped multi-line comment
  continuation prefixes (`//`, `///`, and `*` inside `/* ... */`, via `WithLeadingCommentContinuation`) are folded in as
  prefixes.
- Equality, ordering, and hashing ignore trailing whitespace suffixes, leading line indentation, and wrapped comment
  continuation prefixes, providing built-in whitespace and comment-rewrap insensitivity across all matching and diffing
  operations.
- `Resolution[Element]` is a typeclass (with a low-priority `Resolution.defaultResolution` and a dedicated
  `Token.resolution` instance) responsible for resolving `MultiSided` sections and full
  `MultiSidedMergeResult[Section[Element]]` trees into concrete `MergeResult[Element]` values without constraining
  `SectionedCodeExtension` to `Token`. For `Token`, it inspects and recombines leading formatting (indentation and
  wrapped comment continuation prefixes) and trailing whitespace independently of a token's core text at conflict
  boundaries.

### `Sources` & `MappedContentSources`

- Abstract representation of a codebase for a given side (base, left or right).
- Maps file paths to their content sequences.
- Acts as a factory for `Section` instances and maps any section back to its owning file path.
- `filesByPathUtilising` partitions each file into a contiguous sequence of sections such that all mandatory sections
  (from matches) are included, and any gaps are covered by filler sections.

### `Section`

- An immutable closed-open interval `[startOffset, onePastEndOffset)` of token offsets within a specific file on a
  specific side.
- Compared by its defining attributes (`path`, `startOffset`, `size`), *not* by object identity or content equality.
- Provides access to its slice of tokens via `.content`.

### `SectionsSeen`

- Replaces earlier fingertree structures to provide fast interval intersection and subsumption queries (`filterIncludes`,
  `filterIntersections`, and zero-allocation short-circuiting predicates `existsOverlapsOrIsSubsumedBy` and
  `existsStrictlyIncluding`).
- Uses an internal, persistent, high-performance augmented treap, indexing sections by `startOffset` and augmented with
  the maximum `onePastEndOffset` of its subtrees.
- Each treap node caches its precomputed `hashCode` as a `val` to provide determinism in the treap implementation while
  keeping the random balancing aspect of a treap.
- Unlike a standard treap, multiple equivalent items can be stored without deepening the tree - this avoids stack
  overflows in certain pathological situations.

### `DisjointIntRanges`

- An immutable set of disjoint, non-abutting inclusive integer ranges backed by `scala.collection.immutable.TreeMap`
  (a persistent Red-Black tree), guaranteeing $O(\log K)$ worst-case depth for range insertions, removals, and splits.
- Used by `MatchAnalysis` to represent `FingerprintedInclusions`, avoiding the unbalanced tree degeneration that
  `cats.collections.Diet` can suffer under monotonically ordered range knockouts.

### `Match`

- Represents matched sections across sides:
    - `Match.AllSides(base, left, right)`: Matches across all three sides.
    - `Match.BaseAndLeft(base, left)`: Pairwise match between base and left.
    - `Match.BaseAndRight(base, right)`: Pairwise match between base and right.
    - `Match.LeftAndRight(left, right)`: Pairwise match between left and right.
- Sections in a match need not reside at the same file path (supporting inter-file code motion).

### `RollingHash`

- Fast polynomial hash (Rabin-Karp style) operating in `Long` arithmetic modulo the 61-bit Mersenne prime $2^{61} - 1$
  using `Math.multiplyHigh` for exact, overflow-free, division-free modular multiplication over `Int` element hashes.
- Supports both streaming rolling windows (`RollingHash.Factory` / `pushInt`) and precomputed prefix polynomial hashes
  (`RollingHash.PrefixHashes`), allowing `MatchAnalysis` to compute any window's 61-bit fingerprint in $O(1)$ time
  without re-hashing elements or priming windows on each binary-search probe.

### `MatchAnalysis`

- The core engine for match discovery and reconciliation.
- Implements:
    1. Iterated binary search (with deferred state materialization until optimal commit, coalesced-span upward search
       narrowing, `FingerprintLocationMap` pairwise-subsumption pre-filtering, and adaptive downward galloping for
       dense match-size clusters) for surefire matches above the sure-fire window size.
    2. Linear scan downward through window sizes for small-fry matches.
    3. Discovery of tiny matches (down to window size 1) intended to break up gap fills.
    4. `parallelMatchesOnly`: uses meta-matching over matched section sequences to thin out ambiguous matches, retaining
       parallel matches.
    5. `reconcileOverlappingMatches`: resolves overlapping matches by biting contested sections into
       smaller sub-match fragments.
    6. `reconcileSubsumingMatches`: fragments larger pairwise matches that subsume all-sides matches.
    7. `groupsOfParallelMatches`: unifies all-sides and pairwise matches into `ParallelMatchesGroup`s, validating
       bridging pairs and sandwich structures.

### `SectionedCode`

- Represents the final breakdown of all three sides into `File`s containing non-overlapping contiguous `Section`s.
- `SectionedCode.Block`: represents a contiguous sequence of sections in a file covered by a parallel matches group or
  filler.
- Companion factory `SectionedCode.of` coordinates match analysis, builds `baseFilesByPath`, `leftFilesByPath`, and
  `rightFilesByPath`, and constructs condensed `baseBlocks`, `leftBlocks`, and `rightBlocks`.

### `LongestCommonSubsequence`

- Computes three-way and pairwise alignments between sequences of elements.
- Optimized with:
    - A unified `EquivalenceIndex` mapping all three input sides into dense equivalence-class `Int` IDs plus a 3-bit
      side-presence bitmask (with built-in `Order`/`Eq` consistency assertions), so matchability filtering, affix
      trimming, and 3D dynamic programming all operate on integer IDs and $O(1)$ bitmask tests without rebuilding
      multiple trees.
    - Matchability filtering to strip elements that do not occur on other sides.
    - Common affix trimming to eagerly peel off common prefixes and suffixes taking into account pairwise and three-way
      matches without dynamic programming overhead.
    - Backward (suffix) primitive 3D dynamic programming over precomputed element sizes, two rolling `Array[Long]`
      score planes (packing `(commonSizeSum << 32) | pairwiseSizeSum`), compact 1-byte choice arrays, and 6-bit packed
      first-element contribution scores for $O(1)$ index-ordered tie-breaking, followed by a single linear forward
      reconstruction pass.
- Used as an input by `merge.scala` for three-way merging and in `SectionedCodeExtension` to eliminate crossed-over
  alignment matches. In addition to the alignments, it also holds the differences that cannot be aligned, so the merge
  has all the data to work with in one place.

### `SectionedCodeExtension`

- Extension method `longestCommonSubsequenceOf` that constructs an approximate LCS per file path, avoiding using
  the heavyweight exact LCS algorithm on an entire file.
- Extension method `merge`:
    1. Initial per-path move exploration pass using `MoveExplorationMergeResult.mergeAlgebra`, executed concurrently
       across file paths behind a single shared `"Files merged:"` progress session and folded in deterministic path
       order to record merge operations and identify speculative move sources and destinations.
    2. Evaluates global moves via `MoveDestinationsReport.evaluateSpeculativeSourcesAndDestinations`.
    3. Plays back operations into `finalPassMergeResultsByPath` using `finalPassMergeAlgebra` (the `MergeAlgebra.product` of
       `MoveAwareMergeAlgebra` and `Resolution.CoincidentBaseProvenance.mergeAlgebra`).
    4. Generates and applies change migrations and splice migrations.
    5. Final resolution (`resolveSections`) collects outer-edge replaced base tokens from `coincidentEdit` steps
       (`Resolution.CoincidentBaseProvenance`, across both final-pass playback and splice merges), expands
       `MultiSided[Section[Element]]` into `Resolution.Sided[Element]` via `Resolution.expandSection` (using Scala's
       `lazyZip`), and delegates to `Resolution[Element].resolve`. Clean merges take the fast path resolving each
       `Resolution.Sided` element directly, while conflicted merges in `Token.resolution` absorb any boundary token whose
       conflict-facing whitespace differs across sides into the adjacent `Segment.Conflicted` (preserving each side's
       exact boundary whitespace, harvesting the original base token's conflict-facing whitespace when synthesizing a
       `Coincident` edit's `base` arm, and omitting disputed boundary whitespace when no base provenance is available
       as in coincident insertions).

### `MergeAlgebra` & `MoveAwareMergeAlgebra`

- An object algebra defining how the three-way merge algorithm handles preservation, insertions, deletions, edits, and
  conflicts across sides, together with `MergeAlgebra.product` for composing two algebras in parallel and
  `MergeAlgebra.NoOp` for partial-observer algebras.
- `MoveExplorationMergeResult`: Accumulates speculative move sources / destinations and records merge algebra steps.
- `MoveAwareMergeAlgebra`: Replays recorded steps, suppressing conflict noise due to sections moving out from
  their original locations to move destinations.

### `MergeResult`

- Algebraic data type representing merge outcomes:
    - `FullyMerged[Element]`: Cleanly merged sequence of elements.
    - `MergedWithConflicts[Element]`: Conflicted result with distinct `leftElements` and `rightElements` (and optional
      `baseElements`).
- Supports flattening of nested results, allowing splice merges to be embedded and resolved into an overall file merge.

### `MoveDestinationsReport`

- Analyses speculative move sources and destinations across all paths.
- Distinguishes between coincident moves (moved to both left and right to matching locations), divergent moves (moved to
  conflicting locations), and one-sided moves.
- Produces `MoveEvaluation` containing proven anchored moves, substitution mappings, and edit suppressions.
- Generates the full textual move-destinations report (`summarizeInText`) when `--report` is requested.

### `CodeMotionSummary` & `CodeMotionDiagram`

- `CodeMotionSummary` projects `MoveDestinationsReport` onto `SectionedCode.parallelMatchesGroupIdsByMatch`, selecting
  significant moved groups (all multi-match groups plus top-quartile singletons) alongside stationary context regions in
  split or reordered files.
- `CodeMotionDiagram` renders terminal-width-bounded Unicode/colour TUI diagrams (`auto`, `flow`, `columns`, `strips`,
  and `boxes`) displayed by both CLI applications in interactive terminals unless `--no-diagram` is passed or stdout is
  redirected.
