# Match Analysis & Sectioned Code Construction

In earlier versions of Kinetic Merge, match analysis and code breakdown were combined in a single monolith
(`CodeMotionAnalysis`). In the current codebase, the responsibility is split into:

1. `MatchAnalysis`: The iterative discovery, thinning, overlap fragmentation, and subsumption reconciliation of
   matches across three sides.
2. `SectionedCode`: The final breakdown of files into contiguous sections, grouping of parallel matches and
   construction of blocks for alignment.

---

## The End-to-End Pipeline in `SectionedCode.of`

The factory method `SectionedCode.of` executes the following sequence of transformations:

```scala
val parallelMatchesOnly =
  discoverParallelMatchesFrom(empty, Set.empty)
    .withBoundarySplitDuplicateAllSidesMatches
  // Each pass of `discoverParallelMatchesFrom` runs:
  //   withAllMatchesOfAtLeastTheSureFireWindowSize
  //     .withAllSmallFryMatches
  //     .withTinyMatches
  //     .parallelMatchesOnly
  // repeating if `parallelMatchesOnly` orphaned any `AllSides` sections.

val withOverlapsReconciled =
  parallelMatchesOnly.reconcileOverlappingMatches(
    reconcileMatchesInvolvingOverlappingSections
  )

val matchesAndTheirSections =
  withOverlapsReconciled.reconcileSubsumingMatches
    .withAbuttingDuplicatePairwiseMatches
```

Let's examine each phase in detail.

---

## 1. Match Discovery: Binary Search and Linear Scan

Match discovery identifies identical token sequences across sides using 61-bit Mersenne prime ($2^{61} - 1$) polynomial
hashes (`RollingHash.PrefixHashes`). Per-file element hashes and prefix hashes are precomputed once at the start of
`MatchAnalysis.emptyInContextOf`, allowing any window `[startOffset, startOffset + windowSize)` to be fingerprinted in
$O(1)$ time with zero priming cost.

To keep match discovery fast and allocation-light across repeated probes:

- `FingerprintedInclusions` is represented by `DisjointIntRanges` (an immutable set of disjoint, non-abutting inclusive
  integer ranges backed by `scala.collection.immutable.TreeMap[Int, Int]`), guaranteeing $O(\log K)$ depth even under
  thousands of monotonically ordered range knockouts and exposing zero-tuple-allocation `foreachRange` scans.
- For each candidate window size, `matchesForWindowSize` builds compact primitive open-addressed `Long`
  `FingerprintLocationMap`s for the two sides with fewer eligible windows (recording a single packed `(fileId,
  startOffset)` when a fingerprint occurs uniquely on that side, or a multi-occurrence sentinel otherwise) and probes
  the largest side against them in parallel across processor-sized chunks. Unique hits that are already strictly
  subsumed by an earlier pairwise match—or pairwise-only hits during `AllSidesOnly` discovery—are short-circuited
  directly during probing via per-`fileId` `PairwiseSubsumptionCache` lookups before indexing or collecting occurrences.
  Negative probes exit immediately without allocating `Section`s or comparing elements.
- Occurrences `(fileId, startOffset)` are collected into flat primitive packed arrays only for those surviving matched
  fingerprints (reusing the captured hits for the largest side and scanning the smaller sides in parallel).
- Candidate fingerprints are evaluated (in parallel across chunks when large) using raw `(fileId, startOffset)`
  coordinates via zero-allocation `SectionsSeen` queries (`existsOverlapsOrIsSubsumedBy` and single-treap
  `existsStrictlyIncluding` backed by `PairwiseSubsumptionCache`), checking subsumption before overlap walks and
  skipping `Section` allocation and prefix element tie-breaking for already-subsumed pairwise windows. Each chunk records
  emitted start offsets into per-file primitive `IntBuffer`s and merges results without intermediate `HashSet`s,
  computing the coalesced maximum-span estimate via primitive sorting (`strictConsecutive` when no ambiguous matches
  were trimmed outside `PairwiseOnly` mode, so abutting matches across one-sided edits do not inflate estimates past
  the upper bound). Candidate `AllSides` matches are **not** filtered out by partial overlaps with previously discovered
  pairwise matches (every committed `AllSides` match already knocks out its ranges from `FingerprintedInclusions`, and
  any surviving overlap with a pairwise match is reconciled later by `reconcileOverlappingMatches` /
  `reconcileSubsumingMatches`); this prevents an earlier ambiguous pairwise match from masking a smaller unique
  `AllSides` match. Any rare 61-bit fingerprint collisions are resolved by direct indexed comparison of the leading
  elements without slicing the underlying file content.

To prevent match explosions and maintain efficiency, discovery progresses downwards from larger window sizes to
smaller ones.

### Why Pairwise and All-Sides Matches Coexist During Discovery (The "Ghost Outline")

During sure-fire and small-fry discovery, committed `AllSides` matches knock out their token ranges from
`FingerprintedInclusions`, whereas committed pairwise matches (`BaseAndLeft`, `BaseAndRight`, `LeftAndRight`) do
**not** knock out `FingerprintedInclusions`. As a result, a larger pairwise match is deliberately allowed to coexist
with smaller `AllSides` matches embedded within it until `reconcileSubsumingMatches` carves them apart.

It is tempting to eliminate that asymmetry — either by knocking out pairwise matches symmetrically in a single pass, or
by splitting discovery into an `AllSides`-only pass followed by a pairwise-only pass so that `reconcileSubsumingMatches`
can be retired. Both alternatives break down for structural reasons:

- **One-pass symmetric knockouts fail on single-side edits**: whenever a file is edited on only one side, the larger
  full-file pairwise match between the two unchanged sides is discovered first and knocks out the entire file,
  preventing smaller embedded `AllSides` matches from ever being found and disconnecting the edited side from the merge.
- **Two-pass (`AllSides` first, then pairwise) shatters the "ghost outline"**: discovering all match kinds top-down by
  size captures a complete *ghost outline* of each large subsuming pairwise match while it is still large and
  unambiguous, serving two coupled roles before `reconcileSubsumingMatches` refines it:
  1. **Contextual anchoring (slipping carved pairwise fragments past size and ambiguity cutoffs)**: when one side edits
     a short or common token span (e.g. a renamed type like `Path` or a short expression appearing dozens of times
     elsewhere) inside an otherwise unchanged file, the surrounding pairwise match is large, unique, and well above
     `minimumMatchSize` and `thresholdSizeFractionForMatching`. Carving out the flanking `AllSides` matches leaves the
     small pairwise remnant unambiguously anchored to its exact location — bypassing size and ambiguity cutoffs that
     would reject it if an `AllSides`-first pass knocked out its surroundings and forced pairwise discovery to rediscover
     the isolated gap bottom-up.
  2. **Size-first veto over coincidental cross-file `AllSides` matches**: when a short shared phrase appears inside both
     an unrelated `BaseAndLeft` region and an unrelated `BaseAndRight` region, top-down discovery finds the two large
     pairwise outlines whole first, and `reconcileSubsumingMatches` (`pareDownOrSuppressCompletely`) sees that the small
     `AllSides` match is subsumed on only *one* side by each outline and suppresses it. An `AllSides`-first pass commits
     and knocks out that coincidental `AllSides` match before any pairwise outline exists, punching unmatched holes or
     falsely cross-linking unrelated pairwise blocks.
  3. **Evading `minimumAmbiguousMatchSize` for embedded microstructure (`emitPairwiseSubsumedAllSidesPacked`)**: when
     `windowSize < minimumAmbiguousMatchSize` and `ambiguousMatchesThreshold > 1`, normal `AllSides` discovery caps
     identical content at a single match, which would discard short unchanged fragments separating closely-spaced edits
     inside duplicated passages (or convergent edits across `LeftAndRight` outlines). When that cap is exceeded,
     `matchesForWindowSize` falls back to `emitPairwiseSubsumedAllSidesPacked`, which checks enclosing `BaseAndLeft`,
     `BaseAndRight`, and `LeftAndRight` ghost outlines already discovered at larger window sizes and permits
     offset-aligned subsumed `AllSides` candidates to evade `minimumAmbiguousMatchSize` while remaining bounded by
     `ambiguousMatchesThreshold`. These candidates must subsequently earn parallel corroboration during meta-matching
     (Section 2) so isolated boilerplate idioms inside large single-side-edited files do not flood reconciliation.

Because of this, pairwise matches must remain non-knockout during top-down discovery and coexist with `AllSides`
matches until `reconcileSubsumingMatches` resolves them.

### The Sure-Fire Threshold

A configuration parameter, `thresholdSizeFractionForMatching`, specifies a minimum fraction of a file's size that a
match must cover. This implies a *minimum sure-fire window size*—the smallest window size that is guaranteed not to be
rejected by the threshold in *any* file across the codebase.

### Iterated Binary Search (`MatchAnalysis.of`)

For window sizes clearing the sure fire threshold, candidate window sizes can be searched safely using binary search
without risking threshold rejections:

- The binary search evaluates a candidate window size $W \in [W_{low}, W_{high})$, starting with $W_{low}$ set to the
  sure-fire minimum.
- For that window size, `matchesForWindowSize` fingerprints eligible spans across sides and identifies matching token
  sequences. It returns the raw discovered matches without mutating `SectionsSeen`, `MultiDict`, or
  `FingerprintedInclusions`, together with a coalesced estimate of the maximum attainable match size and a narrowed
  `SearchScope.Narrowed` containing only the coalesced spans strictly longer than $W$.
- If no matches are found, the search lowers the upper bound $W_{high} \leftarrow W$.
- If matches are found but larger potential matches may exist, the search raises the lower bound $W_{low} \leftarrow W$,
  retains the discovered matches in `fallbackMatches` (deferring state materialization so throwaway non-optimal probes
  never mutate `SectionsSeen` or `FingerprintedInclusions`), and restricts subsequent upward probes to the narrowed
  coalesced spans rather than rescanning entire files.
- If optimal matches are found at $W$, `withMatches` materializes only those committed matches into the analysis state,
  and the search restarts with $W_{high} \leftarrow W$ and $W_{low}$ reset to the sure-fire minimum.
- **Adaptive downward galloping**: across consecutive optimal commits, `withAllMatches` tracks the gap between the two
  most recently committed optimal sizes. When `gap > 0 && gap * 8 < remainingSpan` (indicating a dense cluster of
  closely-spaced optimal match sizes, such as repeated edits in large files or meta-matching), the next search probes
  downward from $W_{high}$ with a rapidly expanding stride (starting at `gap` and quadrupling for up to 3 miss probes)
  before falling back to standard bisection; sparse size distributions stay on direct bisection from the start so they
  do not pay extra miss probes.
- This continues until all surefire matches are extracted.

### Linear Scan for Small-Fry Matches (`withAllSmallFryMatches`)

Below the sure-fire threshold, files may independently accept or reject candidate matches based on their individual
sizes. Binary search cannot be used here because missing a match at size $W$ does not guarantee that a valid match does
not exist at $W^{*} > W$ in a smaller file.

Therefore, `withAllSmallFryMatches` proceeds with an exhaustive linear search through window sizes less than the
sure-fire minimum down to `configuration.minimumMatchSize`. Because all larger matches have already been registered, any
match found during this downward scan is immediately maximal.

### Tiny Matches (`withTinyMatches`)

Even below `minimumMatchSize`, tiny matches (down to window size 1) can occur; these are identified by
`withTinyMatches`. Their main purpose is to spot last-chance alignment opportunities when merging amongst what would
otherwise be unbroken gaps between the matches previously found.

`withTinyMatches` runs in two passes mirroring the asymmetric knockout rules of larger matches: first a tiny
`AllSides`-only pass reusing existing `AllSides` knockouts (so larger pairwise matches do not blind tiny `AllSides`
matches that can subsequently be carved out by `reconcileSubsumingMatches`), followed by a tiny pairwise-only pass
after also knocking out all existing pairwise matches and the newly discovered tiny `AllSides` matches (so tiny
pairwise matches cannot be subsumed by larger pairwise matches). Furthermore, during global move evaluation
(`SectionedCodeExtension.merge`), any match below
`effectiveMinimumMoveSize` (`minimumMoveSize max minimumNonTinyMatchSize`) is only move-eligible on a given destination
side (`left` or `right`) if its `ParallelMatchesGroup` contains **at least one qualifying match**
(`size >= effectiveMinimumMoveSize`) **participating on that same destination side**, preventing short standalone
matches, clusters of tiny matches, or small `AllSides` matches riding alongside an opposite-side-only pairwise match
from triggering spurious intra-file or inter-file moves while still letting smaller matches ride along with a genuine
moved block.

---

## 2. Meta-Matching: `parallelMatchesOnly`

Raw match discovery produces many trivial ambiguous matches, e.g. repeated keywords, semicolon statement delimiters or
common boilerplate. These would overwhelm subsequent processing without contributing any value; by and large, they are
noise.

The noise masks genuinely interesting ambiguous moves, say when a block of code is copied into a new destination, but
leaving the old block in place. We want to model both matches in this situation.

What we really want from matching is to identify code that stays in place, and code that moves. We can use the insight
that in both situations, matches will tend to be correlated so that they are *parallel* - in a run of matches, the
matched code fragments are often coordinated from one match to the next, either all staying in place or all moving
together.

The ambiguous match noise doesn't do this - the matches simply jump around all over the place due to the Cartesian
product of matches between the repeated content across the sides.

To filter out this noise, retaining only parallel matches, Kinetic Merge applies *meta-matching*:

1. All matched sections on each side are collected and sorted in order of appearance in their containing files.
2. These sequences of sections are treated as synthetic 'files' where each element is an entire `Section`. The content
   gaps in the original files between the matched sections don't appear at all.
3. `MatchAnalysis.of` is executed over these synthetic sources (*meta-base*, *meta-left* and *meta-right*).
4. Because the elements are sections, this meta-matching pass finds sequences of *matched* sections that appear in the
   exact same relative order across sides.
5. The resulting meta-matches are back-translated into original matches (`backTranslatedParallelMatches`), replacing the
   original matches. Because `metaMatchConfiguration` runs with `minimumAmbiguousMatchSize = 1` and
   `ambiguousMatchesThreshold = Int.MaxValue`, Stage 1 back-translation distinguishes multi-section (`size >= 2`) from
   singleton (`size == 1`) `AllSides` meta-matches: any singleton `AllSides` match that is both smaller than
   `configuration.minimumAmbiguousMatchSize` and ambiguous in the section-level input (having entered via the
   pairwise-subsumed escape hatch in Section 1) is discarded unless it also participates in a parallel run of length
   `>= 2`. Unambiguous matches and normal `>= minimumAmbiguousMatchSize` verbatim singletons are retained, preventing
   isolated 2–9 token boilerplate hits inside large pairwise outlines from surviving into reconciliation while keeping
   genuinely parallel microstructure runs intact.
6. **Preserving 1-to-2+ duplicate `AllSides` copies (Stage 2 residual meta-matching)**: During Stage 1 meta-matching on
   the combined meta-sources (which intentionally keeps pairwise sections in place as structural barriers between
   `AllSides` runs), a longer primary copy (e.g. `Film Script`) wins first and knocks out its `AllSides` sections on
   `meta-base` and `meta-left`, leaving a shorter or edited duplicate copy (e.g. `Film Trailer`) uncovered. Whenever
   ambiguous `AllSides` matches exist and Stage 1 leaves at least one side with a run of `>= 2` consecutive uncovered
   `AllSides` sections, Stage 2 runs over `AllSides`-only meta-sources (preventing pairwise ghost outlines from
   splitting duplicate `AllSides` runs) and recovers residual duplicate runs of length `>= 2` against the full other two
   sides, gated on Stage 1 pairings on the two covered sides. Because Stage 1 runs to `W = 1` first, single-section
   orphans (such as `#557`'s excess 3rd occurrence) remain uncovered at length 1 and continue to be pruned and
   reinstated.
7. This process generates redundant pairwise matches that are cleaned up via `cleanUpPairwiseMatches`.
8. **Orphaned `AllSides` recovery**: During initial discovery, an ambiguous `AllSides` match knocks out *all* of its
   participating occurrences across all three sides from `FingerprintedInclusions`—including excess non-parallel
   occurrences (e.g., a 3rd copy on one side of a 2×2×3 ambiguous match). When `parallelMatchesOnly` prunes those
   non-parallel cross-matches and rebuilds its state from only the surviving parallel matches, any orphaned `AllSides`
   section is automatically reinstated in `FingerprintedInclusions`. Whenever `parallelMatchesOnly` orphans at least one
   `AllSides` section, `SectionedCode.of` re-runs match discovery (`sureFire` → `smallFry` → `tiny`) and
   `parallelMatchesOnly` on the rebuilt state until no new matches are discovered or no `AllSides` sections are
   orphaned, recovering smaller `AllSides` and pairwise matches that had been hidden inside the orphaned spans. To avoid
   re-emitting existing equal-length pairwise matches on follow-up passes, `matchesForWindowSize` treats equal-interval
   sections as overlapping via `SectionsSeen.existsIntersectsWithoutStrictlySubsuming`, and `withTinyMatches`'s
   pairwise pass knocks out all existing pairwise matches (both tiny and non-tiny) alongside existing and newly found
   `AllSides` matches.
9. **Boundary and cross-edit splitting for duplicate `AllSides` copies (`withBoundarySplitDuplicateAllSidesMatches`)**:
   After `discoverParallelMatchesFrom` converges, any shared prefix/suffix of a larger `AllSides` section that was
   swallowed by the primary copy during token-level discovery (e.g. a shorter trailing/leading boundary or the two
   halves of an `AllSides` section split by an edit inside the duplicate copy) is recovered by walking outward from
   confirmed 1-to-2+ duplicate `AllSides` anchors over `AllSides`-only section ordering (skipping intervening tiny
   `AllSides` sections). In each direction it checks the abutting prefix/suffix in the target copy's unmatched gap and
   falls back to the opposite edge to step across mid-section edits, splitting the neighbouring `AllSides` section
   atomically when matched. Because these extensions are contextually anchored to an established duplicate copy, they
   are gated on `minimumMatchSize` / `thresholdSizeFractionForMatching` and `ambiguousMatchesThreshold` rather than
   `minimumAmbiguousMatchSize`.

---

## 3. Reconciling Overlapping Matches (`reconcileOverlappingMatches`)

A fundamental invariant of `SectionedCode` is that on any given side and path, all sections must be contiguous and
disjoint - neither overlaps nor subsumption is permitted. However, match discovery may produce overlapping matches where
rival matches contest the same token span.

`reconcileOverlappingMatches` resolves overlaps using a tail-recursive fragmentation strategy, where in each recursive
step, every match is checked for overlaps against the rest of the matches in that step, hiving off a non-overlapping
fragment if necessary and leaving remaining overlaps to be whittled down further. Any match that overlaps is removed
from the working set of matches and replaced by the fragment and overlaps for the next recursion step.

---

## 4. Reconciling Subsuming Matches (`reconcileSubsumingMatches`)

Often, a large pairwise match subsumes smaller all-sides matches within its interior — the "ghost outline" captured
during top-down discovery (see Section 1).

This is a valid situation (unlike having a larger match subsuming a smaller match of the same kind, which is forbidden
during match discovery) — and retaining that outline until reconciliation is what both contextually anchors carved-out
pairwise fragments past size/ambiguity cutoffs and allows one-sided subsumption to veto coincidental cross-file
all-sides matches. In order to preserve the final disjointness invariant, however, reconciliation has to take place:
dropping the larger pairwise match leads to a poorer merge where only the localised all-sides matches feature, and
dropping the all-sides matches can lead to poor merges where, say, a base and left match overlaps a base and right match
with the common ground being covered by a smaller all-sides match subsumed by both pairwise matches. What we want is to
cover all of that content with matches, but keep them disjoint.

`reconcileSubsumingMatches` resolves this:

1. It identifies pairwise matches that subsume one or more all-sides matches.
2. It iteratively "eats into" or fragments the larger pairwise match around the embedded all-sides matches.
3. The pairwise match is replaced by smaller pairwise fragments that abut the all-sides matches before and after.
4. Redundant pairwise matches that are completely shadowed across all sides by all-sides matches are removed
   (`cleanUpPairwiseMatches`).
5. The reconciliation iterates until the set of matches stabilises.
6. **Abutting duplicate pairwise recovery (`withAbuttingDuplicatePairwiseMatches`)**: Once subsumption reconciliation
   has carved large pairwise ghost outlines down to exact `BaseAndRight` / `BaseAndLeft` fragments on the primary copy,
   a shorter edited copy whose own ghost outline was broken up or knocked out during discovery can still be missing a
   short (e.g. 1-token) `BaseAndRight` / `BaseAndLeft` match immediately abutting a recovered duplicate `AllSides`
   anchor. Checking exact abutment next to confirmed duplicate `AllSides` anchors recovers those missing pairwise
   matches so opposite-side edits migrate cleanly into every copy.

---

## 5. Groups of Parallel Matches & Block Construction

Once all matches are reconciled, `matchesAndTheirSections` satisfies the strong postcondition:

- Every participating section is unique and non-overlapping.
- Pairwise and all-sides matches are cleanly partitioned.

From here, `SectionedCode.of`:

1. Constructs `baseFilesByPath`, `leftFilesByPath`, and `rightFilesByPath` by calling
   `filesByPathUtilising(mandatorySections)`.
   Any remaining token gaps between matched sections are filled with contiguous filler sections.
2. Computes `groupsOfParallelMatches` by unifying parallel all-sides matches, pairwise matches, and bridging pairs.
3. Groups the sections for each file into `Block`s (`baseBlocksFor`, `leftBlocksFor`, `rightBlocksFor`), condensing
   coincident blocks and eliminating nested blocks to form the foundation of the approximate LCS provided by
   `SectionedCodeExtension`.
