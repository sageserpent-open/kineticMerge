# Code Motion & Migration

## 1. What is Code Motion?

Code motion occurs when a piece of code present in the base commit moves to a new location in either the left branch,
the right branch, or both:

1. **Intra-file code motion**: the code jumps to a different location within the same file; it cannot form part of
   the LCS for that file's three-way merge.
2. **Inter-file code motion**: the code moves from one file to another file with a different path, including file
   renames, splits, joins, extractions and consolidations.

In both cases, the move has:

- A *source*: the original location in the base version.
- A *destination*: the new location on the left or right side.

---

## 2. Coincident and Divergent Moves

When code from a single base source moves on *both* the left and right sides:

- **Coincident Move**: the code moves to the same place on both sides (in the same file, aligned by the three-way
  merge). This is typically due to prior cherry-picking of changes as a preview from our branch to their branch, or less
  formal sharing of patches via email (or indeed just plain eyeballing changes and manually duplicating them). Kinetic
  Merge treats this as a shared refactoring; no conflicts are generated; any subtle whitespace variations are merged.
- **Divergent Move**: the code moves to different files or to non-aligned locations within the same file. Kinetic Merge
  honours both destinations equally, allowing the content to appear in both locations. Variations in whitespace are left
  as is on either side.

---

## 3. Migration

Both coincident and divergent moves have the same piece of code disappear from the source and reappear at a destination
on both the left and the right — both sides agree that the moved piece of code still exists, so nothing needs to follow
the move to its destination(s) (neither an edit, a deletion, nor an adjacent insertion).

The situation differs for a move on only one side: when such a move is identified, any modifications made to the
moved code on the opposite branch must follow the move to its destination. This process is termed *migration*.

Migration divides into two distinct mechanisms:

- **Change Migration**: migrating edits or outright deletions of the moved content.
- **Splice Migration**: migrating content inserted adjacent to the moved code.

---

## 4. Change Migration

Change migration applies when a section of code in the base moves to a destination on one side (say, the left), while
the opposite side (the right) either edits or deletes that content at its original location.

### Mechanism

1. **Speculative Detection**: in the move exploration merge pass for each file, `MoveExplorationMergeResult` records
   speculative move destinations and content migrations for speculative move sources.
2. **Global Evaluation**: `MoveDestinationsReport.evaluateSpeculativeSourcesAndDestinations` inspects all speculative
   moves and content migrations globally, putting the actual moves together in `moveDestinationsBySource` and building a
   `MoveEvaluation` from them.
3. **Suppression at Origin**: during the final merge pass for each file, `MoveAwareMergeAlgebra` applies origin-side
   suppressions so migrated edits do not remain marooned in the old file and move-induced fake conflicts at the origin
   are resolved cleanly.
4. **Substitution Application**: within `SectionedCodeExtension.merge`, `applySubstitutions` replaces
   a move destination with the migrated replacement sections.

### Origin Suppression Across Move Cases

During the final merge pass, `MoveAwareMergeAlgebra` distinguishes genuine conflicts from fake conflicts induced by
code motion (and whole-file deletions) using two kinds of suppression sets:

- **Migrated edit suppressions (`migratedEditSuppressions`)**: populated by `MoveDestinationsReport` with replacement
  sections on the opposite side to a one-sided move that are being migrated to the move destination (as well as
  unchanged sections from a renamed file whose `FileDeletionContext` playback turns deletions into `preservation`
  steps). Removing these elements at the origin prevents migrated content from being duplicated in the old location and
  collapses the resulting fake conflict there.
- **Suppressed deletion sources (`suppressedDeletionSources`)**: base sections whose apparent deletion on one side is
  accounted for rather than being a genuine deletion against an edit — formed in `SectionedCodeExtension` as the union
  of all move sources (`moveDestinationsReport.sources`) and whole-file-deletion conflict sources. This covers three
  situations (once migrated edits have already been filtered out by `migratedEditSuppressions`):
  1. **One-sided migrated deletion with an edit on the move side**: the moving side replaced the vacated origin with
     new content while the opposite side deleted the moved section; the deletion migrates to the move destination, so
     the apparent deletion-vs-edit conflict at the origin resolves in favour of keeping the move side's edit in place.
  2. **Two-sided move (coincident or divergent) with an edit on one side at the origin**: because a two-sided move
     never carries a migrated change (neither a deletion nor an edit, regardless of whether the left, the right, or
     both changed the vacated origin), anything written in place of the vacated origin belongs strictly to the origin.
     The four origin outcomes are:
     - *Neither side writes replacement content*: clean coincident deletion at the origin.
     - *One side writes `P`*: `merge.of` sees a fake deletion-vs-edit conflict between the side that merely vacated
       `C` (`C -> ∅`) and the side that replaced it with `P` (`C -> P`). Marking `C` as a suppressed move-induced
       deletion lets `MoveAwareMergeAlgebra` keep `P` at the origin while leaving the moved `C` untouched at its
       coincident (or both divergent) destination(s).
     - *Both sides write the same `P`*: clean coincident edit keeping `P` at the origin without migrating it.
     - *Both sides write differing `P` and `Q`*: genuine edit-vs-edit conflict between `P` and `Q` remains at the
       origin while the moved `C` stays untouched at its destination(s).
  3. **Whole-file deletion against edits on the surviving side**: `SectionedCodeExtension` includes base sections from
     `FileDeletionContext.Left`/`Right` conflicts in `suppressedDeletionSources`, preserving Git-compatible behaviour
     for deleted-vs-modified files while still letting `migratedEditSuppressions` clear out the old path if the file
     was actually renamed.

Whenever a deletion-vs-edit conflict arrives at `MoveAwareMergeAlgebra.conflict` whose surviving edit was not suppressed
and whose deleted base elements are not all in `suppressedDeletionSources`, the residual conflict is preserved rather
than silently taking the edit.

### Move Diagrams

#### Simple Move with a Deletion on the Move Side:

![](diagrams/simpleMoveWithADeletionOnTheMoveSide.excalidraw.svg)

#### Simple Move with an Edit on the Move Side:

![](diagrams/simpleMoveWithAnEditOnTheMoveSide.excalidraw.svg)

#### Migrating a Deletion:

![](diagrams/migratingADeletion.excalidraw.svg)

#### Migrating an Edit:

![](diagrams/migratingAnEdit.excalidraw.svg)

#### Migrating an Edit with an Edit on the Move Side:

![](diagrams/migratingAnEditWithAnEditOnTheMoveSide.excalidraw.svg)

#### Migrating a Deletion with an Edit on the Move Side:

![](diagrams/migratingADeletionWithAnEditOnTheMoveSide.excalidraw.svg)

#### Migrating a Deletion with a Coincident Edit:

![](diagrams/migratingADeletionWithACoincidentEdit.excalidraw.svg)

#### Coincident Move:

![](diagrams/coincidentMove.excalidraw.svg)

#### Coincident Move with an Edit on One Side at the Origin:

![](diagrams/coincidentMoveWithAnEditOnOneSide.excalidraw.svg)

#### Divergent Moves:

![](diagrams/divergentMoves.excalidraw.svg)

#### Divergent Moves with an Edit on One Side at the Origin:

![](diagrams/divergentMovesWithAnEditOnOneSide.excalidraw.svg)

---

## 5. Splice Migration

This is motivated by having to migrate new content **inserted adjacent to moved code**; the insertion takes place on the
opposite side to the move.

In contrast with change migration, the destination section should *not* be substituted; rather the inserted content
should migrate to land adjacent to the destination section, either preceding or succeeding it depending on how it was
originally inserted.

Again, the inserted code has to be suppressed at its original location, because it has migrated.

In practice, it is not enough to simply transplant the inserted sections, because there may be content adjacent to the
destination section that is sitting in exactly the place that the migrated insertion needs to go.

There is also the wrinkle that if we have a move, not only can content be *inserted* adjacent to source of the move, but
there may be *deletions or edits to existing content* that is also adjacent. So it is potentially a mixture of
insertions, deletions and edits that require such migration.

### The Anchors of a Move ###

An `AnchoredMove` represents a move on one side only that acts a boundary for splice migration:

- **Mode destination side**: the side where the move took place - either `MoveDestination.Left` or
  `MoveDestination.Right`.
- **Source Anchor**: the base section.
- **Move Destination Anchor**: the section on the move destination side.
- **Opposite Side Anchor**: the corresponding section on the opposite side that didn't move (or a composite edit
  sequence if the move involves an edit migration).

Anchored moves fit into a hierarchy of moves:

- $AllMoves = OneSidedMoves \sqcup TwoSidedMoves$
- $OneSidedMoves = AnchoredMoves \sqcup MigratedDeletions$
- $AnchoredMoves = PlainMoves \sqcup MigratedEdits$
- $TwoSidedMoves = CoincidentMoves \sqcup DivergentMoves$

Migrated deletions are not anchored moves, because anchoring requires boundaries for splices on all three sides - there
would be no section present on the opposite side to the merge!

---

### Grouping Anchored Moves by Parallel Matches Groups

Rather than evaluating splices independently for every moved section, Kinetic Merge groups anchored moves using their
`ParallelMatchesGroupId` (`anchoredMovesByParallelMatchesGroupId`):

- Successive anchored moves that belong to the same parallel matches group are ordered by their base start offsets:
  `M_1, M_2, ..., M_k`.
- **Intermediate Splices**: for adjacent moves `M_i` and `M_{i+1}` in the group, the intermediate sections sitting
  between them are extracted directly on the base, move destination, and opposite sides:
  ```scala
  // Not exactly the actual code, but gives the idea.
  val intermediateBase = intermediateSectionsBetween(baseFile, M_i.sourceAnchor, M_{i+1}.sourceAnchor)
  val intermediateDestination = intermediateSectionsBetween(destFile, M_i.destinationAnchor, M_{i+1}.destinationAnchor)
  val intermediateOpposite  = intermediateSectionsBetween(oppFile, M_i.oppositeAnchor, M_{i+1}.oppositeAnchor)
  ```
  A three-way merge is executed on these intermediate sections (`spliceMerge`), and the resulting splice is associated
  with
  the succeeding anchor `M_{i+1}`.
- **Boundary Splices**: for the first move `M_1` and last move `M_k` of the group, outward directional scanning finds
  preceding and succeeding content up to the nearest stationary preservations, boundary anchors from other groups or
  beginning/end of file. Because `anchoredMoves` includes moves in both directions (`MoveDestinationSide.Left` and
  `MoveDestinationSide.Right`), any single file on `left` or `right` can contain *both* move destination anchors (from
  moves landing on that side) and opposite-side anchors (from moves going the other way). Anchor sets are therefore
  partitioned upfront by side (`moveDestinationAnchorsOnLeft`/`Right`, `oppositeSideAnchorsOnLeft`/`Right`, and their
  unions `anchorsOnLeft`/`Right`), and three-way splice merges are performed for these outer boundaries:
  - Stationary opposing one-sided edits and deletions (gathered independently of speculative move exploration via a
    `MergeAlgebra.NoOp` observer `OneSidedEditsAndDeletions` and excluding confirmed move sources in
    `moveDestinationsReport.sources`) act as directional analogues of stationary preservations across all three boundary
    scanners: for a left move, stationary `RightEdit` / `RightDeletion` entries stop `anchoredContentFromSource` on
    `base`, stop `anchoredContentFromMoveDestinationSide` on `left` (preventing resurrection of a stationary pre-edit
    section), and for edits stop `anchoredContentFromOppositeSide` on `right` at the edit's replacement elements
    (deletions have no replacement element on the deleted side); symmetrically for right moves and stationary
    `LeftEdit` / `LeftDeletion` entries. Same-side edits/deletions at a move's origin are intentionally *not* stopping
    boundaries on `base` or the opposite side so migrated deletions and edits inside moved/renamed blocks still scan
    across.
  - On the move destination side (`anchoredContentFromMoveDestinationSide`), outward scans also stop at all anchors on
    that side (`anchorsOnLeft` / `anchorsOnRight`), so a move destination never sweeps an opposing move's opposite-side
    anchor into its own local context.
  - On the opposite side (`anchoredContentFromOppositeSide`), intra-file moves likewise stop at all anchors on that
    side (an opposing move destination in the same file already has its own home there). Inter-file moves (e.g. a file
    rename) stop at opposite-side anchors on that side plus any `blockedMoveDestinationAnchors` on that side, allowing
    the scan to pass through unblocked move destination anchors so opposing moves landing in the vacated file are
    forwarded across.
  - If outward opposite-side scans ever form a mutual suppression cycle among move destination anchors with no
    unsuppressed root (e.g. two opposing inter-file moves landing adjacent to each other's origins),
    `resolveAcyclicSplices` detects the cycle (`cyclicSuppressedAnchorsIn`), adds those cyclic anchors to
    `blockedMoveDestinationAnchors`, and recomputes boundary splices so neither anchor nor its splices can be silently
    annihilated or duplicated.

### Nested Splice Merges and Deferred Flattening

A splice merge replaces the content that was adjacent to the move destination anchor, but there is a wrinkle - the
splice merge may be conflicted. Now if that adjacent content made its way cleanly into the file's overall three-way
merge (inside a `MergeResult.Segment.Resolved` run), then `MergeResult.flatMap` inlines the conflicted splice merge
directly at that level; the outcome is just a localised conflict.

Likewise, if the adjacent content itself ends up inside an enclosing conflict and the splice merge is resolved, then we
just replace something inside that conflict arm with the cleanly resolved result.

Where it gets tricky is when a conflicted splice merge ends up inside an arm of an enclosing conflict - good luck with
showing this using standard three-way conflict markers!

`MergeResult` represents such nested conflicts structurally: each arm (`base`, `left`, `right`) of
`MergeResult.Segment.Conflicted` is itself a `MergeResult`. This allows nested splice conflicts to flow losslessly
through the entire post-alignment pipeline in `SectionedCodeExtension.merge` (`applySplices` -> `applySubstitutions` ->
`resolveSections`):

- **`applySplices`** avoids stateful `Deferral` buffering altogether by expanding each section into explicit
  `SplicedItem` markers via `innerFlatMap`, reconciling adjacent `(SucceedingSplice, PrecedingSplice)` pairs across
  resolved runs and `Resolved`/`Conflicted` boundaries (including empty arms) via `MergeResult.reconcileAdjacent`, and
  finally expanding into a structurally nested `MergeResult` via lossless `flatMap`. Expansion runs to a fixed point
  (`insertSplices`) so that move destination anchors forwarded inside an outer move's splice still expand
  their own attached splices rather than silently dropping them, stripping each forwarded anchor's own splice
  suppressions before expanding it and never re-emitting or re-expanding an anchor already placed.
- **`applySubstitutions`** traverses arbitrarily nested `MergeResult` trees via `MergeResult.flatMapAccumulate`,
  forking state across the three arms of each `Conflicted` segment and joining outgoing arm states using Cats
  `Semigroup` set union for both `priorSubstitutions` and `previouslyAppliedSubstitutions`.
- Whenever `applySubstitutions` or `resolveSections` causes two arms of an outer conflict to become equal,
  `MergeResult.fromConflict` resolves the outer conflict and promotes any nested conflicts in the surviving arm up one
  level.

Flattening is deferred until the final boundary when `MergedWithConflicts.unapply` unpicks a conflicted `MergeResult`
into flat `(base, left, right)` token sequences for Git or external diff3 tools: `base` recursively projects nested
`base` arms, while `left` and `right` concatenate nested `left` and `right` arms so neither side's migrated content is
silently dropped. Preserving the nested structure right up to this boundary also paves the way for future interactive
conflict resolution of inner splice conflicts prior to unpicking.

---

## 6. One-Sided Moves Colliding at a Coincident Destination

When distinct base occurrences of equivalent content move independently on opposite sides to the **same aligned
location** in a destination file (or when a one-sided move collides with a genuine coincident move there), the
destination file's per-file merge aligns them via `coincidentInsertion` or `coincidentEdit` into a single
`MultiSided.Coincident(leftDest, rightDest)` and records only `SpeculativeMoveDestination.Coincident((leftDest,
rightDest))`.

Left unreclassified, every matching source would be treated as a coincident move — stranding migrated edits at their
origins and dropping all splice migrations. Kinetic Merge handles this in two stages without coupling
`MoveAwareMergeAlgebra` to destination-side migrations:

1. **Eager Reclassification in `MoveDestinationsReport`**:
   - Any source with `LeftEditOrDeletion` (still untouched on `right`) matching `Coincident((leftDest, rightDest))` is
     reclassified to `Left(leftDest)`; symmetrically, `RightEditOrDeletion` is reclassified to `Right(rightDest)`.
   - When **two or more** distinct sources match the same `Coincident((leftDest, rightDest))`, left-vacated/right-edited
     `Conflict(left = [], right = nonEmpty)` sources are eagerly reclassified to `Left(leftDest)` and symmetrically
     `Conflict(left = nonEmpty, right = [])` sources to `Right(rightDest)`, while `CoincidentEditOrDeletion` /
     `FileDeletion` sources remain genuine `Coincident` moves.
   - Single-source `Coincident` moves with `Conflict` are *not* reclassified, preserving the "coincident move with an
     edit on one side at the origin" semantics in §4.
2. **Destination-Side Reconciliation in `SectionedCodeExtension`**:
   - **`applySplices`**: `unexpandedAnchorsIn` and `expandWithAnchoredSplices` inspect `MultiSided.Coincident(leftDest,
     rightDest)` in addition to `MultiSided.Unique`. When both `leftDest` and `rightDest` contribute a splice on the
     same side of the anchor, they are combined via `MergeResult.fromConflict(base = empty, left, right)` — orienting
     `leftDest`'s migrated splice (from `right`) on `right` and `rightDest`'s migrated splice (from `left`) on `left`,
     except when both splices merely echo destination-file context from their respective sides (preserving destination
     side orientation).
   - **`applySubstitutions`**: When encountering `MultiSided.Coincident(leftDest, rightDest)`, any genuine coincident
     `Preserved` substitution participates in both the `left` and `right` pools (and as `base`) alongside migrations
     keyed on `Unique(rightDest)` (from `left`) and `Unique(leftDest)` (from `right`), combining them via
     `MergeResult.fromConflict(base, left, right)`. When only one side edited, `fromConflict` resolves cleanly to that
     edit; when both sides edited identically, it resolves cleanly to the shared edit; when both edited differently, it
     emits a localised `Segment.Conflicted` at the destination. When a pool itself contains multiple disagreeing
     candidates (for example, a genuine coincident `Preserved` colliding with a one-sided migrated edit), it emits a
     `Segment.Convergence` (§7), which either promotes cleanly (if the other arm agrees with `base`) or nests inside
     the arms of the outer `Segment.Conflicted`.

---

## 7. Converging Moves (`Segment.Convergence`)

When two or more distinct base occurrences of equivalent content move to the **same destination** (either via multiple
same-side moves consolidating onto one destination, or via a one-sided move colliding with a genuine coincident move at
a `MultiSided.Coincident` destination), their migrated changes or adjacent splices compete at that single destination:

- **Agreeing candidates collapse cleanly**:
  - In `SectionedCodeExtension.merge`, `deduplicateMergeResults` (using `deduplicateWhenPossible`, preferring
    `Preserved > Coincident > Unique` on content-equivalent sections) thins out wrapper-only duplicates before emitting
    a convergence, and `MergeResult.fromConvergence` deduplicates alternatives via `Eq[MergeResult]`.
  - Section-boundary differences that turn out to be token-equivalent collapse automatically when `Resolution.expandSection`
    and `Resolution.resolve` flatten sections into tokens.
  - Identical migrated edits, identical migrated deletions, identical plain moves, and identical splices therefore
    produce a normal `FullyMerged` result without raising a convergence.
- **Disagreeing candidates emit `MergeResult.Segment.Convergence(alternatives)`**:
  - `singleAnchorSplice` strips re-emitted anchors from each candidate splice, deduplicates, and emits
    `MergeResult.fromConvergence(strippedSplices)` when two or more distinct non-empty splices remain (empty splices
    continue to be discarded during `computeSplicesAndSuppressions`).
  - `resolveSubstitutionPool` returns a `MultiSidedMergeResult`, emitting
    `MergeResult.fromConvergence(uniqueSubstitutions)` when two or more distinct substitution candidates remain —
    preserving competing migrated edits, plain-move `Preserved` contributions, and migrated deletions (represented as an
    empty `MergeResult` alternative).
  - Origin-side suppressions (`MoveAwareMergeAlgebra`) and acyclic splice suppressions (`resolveAcyclicSplices`) remain
    eager and upfront; future interactive resolution of converging moves can select or veto move edges and replay the
    fast post-alignment pipeline rather than deferring suppression into `MergeResult`.

### Structural Invariants and Pipeline Preservation

Convergence is modelled distinctly from conflict across the entire stack:

- `MergeResult[Element: Order]` exposes recursive `hasConvergences: Boolean`, recursive `isConflicted: Boolean`, and
  `isFullyMerged: Boolean = !isConflicted && !hasConvergences`.
- **Canonical `SortedSet` alternatives**: `Segment.Convergence` stores its alternatives in a
  `SortedSet[MergeResult[Element]]` ordered under `Order[Element]` (guaranteeing pairwise distinctness and canonical
  deterministic ordering by construction, with empty/deletion alternatives sorting first so deletions stand out).
  `MultiSided` orders by representative content first and constructor tag (`Unique < Coincident < Preserved`) second so
  cross-constructor fusion (`deduplicateWhenPossible`) preserves sorted order, allowing `Segment.Convergence.fuseWith`
  to fuse adjacent-anchor converging splices via a linear lockstep zip.
- **Non-fusing adjacency**: adjacent `Resolved` runs coalesce and adjacent `Conflicted` segments coalesce, whereas
  `Convergence` segments represent distinct collision points and never coalesce with adjacent segments of any kind.
- **Lossless propagation**: `attemptLastMinuteResolutionViaContextOfContributions` recurses into `Segment.Convergence`
  alternatives (allowing conflicted splice alternatives to resolve via context, and collapsing the convergence if they
  come to agree), `reconcileAdjacent` passes across nullable `Convergence` segments, `flatMapAccumulate` forks state
  across alternatives and merges outgoing states via `Semigroup`, and `Token.resolution.resolve` confines
  conflict-boundary whitespace pushing strictly to adjacent `Segment.Conflicted` segments while recursing into
  `Convergence` alternatives.

### Inlining Convergences and Provisional Marker Format

At the final boundary, `FullyMerged` (`!isConflicted && !hasConvergences`) and `MergedWithConflicts` (`isConflicted &&
!hasConvergences`) remain strictly convergence-free so callers cannot accidentally treat an unresolved convergence as a
clean merge. To render convergences for Git or external three-way tools, callers check `mergeResult.hasConvergences` and
call `mergeResult.inlineConvergences` (driven by `ConvergenceFormat[Element]`, with `Token.convergenceFormat` provided
for `Token`):

- `inlineConvergences` eliminates every `Segment.Convergence` (at any nesting depth) by emitting provisional markers
  orthogonal to `diff3` conflict markers, while keeping any `Segment.Conflicted` segments structurally intact:

```text
{{{{{{{ convergence (candidate 1 of 2) (deletion)
~~~~~~~ candidate 2 of 2
<candidate 2 tokens>
}}}}}}} convergence
```

- ` (deletion)` is appended to a candidate header iff the original alternative `MergeResult` is empty.
- Because `inlineConvergences` leaves `Segment.Conflicted` segments intact inside convergence alternatives (and recurses
  into conflict arms), `mergeResult.inlineConvergences` partitions strictly across `FullyMerged` (when unconflicted) and
  `MergedWithConflicts` (when conflicted, keeping identical `{{{{{{{` / `~~~~~~~` / `}}}}}}}` headers across `base`,
  `left`, and `right` around any nested conflict so `git merge-file --diff3` places `<<<<<<<` / `|||||||` / `=======` /
  `>>>>>>>` markers strictly inside that candidate block).
- Both CLI applications track `hasConflicts` and `hasConvergences` separately in `MergeOutcome`, report distinct
  diagnostics, block automatic merge commits, and return exit code `1`:
  - **`git-cli-application`**: when `inlineConvergences` yields `FullyMerged` with `hasConvergences`, writes the
    convergence-marked file directly to the working tree and records unmerged index entries (stages 1/2/3 for modified
    files, stages 2/3 for added files) without invoking `git merge-file`; when it yields `MergedWithConflicts`, runs
    `git merge-file --diff3` on the per-side content carrying any orthogonal convergence markers.
  - **`tool-cli-application`**: when `inlineConvergences` yields `FullyMerged` with `hasConvergences`, writes the
    convergence-marked content across `base`, `our`, and `their` directories; when it yields `MergedWithConflicts`,
    writes the per-side content with any embedded convergence markers to each directory.
