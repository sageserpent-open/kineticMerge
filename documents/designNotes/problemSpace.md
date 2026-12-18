# Modelling of the Problem Space #

## Sources, Sides, Sections, and Tokens ##

Kinetic Merge abstracts merging away from version control systems - it uses a *sources* instance to represent the
codebase as seen from a commit or directory tree. A sources instance breaks down into *files*, each of which is
associated with a *path*.

There are three *sides* to a merge:

1. `base`: the common ancestor version.
2. `left`: the version from our branch or directory tree.
3. `right`: the version from their branch or directory tree.

Each side contributes its own sources.

In the core library, path types and content element types are generalised (`Path`, `Element`), allowing thorough unit
testing with simple types for paths and elements, while the CLI applications work with filesystem paths and `Token`
instances.

### Tokens and Whitespace Insensitivity

Source files are tokenized upfront into sequences of `Token`s. Tokens demarcate identifiers, numbers (including
multi-segment dotted numbers such as semantic versions, IPv4 addresses, and Dewey decimals, as well as floating-point,
decimal, and integer literals without swallowing dots in numeric method calls such as `1.toString`), keywords,
contiguous runs of operator-style punctuation (`+=`, `::`, `:+`, `:::`, `=>`, `<-`, `!=`, `//`, `/*`, `*/`, etc. —
keeping structural delimiters `( ) [ ] { } , ; .` and quotes/backticks as individual tokens), or string literals.
Whitespace is folded into adjacent tokens: in general, whitespace is attached as a suffix of the preceding token, while
leading indentation on a line is attached as a prefix to make reading through tokens more natural. Similarly, wrapped
multi-line comment continuation prefixes (`//`, `///`, and `*` inside `/* ... */`, along with their following horizontal
whitespace, when preceded by a single linebreak from an open comment of the same style and followed by content on the
same line) are absorbed onto the following token as leading formatting (`Token.WithLeadingCommentContinuation`) so
re-wrapped comments produce the same significant token stream without splitting a comment across line-break boundaries.

Only whitespace-only lines at the very start of a file are treated as standalone whitespace tokens.

When comparing tokens for equality or hashing, attached whitespace and wrapped comment continuation prefixes are
ignored, delivering **whitespace and comment-rewrap insensitivity** while preserving each side's exact original text on
reconstruction. This insensitivity also applies to standalone whitespace tokens. String literals are treated as atomic
tokens (sensitive to internal formatting and whitespace).

Away from conflicts, whitespace and comment-continuation differences across matched `MultiSided` elements (`Preserved`
or `Coincident`) resolve cleanly to a single formatting choice. Directly across a conflict boundary, however, a token's
conflict-facing whitespace or comment continuation prefix (trailing whitespace immediately before a conflict, or leading
indentation / comment continuation immediately after a conflict) is coupled to the adjacent conflict arms — collapsing
it prematurely before unpicking `MergedWithConflicts` can corrupt one side (for example, dropping a space so `in lane.`
becomes `inlane.`, or dropping a `// ` continuation prefix after a conflicted line). During `resolveSections`,
`SectionedCodeExtension` expands `MultiSided[Section[Element]]` into element-level `Resolution.Sided[Element]`
(`Resolution.expandSection`, attaching optional outer-edge base provenance harvested from `coincidentEdit` steps) and
delegates to the `Resolution` typeclass (`Token.resolution` for `Token`s) to withhold resolution of differing
conflict-facing leading formatting or trailing whitespace and absorb that boundary token into the adjacent conflict's
arms (retaining each side's own boundary formatting, harvesting the original base token's conflict-facing formatting on
a `Coincident` edit's synthesized `base` arm or omitting disputed formatting when none exists as in coincident
insertions, and leaving non-boundary formatting and clean merges unaffected).

### Sections and Files

A file in a source is covered by an indexed sequence of non-overlapping, contiguous *sections* (`Section[Element]`).
Each section covers a continuous piece of content in a file that is demarcated by a start offset and one past the end
offset - so a closed-open interval of offsets into the file content. A section does not have to align with line
boundaries - it may refer to just a part of a single line, or span several lines with the start and / or end being
ragged, i.e. not spanning an entire line.

Crucially:

- A `Sources` instance is a factory for sections and maps sections back to their file paths.
- Sections are compared by their defining attributes (`path`, `startOffset`, `size`), *not* by object identity or
  content equality. Two sections with identical text on different sides are distinct objects.
- A `File[Element]` is a synthetic container whose total content is formed by the concatenation of its contiguous
  constituent sections.

## Matches and Merging ##

`MatchAnalysis` discovers matches of equivalent swathes of content across sides:

- **All-Sides Match (`Match.AllSides`)**: a three-way match comprising a section in the base, a section on the left, and a section on the right.
- **Pairwise Match (`Match.BaseAndLeft`, `Match.BaseAndRight`, or `Match.LeftAndRight`)**: a two-way match comprising
  sections on two sides.

Note the subtlety - a match consists of sections covering equivalent content (i.e. the same elements), but the sections
in a match cannot be equal because they come from different sides.

The matches are optimised so that:

- The matched content in each match is as long as possible.
- As many matches as is practical are found. Once discovered, matches are reconciled to resolve overlaps and eliminate
  redundancies.

### Three-Way Merging and Longest Common Subsequence ###

Merging takes place both at a global level, looking at all the paths and taking code motion into account, and also at a
file-by-file level, performing an augmented three-way merge on each file path. What is merged is not the raw content
of the sources' files, rather it is the sections that are rearranged by the merge at both global and file-by-file level.
While a section belongs to a sources instance for one of the three sides, it can be queried for the content it covers -
so rearranging sections is tantamount to rearranging the underlying content.

The file-by-file three-way merge itself depends on a more fundamental notion, that of finding the *longest common
subsequence* (LCS). The longest common subsequence, in concert with matching, contributes in two ways to the big picture
of
merging:

1. it provides a skeleton to hang the three-way merge around for each file path and
2. it identifies code motion.

Bear in mind that in a merge, both the left and right side will see changes to the content of a file, so even if a piece
of code doesn't move to a completely different location from the point of view of how the code is logically
structured, it may still move from one offset to another if we compare content for the same file across different sides.
So to detect genuine code motion, we need a more flexible notion of movement - and this is what the combination of the
longest common subsequence and matching gives us.

The longest common subsequence for a file path is made from the sections taken from all three sides, aligning
corresponding sections across the sides, throwing away sections that don't correspond across the sides and respecting
the original order of the sections that are aligned.

Let's see an example, where sections with matching content across the three sides are given the same letter:

Given a base file for `example.txt` that breaks down into sections *A*, *B*, *C*, *D*, *E*,
a left file for `example.txt` that breaks down into sections *A*, *B*, *C*, **F**, *E* and
a right file for `example.txt` that breaks down into sections *A*, **E**, *B*, *C*, *D*,
this then yields the longest common subsequence of *A*, *B*, *C*.

![](./diagrams/threeWayMergeAndLCS.excalidraw.svg)

*D* is not present on the left - it has been edited into *F*, and *E* has moved backwards on the right to come in
between *A* and *B*.

In fact, we can extend this by considering *D* to be part of the longest common subsequence, but in a weaker role - it
only aligns on the base and right side.

What drives the correspondence of three sections from across the sides is whether they all belong to the same match (or
just two of them for the weaker situation). The resulting longest common subsequence then forms the backbone of the
three-way merge, the shared content for a full alignment across all three sides making it through directly into the
output of the three-way merge. Weaker alignments across just two sides could denote either an edit or a deletion (if
between the base and either the left or the right), or a coincident edit or insertion (if between the left and right).

What happens if the sections are matched across three or two sides, but can't be brought into alignment by the longest
common subsequence algorithm? This is the case for section *E* - it is present on all three sides, but attempting to
align it would throw *B* and *C* out of kilter, thus resulting in a suboptimal common subsequence.

In this situation, we take this as evidence of intra-file code motion - because *E* can't join the backbone of the
merge, it is considered to have 'jumped around' on the right.

### Identifying Code Motion and Performing Migrations ###

The combination of global match analysis and per-file LCS alignment cleanly separates stationary code from moved code:

- **Preservations**: sections on the LCS backbone across all three sides are stationary.
- **Code Motion**: when a section in the base has matched content on the left or right, but does *not* align on
  all three sides of the LCS backbone, it has **moved**.
    - **Intra-file move**: moved to a different offset within the same file.
    - **Inter-file move**: moved to a file at a different path.
- **Change Migration**: if code moves from the base to a destination on one side, and the opposite side edits or deletes
  that code at its original location, Kinetic Merge migrates the edit or deletion to the move destination.
- **Splice Migration**: if new content is inserted, deleted or edited adjacent to the source of a move, Kinetic Merge
  migrates the change adjacent to the moved section at its destination, using a special *splice merge*.

### Parallel Matches Groups ###

Individual matches are not isolated; they frequently occur in sequences where successive matches move together in
parallel (for example, several functions moved together from one file to another, interspersed with minor local edits).

Kinetic Merge unifies such correlated matches into *parallel matches groups*, identified by a unique
`ParallelMatchesGroupId`.

1. Parallel sequences of all-sides matches are unified across all three sides.
2. Parallel sequences of pairwise matches are unified across their participating sides.
3. Bridges between all-sides groups and pairwise groups are established when they align continuously, including
   "sandwich" structures where a pairwise match accompanies an edit or deletion lying between two all-sides matches.
4. Matches within each parallel matches group must strictly march upward in start offsets on all shared sides without
   collisions.

The matches discovered by match analysis are thinned out into parallel matches groups to prevent a combinatoric
explosion of matches, while keeping the code motion modelling intact.

### Blocks ###

In large codebases, running a full LCS algorithm over individual sections across all three versions of a file is
computationally not feasible, except for quite small files.

To make alignment fast and scalable, Kinetic Merge groups sections into higher-level *blocks* (`SectionedCode.Block`):

- A block covers a contiguous sequence of sections in a file spanned by a parallel matches group on a given side; gaps
  between the matches are included.
- Intervening gaps between group-originated blocks are covered by *filler blocks*.
- Blocks covering the same file content due to colliding parallel matches groups are coalesced together.
- All nested blocks are suppressed, while overlapping blocks spanning different ranges are permitted.
