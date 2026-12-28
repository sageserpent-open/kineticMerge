# kineticMerge

Merge a heavily refactored codebase and stay sane.

![Code in motion](/code-in-motion.png "Code in motion.")

[Homebrew tap](https://github.com/sageserpent-open/homebrew-tap)

[Scoop bucket](https://github.com/sageserpent-open/scoop-bucket)

[![Maven Central](https://index.scala-lang.org/sageserpent-open/kineticmerge/kinetic-merge/latest-by-scala-version.svg?color=2465cd&style=flat)](https://index.scala-lang.org/sageserpent-open/kineticmerge/kinetic-merge)

[![Scala Steward badge](https://img.shields.io/badge/Scala_Steward-helping-blue.svg?style=flat&logo=data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAA4AAAAQCAMAAAARSr4IAAAAVFBMVEUAAACHjojlOy5NWlrKzcYRKjGFjIbp293YycuLa3pYY2LSqql4f3pCUFTgSjNodYRmcXUsPD/NTTbjRS+2jomhgnzNc223cGvZS0HaSD0XLjbaSjElhIr+AAAAAXRSTlMAQObYZgAAAHlJREFUCNdNyosOwyAIhWHAQS1Vt7a77/3fcxxdmv0xwmckutAR1nkm4ggbyEcg/wWmlGLDAA3oL50xi6fk5ffZ3E2E3QfZDCcCN2YtbEWZt+Drc6u6rlqv7Uk0LdKqqr5rk2UCRXOk0vmQKGfc94nOJyQjouF9H/wCc9gECEYfONoAAAAASUVORK5CYII=)](https://scala-steward.org)

YouTube:

- [Kinetic Merge: Merging through a File Split](https://youtu.be/JHb9DKK0LIA)
- [Kinetic Merge: Complex Merge Demonstration](https://youtu.be/6jry6NKxGJA)
- [Kinetic merge: merging code embedded inside an if-statement.](https://www.youtube.com/watch?v=sm4Naq_zJU0&t=2s)

## Goals

- Merge two branches of a Git repository *holistically across the entire codebase*.
- Take into account the motion of code in either branch due to refactoring.
- Handle file renames, file splits, file concatenation.
- Handle code being excised from one place in a file and moved elsewhere in that file or to somewhere within another
  file, or hived off all by itself in its own new file.
- Work alongside the usual Git workflows, allowing ordinary Git merge to take over at the end if necessary.
- A simple command line tool that tries to do as much as it can without supervision, and with minimal supervision when
  complexities are encountered.

## What's on offer? ##

There are three deliverables from this project:

- `kinetic-merge`. This is a command-line application that runs on Linux, macOS and Windows. It integrates with Git, so
  if you work on a Git repository, this is for you.
- `kinetic-merge-tool`. This is a command-line application that runs on Linux, macOS and Windows. It works with
  directories of files that require merging and knows nothing about version control. Think of it as being analogous to
  `git merge-file`, only working on entire directories instead of files.
- The Kinetic Merge library. This is published to Sonatype
  here: [![Maven Central](https://index.scala-lang.org/sageserpent-open/kineticmerge/kinetic-merge/latest-by-scala-version.svg?color=2465cd&style=flat)](https://index.scala-lang.org/sageserpent-open/kineticmerge/kinetic-merge).
  It contains the core logic shared by both applications.

## Installation ##

Both `kinetic-merge` and `kinetic-merge-tool` are distributed via Homebrew for Linux and OSX and via Scoop for Windows.

### Linux / macOS ###

You'll need [Homebrew to be installed](https://docs.brew.sh/Installation).

You can install either or both applications, skip as appropriate:

```bash
$ brew install sageserpent-open/tap/kinetic-merge

$ brew install sageserpent-open/tap/kinetic-merge-tool
```

Alternatively:

```bash
$ brew tap sageserpent-open/tap

$ brew install kinetic-merge

$ brew install kinetic-merge-tool
```

### Windows ###

You'll need [Scoop to be installed](https://github.com/ScoopInstaller/Install).

You can install either or both applications, skip as appropriate:

```bash
$ scoop bucket add sageserpent-open https://github.com/sageserpent-open/scoop-bucket.git

$ scoop install kinetic-merge

$ scoop install kinetic-merge-tool
```

## Running `kinetic-merge` ##

Go to your Git repository. Check your repository has a branch checked out (so not a *bare* repository) and that it
doesn't have uncommitted work; decide what branch you want to merge from and off you go:

```bash
git status

kinetic-merge <the branch you want to merge into the current one>
```

If the merge goes through cleanly, Kinetic Merge will make a merge commit and advance the current branch to it, just
like `git merge` would do.

If the merge encounters conflicts, Kinetic Merge will do as much merging as it can up-front, and stage conflicting
*partially merged* files into the Git index along with writing the file with conflict markers in it, so you can use your
usual workflow to resolve the conflicts. You can open up an editor directly on the file and resolve the conflicts by
hand - mark them as resolved in the usual way with `git add <resolved file>` and the commit with `git commit`, or
just `git merge --continue` - or use your usual IDE to resolve the conflicts; I use IntelliJ, that works nicely.

Unlike a conventional Git merge, if you use an IDE that reads the staged conflicting files, you will see that the
*base*, *left*
and *right* versions are already partially merged for you. This lets you concentrate on the conflicting parts by
bringing all three sides closer together, sharing the resolved parts of the merge.

What's more, the staged files and the conflicts already have any code motion applied to them, so they are less
confusing; the conflicts are shown in the right place.

It supports fast-forwarding, plus the `--no-ff` and `--no-commit` options too. Use `--help` if you need a reminder.

## Why?

Meet Noah Shortcut and Seymour Checks, two likely software engineers
from [ThreePhantasticTales](https://accu.org/journals/overload/11/56/griffiths_347/), and their manager, Mr Deadline.

Some time has passed since that those tales were told, and Messrs Shortcut and Checks work with Java in some giant
corporate blob these days. Noah likes to work lean and mean with Emacs or vi, or is it Atom or Sublime now? He's pumping
out code straight into CI/CD as fast as possible with no tests to slow him down, and Mr Deadline is very happy. Seymour
likes TDD, also spends a lot of time adding tests to the existing codebase before working on new functionality, and
refactors the old codebase a lot with IntelliJ or Visual Studio Code to keep it tractable.

All this would be great, only each time a PR is raised, all hell breaks loose when Seymour's beautifully rearranged code
hits Noah's latest tidal wave of new functionality that has been hacked in place.

As an example, Seymour likes to extract helper methods from overly long passages of code to make them comprehensible -
so the extracted code is moved around in the file. He has method sorting switched on, so the newly extracted methods are
moved far away from the original locations. In fact, every time Seymour starts working on the codebase, the method
sorting rearranges all the code written in the last tidal wave by Noah, who just lays new code down fast and loose. When
files get too big to read, Seymour extracts classes and puts them into other files, and if implementing classes get too
weighty, some of their methods and state get hoisted up into abstract classes, or into interfaces as default methods.
Classes get renamed, and IntelliJ sensibly renames the file to match.

Come the PR, Noah's changes all live in their original location, and so Git regards the merge as fusing two radically
different sets of changes - other than some fairly simple file renames with perhaps a few edits, it can't follow all the
code motion due to Seymour's refactoring. So the PR is either rejected as unworkable by Mr Deadline, or Seymour
painstakingly and time-consumingly tries to resolve the many conflicts by pick-axeing through the code to match what
went where, or Noah simply copies and pastes code from the head of one branch into the other without any idea as to
whether the 'change' was really made since the shared base commit of the PR, or is simply a reversion back to old code.

Kinetic Merge's job is to augment the process of merging in Git so that the code motion due to refactoring is sensibly
interpreted, taking into account all the files in the repository. If it can do a clean merge, it will and Git will see
an ordinary merge commit. If it can't fully complete the merge, it writes the same staging information that Git would in
a conflicted merge; it then hands over to Git and you, the user, to resolve the final conflicts - but it tries to take
the code motion pain out of the process before it hands over, so that the final manual merge should feel like a simple
one.

**UPDATE:** *since I wrote this copy, Mr Deadline has retired, Noah has been promoted and Seymour has left and joined a
retreat; Noah now manages a small team of developers who wrangle Antigravity, Claude Code and Codex. That code
still needs merging, though!*

## Status

Well, it works; there are stable releases. Code motion is tracked both intra-file and inter-file. You can split a file
into pieces on one branch and edit the original file on another - those edits will find their way into the right places
when you merge. Correspondingly, you can join several files together on one branch and edit all of them on another -
again, the edits will arrive in the right place on merging. Cool.

As befits any piece of non-vapourware, there are known bugs / deficiencies and there are always new features to add, but
that's why GitHub provides an issue tracker.

The author uses it regularly on his own projects.

## What do the command-line options do?

```text
  --help                   Output this summary.
  --version                Show the version of this command.
  --no-commit              Do not commit a successful merge - leave merged changes staged in the index for review.
                           Off by default.
  --no-ff                  Prevent fast-forward merge - make a merge commit instead.
                           Off by default.
  --no-progress            Suppress the displayed progress bar as the application runs, but still print a timing summary once a task is finished.
                           Default is to display the progress bar, unless standard output is redirected.
  --no-diagram             Suppress the terminal code-motion diagram displayed at the end of a merge.
                           Default is to display the diagram when running in an interactive terminal, unless standard output is redirected.
  --diagram-style <value>  Layout style for the terminal code-motion diagram: 'auto', 'flow', 'columns', 'strips', or 'boxes'.
                           Default of auto.
  --report                 Output the detailed textual report of all detected code motion destinations.
                           Off by default.
  --minimum-match-size <value>
                           Minimum number of tokens for a match to be considered.
                           Default of 2.
  --minimum-move-size <value>
                           Minimum number of tokens for a standalone matched section to qualify as a move (smaller matches still move when accompanying a qualifying match in the same parallel-matches group).
                           Default of 7.
  --match-threshold <value>
                           Minimum fraction of a containing file's size for a section of text to qualify for matching; zero implying no restriction.
                           Default of 0.0.
  --minimum-ambiguous-match-size <value>
                           Minimum number of tokens for an ambiguous match to be considered.
                           Default of 10.
  --ambiguous-matches-threshold <value>
                           Maximum number of matches of the same kind that can refer to the same matched content.
                           Default of 20.
```

Hopefully `--help` and `--version` are self-explanatory.

As for `--no-commit` and `--no-ff`, these are for feature parity with plain Git merge and do the same thing.

The `--no-progress` option is handy if you've enabled logging (see below) and don't want the progress bar redrawing to
interfere with the log output. If you are piping or redirecting the output, the progress bar will be suppressed anyway,
so you shouldn't need this option for *that* situation.

When code motion is detected in an interactive terminal, Kinetic Merge prints a concise terminal diagram at the end of
the merge (before the final merge status) showing the most significant moved groups and stationary context:

- `--no-diagram`: suppresses this terminal diagram explicitly. As with `--no-progress`, the diagram is automatically
  suppressed when standard output is piped or redirected.
- `--diagram-style`: chooses the layout style used for the diagram — `auto` (the default), `flow`, `columns`, `strips`,
  or `boxes`:
    - `auto`: picks a layout automatically based on terminal width and the shape of the merge (`strips` for compact
      merges with intra-file moves or stationary anchors, `columns` for wide two-sided merges, and `flow` otherwise).
    - `flow`: per-base-file rows with proportional position mini-bars, arrows showing side/size/destination, and
      stationary context rows.
    - `columns`: side-by-side three-column layout (`OURS` ← `BASE` → `THEIRS`).
    - `strips`: colour-coded horizontal file strips per side with group-ID pills and a legend below.
    - `boxes`: rectangular file outlines for `OURS`, `BASE`, and `THEIRS` with routed connectors and split/merge
      junctions.
- `--report`: prints the full, exhaustive textual report of every detected code motion destination (off by default).
  This works independently of the terminal diagram — including when standard output is piped or redirected, or combined
  with `--no-diagram` — which is useful for inspecting smaller moves elided from the diagram or for tooling and CI logs.

Where it gets interesting is:

`--minimum-match-size`: this is the minimum size of content measured *in tokens* required for a match across two or more
sides of the merge to be eligible for discovery. Making this larger means that potential matches of content may be left
undiscovered. However, setting this right down to one token can lead to a bombardment of useless matches because it is
likely for a single token to be repeated many times across the codebase.

`--minimum-move-size`: this is the minimum size *in tokens* for a standalone matched section to qualify as a code move
(both intra-file and inter-file). Smaller matches are still eligible for in-place alignment — and still move when they
accompany at least one qualifying match in the same parallel-matches group — without allowing short boilerplate or
punctuation snippets to trigger spurious moves across unrelated code or files.

`--match-threshold`: this is a looser alternative to `--minimum-match-size` where content in a file is only eligible for
match discovery if its size in tokens is at least a fraction of that file's size *as measured in content tokens*. This
means that a potential match may be deemed unsuitable even if just one of its sides fails to meet the threshold.

The match threshold fraction is specified as either an explicit percentage - eg `10%`, the digits following the decimal
point for a non-negative fraction less than one - eg `05` (meaning 0.05, or 5%) or an explicit non-negative fraction at
most one - eg `0.0`, `0.34`, `1.0`.

**NOTE:**

1. Tokens include words, numbers, structural delimiters (such as brackets, commas, semicolons and dots), contiguous
   runs of operator-style punctuation (such as `+=`, `::`, `:+`, `:::`, `=>`, `<-`, `!=`, `//`, `/*`, `*/`), and string
   literals. Intervening whitespace is usually considered to be a suffix of the preceding token, while leading
   indentation and wrapped multi-line comment continuation prefixes (`//`, `///`, and `*` inside `/* ... */`) are
   attached as leading formatting on the following token so re-wrapped comments still match cleanly. A string constant
   (strictly speaking, a Java string constant, but this seems to work well enough in other languages) is treated as a
   single token that includes the opening and closing quotation marks.
2. When both `--minimum-match-size` and `--match-threshold` are specified, the largest one takes precedence on a
   file-by-file basis.
3. While both `--minimum-match-size` and `--match-threshold` control the minimum size of content eligible for match
   discovery, it is possible and indeed desirable for Kinetic Merge to break down matches into smaller pieces whose size
   in tokens is less than that minimum size. The full story is
   on [this ticket](https://github.com/sageserpent-open/kineticMerge/issues/23).

`--minimum-ambiguous-match-size`: this is an extra restriction applied *after* `--minimum-match-size` and
`--match-threshold`, limiting the size of ambiguous matches where the same content can match in multiple places. This
allows important small matches of some special content that occurs only in one place to be picked up, while blocking the
usual noise that results from single and double-token ambiguous matches.

`--ambiguous-matches-threshold`: this permits case-by-case vetting of ambiguous matches; if the number of ambiguous
matches *for some specific content* exceeds the threshold, than that content will not be matched.

**TIP:**

If `--minimum-ambiguous-match-size` is set to a low value and then results in a lot of noise, experiment with
`--ambiguous-matches-threshold`, setting it to a low enough value to weed out the unwanted matches.

## Simple Use Cases

[Behold the Chamber of Horrors...](./documents/EXAMPLES.md)

## Honourable Mentions

For a while, this project made heavy use of Rabin fingerprinting, which is a kind of rolling hash *distinct* from the
rolling polynomial hash frequently used in the Rabin-Karp algorithm we all know and love.

In the end, a simpler rolling polynomial hash was good enough and a lot faster to compute, but if you're looking for a
good collision resistant hash, head over to this
project: [rabinfingerprint](https://github.com/themadcreator/rabinfingerprint).
The price paid by Kinetic Merge for dropping this was the appearance of a bug due to the higher probability of
collisions using rolling polynomial hashing; that has been since fixed. The fact that the bug was latent in the code for
so long is a testament to the collision resistance of Rabin fingerprinting!

For an even longer time, this project used the [fingertree implementation](https://codeberg.org/sciss/FingerTree) as a
vital part of `MatchesAndTheirSections`. It was a performant and robust way of dealing with interval testing, as well as
a nice example of a pure-functional core fingertree implementation with various front-end APIs. At time of writing, the
APIs were a bit rough-and-ready, but it did the job well. It was eventually swapped out for an LLM-rolled treap
implementation, but it is still pulled in as a test dependency so that the treap implementation can be validated against
it
as a reference.

## Design Documents

- [Job Description](./documents/designNotes/jobDescription.md)
- [Problem Space](./documents/designNotes/problemSpace.md)
- [Component Breakdown](./documents/designNotes/componentBreakdown.md)
- [Match Analysis & Sectioned Code Construction](./documents/designNotes/sectionedCode.md)
- [Parallel Matches Groups & Block Construction](./documents/designNotes/parallelMatchesAndBlocks.md)
- [Two-Tier Approximate Longest Common Subsequence](./documents/designNotes/approximateLCS.md)
- [Code Motion & Migration](./documents/designNotes/codeMotion.md)

## Do you use these yet?

- [GHA Scala Library Release Workflow](https://github.com/guardian/gha-scala-library-release-workflow) - a professional
  release process.
- [JReleaser](https://jreleaser.org) - this project's deployment maven. Tricky to set up, but once it's running,
  deployment is a breeze.

Direct dependencies in `build.sbt` and why they are used...

- `scala-logging` and `logback-*`. Duh, of course. Lots of documentation, does what it says on the tin.
- `cats-*`. For all those slightly high-church functional programming idioms that you don't want to write and test from
  scratch, not to mention keep maintaining. Again, *documentation*.
- `alleycats-core`. For when you need the Devil to accompany you to mass in the high-church.
- `scopt`. No-nonsense, robust command line parsing. Small and gets the job done.
- `scala-collection-contrib`. `MultiDict`, and in the past for `MapDecorator`. Move on from `MultiMap`!
- `monocle`. Try rewriting the code without lenses and you'll see why.
- `scala-parser-combinators`. No-nonsense, robust tokenization in a pure functional manner.
- `os-lib`. Stop using the various messy Java and Scala APIs for paths, files and processes and just use this for a
  well-documented, coherent, one-stop-shop experience.
- `fansi`. I like <ins>underlined</ins> text in my application messages for things that vary.
- `pprint`. *Readable* debugging output.
- `tagging`. Stop your code from being both *stringly-typed* and looking like 1970s C with all those integers.
- `guava`. Hashing, hashing and yet more hashing.
- `caffeine`. If you want a well-documented, one-stop-shop Java caching API that plugs into everything and is endlessly
  configurable, here it is.
- `progressbar`. A straightforward way of displaying a progress bar for a console application.
- `americium`. Possibly the world's best parameterised test support framework. Your scribe is of course completely
  unbiased. If you want tests that automatically shrink down failing test cases, you're in the right place.
- `expecty`. Scala's most minimal and yet most effective assertion framework. Less is more!
- `jupiter-interface`. Yes, use *JUnit5 for your Scala tests*. Works a treat in concert with `americium` and `expecty`.
