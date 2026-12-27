package com.sageserpent.kineticmerge.core

import com.sageserpent.kineticmerge.core.MatchAnalysis.ParallelMatchesGroupId

/** Summary of code motion detected during a three-way merge, aggregated by
  * parallel matches groups and enriched with contextual stationary landmarks
  * for files that participate in selected moves.
  */
case class CodeMotionSummary[Path](
    selectedGroups: IndexedSeq[CodeMotionSummary.MovedGroup[Path]],
    omittedGroups: IndexedSeq[CodeMotionSummary.MovedGroup[Path]],
    stationaryRegionsByPath: Map[Path, IndexedSeq[
      CodeMotionSummary.StationaryRegion[Path]
    ]],
    allStationaryRegionsByPath: Map[Path, IndexedSeq[
      CodeMotionSummary.StationaryRegion[Path]
    ]],
    fileInfoBySide: CodeMotionSummary.FileInfoBySide[Path],
    oppositeSideMovedOnLeftByPath: Map[Path, IndexedSeq[
      CodeMotionSummary.CodeSpan[Path]
    ]] = Map.empty[Path, IndexedSeq[CodeMotionSummary.CodeSpan[Path]]],
    oppositeSideMovedOnRightByPath: Map[Path, IndexedSeq[
      CodeMotionSummary.CodeSpan[Path]
    ]] = Map.empty[Path, IndexedSeq[CodeMotionSummary.CodeSpan[Path]]]
):
  def isEmpty: Boolean = selectedGroups.isEmpty && omittedGroups.isEmpty

  def totalMovedGroups: Int = selectedGroups.size + omittedGroups.size

  def selectedMovedTokens: Int = selectedGroups.map(_.movedTokens).sum

  def omittedMovedTokens: Int = omittedGroups.map(_.movedTokens).sum

  def totalMovedTokens: Int = selectedMovedTokens + omittedMovedTokens

  def omittedFileCount: Int =
    omittedGroups
      .flatMap(g => g.source.path +: g.targetPaths)
      .distinct
      .size
end CodeMotionSummary

object CodeMotionSummary:
  case class FileMetadata(
      tokenSize: Int,
      lineCount: Option[Int]
  )

  case class FileInfoBySide[Path](
      base: Map[Path, FileMetadata],
      left: Map[Path, FileMetadata],
      right: Map[Path, FileMetadata]
  )

  case class CodeSpan[Path](
      path: Path,
      startOffset: Int,
      onePastEndOffset: Int,
      fileTokenSize: Int,
      lineRange: Option[(Int, Int)],
      fileLineCount: Option[Int]
  ):
    def spanTokens: Int = onePastEndOffset - startOffset

    def startFraction: Double =
      if fileTokenSize <= 0 then 0.0
      else (startOffset.toDouble / fileTokenSize).max(0.0).min(1.0)

    def endFraction: Double =
      if fileTokenSize <= 0 then 1.0
      else (onePastEndOffset.toDouble / fileTokenSize).max(0.0).min(1.0)
  end CodeSpan

  enum MoveKind:
    case Ours
    case Theirs
    case Coincident
    case Divergent
    case Ambiguous(isDivergent: Boolean)
  end MoveKind

  enum MoveTarget[Path]:
    def paths: Seq[Path] = this match
      case Ours(span)              => Seq(span.path)
      case Theirs(span)            => Seq(span.path)
      case Coincident(left, right) => Seq(left.path, right.path).distinct

    case Ours(span: CodeSpan[Path])
    case Theirs(span: CodeSpan[Path])
    case Coincident(leftSpan: CodeSpan[Path], rightSpan: CodeSpan[Path])
  end MoveTarget

  case class MovedGroup[Path](
      id: Int,
      source: CodeSpan[Path],
      targets: IndexedSeq[MoveTarget[Path]],
      movedTokens: Int,
      matchCount: Int,
      isNonSingletonGroup: Boolean,
      kind: MoveKind
  ):
    def targetPaths: IndexedSeq[Path] =
      targets.flatMap(_.paths).distinct

    def isIntraFile: Boolean =
      targets.forall {
        case MoveTarget.Ours(span)              => span.path == source.path
        case MoveTarget.Theirs(span)            => span.path == source.path
        case MoveTarget.Coincident(left, right) =>
          left.path == source.path && right.path == source.path
      }

    def isWholeFileRelocation: Boolean =
      !isIntraFile && source.fileTokenSize > 0 && 2 * movedTokens >= source.fileTokenSize
  end MovedGroup

  /** A coalesced stretch of stationary matched code within an active file that
    * stayed in the same file without moving (useful for distinguishing file
    * splits from renames and making intra-file jumps legible).
    */
  case class StationaryRegion[Path](
      base: CodeSpan[Path],
      left: Option[CodeSpan[Path]],
      right: Option[CodeSpan[Path]],
      matchedTokens: Int
  )

  /** Controls which moved groups and stationary landmarks are highlighted in
    * the summary diagram.
    *
    * @param smallMergeBypassCount
    *   If total moved groups does not exceed this count, show all moved groups
    *   without filtering.
    * @param singletonCumulativeMassFraction
    *   For singleton moved groups when filtering is active, retain the largest
    *   singletons until their cumulative moved tokens reach this fraction of
    *   total singleton moved tokens (including ties at the boundary).
    * @param minimumStationaryFraction
    *   Minimum fraction of a base file's tokens a coalesced stationary region
    *   must cover to be shown as a contextual landmark.
    */
  case class FilterConfig(
      smallMergeBypassCount: Int = 8,
      singletonCumulativeMassFraction: Double = 0.75,
      minimumStationaryFraction: Double = 0.05,
      maxSelectedGroups: Int = 24
  )

  trait LineLookup[Path, Element]:
    def lineRangeOnBase(section: Section[Element]): Option[(Int, Int)]
    def lineRangeOnLeft(section: Section[Element]): Option[(Int, Int)]
    def lineRangeOnRight(section: Section[Element]): Option[(Int, Int)]
    def lineCountOnBase(path: Path): Option[Int]
    def lineCountOnLeft(path: Path): Option[Int]
    def lineCountOnRight(path: Path): Option[Int]
  end LineLookup

  object LineLookup:
    def none[Path, Element]: LineLookup[Path, Element] =
      new LineLookup[Path, Element]:
        override def lineRangeOnBase(
            section: Section[Element]
        ): Option[(Int, Int)] = None
        override def lineRangeOnLeft(
            section: Section[Element]
        ): Option[(Int, Int)] = None
        override def lineRangeOnRight(
            section: Section[Element]
        ): Option[(Int, Int)]                                  = None
        override def lineCountOnBase(path: Path): Option[Int]  = None
        override def lineCountOnLeft(path: Path): Option[Int]  = None
        override def lineCountOnRight(path: Path): Option[Int] = None

    def fromTokenSources[Path](
        baseSources: MappedContentSourcesOfTokens[Path],
        leftSources: MappedContentSourcesOfTokens[Path],
        rightSources: MappedContentSourcesOfTokens[Path]
    ): LineLookup[Path, Token] =
      new LineLookup[Path, Token]:
        override def lineRangeOnBase(
            section: Section[Token]
        ): Option[(Int, Int)] = baseSources.lineRangeFor(section)
        override def lineRangeOnLeft(
            section: Section[Token]
        ): Option[(Int, Int)] = leftSources.lineRangeFor(section)
        override def lineRangeOnRight(
            section: Section[Token]
        ): Option[(Int, Int)] = rightSources.lineRangeFor(section)
        override def lineCountOnBase(path: Path): Option[Int] =
          baseSources.lineCountFor(path)
        override def lineCountOnLeft(path: Path): Option[Int] =
          leftSources.lineCountFor(path)
        override def lineCountOnRight(path: Path): Option[Int] =
          rightSources.lineCountFor(path)
  end LineLookup

  private enum DestGroupKey:
    def groupId: ParallelMatchesGroupId

    case Left(groupId: ParallelMatchesGroupId)
    case Right(groupId: ParallelMatchesGroupId)
    case Coincident(groupId: ParallelMatchesGroupId)
  end DestGroupKey

  private given Ordering[DestGroupKey] = Ordering.by {
    case DestGroupKey.Left(id)       => (0, id)
    case DestGroupKey.Right(id)      => (1, id)
    case DestGroupKey.Coincident(id) => (2, id)
  }

  def from[Path, Element](
      sectionedCode: SectionedCode[Path, Element],
      moveDestinationsReport: MoveDestinationsReport[Section[Element]],
      lineLookup: LineLookup[Path, Element] = LineLookup.none[Path, Element],
      filterConfig: FilterConfig = FilterConfig(),
      pathOrdering: Ordering[Path] = Ordering.by[Path, String](_.toString)
  ): CodeMotionSummary[Path] =
    val fileInfoBySide = FileInfoBySide(
      base = sectionedCode.base.map { (path, file) =>
        path -> FileMetadata(file.size, lineLookup.lineCountOnBase(path))
      },
      left = sectionedCode.left.map { (path, file) =>
        path -> FileMetadata(file.size, lineLookup.lineCountOnLeft(path))
      },
      right = sectionedCode.right.map { (path, file) =>
        path -> FileMetadata(file.size, lineLookup.lineCountOnRight(path))
      }
    )

    if moveDestinationsReport.moveDestinationsBySources.isEmpty then
      return CodeMotionSummary(
        selectedGroups = IndexedSeq.empty,
        omittedGroups = IndexedSeq.empty,
        stationaryRegionsByPath = Map.empty,
        allStationaryRegionsByPath = Map.empty,
        fileInfoBySide = fileInfoBySide
      )
    end if

    val groupIdsByMatch = sectionedCode.parallelMatchesGroupIdsByMatch
    val groupsById      = sectionedCode.groupsOfParallelMatches

    def resolveLeftGroupId(
        source: Section[Element],
        leftDest: Section[Element]
    ): Option[ParallelMatchesGroupId] =
      val candidates = sectionedCode
        .matchesFor(source)
        .filter(m =>
          m.leftContribution.contains(leftDest) && groupIdsByMatch.contains(m)
        )
      candidates
        .collectFirst { case m: Match.BaseAndLeft[Section[Element]] =>
          groupIdsByMatch(m)
        }
        .orElse(candidates.headOption.map(groupIdsByMatch))
    end resolveLeftGroupId

    def resolveRightGroupId(
        source: Section[Element],
        rightDest: Section[Element]
    ): Option[ParallelMatchesGroupId] =
      val candidates = sectionedCode
        .matchesFor(source)
        .filter(m =>
          m.rightContribution.contains(rightDest) && groupIdsByMatch.contains(m)
        )
      candidates
        .collectFirst { case m: Match.BaseAndRight[Section[Element]] =>
          groupIdsByMatch(m)
        }
        .orElse(candidates.headOption.map(groupIdsByMatch))
    end resolveRightGroupId

    def resolveCoincidentGroupId(
        source: Section[Element],
        leftDest: Section[Element],
        rightDest: Section[Element]
    ): Option[ParallelMatchesGroupId] =
      sectionedCode
        .matchesFor(source)
        .collectFirst {
          case m @ Match.AllSides(b, l, r)
              if b == source && l == leftDest && r == rightDest && groupIdsByMatch
                .contains(m) =>
            groupIdsByMatch(m)
        }
    end resolveCoincidentGroupId

    def makeSpan(
        path: Path,
        sections: IndexedSeq[Section[Element]],
        filesByPath: Map[Path, File[Element]],
        lineRangeOf: Section[Element] => Option[(Int, Int)],
        lineCountOf: Path => Option[Int]
    ): CodeSpan[Path] =
      val startOffset      = sections.map(_.startOffset).min
      val onePastEndOffset = sections.map(_.onePastEndOffset).max
      val fileTokenSize = filesByPath.get(path).fold(onePastEndOffset)(_.size)
      val lineRanges    = sections.flatMap(lineRangeOf)
      val combinedLineRange =
        Option.when(lineRanges.nonEmpty)(
          lineRanges.map(_._1).min -> lineRanges.map(_._2).max
        )
      CodeSpan(
        path = path,
        startOffset = startOffset,
        onePastEndOffset = onePastEndOffset,
        fileTokenSize = fileTokenSize,
        lineRange = combinedLineRange,
        fileLineCount = lineCountOf(path)
      )
    end makeSpan

    // Per-source resolved destination bindings.
    case class ResolvedSourceEntry(
        basePath: Path,
        source: Section[Element],
        leftByKey: Map[DestGroupKey.Left, Section[Element]],
        rightByKey: Map[DestGroupKey.Right, Section[Element]],
        coincidentByKey: Map[
          DestGroupKey.Coincident,
          (Section[Element], Section[Element])
        ]
    ):
      def groupKeySet: Set[DestGroupKey] =
        (leftByKey.keysIterator ++ rightByKey.keysIterator ++ coincidentByKey.keysIterator)
          .toSet[DestGroupKey]
    end ResolvedSourceEntry

    val resolvedEntries: IndexedSeq[ResolvedSourceEntry] =
      moveDestinationsReport.moveDestinationsBySources.toIndexedSeq.flatMap {
        case (source, destinations) =>
          val basePath = sectionedCode.basePathFor(source)

          val leftByKey = destinations.left.toSeq
            .flatMap(l =>
              resolveLeftGroupId(source, l)
                .map(id => DestGroupKey.Left(id) -> l)
            )
            .toMap

          val rightByKey = destinations.right.toSeq
            .flatMap(r =>
              resolveRightGroupId(source, r)
                .map(id => DestGroupKey.Right(id) -> r)
            )
            .toMap

          val coincidentByKey = destinations.coincident.toSeq.flatMap {
            case (l, r) =>
              resolveCoincidentGroupId(source, l, r)
                .map(id => DestGroupKey.Coincident(id) -> (l, r))
          }.toMap

          val entry = ResolvedSourceEntry(
            basePath = basePath,
            source = source,
            leftByKey = leftByKey,
            rightByKey = rightByKey,
            coincidentByKey = coincidentByKey
          )
          Option.when(entry.groupKeySet.nonEmpty)(entry)
      }

    // Group moved source sections that share the exact same base file and
    // destination parallel-matches group(s).
    val rawGroups: IndexedSeq[MovedGroup[Path]] =
      resolvedEntries
        .groupBy(entry => (entry.basePath, entry.groupKeySet))
        .toIndexedSeq
        .map { case ((basePath, keySet), entries) =>
          val sortedEntries  = entries.sortBy(_.source.startOffset)
          val sourceSections = sortedEntries.map(_.source)
          val sourceSpan     = makeSpan(
            path = basePath,
            sections = sourceSections,
            filesByPath = sectionedCode.base,
            lineRangeOf = lineLookup.lineRangeOnBase,
            lineCountOf = lineLookup.lineCountOnBase
          )

          val sortedKeys                            = keySet.toIndexedSeq.sorted
          val targets: IndexedSeq[MoveTarget[Path]] = sortedKeys.map {
            case key: DestGroupKey.Left =>
              val leftSections = sortedEntries.map(_.leftByKey(key))
              val leftPath     = sectionedCode.leftPathFor(leftSections.head)
              MoveTarget.Ours(
                makeSpan(
                  path = leftPath,
                  sections = leftSections,
                  filesByPath = sectionedCode.left,
                  lineRangeOf = lineLookup.lineRangeOnLeft,
                  lineCountOf = lineLookup.lineCountOnLeft
                )
              )
            case key: DestGroupKey.Right =>
              val rightSections = sortedEntries.map(_.rightByKey(key))
              val rightPath     = sectionedCode.rightPathFor(rightSections.head)
              MoveTarget.Theirs(
                makeSpan(
                  path = rightPath,
                  sections = rightSections,
                  filesByPath = sectionedCode.right,
                  lineRangeOf = lineLookup.lineRangeOnRight,
                  lineCountOf = lineLookup.lineCountOnRight
                )
              )
            case key: DestGroupKey.Coincident =>
              val pairs         = sortedEntries.map(_.coincidentByKey(key))
              val leftSections  = pairs.map(_._1)
              val rightSections = pairs.map(_._2)
              val leftPath      = sectionedCode.leftPathFor(leftSections.head)
              val rightPath     = sectionedCode.rightPathFor(rightSections.head)
              MoveTarget.Coincident(
                leftSpan = makeSpan(
                  path = leftPath,
                  sections = leftSections,
                  filesByPath = sectionedCode.left,
                  lineRangeOf = lineLookup.lineRangeOnLeft,
                  lineCountOf = lineLookup.lineCountOnLeft
                ),
                rightSpan = makeSpan(
                  path = rightPath,
                  sections = rightSections,
                  filesByPath = sectionedCode.right,
                  lineRangeOf = lineLookup.lineRangeOnRight,
                  lineCountOf = lineLookup.lineCountOnRight
                )
              )
          }

          val leftCount  = targets.count(_.isInstanceOf[MoveTarget.Ours[Path]])
          val rightCount =
            targets.count(_.isInstanceOf[MoveTarget.Theirs[Path]])
          val coincidentCount =
            targets.count(_.isInstanceOf[MoveTarget.Coincident[Path]])

          val isDivergent = leftCount > 0 && rightCount > 0
          val isAmbiguous = 1 < (leftCount max rightCount) + coincidentCount

          val kind =
            if isAmbiguous then MoveKind.Ambiguous(isDivergent)
            else if isDivergent then MoveKind.Divergent
            else if coincidentCount > 0 then MoveKind.Coincident
            else if leftCount > 0 then MoveKind.Ours
            else MoveKind.Theirs

          val isNonSingleton = sourceSections.size > 1

          MovedGroup(
            id = 0,
            source = sourceSpan,
            targets = targets,
            movedTokens = sourceSections.map(_.size).sum,
            matchCount = sourceSections.size,
            isNonSingletonGroup = isNonSingleton,
            kind = kind
          )
        }

    // Filter moved groups: keep all non-singletons + top token-mass singletons
    // (or keep everything when the merge has only a few moved groups).
    val (selectedUnsorted, omittedUnsorted) =
      if rawGroups.size <= filterConfig.smallMergeBypassCount then
        (rawGroups, IndexedSeq.empty[MovedGroup[Path]])
      else
        val (nonSingletons, singletons) =
          rawGroups.partition(_.isNonSingletonGroup)

        val (keptSingletons, droppedSingletons) =
          if singletons.isEmpty then
            (
              IndexedSeq.empty[MovedGroup[Path]],
              IndexedSeq.empty[MovedGroup[Path]]
            )
          else
            // Deterministic sort descending by movedTokens, using explicit
            // pathOrdering
            val descSingletons = singletons.sortWith { (a, b) =>
              if a.movedTokens != b.movedTokens then
                a.movedTokens > b.movedTokens
              else
                val cmp = pathOrdering.compare(a.source.path, b.source.path)
                if cmp != 0 then cmp < 0
                else a.source.startOffset < b.source.startOffset
                end if
            }

            val totalSingletonTokens =
              descSingletons.map(_.movedTokens.toLong).sum
            val targetMass =
              (totalSingletonTokens.toDouble * filterConfig.singletonCumulativeMassFraction).ceil.toLong

            var runningMass = 0L
            var cutoffSize  = Int.MaxValue
            val keptBuilder = IndexedSeq.newBuilder[MovedGroup[Path]]
            val dropBuilder = IndexedSeq.newBuilder[MovedGroup[Path]]

            descSingletons.foreach { g =>
              if runningMass < targetMass then
                keptBuilder += g
                runningMass += g.movedTokens.toLong
                cutoffSize = g.movedTokens
              else if g.movedTokens == cutoffSize then
                // Include boundary ties so equal-sized moves are treated
                // symmetrically.
                keptBuilder += g
              else dropBuilder += g
            }

            (keptBuilder.result(), dropBuilder.result())
          end if
        end val

        val combined = nonSingletons ++ keptSingletons
        if combined.size <= filterConfig.maxSelectedGroups then
          (combined, droppedSingletons)
        else
          val ranked = combined.sortWith { (a, b) =>
            if a.movedTokens != b.movedTokens then a.movedTokens > b.movedTokens
            else if a.isNonSingletonGroup != b.isNonSingletonGroup then
              a.isNonSingletonGroup
            else
              val cmp = pathOrdering.compare(a.source.path, b.source.path)
              if cmp != 0 then cmp < 0
              else a.source.startOffset < b.source.startOffset
              end if
          }
          val (kept, overflow) = ranked.splitAt(filterConfig.maxSelectedGroups)
          (kept, overflow ++ droppedSingletons)
        end if

    // Order selected groups: highest-impact source files first, then by base
    // startOffset within each file for natural reading order.
    val movedTokensByBasePath: Map[Path, Int] =
      selectedUnsorted
        .groupBy(_.source.path)
        .view
        .mapValues(_.map(_.movedTokens).sum)
        .toMap

    val selectedGroups: IndexedSeq[MovedGroup[Path]] =
      selectedUnsorted
        .sortWith { (a, b) =>
          val tokensA = movedTokensByBasePath(a.source.path)
          val tokensB = movedTokensByBasePath(b.source.path)
          if tokensA != tokensB then tokensA > tokensB
          else
            val pathCmp = pathOrdering.compare(a.source.path, b.source.path)
            if pathCmp != 0 then pathCmp < 0
            else if a.source.startOffset != b.source.startOffset then
              a.source.startOffset < b.source.startOffset
            else a.movedTokens > b.movedTokens
            end if
          end if
        }
        .zipWithIndex
        .map { case (group, index) => group.copy(id = index + 1) }

    val omittedGroups: IndexedSeq[MovedGroup[Path]] =
      omittedUnsorted.sortWith { (a, b) =>
        if a.movedTokens != b.movedTokens then a.movedTokens > b.movedTokens
        else
          val pathCmp = pathOrdering.compare(a.source.path, b.source.path)
          if pathCmp != 0 then pathCmp < 0
          else a.source.startOffset < b.source.startOffset
          end if
      }

    // Build contextual stationary landmarks ONLY for files participating in at
    // least one selected moved group.
    val activePaths: Set[Path] =
      selectedGroups.flatMap(g => g.source.path +: g.targetPaths).toSet

    val selectedBaseMovedSpansByPath: Map[Path, IndexedSeq[(Int, Int)]] =
      selectedGroups
        .groupBy(_.source.path)
        .view
        .mapValues(
          _.map(g => g.source.startOffset -> g.source.onePastEndOffset)
        )
        .toMap

    val selectedLeftMovedSpansByPath: Map[Path, IndexedSeq[(Int, Int)]] =
      selectedGroups
        .flatMap(_.targets.collect {
          case MoveTarget.Ours(span)          => span
          case MoveTarget.Coincident(left, _) => left
        })
        .groupBy(_.path)
        .view
        .mapValues(_.map(s => s.startOffset -> s.onePastEndOffset))
        .toMap

    val selectedRightMovedSpansByPath: Map[Path, IndexedSeq[(Int, Int)]] =
      selectedGroups
        .flatMap(_.targets.collect {
          case MoveTarget.Theirs(span)         => span
          case MoveTarget.Coincident(_, right) => right
        })
        .groupBy(_.path)
        .view
        .mapValues(_.map(s => s.startOffset -> s.onePastEndOffset))
        .toMap

    def hasSpanBetween(
        intervals: IndexedSeq[(Int, Int)],
        leftBound: Int,
        rightBound: Int
    ): Boolean =
      intervals.exists { case (s, e) =>
        // Interval overlaps or lies inside the gap [leftBound, rightBound)
        s < rightBound && e > leftBound
      }

    case class StationaryStep(
        base: Section[Element],
        left: Option[Section[Element]],
        right: Option[Section[Element]]
    )

    val allAndMajorStationaryByPath: Map[
      Path,
      (IndexedSeq[StationaryRegion[Path]], IndexedSeq[StationaryRegion[Path]])
    ] =
      activePaths.toSeq.flatMap { path =>
        sectionedCode.base.get(path).flatMap { baseFile =>
          val baseMoved =
            selectedBaseMovedSpansByPath.getOrElse(path, IndexedSeq.empty)
          val leftMoved =
            selectedLeftMovedSpansByPath.getOrElse(path, IndexedSeq.empty)
          val rightMoved =
            selectedRightMovedSpansByPath.getOrElse(path, IndexedSeq.empty)

          // Walk base sections in offset order, tracking the latest stationary
          // left/right offsets so ambiguous same-path matches pick the
          // monotonic in-order counterpart rather than breaking coalescing.
          case class StationaryScanState(
              steps: Vector[StationaryStep],
              lastLeftEnd: Int,
              lastRightEnd: Int
          )

          val stationarySteps: IndexedSeq[StationaryStep] =
            baseFile.sections
              .foldLeft(StationaryScanState(Vector.empty, 0, 0)) {
                case (state, baseSection) =>
                  if moveDestinationsReport.sources.contains(baseSection) then
                    state
                  else
                    val matches = sectionedCode.matchesFor(baseSection)

                    def pickMonotonic(
                        candidates: Iterable[Section[Element]],
                        minOffset: Int
                    ): Option[Section[Element]] =
                      val sorted = candidates.toSeq.sortBy(_.startOffset)
                      sorted
                        .find(_.startOffset >= minOffset)
                        .orElse(sorted.headOption)
                    end pickMonotonic

                    val samePathLeft = pickMonotonic(
                      matches
                        .flatMap(_.leftContribution)
                        .filter(l => sectionedCode.leftPathFor(l) == path),
                      state.lastLeftEnd
                    )
                    val samePathRight = pickMonotonic(
                      matches
                        .flatMap(_.rightContribution)
                        .filter(r => sectionedCode.rightPathFor(r) == path),
                      state.lastRightEnd
                    )

                    if samePathLeft.isDefined || samePathRight.isDefined then
                      StationaryScanState(
                        steps = state.steps :+ StationaryStep(
                          baseSection,
                          samePathLeft,
                          samePathRight
                        ),
                        lastLeftEnd = samePathLeft
                          .map(_.onePastEndOffset)
                          .getOrElse(state.lastLeftEnd),
                        lastRightEnd = samePathRight
                          .map(_.onePastEndOffset)
                          .getOrElse(state.lastRightEnd)
                      )
                    else state
                    end if
              }
              .steps

          // Coalesce consecutive stationary steps unless a selected moved span
          // intervenes on base, left, or right (or order reverses on a side).
          case class StationaryBucket(
              steps: Vector[StationaryStep],
              lastLeft: Option[Section[Element]],
              lastRight: Option[Section[Element]]
          )

          val coalescedBuckets =
            stationarySteps
              .foldLeft(Vector.empty[StationaryBucket]) { case (acc, step) =>
                acc.lastOption match
                  case None =>
                    Vector(
                      StationaryBucket(Vector(step), step.left, step.right)
                    )
                  case Some(currentBucket) =>
                    val prevBase  = currentBucket.steps.last.base
                    val baseClear =
                      !hasSpanBetween(
                        baseMoved,
                        prevBase.onePastEndOffset,
                        step.base.startOffset
                      )
                    val leftClear = (currentBucket.lastLeft, step.left) match
                      case (Some(pl), Some(sl)) =>
                        pl.onePastEndOffset <= sl.startOffset &&
                        !hasSpanBetween(
                          leftMoved,
                          pl.onePastEndOffset,
                          sl.startOffset
                        )
                      case _ => true
                    val rightClear = (currentBucket.lastRight, step.right) match
                      case (Some(pr), Some(sr)) =>
                        pr.onePastEndOffset <= sr.startOffset &&
                        !hasSpanBetween(
                          rightMoved,
                          pr.onePastEndOffset,
                          sr.startOffset
                        )
                      case _ => true

                    if baseClear && leftClear && rightClear then
                      acc.updated(
                        acc.size - 1,
                        StationaryBucket(
                          steps = currentBucket.steps :+ step,
                          lastLeft = step.left.orElse(currentBucket.lastLeft),
                          lastRight = step.right.orElse(currentBucket.lastRight)
                        )
                      )
                    else
                      acc :+ StationaryBucket(
                        Vector(step),
                        step.left,
                        step.right
                      )
                    end if
              }
              .map(_.steps)

          val minStationaryTokens =
            ((baseFile.size.toDouble * filterConfig.minimumStationaryFraction).ceil.toInt) max 1

          val allRegions = coalescedBuckets.map { bucket =>
            val matchedTokens = bucket.map(_.base.size).sum
            val baseSpan      = makeSpan(
              path = path,
              sections = bucket.map(_.base),
              filesByPath = sectionedCode.base,
              lineRangeOf = lineLookup.lineRangeOnBase,
              lineCountOf = lineLookup.lineCountOnBase
            )
            val leftSections = bucket.flatMap(_.left)
            val leftSpan     = Option.when(leftSections.nonEmpty)(
              makeSpan(
                path = path,
                sections = leftSections,
                filesByPath = sectionedCode.left,
                lineRangeOf = lineLookup.lineRangeOnLeft,
                lineCountOf = lineLookup.lineCountOnLeft
              )
            )
            val rightSections = bucket.flatMap(_.right)
            val rightSpan     = Option.when(rightSections.nonEmpty)(
              makeSpan(
                path = path,
                sections = rightSections,
                filesByPath = sectionedCode.right,
                lineRangeOf = lineLookup.lineRangeOnRight,
                lineCountOf = lineLookup.lineCountOnRight
              )
            )
            StationaryRegion(
              base = baseSpan,
              left = leftSpan,
              right = rightSpan,
              matchedTokens = matchedTokens
            )
          }

          val majorRegions =
            allRegions.filter(_.matchedTokens >= minStationaryTokens)

          Option.when(allRegions.nonEmpty)(path -> (allRegions, majorRegions))
        }
      }.toMap

    val allStationaryRegionsByPath
        : Map[Path, IndexedSeq[StationaryRegion[Path]]] =
      allAndMajorStationaryByPath.view.mapValues(_._1).toMap

    val stationaryRegionsByPath: Map[Path, IndexedSeq[StationaryRegion[Path]]] =
      allAndMajorStationaryByPath.collect {
        case (path, (_, major)) if major.nonEmpty => path -> major
      }

    // For `strips`, collect spans that stayed in place on one side while the
    // opposing side moved them elsewhere, so they render blank (` `) instead of
    // being misclassified as edited (`·`) or genuinely stationary (`═`).
    val oppositeSideMovedOnLeftByPath: Map[Path, IndexedSeq[CodeSpan[Path]]] =
      moveDestinationsReport.moveDestinationsBySources.toIndexedSeq
        .flatMap { case (baseSection, destinations) =>
          val basePath = sectionedCode.basePathFor(baseSection)
          if activePaths.contains(basePath) &&
            destinations.left.isEmpty &&
            destinations.coincident.isEmpty &&
            destinations.right.nonEmpty
          then
            sectionedCode
              .matchesFor(baseSection)
              .flatMap(_.leftContribution)
              .filter(l => sectionedCode.leftPathFor(l) == basePath)
              .toSeq
              .map { l =>
                basePath -> makeSpan(
                  path = basePath,
                  sections = IndexedSeq(l),
                  filesByPath = sectionedCode.left,
                  lineRangeOf = lineLookup.lineRangeOnLeft,
                  lineCountOf = lineLookup.lineCountOnLeft
                )
              }
          else Seq.empty
          end if
        }
        .groupMap(_._1)(_._2)

    val oppositeSideMovedOnRightByPath: Map[Path, IndexedSeq[CodeSpan[Path]]] =
      moveDestinationsReport.moveDestinationsBySources.toIndexedSeq
        .flatMap { case (baseSection, destinations) =>
          val basePath = sectionedCode.basePathFor(baseSection)
          if activePaths.contains(basePath) &&
            destinations.right.isEmpty &&
            destinations.coincident.isEmpty &&
            destinations.left.nonEmpty
          then
            sectionedCode
              .matchesFor(baseSection)
              .flatMap(_.rightContribution)
              .filter(r => sectionedCode.rightPathFor(r) == basePath)
              .toSeq
              .map { r =>
                basePath -> makeSpan(
                  path = basePath,
                  sections = IndexedSeq(r),
                  filesByPath = sectionedCode.right,
                  lineRangeOf = lineLookup.lineRangeOnRight,
                  lineCountOf = lineLookup.lineCountOnRight
                )
              }
          else Seq.empty
          end if
        }
        .groupMap(_._1)(_._2)

    CodeMotionSummary(
      selectedGroups = selectedGroups,
      omittedGroups = omittedGroups,
      stationaryRegionsByPath = stationaryRegionsByPath,
      allStationaryRegionsByPath = allStationaryRegionsByPath,
      fileInfoBySide = fileInfoBySide,
      oppositeSideMovedOnLeftByPath = oppositeSideMovedOnLeftByPath,
      oppositeSideMovedOnRightByPath = oppositeSideMovedOnRightByPath
    )
  end from
end CodeMotionSummary
