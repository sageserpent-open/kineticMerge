package com.sageserpent.kineticmerge.core

import cats.Eq
import com.google.common.hash.{Funnel, HashFunction}
import com.sageserpent.kineticmerge
import com.sageserpent.kineticmerge.core
import com.sageserpent.kineticmerge.core.MatchAnalysis.*
import com.sageserpent.kineticmerge.core.SectionedCode.Block
import com.typesafe.scalalogging.StrictLogging

import scala.annotation.tailrec
import scala.collection.Searching
import scala.collection.immutable.SortedSet

trait SectionedCode[Path, Element]:
  def base: Map[Path, File[Element]]
  def left: Map[Path, File[Element]]
  def right: Map[Path, File[Element]]

  def matchesFor(
      section: Section[Element]
  ): collection.Set[Match[Section[Element]]]

  def basePathFor(baseSection: Section[Element]): Path
  def leftPathFor(leftSection: Section[Element]): Path
  def rightPathFor(rightSection: Section[Element]): Path

  // TODO: trim out some if not all of the methods for getting at groups once
  // blocks have fully landed.

  def parallelMatchesGroupIdsByMatch: ParallelMatchesGroupIdsByMatch[Element]

  def groupsOfParallelMatches
      : Map[ParallelMatchesGroupId, SortedSet[GenericMatch[Element]]]

  def minimumNonTinyMatchSize: Int

  def baseBlocksFor(path: Path): IndexedSeq[Block[Element]]

  def leftBlocksFor(path: Path): IndexedSeq[Block[Element]]

  def rightBlocksFor(path: Path): IndexedSeq[Block[Element]]
end SectionedCode

object SectionedCode extends StrictLogging:
  /** @param baseSources
    *   The common base sources from which the left and right sources are
    *   derived.
    * @param leftSources
    *   'Our' sources, from the Git standpoint...
    * @param rightSources
    *   'Their' sources, from the Git standpoint...
    * @param configuration
    *   [[Configuration]] parameter object.
    * @tparam Path
    * @return
    *   A [[SectionedCode]] that contains a breakdown into [[File]] instances
    *   and thence into [[Section]] instances for each of the three sources.
    */
  def of[Path, Element: {Eq, Funnel}](
      baseSources: Sources[Path, Element],
      leftSources: Sources[Path, Element],
      rightSources: Sources[Path, Element]
  )(
      configuration: AbstractConfiguration,
      reconcileMatchesInvolvingOverlappingSections: Boolean = true
  )(using
      hashFunction: HashFunction
  ): Either[Throwable, SectionedCode[Path, Element]] =
    val empty =
      MatchAnalysis.emptyInContextOf(baseSources, leftSources, rightSources)(
        configuration
      )

    def allSidesSectionsOf(
        analysis: MatchAnalysis[Path, Element]
    ): (Set[Section[Element]], Set[Section[Element]], Set[Section[Element]]) =
      val baseSections  = Set.newBuilder[Section[Element]]
      val leftSections  = Set.newBuilder[Section[Element]]
      val rightSections = Set.newBuilder[Section[Element]]
      analysis.matches.foreach {
        case Match.AllSides(baseSection, leftSection, rightSection) =>
          baseSections += baseSection
          leftSections += leftSection
          rightSections += rightSection
        case _ =>
      }
      (baseSections.result(), leftSections.result(), rightSections.result())
    end allSidesSectionsOf

    def hasOrphanedAllSidesSections(
        before: MatchAnalysis[Path, Element],
        after: MatchAnalysis[Path, Element]
    ): Boolean =
      val (baseBefore, leftBefore, rightBefore) = allSidesSectionsOf(before)
      val (baseAfter, leftAfter, rightAfter)    = allSidesSectionsOf(after)
      !baseBefore.subsetOf(baseAfter) ||
      !leftBefore.subsetOf(leftAfter) ||
      !rightBefore.subsetOf(rightAfter)
    end hasOrphanedAllSidesSections

    // When `parallelMatchesOnly` prunes non-parallel occurrences of an
    // ambiguous `AllSides` match, those dropped sections had been knocked out
    // of `FingerprintedInclusions` during discovery, hiding smaller matches
    // within them. Because `parallelMatchesOnly` rebuilds its state from only
    // the surviving parallel matches, those orphaned sections are automatically
    // reinstated; re-running discovery recovers any newly exposed matches.
    @tailrec
    def discoverParallelMatchesFrom(
        initial: MatchAnalysis[Path, Element],
        seenMatchSets: Set[Set[GenericMatch[Element]]]
    ): MatchAnalysis[Path, Element] =
      val discovered =
        initial.withAllMatchesOfAtLeastTheSureFireWindowSize.withAllSmallFryMatches.withTinyMatches

      if discovered.matches == initial.matches then initial
      else
        val parallel = discovered.parallelMatchesOnly
        if hasOrphanedAllSidesSections(discovered, parallel) &&
          !seenMatchSets.contains(parallel.matches)
        then
          discoverParallelMatchesFrom(
            parallel,
            seenMatchSets + parallel.matches
          )
        else parallel
        end if
      end if
    end discoverParallelMatchesFrom

    try
      val parallelMatchesOnly =
        discoverParallelMatchesFrom(
          empty,
          Set.empty
        ).withBoundarySplitDuplicateAllSidesMatches.withSubsumedDuplicateAllSidesMatches

      val withOverlapsReconciled =
        parallelMatchesOnly.reconcileOverlappingMatches(
          reconcileMatchesInvolvingOverlappingSections
        )

      val matchesAndTheirSections =
        withOverlapsReconciled.reconcileSubsumingMatches.withAbuttingDuplicatePairwiseMatches

      val sectionsAndTheirMatches =
        matchesAndTheirSections.sectionsAndTheirMatches

      // Use the sections covered by the tiny matches to break up gap fills on
      // all sides. This gives the downstream merge a chance to make last-minute
      // matches of its own between small unmatched sections that are deleted
      // from the base and their counterparts on the left or right.
      // See https://github.com/sageserpent-open/kineticMerge/issues/42 and
      // https://github.com/sageserpent-open/kineticMerge/issues/43.

      val baseFilesByPath =
        baseSources.filesByPathUtilising(mandatorySections =
          matchesAndTheirSections.baseSections
        )
      val leftFilesByPath =
        leftSources.filesByPathUtilising(mandatorySections =
          matchesAndTheirSections.leftSections
        )
      val rightFilesByPath =
        rightSources.filesByPathUtilising(mandatorySections =
          matchesAndTheirSections.rightSections
        )

      val groupsOfParallelMatches =
        matchesAndTheirSections.groupsOfParallelMatches

      def blocksForASide(
          sectionExtractor: Match[Section[Element]] => Option[Section[Element]],
          pathExtractor: Section[Element] => Path,
          filesByPath: Map[Path, File[Element]]
      ): Map[Path, IndexedSeq[Block[Element]]] =
        def blockFrom(
            parallelMatchesGroupId: ParallelMatchesGroupId,
            parallelMatches: SortedSet[GenericMatch[Element]]
        ): Option[(Path, Block[Element])] =
          val relevantSections =
            parallelMatches.toIndexedSeq
              .flatMap(sectionExtractor)

          Option
            .when(relevantSections.nonEmpty) {
              val path = pathExtractor(relevantSections.head)

              val file = filesByPath(path)

              val Searching.Found(startingSectionIndex) =
                file.searchByStartOffset(
                  relevantSections.head.startOffset
                ): @unchecked

              val Searching.Found(endingSectionIndex) =
                file.searchByStartOffset(
                  relevantSections.last.startOffset
                ): @unchecked

              val sectionsCoveredByBlock = file.sections.slice(
                startingSectionIndex,
                1 + endingSectionIndex
              )

              path -> Block(
                parallelMatchesGroupIds = SortedSet(parallelMatchesGroupId),
                sectionsCoveredByGroup = sectionsCoveredByBlock
              )
            }
        end blockFrom

        val matchedBlocksByPath = groupsOfParallelMatches.toSeq
          .map(blockFrom)
          .collect { case Some((path, block)) => path -> block }
          .groupMap(_._1)(_._2)

        filesByPath.map { (path, file) =>
          val matchedBlocks =
            matchedBlocksByPath.getOrElse(path, IndexedSeq.empty)

          val sortedMatchedBlocks = matchedBlocks.sortBy(_.startOffset)

          val allFillerBlocks =
            val (onePastLastEndOffset, fillerBlocks) =
              sortedMatchedBlocks.foldLeft(0 -> Vector.empty[Block[Element]]) {
                case ((currentEnd, fillers), block) =>
                  val nextFillers =
                    if block.startOffset > currentEnd then
                      val Searching.Found(startingSectionIndex) =
                        file.searchByStartOffset(currentEnd): @unchecked
                      val Searching.Found(endingSectionIndex) =
                        file.searchByStartOffset(block.startOffset): @unchecked
                      fillers :+ Block(
                        parallelMatchesGroupIds = SortedSet.empty,
                        sectionsCoveredByGroup = file.sections
                          .slice(startingSectionIndex, endingSectionIndex)
                      )
                    else fillers
                  (currentEnd max block.onePastEndOffset) -> nextFillers
              }
            end val

            if onePastLastEndOffset < file.size then
              val Searching.Found(startingSectionIndex) =
                file.searchByStartOffset(onePastLastEndOffset): @unchecked
              fillerBlocks :+ Block(
                parallelMatchesGroupIds = SortedSet.empty,
                sectionsCoveredByGroup =
                  file.sections.drop(startingSectionIndex)
              )
            else fillerBlocks
            end if
          end allFillerBlocks

          val blocksSortedInOrderOfAppearanceInTheFile =
            (matchedBlocks ++ allFillerBlocks).toIndexedSeq.sortBy(block =>
              (
                block.startOffset,
                // NASTY HACK: using the negative of the one-past-end offset
                // causes a nested block that aligns with the start of its
                // nesting block to come *after* said nesting block: that in
                // turn allows the simplistic logic in
                // `eliminateFollowingNestedBlocks` to deal with this situation.
                -block.onePastEndOffset
              )
            )

          import com.sageserpent.americium.utilities.seqEnrichment.given

          val condensedBlocks = blocksSortedInOrderOfAppearanceInTheFile
            .groupWhile((lhs, rhs) =>
              // NOTE: we have to strict about the two blocks having to cover
              // the exact same part of the file as opposed to say, sharing the
              // same matches. It's OK and required for splice migration for
              // blocks on different sides to disagree about filler sections and
              // indeed the file location, but on the same side we want the
              // parallel matches groups to refer to the exact same part of the
              // file.
              lhs.startOffset == rhs.startOffset && lhs.onePastEndOffset == rhs.onePastEndOffset
            ) // TODO: change `groupWhile` in Americium to preserve the container type on the outer collection rather than the inner one.
            .map { blocksCoveringTheSamePartOfTheFile =>
              val parallelMatchesGroupIds = blocksCoveringTheSamePartOfTheFile
                .map(
                  _.parallelMatchesGroupIds
                )
                .reduce(_ union _)

              val sectionsCoveredByGroup =
                blocksCoveringTheSamePartOfTheFile.head.sectionsCoveredByGroup

              Block(parallelMatchesGroupIds, sectionsCoveredByGroup)
            }
            .toIndexedSeq

          val withoutNestedBlocks =
            // This only eliminates nested blocks that follow their nesting
            // blocks; see the comment above regarding block sort order.
            @tailrec
            def eliminateFollowingNestedBlocks(
                startOffset: ParallelMatchesGroupId,
                onePastEndOffset: ParallelMatchesGroupId,
                blocksToExamine: IndexedSeq[Block[Element]],
                partialResult: IndexedSeq[Block[Element]]
            ): IndexedSeq[Block[Element]] =
              if blocksToExamine.isEmpty then partialResult
              else
                val head = blocksToExamine.head

                // NOTE: strictly speaking, `head` might just cover the same
                // content, but as we have condensed the blocks already, we
                // don't have to worry about that possibility.
                val headIsNested =
                  startOffset <= head.startOffset && onePastEndOffset >= head.onePastEndOffset

                if headIsNested then
                  eliminateFollowingNestedBlocks(
                    startOffset,
                    onePastEndOffset,
                    blocksToExamine.tail,
                    partialResult
                  )
                else
                  eliminateFollowingNestedBlocks(
                    head.startOffset,
                    head.onePastEndOffset,
                    blocksToExamine.tail,
                    partialResult.appended(head)
                  )
                end if

            eliminateFollowingNestedBlocks(
              startOffset = -1,
              onePastEndOffset = 0,
              blocksToExamine = condensedBlocks,
              partialResult = Vector.empty
            )
          end withoutNestedBlocks

          path -> withoutNestedBlocks
        }
      end blocksForASide

      val baseBlocks = blocksForASide(
        sectionExtractor = _.baseContribution,
        pathExtractor = baseSources.pathFor,
        filesByPath = baseFilesByPath
      )
      val leftBlocks = blocksForASide(
        sectionExtractor = _.leftContribution,
        pathExtractor = leftSources.pathFor,
        filesByPath = leftFilesByPath
      )
      val rightBlocks = blocksForASide(
        sectionExtractor = _.rightContribution,
        pathExtractor = rightSources.pathFor,
        filesByPath = rightFilesByPath
      )

      Right(new SectionedCode[Path, Element]:
        override def base: Map[Path, File[Element]] = baseFilesByPath

        override def left: Map[Path, File[Element]] = leftFilesByPath

        override def right: Map[Path, File[Element]] = rightFilesByPath

        override def matchesFor(
            section: Section[Element]
        ): collection.Set[Match[Section[Element]]] =
          sectionsAndTheirMatches.get(section)

        export baseSources.pathFor as basePathFor
        export leftSources.pathFor as leftPathFor
        export rightSources.pathFor as rightPathFor

        export matchesAndTheirSections.parallelMatchesGroupIdsByMatch

        export matchesAndTheirSections.groupsOfParallelMatches

        export matchesAndTheirSections.minimumNonTinyMatchSize

        override def baseBlocksFor(path: Path): IndexedSeq[Block[Element]] =
          baseBlocks.getOrElse(path, IndexedSeq.empty)

        override def leftBlocksFor(path: Path): IndexedSeq[Block[Element]] =
          leftBlocks.getOrElse(path, IndexedSeq.empty)

        override def rightBlocksFor(path: Path): IndexedSeq[Block[Element]] =
          rightBlocks.getOrElse(path, IndexedSeq.empty)

        {
          // Invariant: the matches are referenced only by their participating
          // sections.
          val allMatchKeys = sectionsAndTheirMatches.keySet

          val allParticipatingSections = sectionsAndTheirMatches.values.toSet
            .map {
              case Match.AllSides(baseSection, leftSection, rightSection) =>
                Set(baseSection, leftSection, rightSection)
              case Match.BaseAndLeft(baseSection, leftSection) =>
                Set(baseSection, leftSection)
              case Match.BaseAndRight(baseSection, rightSection) =>
                Set(baseSection, rightSection)
              case Match.LeftAndRight(leftSection, rightSection) =>
                Set(leftSection, rightSection)
            }
            .reduceOption(_ union _)
            .getOrElse(Set.empty)

          require(allMatchKeys == allParticipatingSections)

          // Invariant - every section across all paths on all three sides is
          // unique. This is vital for `CodeMotionAnalysisExtension` to be able
          // to work with move sources, destinations and to recognise where to
          // perform substitutions.

          val allSections =
            (baseFilesByPath.values ++ leftFilesByPath.values ++ rightFilesByPath.values)
              .flatMap(_.sections)
              .toSeq

          val allDistinctSections = allSections.toSet

          require(allSections.size == allDistinctSections.size)

          // Invariant: all the match keys should belong to the breakdown
          // of sections.

          val rogueMatches =
            (allMatchKeys diff allDistinctSections).flatMap(
              sectionsAndTheirMatches.get
            )

          require(
            rogueMatches.isEmpty,
            s"Found rogue matches whose sections do not belong to the breakdown: ${pprintCustomised(rogueMatches)}."
          )
        })
    catch
      // NOTE: don't convert this to use of `Try` with a subsequent `.toEither`
      // conversion. We want most flavours of exception to propagate, as they
      // are likely to be logic errors or something just as unwholesome.
      case admissibleException: AdmissibleFailure => Left(admissibleException)
    end try
  end of

  case class Block[Element](
      parallelMatchesGroupIds: Set[ParallelMatchesGroupId],
      sectionsCoveredByGroup: IndexedSeq[Section[Element]]
  ):
    require(sectionsCoveredByGroup.nonEmpty)
    sectionsCoveredByGroup.zip(sectionsCoveredByGroup.tail).foreach {
      case (predecessor, successor) =>
        require(predecessor.onePastEndOffset == successor.startOffset)
    }

    def startOffset: Int = sectionsCoveredByGroup.head.startOffset

    def onePastEndOffset: Int = sectionsCoveredByGroup.last.onePastEndOffset

    def size: Int = sectionsCoveredByGroup.map(_.size).sum
  end Block
end SectionedCode
