package com.sageserpent.kineticmerge.core

import cats.collections.{AvlSet, DisjointSets}
import cats.data.State
import cats.syntax.flatMap.catsSyntaxFlatMapOps
import cats.{Eq, Foldable, Order}
import com.sageserpent.kineticmerge.core
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult
import com.sageserpent.kineticmerge.core.FirstPassMergeResult.{
  FileDeletionContext,
  Recording
}
import com.sageserpent.kineticmerge.core.LongestCommonSubsequence.{
  Contribution,
  Sized
}
import com.sageserpent.kineticmerge.core.MatchAnalysis.ParallelMatchesGroupId
import com.sageserpent.kineticmerge.core.MergeResult.given
import com.sageserpent.kineticmerge.core.MoveDestinationsReport.{
  AnchoredMove,
  MoveEvaluation,
  OppositeSideAnchor
}
import com.sageserpent.kineticmerge.core.SectionedCode.Block
import com.sageserpent.kineticmerge.core.merge.{
  MergeAlgebra,
  mergeUsing,
  of as mergeOf
}
import com.typesafe.scalalogging.StrictLogging
import monocle.syntax.all.*

import scala.annotation.tailrec
import scala.collection.immutable.{MultiDict, SortedSet}
import scala.collection.parallel.CollectionConverters.*
import scala.collection.{IndexedSeqView, Searching}
import scala.math.Ordering.Implicits.seqOrdering
import scala.util.Using

object SectionedCodeExtension extends StrictLogging:
  private object OffsetPairScope:
    /** A pair of non-negative section start offsets packed into a single 64-bit
      * `Long` (`first` in bits 63..32, `second` in bits 31..0). Because both
      * offsets are non-negative `Int`s, signed `Long` ordering sorts strictly
      * lexicographically by `(first, second)` with zero boxing.
      */
    opaque type OffsetPair = Long

    object OffsetPair:
      inline def apply(first: Int, second: Int): OffsetPair =
        (first.toLong << 32) | (second.toLong & 0xffffffffL)

      inline def newArray(size: Int): Array[OffsetPair] =
        new Array[Long](size)

      inline def sort(pairs: Array[OffsetPair], count: Int): Unit =
        java.util.Arrays.sort(pairs, 0, count)

      extension (pair: OffsetPair)
        inline def first: Int  = (pair >>> 32).toInt
        inline def second: Int = pair.toInt
      end extension
    end OffsetPair
  end OffsetPairScope

  import OffsetPairScope.OffsetPair

  /** Add merging capability to a [[SectionedCode]]. */
  extension [Path, Element: Order](
      sectionedCode: SectionedCode[Path, Element]
  )
    def longestCommonSubsequenceOf(
        path: Path
    )(using
        progressRecording: ProgressRecording,
        sectionOrder: Order[Section[Element]],
        sectionSized: Sized[Section[Element]]
    ): LongestCommonSubsequence[Section[Element]] =
      val groupsOfParallelMatches = sectionedCode.groupsOfParallelMatches

      val baseBlocks  = sectionedCode.baseBlocksFor(path)
      val leftBlocks  = sectionedCode.leftBlocksFor(path)
      val rightBlocks = sectionedCode.rightBlocksFor(path)

      type ComparableBlockContent = Either[
        Seq[Section[Element]],
        (Array[ParallelMatchesGroupId], Seq[(Option[Seq[Element]], Int)])
      ]

      def computeComparableContent(
          block: Block[Element]
      ): ComparableBlockContent =
        if block.parallelMatchesGroupIds.nonEmpty then
          def laxMatchesFrom(
              groupId: ParallelMatchesGroupId
          ): SortedSet[Match[Section[Element]]] =
            val matchesGroup = groupsOfParallelMatches(groupId)

            val allSidesMatchesOnly =
              matchesGroup.filter(_.isAnAllSidesMatch)

            if allSidesMatchesOnly.nonEmpty then allSidesMatchesOnly
            else matchesGroup
            end if
          end laxMatchesFrom

          val content = block.parallelMatchesGroupIds
            .map(laxMatchesFrom)
            .flatMap(
              _.toSeq.map(aMatch =>
                (
                  (aMatch.baseContribution orElse aMatch.leftContribution orElse aMatch.rightContribution)
                    .map(_.content: Seq[Element]),
                  aMatch.ordinal
                )
              )
            )
            .toSeq
          val groupIds = block.parallelMatchesGroupIds.toArray
          if groupIds.length > 1 then java.util.Arrays.sort(groupIds)
          Right((groupIds, content))
        else Left(block.sectionsCoveredByGroup)
      end computeComparableContent

      val comparableContentByBlock =
        new java.util.IdentityHashMap[Block[Element], ComparableBlockContent](
          baseBlocks.size + leftBlocks.size + rightBlocks.size
        )

      def registerBlocks(blocks: IndexedSeq[Block[Element]]): Unit =
        var idx = 0
        while idx < blocks.size do
          val block = blocks(idx)
          if !comparableContentByBlock.containsKey(block) then
            comparableContentByBlock.put(block, computeComparableContent(block))
          end if
          idx += 1
        end while
      end registerBlocks

      registerBlocks(baseBlocks)
      registerBlocks(leftBlocks)
      registerBlocks(rightBlocks)

      def comparableContentFor(block: Block[Element]): ComparableBlockContent =
        val cached = comparableContentByBlock.get(block)
        if cached != null then cached
        else computeComparableContent(block)
        end if
      end comparableContentFor

      given Order[Block[Element]] =
        (lhs, rhs) =>
          // NOTE: be *very* careful about changing the logic here - for the
          // order to be consistent, comparisons have to be partitioned into
          // those between blocks that both have an associated parallel matches
          // group and those that are merely filler-only blocks. The former are
          // taken to be greater than the latter for cross-over comparisons.
          // Consistency is much more stringent for `Order` than for `Eq`;
          // expect bugs that are difficult to diagnose if you botch this up!
          if lhs eq rhs then 0
          else
            (comparableContentFor(lhs), comparableContentFor(rhs)) match
              case (
                    Right((lhsGroupIds, lhsContent)),
                    Right((rhsGroupIds, rhsContent))
                  ) =>
                if java.util.Arrays.equals(lhsGroupIds, rhsGroupIds) then 0
                else Order.compare(lhsContent, rhsContent)
              case (Right(_), Left(_))                    => -1
              case (Left(_), Right(_))                    => 1
              case (Left(lhsSections), Left(rhsSections)) =>
                Order[Seq[Section[Element]]].compare(lhsSections, rhsSections)
      end given

      given Sized[Block[Element]] = _.size

      case class ThreeSidedClump[X](
          base: IndexedSeq[X],
          left: IndexedSeq[X],
          right: IndexedSeq[X]
      ):
        def concatenate(successor: ThreeSidedClump[X]): ThreeSidedClump[X] =
          ThreeSidedClump(
            base = base ++ successor.base,
            left = left ++ successor.left,
            right = right ++ successor.right
          )
      end ThreeSidedClump

      type ThreeSidedClumps[X] = Vector[ThreeSidedClump[X]]

      val blockLevelMergeAlgebra =
        new MergeAlgebra[ThreeSidedClumps, Block[Element]]:
          override def empty: ThreeSidedClumps[Block[Element]] = Vector.empty
          override def preservation(
              result: ThreeSidedClumps[Block[Element]],
              preservedBaseElement: Block[Element],
              preservedElementOnLeft: Block[Element],
              preservedElementOnRight: Block[Element]
          ): ThreeSidedClumps[Block[Element]] = result.appended(
            ThreeSidedClump(
              Vector(preservedBaseElement),
              Vector(preservedElementOnLeft),
              Vector(preservedElementOnRight)
            )
          )

          override def leftInsertion(
              result: ThreeSidedClumps[Block[Element]],
              insertedElement: Block[Element]
          ): ThreeSidedClumps[Block[Element]] =
            result.appended(
              ThreeSidedClump(
                Vector.empty,
                Vector(insertedElement),
                Vector.empty
              )
            )

          override def rightInsertion(
              result: ThreeSidedClumps[Block[Element]],
              insertedElement: Block[Element]
          ): ThreeSidedClumps[Block[Element]] =
            result.appended(
              ThreeSidedClump(
                Vector.empty,
                Vector.empty,
                Vector(insertedElement)
              )
            )

          override def coincidentInsertion(
              result: ThreeSidedClumps[Block[Element]],
              insertedElementOnLeft: Block[Element],
              insertedElementOnRight: Block[Element]
          ): ThreeSidedClumps[Block[Element]] = result.appended(
            ThreeSidedClump(
              Vector.empty,
              Vector(insertedElementOnLeft),
              Vector(insertedElementOnRight)
            )
          )

          override def leftDeletion(
              result: ThreeSidedClumps[Block[Element]],
              deletedBaseElement: Block[Element],
              deletedRightElement: Block[Element]
          ): ThreeSidedClumps[Block[Element]] = result.appended(
            ThreeSidedClump(
              Vector(deletedBaseElement),
              Vector.empty,
              Vector(deletedRightElement)
            )
          )

          override def rightDeletion(
              result: ThreeSidedClumps[Block[Element]],
              deletedBaseElement: Block[Element],
              deletedLeftElement: Block[Element]
          ): ThreeSidedClumps[Block[Element]] = result.appended(
            ThreeSidedClump(
              Vector(deletedBaseElement),
              Vector(deletedLeftElement),
              Vector.empty
            )
          )

          override def coincidentDeletion(
              result: ThreeSidedClumps[Block[Element]],
              deletedElement: Block[Element]
          ): ThreeSidedClumps[Block[Element]] =
            result.appended(
              ThreeSidedClump(
                Vector(deletedElement),
                Vector.empty,
                Vector.empty
              )
            )

          override def leftEdit(
              result: ThreeSidedClumps[Block[Element]],
              editedBaseElement: Block[Element],
              editedRightElement: Block[Element],
              editElements: IndexedSeq[Block[Element]]
          ): ThreeSidedClumps[Block[Element]] = result.appended(
            ThreeSidedClump(
              Vector(editedBaseElement),
              editElements,
              Vector(editedRightElement)
            )
          )

          override def rightEdit(
              result: ThreeSidedClumps[Block[Element]],
              editedBaseElement: Block[Element],
              editedLeftElement: Block[Element],
              editElements: IndexedSeq[Block[Element]]
          ): ThreeSidedClumps[Block[Element]] = result.appended(
            ThreeSidedClump(
              Vector(editedBaseElement),
              Vector(editedLeftElement),
              editElements
            )
          )

          override def coincidentEdit(
              result: ThreeSidedClumps[Block[Element]],
              editedElement: Block[Element],
              editElements: IndexedSeq[(Block[Element], Block[Element])]
          ): ThreeSidedClumps[Block[Element]] =
            val (leftEditElements, rightEditElements) = editElements.unzip
            result.appended(
              ThreeSidedClump(
                Vector(editedElement),
                leftEditElements,
                rightEditElements
              )
            )
          end coincidentEdit

          override def conflict(
              result: ThreeSidedClumps[Block[Element]],
              editedElements: IndexedSeq[Block[Element]],
              leftEditElements: IndexedSeq[Block[Element]],
              rightEditElements: IndexedSeq[Block[Element]]
          ): ThreeSidedClumps[Block[Element]] =
            result.appended(
              ThreeSidedClump(
                editedElements,
                leftEditElements,
                rightEditElements
              )
            )
        end new
      end blockLevelMergeAlgebra

      val threeSidedClumps: ThreeSidedClumps[Block[Element]] =
        mergeOf(blockLevelMergeAlgebra)(
          baseBlocks,
          leftBlocks,
          rightBlocks,
          label = "Blocks merged:"
        )

      val sectionClumps: Vector[ThreeSidedClump[Section[Element]]] =
        threeSidedClumps.map { clump =>
          ThreeSidedClump(
            base = clump.base.flatMap(_.sectionsCoveredByGroup).distinct,
            left = clump.left.flatMap(_.sectionsCoveredByGroup).distinct,
            right = clump.right.flatMap(_.sectionsCoveredByGroup).distinct
          )
        }

      val nonOverlappingCoalescedSectionClumps
          : Vector[ThreeSidedClump[Section[Element]]] =
        val coalescedWithMaxes = sectionClumps.foldLeft(
          Vector.empty[(ThreeSidedClump[Section[Element]], Int, Int, Int)]
        ) { (coalescedClumps, successor) =>
          def overlaps(clump: ThreeSidedClump[Section[Element]]): Boolean =
            import cats.syntax.apply.catsSyntaxTuple2Semigroupal

            val baseOverlap = (
              clump.base.lastOption.map(_.onePastEndOffset),
              successor.base.headOption.map(_.startOffset)
            ).mapN(_ > _)

            val leftOverlap = (
              clump.left.lastOption.map(_.onePastEndOffset),
              successor.left.headOption.map(_.startOffset)
            ).mapN(_ > _)

            val rightOverlap = (
              clump.right.lastOption.map(_.onePastEndOffset),
              successor.right.headOption.map(_.startOffset)
            ).mapN(_ > _)

            baseOverlap
              .orElse(leftOverlap)
              .orElse(rightOverlap)
              .getOrElse(false)
          end overlaps

          var earliestOverlappingIndexOpt = -1
          var index                       = coalescedClumps.size - 1
          var keepScanning                = true
          while index >= 0 && keepScanning do
            val (clump, maxBase, maxLeft, maxRight) = coalescedClumps(index)

            val basePruned = maxBase <= successor.base.headOption
              .map(_.startOffset)
              .getOrElse(Int.MaxValue)
            val leftPruned = maxLeft <= successor.left.headOption
              .map(_.startOffset)
              .getOrElse(Int.MaxValue)
            val rightPruned = maxRight <= successor.right.headOption
              .map(_.startOffset)
              .getOrElse(Int.MaxValue)

            if basePruned && leftPruned && rightPruned then keepScanning = false
            else
              if overlaps(clump) then earliestOverlappingIndexOpt = index
              index -= 1
            end if
          end while

          if earliestOverlappingIndexOpt != -1 then
            val (prefix, toCoalesceWithMaxes) =
              coalescedClumps.splitAt(earliestOverlappingIndexOpt)
            val toCoalesce    = toCoalesceWithMaxes.map(_._1)
            val allToCoalesce = toCoalesce :+ successor
            val coalesced     = ThreeSidedClump(
              base = allToCoalesce.flatMap(_.base).distinct,
              left = allToCoalesce.flatMap(_.left).distinct,
              right = allToCoalesce.flatMap(_.right).distinct
            )
            val (prevMaxBase, prevMaxLeft, prevMaxRight) = prefix.lastOption
              .map { case (_, mb, ml, mr) =>
                (mb, ml, mr)
              }
              .getOrElse((0, 0, 0))

            val coalescedMaxBase = Math.max(
              prevMaxBase,
              coalesced.base.lastOption.map(_.onePastEndOffset).getOrElse(0)
            )
            val coalescedMaxLeft = Math.max(
              prevMaxLeft,
              coalesced.left.lastOption.map(_.onePastEndOffset).getOrElse(0)
            )
            val coalescedMaxRight = Math.max(
              prevMaxRight,
              coalesced.right.lastOption.map(_.onePastEndOffset).getOrElse(0)
            )

            prefix :+ (
              coalesced,
              coalescedMaxBase,
              coalescedMaxLeft,
              coalescedMaxRight
            )
          else
            val (prevMaxBase, prevMaxLeft, prevMaxRight) =
              coalescedClumps.lastOption
                .map { case (_, mb, ml, mr) =>
                  (mb, ml, mr)
                }
                .getOrElse((0, 0, 0))

            val successorMaxBase = Math.max(
              prevMaxBase,
              successor.base.lastOption.map(_.onePastEndOffset).getOrElse(0)
            )
            val successorMaxLeft = Math.max(
              prevMaxLeft,
              successor.left.lastOption.map(_.onePastEndOffset).getOrElse(0)
            )
            val successorMaxRight = Math.max(
              prevMaxRight,
              successor.right.lastOption.map(_.onePastEndOffset).getOrElse(0)
            )

            coalescedClumps :+ (
              successor,
              successorMaxBase,
              successorMaxLeft,
              successorMaxRight
            )
          end if
        }
        coalescedWithMaxes.map(_._1)
      end nonOverlappingCoalescedSectionClumps

      type MatchSequence[X] = Vector[Match[X]]

      val matchSequence: MatchSequence[Section[Element]] =
        def matchSequenceOf(
            threeSidedClump: ThreeSidedClump[Section[Element]]
        ): MatchSequence[Section[Element]] =
          val sectionLevelMergeAlgebraExtractingAlignedMatchesOnly =
            new MergeAlgebra[MatchSequence, Section[Element]]:
              override def empty: MatchSequence[Section[Element]] = Vector.empty

              override def preservation(
                  result: MatchSequence[Section[Element]],
                  preservedBaseElement: Section[Element],
                  preservedElementOnLeft: Section[Element],
                  preservedElementOnRight: Section[Element]
              ): MatchSequence[Section[Element]] = result.appended(
                Match.AllSides(
                  preservedBaseElement,
                  preservedElementOnLeft,
                  preservedElementOnRight
                )
              )

              override def leftInsertion(
                  result: MatchSequence[Section[Element]],
                  insertedElement: Section[Element]
              ): MatchSequence[Section[Element]] = result

              override def rightInsertion(
                  result: MatchSequence[Section[Element]],
                  insertedElement: Section[Element]
              ): MatchSequence[Section[Element]] = result

              override def coincidentInsertion(
                  result: MatchSequence[Section[Element]],
                  insertedElementOnLeft: Section[Element],
                  insertedElementOnRight: Section[Element]
              ): MatchSequence[Section[Element]] = result.appended(
                Match.LeftAndRight(
                  insertedElementOnLeft,
                  insertedElementOnRight
                )
              )

              override def leftDeletion(
                  result: MatchSequence[Section[Element]],
                  deletedBaseElement: Section[Element],
                  deletedRightElement: Section[Element]
              ): MatchSequence[Section[Element]] = result.appended(
                Match.BaseAndRight(deletedBaseElement, deletedRightElement)
              )

              override def rightDeletion(
                  result: MatchSequence[Section[Element]],
                  deletedBaseElement: Section[Element],
                  deletedLeftElement: Section[Element]
              ): MatchSequence[Section[Element]] = result.appended(
                Match.BaseAndLeft(deletedBaseElement, deletedLeftElement)
              )

              override def coincidentDeletion(
                  result: MatchSequence[Section[Element]],
                  deletedElement: Section[Element]
              ): MatchSequence[Section[Element]] = result

              override def leftEdit(
                  result: MatchSequence[Section[Element]],
                  editedBaseElement: Section[Element],
                  editedRightElement: Section[Element],
                  editElements: IndexedSeq[Section[Element]]
              ): MatchSequence[Section[Element]] = result.appended(
                Match.BaseAndRight(editedBaseElement, editedRightElement)
              )

              override def rightEdit(
                  result: MatchSequence[Section[Element]],
                  editedBaseElement: Section[Element],
                  editedLeftElement: Section[Element],
                  editElements: IndexedSeq[Section[Element]]
              ): MatchSequence[Section[Element]] = result.appended(
                Match.BaseAndLeft(editedBaseElement, editedLeftElement)
              )

              override def coincidentEdit(
                  result: MatchSequence[Section[Element]],
                  editedElement: Section[Element],
                  editElements: IndexedSeq[(Section[Element], Section[Element])]
              ): MatchSequence[Section[Element]] =
                result.concat(editElements.map(Match.LeftAndRight.apply))

              override def conflict(
                  result: MatchSequence[Section[Element]],
                  editedElements: IndexedSeq[Section[Element]],
                  leftEditElements: IndexedSeq[Section[Element]],
                  rightEditElements: IndexedSeq[Section[Element]]
              ): MatchSequence[Section[Element]] = result

          given ProgressRecording = SilentProgressRecording

          // A section may be involved in more than one block - that's fine in
          // itself and is important to model in the preceding block-level
          // merge, but here we are merging sections and thus need to avoid
          // making fake alignments due to the same section being repeated on
          // one side, say, but matching with distinct sections on the other.
          mergeOf(sectionLevelMergeAlgebraExtractingAlignedMatchesOnly)(
            threeSidedClump.base,
            threeSidedClump.left,
            threeSidedClump.right,
            label = "Sections merged in three-sided clump:"
          )
        end matchSequenceOf

        nonOverlappingCoalescedSectionClumps.flatMap(matchSequenceOf)
      end matchSequence

      // PLAN: put each match into its own disjoint set and use a mapping from
      // section to match to see if a match shares any of its sections with a
      // previously encountered match. If it does, unify the disjoint sets for
      // the two matches. Then go through each of the resulting disjoint sets
      // and select the best ranked match - so an all-sides if one is
      // available, otherwise a pairwise one (there should only be one kind of
      // pairwise match). If there is more than one best ranked match, choose
      // the one that comes first in the match sequence. Explode the chosen
      // matches into contributions.

      val setsOfMatchesThatShareSectionsOnAtLeastOneSide =
        import cats.instances.vector.catsStdInstancesForVector

        val workflow = Foldable[Vector].foldM(
          matchSequence,
          Map.empty[Section[Element], Match[Section[Element]]]
        ) { case (matchesBySection, matchJustEncountered) =>
          val sectionsFromEncounteredMatch = Seq(
            matchJustEncountered.baseContribution,
            matchJustEncountered.leftContribution,
            matchJustEncountered.rightContribution
          ).flatten

          val previouslySeenMatchesSharingAtLeastOneSection =
            sectionsFromEncounteredMatch
              .flatMap(matchesBySection.get)
              .distinct

          val resultStep = State.pure[DisjointSets[
            Match[Section[Element]]
          ], Map[Section[Element], Match[Section[Element]]]](
            sectionsFromEncounteredMatch.foldLeft(matchesBySection)(
              (partialResult, section) =>
                partialResult.updated(section, matchJustEncountered)
            )
          )

          // NOTE: have to unify *all* of the previously seen matches, because
          // sharing a section between matches is not a transitive relationship
          // in general.
          previouslySeenMatchesSharingAtLeastOneSection
            .foldRight(resultStep)(
              (previouslySeenMatchSharingAtLeastOneSection, partialResult) =>
                DisjointSets.union(
                  matchJustEncountered,
                  previouslySeenMatchSharingAtLeastOneSection
                ) >> partialResult
            )
        } >> DisjointSets.toSets

        // NOTE: this is a tiebreaking order that works across from base to left
        // to right. It is required by `DisjointSets`, but also turns up later
        // in `representativeMatchesFrom`, because that order is carried over to
        // each `AvlSet` that is passed in. The matches in that set all share at
        // least one section in common with another, and the unshared sections
        // should be correlated by the section-level merging that produced them,
        // so it is safe to assume that this order aligns with order of
        // appearance of the sections on each side.
        given Order[Match[Section[Element]]] = Order.by(aMatch =>
          (
            aMatch.baseContribution.map(_.startOffset),
            aMatch.leftContribution.map(_.startOffset),
            aMatch.rightContribution.map(_.startOffset)
          )
        )

        workflow
          .runA(DisjointSets(matchSequence*))
          .value
      end setsOfMatchesThatShareSectionsOnAtLeastOneSide

      def representativeMatchesFrom[X](
          matchesSharingAtLeastOneSection: AvlSet[Match[X]]
      ): Seq[Match[X]] =
        require(!matchesSharingAtLeastOneSection.isEmpty)

        val (allSidesMatches, pairwiseMatches) =
          matchesSharingAtLeastOneSection.toIterator.partition(
            _.isAnAllSidesMatch
          )

        if allSidesMatches.hasNext then
          var seenBase  = Set.empty[X]
          var seenLeft  = Set.empty[X]
          var seenRight = Set.empty[X]

          def markSeen(aMatch: Match[X]): Unit =
            aMatch.baseContribution.foreach(seenBase += _)
            aMatch.leftContribution.foreach(seenLeft += _)
            aMatch.rightContribution.foreach(seenRight += _)
          end markSeen

          allSidesMatches.flatMap { aMatch =>
            val base =
              aMatch.baseContribution.filterNot(seenBase.contains)
            val left =
              aMatch.leftContribution.filterNot(seenLeft.contains)
            val right =
              aMatch.rightContribution.filterNot(seenRight.contains)

            val demotedMatch = (base, left, right) match
              case (Some(b), Some(l), Some(r)) => Some(Match.AllSides(b, l, r))
              case (Some(b), Some(l), None)    => Some(Match.BaseAndLeft(b, l))
              case (Some(b), None, Some(r))    => Some(Match.BaseAndRight(b, r))
              case (None, Some(l), Some(r))    => Some(Match.LeftAndRight(l, r))
              case _                           => None

            demotedMatch.foreach(markSeen)

            demotedMatch
          }.toSeq
        else Seq(pairwiseMatches.next())
        end if
      end representativeMatchesFrom

      def assertNoCrossingMatches(
          matches: IndexedSeq[Match[Section[Element]]]
      ): Unit =
        def assertNoCrossingsForSidePair(
            pairs: Array[OffsetPair],
            count: Int
        ): Unit =
          if count > 1 then
            OffsetPair.sort(pairs, count)
            var maxSecondBeforeCurrentFirst = Int.MinValue
            var idx                         = 0
            while idx < count do
              val first            = pairs(idx).first
              var maxSecondInGroup = Int.MinValue
              while idx < count && pairs(idx).first == first do
                val second = pairs(idx).second
                assert(
                  second > maxSecondBeforeCurrentFirst,
                  "Post-condition failed: matches cross!\n\n"
                )
                if second > maxSecondInGroup then maxSecondInGroup = second
                idx += 1
              end while
              if maxSecondInGroup > maxSecondBeforeCurrentFirst then
                maxSecondBeforeCurrentFirst = maxSecondInGroup
              end if
            end while
          end if
        end assertNoCrossingsForSidePair

        val n         = matches.size
        val baseLeft  = OffsetPair.newArray(n)
        var blCount   = 0
        val baseRight = OffsetPair.newArray(n)
        var brCount   = 0
        val leftRight = OffsetPair.newArray(n)
        var lrCount   = 0
        var i         = 0
        while i < n do
          matches(i) match
            case Match.AllSides(b, l, r) =>
              baseLeft(blCount) = OffsetPair(b.startOffset, l.startOffset)
              blCount += 1
              baseRight(brCount) = OffsetPair(b.startOffset, r.startOffset)
              brCount += 1
              leftRight(lrCount) = OffsetPair(l.startOffset, r.startOffset)
              lrCount += 1
            case Match.BaseAndLeft(b, l) =>
              baseLeft(blCount) = OffsetPair(b.startOffset, l.startOffset)
              blCount += 1
            case Match.BaseAndRight(b, r) =>
              baseRight(brCount) = OffsetPair(b.startOffset, r.startOffset)
              brCount += 1
            case Match.LeftAndRight(l, r) =>
              leftRight(lrCount) = OffsetPair(l.startOffset, r.startOffset)
              lrCount += 1
          end match
          i += 1
        end while

        assertNoCrossingsForSidePair(baseLeft, blCount)
        assertNoCrossingsForSidePair(baseRight, brCount)
        assertNoCrossingsForSidePair(leftRight, lrCount)
      end assertNoCrossingMatches

      extension (m: Match[Section[Element]])
        private def size: Int = m match
          case Match.AllSides(baseSection, _, _)  => baseSection.size
          case Match.BaseAndLeft(baseSection, _)  => baseSection.size
          case Match.BaseAndRight(baseSection, _) => baseSection.size
          case Match.LeftAndRight(leftSection, _) => leftSection.size
      end extension

      val bestMatches =
        val initialMatches =
          setsOfMatchesThatShareSectionsOnAtLeastOneSide.toList
            .flatMap((_, matchesSharingASectionOnAtLeastOneSide) =>
              representativeMatchesFrom(matchesSharingASectionOnAtLeastOneSide)
            )

        val canonicallyOrderedMatches = initialMatches.sortBy(m =>
          (
            m.baseContribution.map(_.startOffset),
            m.leftContribution.map(_.startOffset),
            m.rightContribution.map(_.startOffset)
          )
        )

        val baseMatches = canonicallyOrderedMatches
          .filter(_.baseContribution.isDefined)
          .sortBy(_.baseContribution.get.startOffset)
          .toVector

        val leftMatches = canonicallyOrderedMatches
          .filter(_.leftContribution.isDefined)
          .sortBy(_.leftContribution.get.startOffset)
          .toVector

        val rightMatches = canonicallyOrderedMatches
          .filter(_.rightContribution.isDefined)
          .sortBy(_.rightContribution.get.startOffset)
          .toVector

        given Sized[Match[Section[Element]]] = _.size

        given Order[Match[Section[Element]]] = Order.by(aMatch =>
          (
            aMatch.baseContribution.map(_.startOffset),
            aMatch.leftContribution.map(_.startOffset),
            aMatch.rightContribution.map(_.startOffset)
          )
        )

        val lcs = LongestCommonSubsequence.of(
          baseMatches,
          leftMatches,
          rightMatches
        )

        val rawMatchesFromBase = lcs.base.collect {
          case Contribution.Common(aMatch)                  => aMatch
          case Contribution.CommonToBaseAndLeftOnly(aMatch) =>
            Match.BaseAndLeft(
              aMatch.baseContribution.get,
              aMatch.leftContribution.get
            )
          case Contribution.CommonToBaseAndRightOnly(aMatch) =>
            Match.BaseAndRight(
              aMatch.baseContribution.get,
              aMatch.rightContribution.get
            )
        }

        val rawMatchesFromLeft = lcs.left.collect {
          case Contribution.CommonToLeftAndRightOnly(aMatch) =>
            Match.LeftAndRight(
              aMatch.leftContribution.get,
              aMatch.rightContribution.get
            )
        }

        val rawMatches = rawMatchesFromBase ++ rawMatchesFromLeft

        assertNoCrossingMatches(rawMatches)

        rawMatches
      end bestMatches
      type Contributions = Map[Section[Element], Contribution[Section[Element]]]

      def recordContributionsFromMatch(
          partialResult: Contributions,
          aMatch: Match[Section[Element]]
      ): Contributions =
        aMatch match
          case Match.AllSides(baseSection, leftSection, rightSection) =>
            partialResult
              .updated(baseSection, Contribution.Common(baseSection))
              .updated(leftSection, Contribution.Common(leftSection))
              .updated(rightSection, Contribution.Common(rightSection))
          case Match.BaseAndLeft(baseSection, leftSection) =>
            partialResult
              .updated(
                baseSection,
                Contribution.CommonToBaseAndLeftOnly(baseSection)
              )
              .updated(
                leftSection,
                Contribution.CommonToBaseAndLeftOnly(leftSection)
              )
          case Match.BaseAndRight(baseSection, rightSection) =>
            partialResult
              .updated(
                baseSection,
                Contribution.CommonToBaseAndRightOnly(baseSection)
              )
              .updated(
                rightSection,
                Contribution.CommonToBaseAndRightOnly(rightSection)
              )
          case Match.LeftAndRight(leftSection, rightSection) =>
            partialResult
              .updated(
                leftSection,
                Contribution.CommonToLeftAndRightOnly(leftSection)
              )
              .updated(
                rightSection,
                Contribution.CommonToLeftAndRightOnly(rightSection)
              )

      val bestContributions: Contributions =
        bestMatches.foldLeft(Map.empty)(recordContributionsFromMatch)

      val bestContributionsWithFallback =
        bestContributions.withDefault(Contribution.Difference.apply)

      def assignContributions(
          sections: IndexedSeq[Section[Element]]
      ): IndexedSeq[Contribution[Section[Element]]] =
        sections.map(bestContributionsWithFallback)

      extension (filesByPath: Map[Path, File[Element]])
        private def sectionsAt(path: Path): IndexedSeq[Section[Element]] =
          filesByPath.get(path).fold(ifEmpty = IndexedSeq.empty)(_.sections)
      end extension

      LongestCommonSubsequence(
        base = assignContributions(sectionedCode.base.sectionsAt(path)),
        left = assignContributions(sectionedCode.left.sectionsAt(path)),
        right = assignContributions(sectionedCode.right.sectionsAt(path))
      )
    end longestCommonSubsequenceOf

    def merge(using
        progressRecording: ProgressRecording,
        boundaryWhitespace: BoundaryWhitespace[Element]
    ): (
        Map[Path, MergeResult[Element]],
        MoveDestinationsReport[Section[Element]]
    ) =
      import sectionedCode.matchesFor

      given sectionSized[X]: Sized[Section[X]] = _.size

      given Order[Section[Element]] with
        /** We want to use matching of content, as the sections are expected to
          * come from *different* sides. <p>If neither section is involved in a
          * match, fall back to comparing the contents; this is vital for
          * comparing sections that would have been part of a larger match if
          * not for that match not achieving the threshold size.
          */
        override def compare(
            lhs: Section[Element],
            rhs: Section[Element]
        ): Int =
          val bothBelongToTheSameMatches =
            matchesFor(lhs).intersect(matchesFor(rhs)).nonEmpty

          if bothBelongToTheSameMatches then 0
          else Order[Seq[Element]].compare(lhs.content, rhs.content)
          end if
        end compare
      end given

      extension [Item: Sized](multiSided: MultiSided[Item])
        private def size: Int =
          val sized = summon[Sized[Item]]
          multiSided match
            case MultiSided.Unique(unique)          => sized.sizeOf(unique)
            case MultiSided.Coincident(left, right) =>
              sized.sizeOf(left)
            case MultiSided.Preserved(base, left, right) =>
              sized.sizeOf(base)
          end match
      end extension

      val paths =
        sectionedCode.base.keySet ++ sectionedCode.left.keySet ++ sectionedCode.right.keySet

      def resolution(
          multiSided: MultiSided[Section[Element]]
      ): IndexedSeq[Element] =
        multiSided match
          case MultiSided.Unique(element) => element.content
          case MultiSided.Coincident(leftElement, rightElement) =>
            // Break the symmetry - choose the left.
            leftElement.content
          case MultiSided.Preserved(
                baseElement,
                leftElement,
                rightElement
              ) =>
            // Look at the content and use *exact* comparison.
            val lhsIsCompletelyUnchanged =
              baseElement.content == leftElement.content
            val rhsIsCompletelyUnchanged =
              baseElement.content == rightElement.content

            (lhsIsCompletelyUnchanged, rhsIsCompletelyUnchanged) match
              case (false, true) => leftElement.content
              case (true, false) => rightElement.content
              case _             =>
                // Break the symmetry - choose the left.
                leftElement.content
            end match

      type SecondPassInput =
        Either[MergeResult[Section[Element]], Recording[Section[Element]]]

      case class AggregatedInitialMergeResult(
          secondPassInputsByPath: Map[Path, SecondPassInput],
          speculativeMigrationsBySource: Map[Section[
            Element
          ], SpeculativeContentMigration[
            Section[Element]
          ]],
          speculativeMoveDestinations: Set[
            SpeculativeMoveDestination[Section[Element]]
          ],
          basePreservations: Set[Section[Element]],
          leftPreservations: Set[Section[Element]],
          rightPreservations: Set[Section[Element]]
      ):
        def recordContentOfFileAddedOnLeft(
            path: Path,
            leftSections: IndexedSeq[Section[Element]]
        ): AggregatedInitialMergeResult =
          this
            .focus(_.secondPassInputsByPath)
            .modify(
              _ + (path -> Left(
                MergeResult.of(leftSections*)
              ))
            )
            .focus(_.speculativeMoveDestinations)
            .modify(
              leftSections.foldLeft(_)(
                _ + SpeculativeMoveDestination.Left(_)
              )
            )

        def recordContentOfFileAddedOnRight(
            path: Path,
            rightSections: IndexedSeq[Section[Element]]
        ): AggregatedInitialMergeResult =
          this
            .focus(_.secondPassInputsByPath)
            .modify(
              _ + (path -> Left(
                MergeResult.of(rightSections*)
              ))
            )
            .focus(_.speculativeMoveDestinations)
            .modify(
              rightSections.foldLeft(_)(
                _ + SpeculativeMoveDestination.Right(_)
              )
            )

        def recordContentOfFileDeletedOnLeftAndRight(
            baseSections: IndexedSeq[Section[Element]]
        ): AggregatedInitialMergeResult =
          this
            .focus(_.speculativeMigrationsBySource)
            .modify(
              _ ++ baseSections.map(
                _ -> SpeculativeContentMigration.FileDeletion()
              )
            )

        def aggregate(
            path: Path,
            firstPassMergeResult: FirstPassMergeResult[Section[Element]]
        ): AggregatedInitialMergeResult =
          this
            .focus(_.secondPassInputsByPath)
            .modify(
              _ + (path -> Right(
                firstPassMergeResult.recording
              ))
            )
            .focus(_.speculativeMigrationsBySource)
            .modify(_ concat firstPassMergeResult.speculativeMigrationsBySource)
            .focus(_.speculativeMoveDestinations)
            .modify(_ union firstPassMergeResult.speculativeMoveDestinations)
            .focus(_.basePreservations)
            .modify(_ union firstPassMergeResult.basePreservations)
            .focus(_.leftPreservations)
            .modify(_ union firstPassMergeResult.leftPreservations)
            .focus(_.rightPreservations)
            .modify(_ union firstPassMergeResult.rightPreservations)
      end AggregatedInitialMergeResult

      object AggregatedInitialMergeResult:
        def empty: AggregatedInitialMergeResult = AggregatedInitialMergeResult(
          secondPassInputsByPath = Map.empty,
          speculativeMigrationsBySource = Map.empty,
          speculativeMoveDestinations = Set.empty,
          basePreservations = Set.empty,
          leftPreservations = Set.empty,
          rightPreservations = Set.empty
        )
      end AggregatedInitialMergeResult

      enum PerPathFirstPassResult:
        case AddedOnLeft(
            path: Path,
            leftSections: IndexedSeq[Section[Element]]
        )
        case AddedOnRight(
            path: Path,
            rightSections: IndexedSeq[Section[Element]]
        )
        case DeletedOnLeftAndRight(
            baseSections: IndexedSeq[Section[Element]]
        )
        case Merged(
            path: Path,
            firstPassMergeResult: FirstPassMergeResult[Section[Element]]
        )
      end PerPathFirstPassResult

      val orderedPaths = paths.toVector

      val perPathResults: IndexedSeq[PerPathFirstPassResult] =
        if orderedPaths.isEmpty then Vector.empty
        else
          Using(
            progressRecording.newSession(
              label = "Files merged:",
              maximumProgress = orderedPaths.size
            )(initialProgress = 0)
          ) { progressRecordingSession =>
            var filesCompleted = 0

            def mergePath(path: Path): PerPathFirstPassResult =
              // Per-path merges run concurrently across files, so suppress
              // nested progress sessions inside workers and report aggregate
              // file completion on the single top-level session above.
              given ProgressRecording = SilentProgressRecording

              val base  = sectionedCode.base.get(path).map(_.sections)
              val left  = sectionedCode.left.get(path).map(_.sections)
              val right = sectionedCode.right.get(path).map(_.sections)

              val result =
                (base, left, right) match
                  case (None, Some(leftSections), None) =>
                    PerPathFirstPassResult.AddedOnLeft(path, leftSections)
                  case (None, None, Some(rightSections)) =>
                    PerPathFirstPassResult.AddedOnRight(path, rightSections)
                  case (Some(baseSections), None, None) =>
                    // The file has disappeared on both sides. That may
                    // indicate a coincident deletion of the entire file, or
                    // may be a coincident renaming of the file on both sides,
                    // or a divergent rename to different paths on either side,
                    // or a conflict between a deletion of the entire file on
                    // one side and its renaming on the other. Unlike the
                    // situation where a file disappears on just *one* side,
                    // there is no need to actually perform a merge, so there
                    // is no merge result made under `path`.
                    PerPathFirstPassResult.DeletedOnLeftAndRight(baseSections)
                  case (
                        Some(IndexedSeq(wholeBaseFileSection)),
                        None,
                        Some(IndexedSeq(wholeRightFileSection))
                      )
                      if (sectionedCode.matchesFor(
                        wholeBaseFileSection
                      ) `intersect` sectionedCode.matchesFor(
                        wholeRightFileSection
                      )).nonEmpty =>
                    // The file has disappeared on the left side. That may
                    // indicate a simple deletion of the file, or may be a
                    // renaming on the left.

                    // Merge with fake empty content on the left...

                    val firstPassMergeResult
                        : FirstPassMergeResult[Section[Element]] =
                      longestCommonSubsequenceOf(path).mergeUsing(
                        mergeAlgebra = FirstPassMergeResult.mergeAlgebra(
                          fileDeletionContext = FileDeletionContext.None
                        ),
                        label = s"Sections merged:"
                      )

                    PerPathFirstPassResult.Merged(path, firstPassMergeResult)
                  case (Some(_), None, Some(_)) =>
                    // The file has disappeared on the left side. That may
                    // indicate a simple deletion of the file, or may be a
                    // renaming on the left.

                    // Merge with fake empty content on the left...

                    val firstPassMergeResult
                        : FirstPassMergeResult[Section[Element]] =
                      longestCommonSubsequenceOf(path).mergeUsing(
                        mergeAlgebra = FirstPassMergeResult.mergeAlgebra(
                          fileDeletionContext = FileDeletionContext.Left
                        ),
                        label = s"Sections merged:"
                      )

                    PerPathFirstPassResult.Merged(path, firstPassMergeResult)
                  case (
                        Some(IndexedSeq(wholeBaseFileSection)),
                        Some(IndexedSeq(wholeLeftFileSection)),
                        None
                      )
                      if (sectionedCode.matchesFor(
                        wholeBaseFileSection
                      ) `intersect` sectionedCode.matchesFor(
                        wholeLeftFileSection
                      )).nonEmpty =>
                    // The file has disappeared on the right side. That may
                    // indicate a simple deletion of the file, or may be a
                    // renaming on the right.

                    // Merge with fake empty content on the right...

                    val firstPassMergeResult
                        : FirstPassMergeResult[Section[Element]] =
                      longestCommonSubsequenceOf(path).mergeUsing(
                        mergeAlgebra = FirstPassMergeResult.mergeAlgebra(
                          fileDeletionContext = FileDeletionContext.None
                        ),
                        label = s"Sections merged:"
                      )

                    PerPathFirstPassResult.Merged(path, firstPassMergeResult)
                  case (Some(_), Some(_), None) =>
                    // The file has disappeared on the right side. That may
                    // indicate a simple deletion of the file, or may be a
                    // renaming on the right.

                    // Merge with fake empty content on the right...

                    val firstPassMergeResult
                        : FirstPassMergeResult[Section[Element]] =
                      longestCommonSubsequenceOf(path).mergeUsing(
                        mergeAlgebra = FirstPassMergeResult.mergeAlgebra(
                          fileDeletionContext = FileDeletionContext.Right
                        ),
                        label = s"Sections merged:"
                      )

                    PerPathFirstPassResult.Merged(path, firstPassMergeResult)
                  case (
                        _,
                        Some(_),
                        Some(_)
                      ) =>
                    // Mix of possibilities - the file may have been added on
                    // both sides, or modified on either or both sides. There
                    // is also an extraneous case where the file is on all
                    // three sides but hasn't changed.

                    // Whichever is the case, merge...

                    val firstPassMergeResult
                        : FirstPassMergeResult[Section[Element]] =
                      longestCommonSubsequenceOf(path).mergeUsing(
                        mergeAlgebra = FirstPassMergeResult.mergeAlgebra(
                          fileDeletionContext = FileDeletionContext.None
                        ),
                        label = s"Sections merged:"
                      )

                    PerPathFirstPassResult.Merged(path, firstPassMergeResult)

                  case (None, None, None) =>
                    throw new AssertionError(
                      s"Logic error: path $path does not exist on the base, left or right side."
                    )
                end match
              end result

              progressRecordingSession.synchronized {
                filesCompleted += 1
                progressRecordingSession.upTo(filesCompleted)
              }

              result
            end mergePath

            if orderedPaths.size > 1 then orderedPaths.par.map(mergePath).seq
            else orderedPaths.map(mergePath)
            end if
          }.get

      val AggregatedInitialMergeResult(
        secondPassInputsByPath,
        speculativeMigrationsBySource,
        speculativeMoveDestinations,
        basePreservations,
        leftPreservations,
        rightPreservations
      ) =
        perPathResults.foldLeft(AggregatedInitialMergeResult.empty) {
          case (
                partialMergeResult,
                PerPathFirstPassResult.AddedOnLeft(path, leftSections)
              ) =>
            partialMergeResult.recordContentOfFileAddedOnLeft(
              path,
              leftSections
            )
          case (
                partialMergeResult,
                PerPathFirstPassResult.AddedOnRight(path, rightSections)
              ) =>
            partialMergeResult.recordContentOfFileAddedOnRight(
              path,
              rightSections
            )
          case (
                partialMergeResult,
                PerPathFirstPassResult.DeletedOnLeftAndRight(baseSections)
              ) =>
            partialMergeResult.recordContentOfFileDeletedOnLeftAndRight(
              baseSections
            )
          case (
                partialMergeResult,
                PerPathFirstPassResult.Merged(path, firstPassMergeResult)
              ) =>
            partialMergeResult.aggregate(path, firstPassMergeResult)
        }

      val (
        coincidentInsertionsOrEditsOnLeft,
        coincidentInsertionsOrEditsOnRight
      ) = speculativeMoveDestinations.collect {
        case SpeculativeMoveDestination.Coincident(leftSection, rightSection) =>
          leftSection -> rightSection
      }.unzip

      logger.debug(
        s"Base preservations: ${pprintCustomised(basePreservations)}."
      )
      logger.debug(
        s"Left preservations: ${pprintCustomised(leftPreservations)}."
      )
      logger.debug(
        s"Right preservations: ${pprintCustomised(rightPreservations)}."
      )
      logger.debug(
        s"Coincident insertions or edits on left: ${pprintCustomised(coincidentInsertionsOrEditsOnLeft)}."
      )
      logger.debug(
        s"Coincident insertions or edits on right: ${pprintCustomised(coincidentInsertionsOrEditsOnRight)}."
      )

      val moveEvaluation @ MoveEvaluation(
        moveDestinationsReport,
        migratedEditSuppressions,
        substitutionsByDestination,
        anchoredMoves
      ) =
        MoveDestinationsReport.evaluateSpeculativeSourcesAndDestinations(
          speculativeMigrationsBySource,
          speculativeMoveDestinations
        )(matchesFor)

      logger.debug(s"Move evaluation: ${pprintCustomised(moveEvaluation)}.")

      val sourceAnchors       = anchoredMoves.map(_.sourceAnchor)
      val oppositeSideAnchors =
        anchoredMoves.flatMap(_.oppositeSideAnchor.boundaryElements)
      val moveDestinationAnchors = anchoredMoves.map(_.moveDestinationAnchor)

      given sectionOrdering: Ordering[Section[Element]] =
        summon[Order[Section[Element]]].toOrdering

      val specialCaseEquivalenceBasedOnOrdering
          : Eq[MultiSided[Section[Element]]] =
        Order.fromOrdering[MultiSided[Section[Element]]]

      def uniqueSortedItemsFrom[Item](
          items: collection.Set[Item]
      )(using itemOrdering: Ordering[Item]): List[Item] =
        require(items.nonEmpty)

        val itemsSortedByContent =
          items.toSeq.sorted(using itemOrdering)

        val result =
          itemsSortedByContent.tail.foldLeft(
            List(itemsSortedByContent.head)
          ) {
            case (partialResult @ head :: _, change) =>
              if 0 == itemOrdering.compare(head, change) then partialResult
              else change :: partialResult
            case (Nil, _) => Nil
          }

        assume(result.nonEmpty)

        result
      end uniqueSortedItemsFrom

      /** Describes the position of an anchor relative to its adjacent splice
        * content:
        *   - [[Predecessor]]: the anchor comes first, followed by the splice
        *     content (`[anchor][splice]`).
        *   - [[Successor]]: the anchor comes second, preceded by the splice
        *     content (`[splice][anchor]`).
        */
      enum AnchoringSense:
        case Predecessor
        case Successor
      end AnchoringSense

      def precedingAnchoredContentUsingSelection(
          file: File[Element],
          anchor: Section[Element]
      )(
          selection: IndexedSeqView[Section[Element]] => IndexedSeq[
            Section[Element]
          ]
      ) =
        val Searching.Found(indexOfSection) =
          file.searchByStartOffset(anchor.startOffset): @unchecked

        selection(
          file.sections.view.take(indexOfSection).reverse
        ).reverse
      end precedingAnchoredContentUsingSelection

      def succeedingAnchoredContentUsingSelection(
          file: File[Element],
          anchor: Section[Element]
      )(
          selection: IndexedSeqView[Section[Element]] => IndexedSeq[
            Section[Element]
          ]
      ) =
        val Searching.Found(indexOfSection) =
          file.searchByStartOffset(anchor.startOffset): @unchecked

        selection(file.sections.view.drop(1 + indexOfSection))
      end succeedingAnchoredContentUsingSelection

      def anchoredContentFromSource(
          sourceAnchor: Section[Element],
          anchoringSense: AnchoringSense
      ): IndexedSeq[Section[Element]] =
        val file =
          sectionedCode.base(sectionedCode.basePathFor(sourceAnchor))

        def selection(
            candidates: IndexedSeqView[Section[Element]]
        ): IndexedSeq[Section[Element]] =
          candidates.takeWhile { candidate =>
            val isNotStationaryPreservation =
              !basePreservations.contains(candidate)
            val isNotAnchor =
              !sourceAnchors.contains(candidate)

            isNotStationaryPreservation && isNotAnchor
          }.toIndexedSeq

        anchoringSense match
          case AnchoringSense.Predecessor =>
            succeedingAnchoredContentUsingSelection(file, sourceAnchor)(
              selection
            )
          case AnchoringSense.Successor =>
            precedingAnchoredContentUsingSelection(file, sourceAnchor)(
              selection
            )
        end match
      end anchoredContentFromSource

      def anchoredContentFromOppositeSide(
          moveDestinationSide: MoveDestinationSide,
          oppositeSideAnchor: OppositeSideAnchor[Section[Element]],
          anchoringSense: AnchoringSense
      ): Option[IndexedSeq[Section[Element]]] =
        val (file, preservations, coincidentInsertionsOrEdits) =
          moveDestinationSide match
            case MoveDestinationSide.Left =>
              (
                sectionedCode.right(
                  sectionedCode.rightPathFor(
                    oppositeSideAnchor.boundaryElements.head
                  )
                ),
                rightPreservations,
                coincidentInsertionsOrEditsOnRight
              )
            case MoveDestinationSide.Right =>
              (
                sectionedCode.left(
                  sectionedCode.leftPathFor(
                    oppositeSideAnchor.boundaryElements.head
                  )
                ),
                leftPreservations,
                coincidentInsertionsOrEditsOnLeft
              )

        def selection(
            candidates: IndexedSeqView[Section[Element]]
        ): IndexedSeq[Section[Element]] = candidates.takeWhile { candidate =>
          val isNotStationaryPreservation =
            !preservations.contains(candidate)
          val isNotAnchor =
            !oppositeSideAnchors.contains(candidate)
          val isNotCoincidentInsertionOrEdit =
            !coincidentInsertionsOrEdits.contains(candidate)

          isNotStationaryPreservation &&
          isNotAnchor &&
          isNotCoincidentInsertionOrEdit
        }.toIndexedSeq

        oppositeSideAnchor match
          case OppositeSideAnchor.Plain(element) =>
            Some(
              anchoringSense match
                case AnchoringSense.Predecessor =>
                  succeedingAnchoredContentUsingSelection(
                    file,
                    element
                  )(selection)
                case AnchoringSense.Successor =>
                  precedingAnchoredContentUsingSelection(
                    file,
                    element
                  )(selection)
            )
          case OppositeSideAnchor.OnlyOneInMigratedEdit(element) =>
            Some(
              anchoringSense match
                case AnchoringSense.Predecessor =>
                  succeedingAnchoredContentUsingSelection(
                    file,
                    element
                  )(selection)
                case AnchoringSense.Successor =>
                  precedingAnchoredContentUsingSelection(
                    file,
                    element
                  )(selection)
            )
          case OppositeSideAnchor.AtLeastTwoInMigratedEdit(
                firstElement,
                lastElement
              ) =>
            Some(
              anchoringSense match
                case AnchoringSense.Predecessor =>
                  succeedingAnchoredContentUsingSelection(
                    file,
                    lastElement
                  )(selection)
                case AnchoringSense.Successor =>
                  precedingAnchoredContentUsingSelection(
                    file,
                    firstElement
                  )(selection)
            )
        end match
      end anchoredContentFromOppositeSide

      def anchoredContentFromModeDestinationSide(
          moveDestinationSide: MoveDestinationSide,
          moveDestinationAnchor: Section[Element],
          anchoringSense: AnchoringSense
      ): IndexedSeq[Section[Element]] =
        val (file, preservations, coincidentInsertionsOrEdits) =
          moveDestinationSide match
            case MoveDestinationSide.Left =>
              (
                sectionedCode.left(
                  sectionedCode.leftPathFor(moveDestinationAnchor)
                ),
                leftPreservations,
                coincidentInsertionsOrEditsOnLeft
              )
            case MoveDestinationSide.Right =>
              (
                sectionedCode.right(
                  sectionedCode.rightPathFor(moveDestinationAnchor)
                ),
                rightPreservations,
                coincidentInsertionsOrEditsOnRight
              )

        def selection(
            candidates: IndexedSeqView[Section[Element]]
        ): IndexedSeq[Section[Element]] = candidates.takeWhile { candidate =>
          val isNotStationaryPreservation =
            !preservations.contains(candidate)
          val isNotAnchor =
            !moveDestinationAnchors.contains(candidate)
          val isNotCoincidentInsertionOrEdit =
            !coincidentInsertionsOrEdits.contains(candidate)

          isNotStationaryPreservation &&
          isNotAnchor &&
          isNotCoincidentInsertionOrEdit
        }.toIndexedSeq

        anchoringSense match
          case AnchoringSense.Predecessor =>
            succeedingAnchoredContentUsingSelection(
              file,
              moveDestinationAnchor
            )(selection)
          case AnchoringSense.Successor =>
            precedingAnchoredContentUsingSelection(file, moveDestinationAnchor)(
              selection
            )
        end match
      end anchoredContentFromModeDestinationSide

      val conflictResolvingMergeAlgebra =
        new ConflictResolvingMergeAlgebra(migratedEditSuppressions)

      def spliceMerge(
          moveDestinationSide: MoveDestinationSide,
          anchoredContentFromSource: IndexedSeq[Section[Element]],
          anchoredContentFromOppositeSide: IndexedSeq[Section[Element]],
          anchoredContentFromMoveDestinationSide: IndexedSeq[Section[Element]]
      ): MultiSidedMergeResult[Section[Element]] =
        moveDestinationSide match
          case MoveDestinationSide.Left =>
            logger.debug(
              s"""Requesting merge of anchored content,\nsource:\n${pprintCustomised(
                  anchoredContentFromSource
                )}, 
                 |left is the anchored move destination side:\n${pprintCustomised(
                  anchoredContentFromMoveDestinationSide
                )}, 
                 |right side:\n${pprintCustomised(
                  anchoredContentFromOppositeSide
                )}""".stripMargin
            )
          case MoveDestinationSide.Right =>
            logger.debug(
              s"""Requesting merge of anchored content,\nsource:\n${pprintCustomised(
                  anchoredContentFromSource
                )}, 
                 |left side:\n${pprintCustomised(
                  anchoredContentFromOppositeSide
                )}, 
                 |right is the anchored move destination side:\n${pprintCustomised(
                  anchoredContentFromMoveDestinationSide
                )}""".stripMargin
            )

        end match

        given ProgressRecording = SilentProgressRecording

        moveDestinationSide match
          case MoveDestinationSide.Left =>
            mergeOf(mergeAlgebra = conflictResolvingMergeAlgebra)(
              base = anchoredContentFromSource,
              left = anchoredContentFromMoveDestinationSide,
              right = anchoredContentFromOppositeSide,
              label = "Splice merge to left destination:"
            )
          case MoveDestinationSide.Right =>
            mergeOf(mergeAlgebra = conflictResolvingMergeAlgebra)(
              base = anchoredContentFromSource,
              left = anchoredContentFromOppositeSide,
              right = anchoredContentFromMoveDestinationSide,
              label = "Splice merge to right destination:"
            )
        end match
      end spliceMerge

      def matchFrom(
          anchoredMove: AnchoredMove[Section[Element]]
      ): Match[Section[Element]] =
        anchoredMove.oppositeSideAnchor match
          case OppositeSideAnchor.Plain(oppositeElement) =>
            anchoredMove.moveDestinationSide match
              case MoveDestinationSide.Left =>
                Match.AllSides(
                  baseElement = anchoredMove.sourceAnchor,
                  leftElement = anchoredMove.moveDestinationAnchor,
                  rightElement = oppositeElement
                )
              case MoveDestinationSide.Right =>
                Match.AllSides(
                  baseElement = anchoredMove.sourceAnchor,
                  leftElement = oppositeElement,
                  rightElement = anchoredMove.moveDestinationAnchor
                )
          case _ =>
            anchoredMove.moveDestinationSide match
              case MoveDestinationSide.Left =>
                Match.BaseAndLeft(
                  baseElement = anchoredMove.sourceAnchor,
                  leftElement = anchoredMove.moveDestinationAnchor
                )
              case MoveDestinationSide.Right =>
                Match.BaseAndRight(
                  baseElement = anchoredMove.sourceAnchor,
                  rightElement = anchoredMove.moveDestinationAnchor
                )
      end matchFrom

      val anchoredMovesByParallelMatchesGroupId: Map[
        ParallelMatchesGroupId,
        IndexedSeq[AnchoredMove[Section[Element]]]
      ] = anchoredMoves
        .groupBy { anchoredMove =>
          val directMatch = matchFrom(anchoredMove)
          sectionedCode.parallelMatchesGroupIdsByMatch
            .get(directMatch)
            .orElse {
              val candidateMatches =
                sectionedCode.matchesFor(anchoredMove.sourceAnchor)
              candidateMatches.collectFirst {
                case aMatch
                    if sectionedCode.parallelMatchesGroupIdsByMatch
                      .contains(aMatch) && (
                      anchoredMove.moveDestinationSide match
                        case MoveDestinationSide.Left =>
                          aMatch.leftContribution.contains(
                            anchoredMove.moveDestinationAnchor
                          )
                        case MoveDestinationSide.Right =>
                          aMatch.rightContribution.contains(
                            anchoredMove.moveDestinationAnchor
                          )
                    ) =>
                  sectionedCode.parallelMatchesGroupIdsByMatch(aMatch)
              }
            }
            .getOrElse {
              sectionedCode.parallelMatchesGroupIdsByMatch(directMatch)
            }
        }
        .map { (groupId, moves) =>
          groupId -> moves.toIndexedSeq.sortBy(_.sourceAnchor.startOffset)
        }

      def intermediateSectionsBetween(
          file: File[Element],
          precedingBoundary: Section[Element],
          succeedingBoundary: Section[Element]
      ): IndexedSeq[Section[Element]] =
        val Searching.Found(precedingIndex) =
          file.searchByStartOffset(precedingBoundary.startOffset): @unchecked
        val Searching.Found(succeedingIndex) =
          file.searchByStartOffset(succeedingBoundary.startOffset): @unchecked

        file.sections.slice(1 + precedingIndex, succeedingIndex)
      end intermediateSectionsBetween

      val (
        splicesByAnchoredMoveDestination: MultiDict[
          (Section[Element], AnchoringSense),
          MultiSidedMergeResult[Section[Element]]
        ],
        spliceMigrationSuppressions: Set[Section[Element]]
      ) =
        anchoredMovesByParallelMatchesGroupId.values.foldLeft(
          MultiDict.empty[(Section[Element], AnchoringSense), MergeResult[
            MultiSided[Section[Element]]
          ]] -> Set.empty[Section[Element]]
        ) { case ((initialKeyedSplices, initialSuppressions), groupMoves) =>
          require(groupMoves.nonEmpty)

          val firstMove = groupMoves.head
          val lastMove  = groupMoves.last

          // 1. Boundary splice preceding the first move in the group
          val precedingSourceForFirst =
            anchoredContentFromSource(
              firstMove.sourceAnchor,
              AnchoringSense.Successor
            )
          val precedingOppositeForFirst =
            anchoredContentFromOppositeSide(
              firstMove.moveDestinationSide,
              firstMove.oppositeSideAnchor,
              AnchoringSense.Successor
            )
          val precedingDestinationForFirst =
            anchoredContentFromModeDestinationSide(
              firstMove.moveDestinationSide,
              firstMove.moveDestinationAnchor,
              AnchoringSense.Successor
            )

          val precedingSpliceForFirst =
            precedingOppositeForFirst.fold(
              ifEmpty = MergeResult.empty[MultiSided[Section[Element]]]
            )(
              spliceMerge(
                firstMove.moveDestinationSide,
                precedingSourceForFirst,
                _,
                precedingDestinationForFirst
              )
            )

          val firstPrecedingSuppressions =
            precedingOppositeForFirst
              .map(_ ++ precedingDestinationForFirst)
              .getOrElse(IndexedSeq.empty)
              .toSet

          val splicesWithFirst =
            if precedingSpliceForFirst.isEmpty then initialKeyedSplices
            else
              initialKeyedSplices.add(
                firstMove.moveDestinationAnchor -> AnchoringSense.Successor,
                precedingSpliceForFirst
              )

          val suppressionsWithFirst =
            initialSuppressions union firstPrecedingSuppressions

          // 2. Intermediate splices between adjacent moves in the group
          val (splicesWithIntermediates, suppressionsWithIntermediates) =
            groupMoves
              .zip(groupMoves.tail)
              .foldLeft(
                splicesWithFirst -> suppressionsWithFirst
              ) {
                case (
                      (partialSplices, partialSuppressions),
                      (predecessorMove, successorMove)
                    ) =>
                  val baseFile = sectionedCode.base(
                    sectionedCode.basePathFor(predecessorMove.sourceAnchor)
                  )
                  val intermediateBase =
                    intermediateSectionsBetween(
                      baseFile,
                      predecessorMove.sourceAnchor,
                      successorMove.sourceAnchor
                    )

                  val (destinationFile, oppositeFile) =
                    predecessorMove.moveDestinationSide match
                      case MoveDestinationSide.Left =>
                        sectionedCode.left(
                          sectionedCode.leftPathFor(
                            predecessorMove.moveDestinationAnchor
                          )
                        ) -> sectionedCode.right(
                          sectionedCode.rightPathFor(
                            predecessorMove.oppositeSideAnchor.boundaryElements.head
                          )
                        )
                      case MoveDestinationSide.Right =>
                        sectionedCode.right(
                          sectionedCode.rightPathFor(
                            predecessorMove.moveDestinationAnchor
                          )
                        ) -> sectionedCode.left(
                          sectionedCode.leftPathFor(
                            predecessorMove.oppositeSideAnchor.boundaryElements.head
                          )
                        )

                  val intermediateDestination =
                    intermediateSectionsBetween(
                      destinationFile,
                      predecessorMove.moveDestinationAnchor,
                      successorMove.moveDestinationAnchor
                    )

                  val precedingOppositeBoundary =
                    predecessorMove.oppositeSideAnchor.boundaryElements.last
                  val succeedingOppositeBoundary =
                    successorMove.oppositeSideAnchor.boundaryElements.head

                  val intermediateOpposite =
                    intermediateSectionsBetween(
                      oppositeFile,
                      precedingOppositeBoundary,
                      succeedingOppositeBoundary
                    )

                  val intermediateSplice =
                    spliceMerge(
                      predecessorMove.moveDestinationSide,
                      intermediateBase,
                      intermediateOpposite,
                      intermediateDestination
                    )

                  val intermediateSuppressions =
                    (intermediateOpposite ++ intermediateDestination).toSet

                  val nextSplices =
                    if intermediateSplice.isEmpty then partialSplices
                    else
                      partialSplices
                        .add(
                          successorMove.moveDestinationAnchor -> AnchoringSense.Successor,
                          intermediateSplice
                        )

                  nextSplices -> (partialSuppressions union intermediateSuppressions)
              }

          // 3. Boundary splice succeeding the last move in the group
          val succeedingSourceForLast =
            anchoredContentFromSource(
              lastMove.sourceAnchor,
              AnchoringSense.Predecessor
            )
          val succeedingOppositeForLast =
            anchoredContentFromOppositeSide(
              lastMove.moveDestinationSide,
              lastMove.oppositeSideAnchor,
              AnchoringSense.Predecessor
            )
          val succeedingDestinationForLast =
            anchoredContentFromModeDestinationSide(
              lastMove.moveDestinationSide,
              lastMove.moveDestinationAnchor,
              AnchoringSense.Predecessor
            )

          val succeedingSpliceForLast =
            succeedingOppositeForLast.fold(
              ifEmpty = MergeResult.empty[MultiSided[Section[Element]]]
            )(
              spliceMerge(
                lastMove.moveDestinationSide,
                succeedingSourceForLast,
                _,
                succeedingDestinationForLast
              )
            )

          val lastSucceedingSuppressions =
            succeedingOppositeForLast
              .map(_ ++ succeedingDestinationForLast)
              .getOrElse(IndexedSeq.empty)
              .toSet

          val splicesWithLast =
            if succeedingSpliceForLast.isEmpty then splicesWithIntermediates
            else
              splicesWithIntermediates.add(
                lastMove.moveDestinationAnchor -> AnchoringSense.Predecessor,
                succeedingSpliceForLast
              )

          val suppressionsWithLast =
            suppressionsWithIntermediates union lastSucceedingSuppressions

          splicesWithLast -> suppressionsWithLast
        }

      logger.debug(
        s"Splices by anchored move destination: ${pprintCustomised(splicesByAnchoredMoveDestination)}."
      )
      logger.debug(
        s"Splice migration suppressions: ${pprintCustomised(spliceMigrationSuppressions)}."
      )

      def applySplices(
          path: Path,
          mergeResult: MultiSidedMergeResult[Section[Element]]
      ): (Path, MultiSidedMergeResult[Section[Element]]) =
        // Apply the suppressions....

        val withSuppressions = mergeResult.filterNot {
          case MultiSided.Unique(section) =>
            spliceMigrationSuppressions.contains(section)
          case MultiSided.Preserved(_, leftSection, rightSection) =>
            spliceMigrationSuppressions.contains(
              leftSection
            ) || spliceMigrationSuppressions.contains(rightSection)
          case _ => false
        }

        // Insert the splices....

        // Plan:
        // 1. Any anchored splice should be placed right next to the anchor.
        // 2. There has to be just one unique splice.
        // 3. If two anchors are adjacent and the predecessor shares the same
        // splice with the successor, just splice in one copy.

        extension (precedingSection: Option[MultiSided[Section[Element]]])
          private def notingMigratedSplice(
              migratedSplice: MultiSidedMergeResult[Section[Element]]
          ): MultiSidedMergeResult[Section[Element]] =
            if migratedSplice.nonEmpty then
              precedingSection.fold(ifEmpty =
                logger.debug(
                  s"Applying migrated splice of ${pprintCustomised(migratedSplice)} at the start."
                )
              )(destination =>
                logger.debug(
                  s"Applying migrated splice of ${pprintCustomised(migratedSplice)} after destination: ${pprintCustomised(destination)}."
                )
              )
            end if

            migratedSplice
        end extension

        def attemptLastMinuteResolutionViaContextOfContributions(
            mergeResult: MultiSidedMergeResult[Section[Element]],
            anchoringSense: AnchoringSense
        ): MultiSidedMergeResult[Section[Element]] =
          // Look for a conflict at the far end of a conflicted merge result
          // (this will be a splice) away from its *single* anchor; this may be
          // the entire splice. Then see if either side of the conflict turns
          // out to be a prefix (when the anchor precedes the splice) of
          // whatever context originally came after the other side's
          // contribution, or a suffix (when the anchor succeeds the splice) of
          // whatever context originally came before the other side's
          // contribution. Take the side with the longest such affix and use it
          // as a replacement context for the other side, linearising and
          // resolving that conflicted segment.
          Option
            .when(mergeResult.isConflicted)(anchoringSense)
            .flatMap {
              case AnchoringSense.Predecessor => mergeResult.lastOption
              case AnchoringSense.Successor   => mergeResult.headOption
            }
            .collect {
              case MergeResult.Segment.Conflicted(
                    _,
                    FullyMerged(leftSections),
                    FullyMerged(rightSections)
                  ) =>
                val leftAffixSize = (anchoringSense match
                  case AnchoringSense.Predecessor => rightSections.lastOption
                  case AnchoringSense.Successor   => rightSections.headOption
                ).collect { case MultiSided.Unique(element) =>
                  element
                }.flatMap { adjacentToRightContext =>
                  val rightFile = sectionedCode.right(
                    sectionedCode.rightPathFor(adjacentToRightContext)
                  )

                  val Searching.Found(indexOfSection) =
                    rightFile.searchByStartOffset(
                      adjacentToRightContext.startOffset
                    ): @unchecked

                  val rightContext = anchoringSense match
                    case AnchoringSense.Predecessor =>
                      rightFile.sections
                        .drop(1 + indexOfSection)
                        .flatMap(_.content)
                    case AnchoringSense.Successor =>
                      rightFile.sections
                        .take(indexOfSection)
                        .flatMap(_.content)

                  val leftPotentialAffix = leftSections.collect {
                    case MultiSided.Unique(element) => element
                  } flatMap (_.content)

                  Option.when(
                    leftPotentialAffix.nonEmpty && (anchoringSense match
                      case AnchoringSense.Predecessor =>
                        // NOTE: like `.startsWith`, only using `Eq`.
                        rightContext
                          .take(leftPotentialAffix.size)
                          .corresponds(leftPotentialAffix)(Eq.eqv)
                      case AnchoringSense.Successor =>
                        // NOTE: like `.endsWith`, only using `Eq`.
                        rightContext
                          .takeRight(leftPotentialAffix.size)
                          .corresponds(leftPotentialAffix)(Eq.eqv))
                  )(
                    leftPotentialAffix.size
                  )
                }.getOrElse(0)

                val rightAffixSize = (anchoringSense match
                  case AnchoringSense.Predecessor => leftSections.lastOption
                  case AnchoringSense.Successor   => leftSections.headOption
                ).collect { case MultiSided.Unique(element) =>
                  element
                }.flatMap { adjacentToLeftContext =>
                  val leftFile = sectionedCode.left(
                    sectionedCode.leftPathFor(adjacentToLeftContext)
                  )

                  val Searching.Found(indexOfSection) =
                    leftFile.searchByStartOffset(
                      adjacentToLeftContext.startOffset
                    ): @unchecked

                  val leftContext = anchoringSense match
                    case AnchoringSense.Predecessor =>
                      leftFile.sections
                        .drop(1 + indexOfSection)
                        .flatMap(_.content)
                    case AnchoringSense.Successor =>
                      leftFile.sections.take(indexOfSection).flatMap(_.content)

                  val rightPotentialAffix = rightSections.collect {
                    case MultiSided.Unique(element) => element
                  } flatMap (_.content)

                  Option.when(
                    rightPotentialAffix.nonEmpty && (anchoringSense match
                      case AnchoringSense.Predecessor =>
                        // NOTE: like `.startsWith`, only using `Eq`.
                        leftContext
                          .take(rightPotentialAffix.size)
                          .corresponds(rightPotentialAffix)(Eq.eqv)
                      case AnchoringSense.Successor =>
                        // NOTE: like `.endsWith`, only using `Eq`.
                        leftContext
                          .takeRight(rightPotentialAffix.size)
                          .corresponds(rightPotentialAffix)(Eq.eqv))
                  )(
                    rightPotentialAffix.size
                  )
                }.getOrElse(0)

                if leftAffixSize > rightAffixSize then
                  // Use the left sections as replacement context for the
                  // right sections.
                  anchoringSense match
                    case AnchoringSense.Predecessor =>
                      mergeResult.init :+ MergeResult.Segment.Resolved(
                        rightSections ++ leftSections
                      )
                    case AnchoringSense.Successor =>
                      MergeResult.Segment.Resolved(
                        leftSections ++ rightSections
                      ) +: mergeResult.tail
                  end match
                else if leftAffixSize < rightAffixSize then
                  // Use the right sections as replacement context for the
                  // left sections.
                  anchoringSense match
                    case AnchoringSense.Predecessor =>
                      mergeResult.init :+ MergeResult.Segment.Resolved(
                        leftSections ++ rightSections
                      )
                    case AnchoringSense.Successor =>
                      MergeResult.Segment.Resolved(
                        rightSections ++ leftSections
                      ) +: mergeResult.tail
                  end match
                else
                  // Neither can serve as replacement context; either that or
                  // they are both as good as each other. The conflict can't be
                  // resolved.
                  mergeResult
                end if
            }
            .getOrElse(mergeResult)
        end attemptLastMinuteResolutionViaContextOfContributions

        enum SplicedItem:
          case SectionItem(section: MultiSided[Section[Element]])
          case PrecedingSplice(
              splice: MultiSidedMergeResult[Section[Element]],
              anchorIsAmbiguous: Boolean,
              anchorForLogging: MultiSided[Section[Element]]
          )
          case SucceedingSplice(
              splice: MultiSidedMergeResult[Section[Element]],
              anchorIsAmbiguous: Boolean,
              anchorForLogging: MultiSided[Section[Element]]
          )
          case ReconciledSplice(
              splice: MultiSidedMergeResult[Section[Element]],
              precedingAnchorForLogging: MultiSided[Section[Element]]
          )
        end SplicedItem

        given Eq[SplicedItem] with
          override def eqv(x: SplicedItem, y: SplicedItem): Boolean =
            (x, y) match
              case (SplicedItem.SectionItem(s1), SplicedItem.SectionItem(s2)) =>
                Eq[MultiSided[Section[Element]]].eqv(s1, s2)
              case (
                    SplicedItem.PrecedingSplice(sp1, amb1, _),
                    SplicedItem.PrecedingSplice(sp2, amb2, _)
                  ) =>
                amb1 == amb2 && Eq[MultiSidedMergeResult[Section[Element]]]
                  .eqv(sp1, sp2)
              case (
                    SplicedItem.SucceedingSplice(sp1, amb1, _),
                    SplicedItem.SucceedingSplice(sp2, amb2, _)
                  ) =>
                amb1 == amb2 && Eq[MultiSidedMergeResult[Section[Element]]]
                  .eqv(sp1, sp2)
              case (
                    SplicedItem.ReconciledSplice(sp1, _),
                    SplicedItem.ReconciledSplice(sp2, _)
                  ) =>
                Eq[MultiSidedMergeResult[Section[Element]]].eqv(sp1, sp2)
              case _ => false
        end given

        @tailrec
        def deduplicateWhenPossible(
            first: MultiSided[Section[Element]],
            second: MultiSided[Section[Element]]
        ): Option[MultiSided[Section[Element]]] =
          (first, second) match
            case (
                  MultiSided.Preserved(_, firstLeft, firstRight),
                  MultiSided.Coincident(_, _)
                ) =>
              deduplicateWhenPossible(
                MultiSided.Coincident(firstLeft, firstRight),
                second
              )
            case (
                  MultiSided.Coincident(_, _),
                  MultiSided.Preserved(_, secondLeft, secondRight)
                ) =>
              deduplicateWhenPossible(
                first,
                MultiSided.Coincident(secondLeft, secondRight)
              )
            case (
                  MultiSided.Preserved(firstBase, _, _),
                  MultiSided.Unique(_)
                ) =>
              deduplicateWhenPossible(
                MultiSided.Unique(firstBase),
                second
              )
            case (
                  MultiSided.Unique(_),
                  MultiSided.Preserved(secondBase, _, _)
                ) =>
              deduplicateWhenPossible(
                first,
                MultiSided.Unique(secondBase)
              )
            case (
                  MultiSided.Coincident(firstLeft, _),
                  MultiSided.Unique(_)
                ) =>
              deduplicateWhenPossible(
                MultiSided.Unique(firstLeft),
                second
              )
            case (
                  MultiSided.Unique(_),
                  MultiSided.Coincident(secondLeft, _)
                ) =>
              deduplicateWhenPossible(
                first,
                MultiSided.Unique(secondLeft)
              )
            case _ =>
              Option.when(
                Ordering[MultiSided[Section[Element]]]
                  .equiv(first, second)
              )(first)

        def expandWithAnchoredSplices(
            section: MultiSided[Section[Element]]
        ): Seq[SplicedItem] =
          section match
            case MultiSided.Unique(candidateAnchorDestination) =>
              // TODO: shouldn't the helper `deduplicateWhenPossible` be used
              // here to thin out the splice alternatives?
              val precedingSplice =
                val precedingSpliceAlternatives =
                  splicesByAnchoredMoveDestination
                    .get(
                      candidateAnchorDestination -> AnchoringSense.Successor
                    )

                if precedingSpliceAlternatives.nonEmpty then
                  val uniqueSplices =
                    uniqueSortedItemsFrom(precedingSpliceAlternatives)

                  assume(uniqueSplices.nonEmpty)

                  uniqueSplices match
                    case Seq(splice) =>
                      logger.debug(
                        s"Encountered succeeding anchor destination: ${pprintCustomised(candidateAnchorDestination)} with associated preceding migration splice: ${pprintCustomised(splice)}."
                      )

                      Some(splice)
                    case _ =>
                      logger.info(
                        s"""
                               |Multiple potential splices before destination: $candidateAnchorDestination,
                               |these are:
                               |${uniqueSplices
                            .map(splice => s"PRE-INSERTED: $splice")
                            .zipWithIndex
                            .map((splice, index) => s"${1 + index}. $splice")
                            .mkString("\n")}
                               |These are from ambiguous matches of anchor text with the destination.
                               |Consider setting the command line parameter `--minimum-ambiguous-match-size` to something larger than ${candidateAnchorDestination.size}.
                                """.stripMargin
                      )

                      None
                  end match
                else None
                end if
              end precedingSplice

              val anchorIsAmbiguous =
                moveDestinationsReport.ambiguous.contains(
                  candidateAnchorDestination
                )

              val succeedingSplice =
                val succeedingSpliceAlternatives =
                  splicesByAnchoredMoveDestination
                    .get(
                      candidateAnchorDestination -> AnchoringSense.Predecessor
                    )

                if succeedingSpliceAlternatives.nonEmpty then
                  val uniqueSplices =
                    uniqueSortedItemsFrom(succeedingSpliceAlternatives)

                  assume(uniqueSplices.nonEmpty)

                  uniqueSplices match
                    case Seq(splice) =>
                      logger.debug(
                        s"Encountered preceding anchor destination: ${pprintCustomised(candidateAnchorDestination)} with associated following migration splice: ${pprintCustomised(splice)}."
                      )

                      Some(splice)
                    case _ =>
                      logger.info(
                        s"""
                               |Multiple potential splices after destination: $candidateAnchorDestination,
                               |these are:
                               |${uniqueSplices
                            .map(splice => s"POST-INSERTION: $splice")
                            .zipWithIndex
                            .map((splice, index) => s"${1 + index}. $splice")
                            .mkString("\n")}
                               |These are from ambiguous matches of anchor text with the destination.
                               |Consider setting the command line parameter `--minimum-ambiguous-match-size` to something larger than ${candidateAnchorDestination.size}.
                                """.stripMargin
                      )

                      None
                  end match
                else None
                end if
              end succeedingSplice

              val builder = Vector.newBuilder[SplicedItem]
              precedingSplice.foreach(splice =>
                builder += SplicedItem.PrecedingSplice(
                  splice,
                  anchorIsAmbiguous,
                  section
                )
              )
              builder += SplicedItem.SectionItem(section)
              succeedingSplice.foreach(splice =>
                builder += SplicedItem.SucceedingSplice(
                  splice,
                  anchorIsAmbiguous,
                  section
                )
              )
              builder.result()

            case _ =>
              Vector(SplicedItem.SectionItem(section))
        end expandWithAnchoredSplices

        val reconcileAdjacentSplices
            : PartialFunction[(SplicedItem, SplicedItem), Seq[SplicedItem]] =
          Function.unlift {
            case (
                  SplicedItem.SucceedingSplice(
                    deferredSplice,
                    anchorPrecedingDeferredSpliceIsAmbiguous,
                    precedingAnchor
                  ),
                  SplicedItem.PrecedingSplice(
                    precedingMigrationSplice,
                    anchorIsAmbiguous,
                    _
                  )
                ) =>
              val potentiallyDeduplicated = deferredSplice.fuseWith(
                precedingMigrationSplice
              )(deduplicateWhenPossible)

              potentiallyDeduplicated match
                case Some(deduplicated) =>
                  // The preceding anchor and the succeeding anchor bracket a
                  // shared migration.
                  Some(
                    Vector(
                      SplicedItem.ReconciledSplice(
                        deduplicated,
                        precedingAnchor
                      )
                    )
                  )
                case None =>
                  (
                    anchorPrecedingDeferredSpliceIsAmbiguous,
                    anchorIsAmbiguous
                  ) match
                    case (true, false) =>
                      Some(
                        Vector(
                          SplicedItem.ReconciledSplice(
                            precedingMigrationSplice,
                            precedingAnchor
                          )
                        )
                      )
                    case (false, true) =>
                      Some(
                        Vector(
                          SplicedItem.ReconciledSplice(
                            deferredSplice,
                            precedingAnchor
                          )
                        )
                      )
                    case (true, true) | (false, false) =>
                      // Both migrations are kept independently and resolved via
                      // context in the subsequent expansion pass; returning
                      // `None` also avoids pulling either splice across a
                      // conflict boundary when they do not merge.
                      None
                  end match
              end match
            case _ => None
          }

        def expandSplicedItem(
            item: SplicedItem
        ): MultiSidedMergeResult[Section[Element]] =
          item match
            case SplicedItem.SectionItem(section) =>
              MergeResult.of[MultiSided[Section[Element]]](section)
            case SplicedItem.PrecedingSplice(splice, _, _) =>
              None.notingMigratedSplice(
                attemptLastMinuteResolutionViaContextOfContributions(
                  splice,
                  AnchoringSense.Successor
                )
              )
            case SplicedItem.SucceedingSplice(splice, _, anchor) =>
              Some(anchor).notingMigratedSplice(
                attemptLastMinuteResolutionViaContextOfContributions(
                  splice,
                  AnchoringSense.Predecessor
                )
              )
            case SplicedItem.ReconciledSplice(splice, precedingAnchor) =>
              Some(precedingAnchor).notingMigratedSplice(splice)

        path -> withSuppressions
          .innerFlatMap(expandWithAnchoredSplices)
          .reconcileAdjacent(reconcileAdjacentSplices)
          .flatMap(expandSplicedItem)
      end applySplices

      def applySubstitutions(
          path: Path,
          mergeResult: MultiSidedMergeResult[Section[Element]]
      ): (Path, MultiSidedMergeResult[Section[Element]]) =
        def substituteFor(
            section: MultiSided[Section[Element]]
        ): Seq[MultiSided[Section[Element]]] =
          val substitutions = substitutionsByDestination
            .get(section)

          if substitutions.nonEmpty then
            val uniqueSubstitutions = uniqueSortedItemsFrom(substitutions)

            assume(uniqueSubstitutions.nonEmpty)

            uniqueSubstitutions match
              case Seq(substitution) =>
                if substitution.isEmpty then
                  logger.debug(
                    s"Applying migrated deletion to move destination: ${pprintCustomised(section)}."
                  )
                else if !Ordering[Seq[MultiSided[Section[Element]]]]
                    .equiv(substitution, IndexedSeq(section))
                then
                  logger.debug(
                    s"Applying migrated edit into ${pprintCustomised(substitution)} to move destination: ${pprintCustomised(section)}."
                  )
                end if

                substitution

              case _ =>
                logger.info(
                  s"""
                     |Multiple potential changes migrated to destination: $section,
                     |these are:
                     |${uniqueSubstitutions
                      .map(change =>
                        if change.isEmpty then "DELETION"
                        else s"EDIT: $change"
                      )
                      .zipWithIndex
                      .map((change, index) => s"${1 + index}. $change")
                      .mkString("\n")}
                     |These are from ambiguous matches of text with the destination.
                     |Consider setting the command line parameter `--minimum-ambiguous-match-size` to something larger than ${section.size}.
                            """.stripMargin
                )

                IndexedSeq(section)
            end match
          else IndexedSeq(section)
          end if
        end substituteFor

        @tailrec
        def substituteThroughSectionsEliminatingAdjacentDuplicateSubstitutions(
            currentMergeResult: MultiSidedMergeResult[Section[Element]],
            previouslyAppliedSubstitutions: Set[
              Seq[MultiSided[Section[Element]]]
            ]
        ): MultiSidedMergeResult[Section[Element]] =
          val (
            (_, previouslyAppliedSubstitutionsWithLatestAdded),
            withLatestRoundOfSubstitutions
          ) = currentMergeResult.innerFlatMapAccumulate(
            Set.empty[Seq[MultiSided[Section[Element]]]] ->
              previouslyAppliedSubstitutions
          ) {
            case (
                  state @ (
                    priorSubstitutions,
                    previouslyAppliedSubstitutionsPartialUpdate
                  ),
                  section
                ) =>
              val substitution = substituteFor(section)

              // NOTE: the use of `previouslyAppliedSubstitutions` in the
              // if-condition is *not* a mistake - it's perfectly OK (and
              // expected) to perform the same substitution in different
              // places; this check is to stop doing this in successive
              // recursive passes.
              if !previouslyAppliedSubstitutions.contains(substitution) then
                if priorSubstitutions.contains(substitution) then
                  (
                    Set(substitution),
                    previouslyAppliedSubstitutionsPartialUpdate
                  ) -> IndexedSeq.empty
                else
                  (
                    Set(substitution),
                    previouslyAppliedSubstitutionsPartialUpdate + substitution
                  ) -> substitution
              else state -> IndexedSeq(section)
              end if
          }

          if currentMergeResult != withLatestRoundOfSubstitutions then
            // Keep repeating passes of substitution in case we have forwarded
            // edits or deletions. For a detailed example of this in operation,
            // see: https://github.com/sageserpent-open/kineticMerge/issues/205.
            substituteThroughSectionsEliminatingAdjacentDuplicateSubstitutions(
              withLatestRoundOfSubstitutions,
              previouslyAppliedSubstitutionsWithLatestAdded
            )
          else withLatestRoundOfSubstitutions
          end if
        end substituteThroughSectionsEliminatingAdjacentDuplicateSubstitutions

        path -> substituteThroughSectionsEliminatingAdjacentDuplicateSubstitutions(
          mergeResult,
          previouslyAppliedSubstitutions = Set.empty
        )
      end applySubstitutions

      def resolveSections(
          path: Path,
          mergeResult: MultiSidedMergeResult[Section[Element]]
      ): (Path, MergeResult[Element]) =
        type BoundaryTriple = (Seq[Element], Seq[Element], Seq[Element])

        case class SplitResolved(
            toPrecedingConflict: Option[BoundaryTriple],
            middleResolved: IndexedSeq[Element],
            toFollowingConflict: Option[BoundaryTriple]
        )

        def resolutionSlice(
            multiSided: MultiSided[Section[Element]],
            startIndex: Int,
            endIndex: Int
        ): IndexedSeq[Element] =
          if startIndex >= endIndex then IndexedSeq.empty
          else if startIndex == 0 && endIndex == multiSided.size then
            resolution(multiSided)
          else
            multiSided match
              case MultiSided.Unique(element) =>
                element.content.slice(startIndex, endIndex)
              case MultiSided.Coincident(leftElement, _) =>
                leftElement.content.slice(startIndex, endIndex)
              case MultiSided.Preserved(
                    baseElement,
                    leftElement,
                    rightElement
                  ) =>
                val baseSlice  = baseElement.content.slice(startIndex, endIndex)
                val leftSlice  = leftElement.content.slice(startIndex, endIndex)
                val rightSlice =
                  rightElement.content.slice(startIndex, endIndex)
                val lhsIsCompletelyUnchanged = baseSlice == leftSlice
                val rhsIsCompletelyUnchanged = baseSlice == rightSlice

                (lhsIsCompletelyUnchanged, rhsIsCompletelyUnchanged) match
                  case (false, true) => leftSlice
                  case (true, false) => rightSlice
                  case _             => leftSlice
                end match
          end if
        end resolutionSlice

        def elementAt(
            multiSided: MultiSided[Section[Element]],
            index: Int
        ): MultiSided[Element] =
          multiSided match
            case MultiSided.Unique(section) =>
              MultiSided.Unique(section.content(index))
            case MultiSided.Coincident(leftSection, rightSection) =>
              MultiSided.Coincident(
                leftSection.content(index),
                rightSection.content(index)
              )
            case MultiSided.Preserved(
                  baseSection,
                  leftSection,
                  rightSection
                ) =>
              MultiSided.Preserved(
                baseSection.content(index),
                leftSection.content(index),
                rightSection.content(index)
              )
        end elementAt

        def trailingBoundaryPush(
            element: MultiSided[Element]
        ): Option[BoundaryTriple] =
          element match
            case MultiSided.Unique(_)               => None
            case MultiSided.Coincident(left, right) =>
              Option.when(
                boundaryWhitespace.hasTrailingDifference(left, right)
              ) {
                val baseElements = boundaryWhitespace
                  .coincidentBaseWithCommonTrailing(left, left, right)
                  .toSeq
                (
                  baseElements,
                  Seq(left),
                  Seq(boundaryWhitespace.withTrailingFrom(left, right))
                )
              }
            case MultiSided.Preserved(base, left, right) =>
              Option.when(
                boundaryWhitespace.hasTrailingDifference(base, left) ||
                  boundaryWhitespace.hasTrailingDifference(base, right)
              ) {
                val lhsLeadingUnchanged =
                  !boundaryWhitespace.hasLeadingDifference(base, left)
                val rhsLeadingUnchanged =
                  !boundaryWhitespace.hasLeadingDifference(base, right)
                val resolvedLeading =
                  if lhsLeadingUnchanged && !rhsLeadingUnchanged then right
                  else left
                (
                  Seq(
                    boundaryWhitespace.withTrailingFrom(resolvedLeading, base)
                  ),
                  Seq(
                    boundaryWhitespace.withTrailingFrom(resolvedLeading, left)
                  ),
                  Seq(
                    boundaryWhitespace.withTrailingFrom(resolvedLeading, right)
                  )
                )
              }
        end trailingBoundaryPush

        def leadingBoundaryPush(
            element: MultiSided[Element]
        ): Option[BoundaryTriple] =
          element match
            case MultiSided.Unique(_)               => None
            case MultiSided.Coincident(left, right) =>
              Option.when(
                boundaryWhitespace.hasLeadingDifference(left, right)
              ) {
                val baseElements = boundaryWhitespace
                  .coincidentBaseWithCommonLeading(left, left, right)
                  .toSeq
                (
                  baseElements,
                  Seq(left),
                  Seq(boundaryWhitespace.withLeadingFrom(left, right))
                )
              }
            case MultiSided.Preserved(base, left, right) =>
              Option.when(
                boundaryWhitespace.hasLeadingDifference(base, left) ||
                  boundaryWhitespace.hasLeadingDifference(base, right)
              ) {
                val lhsTrailingUnchanged =
                  !boundaryWhitespace.hasTrailingDifference(base, left)
                val rhsTrailingUnchanged =
                  !boundaryWhitespace.hasTrailingDifference(base, right)
                val resolvedTrailing =
                  if lhsTrailingUnchanged && !rhsTrailingUnchanged then right
                  else left
                (
                  Seq(
                    boundaryWhitespace.withLeadingFrom(resolvedTrailing, base)
                  ),
                  Seq(
                    boundaryWhitespace.withLeadingFrom(resolvedTrailing, left)
                  ),
                  Seq(
                    boundaryWhitespace.withLeadingFrom(resolvedTrailing, right)
                  )
                )
              }
        end leadingBoundaryPush

        def bothBoundariesPush(
            element: MultiSided[Element]
        ): BoundaryTriple =
          element match
            case MultiSided.Unique(unique) =>
              (Seq(unique), Seq(unique), Seq(unique))
            case MultiSided.Coincident(left, right) =>
              val baseElements = boundaryWhitespace
                .coincidentBaseWithCommonTrailing(left, left, right)
                .flatMap(withCommonTrailing =>
                  boundaryWhitespace.coincidentBaseWithCommonLeading(
                    withCommonTrailing,
                    left,
                    right
                  )
                )
                .toSeq
              (baseElements, Seq(left), Seq(right))
            case MultiSided.Preserved(base, left, right) =>
              (Seq(base), Seq(left), Seq(right))
        end bothBoundariesPush

        def splitResolvedSegment(
            sections: Seq[MultiSided[Section[Element]]],
            precededByConflict: Boolean,
            followedByConflict: Boolean
        ): SplitResolved =
          val nonEmptySections = sections.filter(_.size > 0).toIndexedSeq
          if nonEmptySections.isEmpty then
            SplitResolved(None, IndexedSeq.empty, None)
          else
            val isSingleElement =
              nonEmptySections.size == 1 && nonEmptySections.head.size == 1

            if isSingleElement then
              val singleElement = elementAt(nonEmptySections.head, 0)
              val leadingPush   =
                if precededByConflict then leadingBoundaryPush(singleElement)
                else None
              val trailingPush =
                if followedByConflict then trailingBoundaryPush(singleElement)
                else None

              (leadingPush, trailingPush) match
                case (Some(_), Some(_)) =>
                  SplitResolved(
                    toPrecedingConflict =
                      Some(bothBoundariesPush(singleElement)),
                    middleResolved = IndexedSeq.empty,
                    toFollowingConflict = None
                  )
                case (Some(_), None) =>
                  SplitResolved(
                    toPrecedingConflict = leadingPush,
                    middleResolved = IndexedSeq.empty,
                    toFollowingConflict = None
                  )
                case (None, Some(_)) =>
                  SplitResolved(
                    toPrecedingConflict = None,
                    middleResolved = IndexedSeq.empty,
                    toFollowingConflict = trailingPush
                  )
                case (None, None) =>
                  SplitResolved(
                    toPrecedingConflict = None,
                    middleResolved = resolution(nonEmptySections.head),
                    toFollowingConflict = None
                  )
              end match
            else
              val leadingPush =
                if precededByConflict then
                  leadingBoundaryPush(elementAt(nonEmptySections.head, 0))
                else None
              val trailingPush =
                if followedByConflict then
                  val lastSection = nonEmptySections.last
                  trailingBoundaryPush(
                    elementAt(lastSection, lastSection.size - 1)
                  )
                else None

              val builder = IndexedSeq.newBuilder[Element]
              val lastIdx = nonEmptySections.size - 1
              var idx     = 0
              while idx <= lastIdx do
                val section = nonEmptySections(idx)
                val start   =
                  if idx == 0 && leadingPush.isDefined then 1 else 0
                val end =
                  if idx == lastIdx && trailingPush.isDefined then
                    section.size - 1
                  else section.size
                builder ++= resolutionSlice(section, start, end)
                idx += 1
              end while

              SplitResolved(
                toPrecedingConflict = leadingPush,
                middleResolved = builder.result(),
                toFollowingConflict = trailingPush
              )
            end if
          end if
        end splitResolvedSegment

        def resolveMergeResult(
            current: MultiSidedMergeResult[Section[Element]]
        ): MergeResult[Element] =
          if !current.isConflicted then current.innerFlatMap(resolution)
          else
            val segments = current.segments.toIndexedSeq
            val splitByIndex: IndexedSeq[Either[
              SplitResolved,
              (MergeResult[Element], MergeResult[Element], MergeResult[Element])
            ]] = segments.indices.map { idx =>
              segments(idx) match
                case MergeResult.Segment.Resolved(sections) =>
                  Left(
                    splitResolvedSegment(
                      sections,
                      precededByConflict = idx > 0,
                      followedByConflict = idx + 1 < segments.size
                    )
                  )
                case MergeResult.Segment.Conflicted(base, left, right) =>
                  Right(
                    (
                      resolveMergeResult(base),
                      resolveMergeResult(left),
                      resolveMergeResult(right)
                    )
                  )
            }

            segments.indices.foldLeft(MergeResult.empty[Element]) {
              (acc, idx) =>
                splitByIndex(idx) match
                  case Left(split) =>
                    acc.addResolved(split.middleResolved)
                  case Right((resolvedBase, resolvedLeft, resolvedRight)) =>
                    val prefixOpt =
                      if idx > 0 then
                        splitByIndex(idx - 1).left.toOption
                          .flatMap(_.toFollowingConflict)
                      else None
                    val suffixOpt =
                      if idx + 1 < segments.size then
                        splitByIndex(idx + 1).left.toOption
                          .flatMap(_.toPrecedingConflict)
                      else None

                    val withPrefixBase = prefixOpt.fold(resolvedBase) {
                      case (bPrefix, _, _) =>
                        MergeResult.fromSeq(bPrefix) ++ resolvedBase
                    }
                    val withPrefixLeft = prefixOpt.fold(resolvedLeft) {
                      case (_, lPrefix, _) =>
                        MergeResult.fromSeq(lPrefix) ++ resolvedLeft
                    }
                    val withPrefixRight = prefixOpt.fold(resolvedRight) {
                      case (_, _, rPrefix) =>
                        MergeResult.fromSeq(rPrefix) ++ resolvedRight
                    }

                    val finalBase = suffixOpt.fold(withPrefixBase) {
                      case (bSuffix, _, _) =>
                        withPrefixBase ++ MergeResult.fromSeq(bSuffix)
                    }
                    val finalLeft = suffixOpt.fold(withPrefixLeft) {
                      case (_, lSuffix, _) =>
                        withPrefixLeft ++ MergeResult.fromSeq(lSuffix)
                    }
                    val finalRight = suffixOpt.fold(withPrefixRight) {
                      case (_, _, rSuffix) =>
                        withPrefixRight ++ MergeResult.fromSeq(rSuffix)
                    }

                    acc.addConflicted(finalBase, finalLeft, finalRight)
            }
          end if
        end resolveMergeResult

        path -> resolveMergeResult(mergeResult)
      end resolveSections

      val secondPassMergeResultsByPath
          : Map[Path, MultiSidedMergeResult[Section[Element]]] =
        secondPassInputsByPath.map {
          case (path, Right(recording)) =>
            path -> recording
              .playback(conflictResolvingMergeAlgebra)
          case (path, Left(fullyMerged)) =>
            path -> fullyMerged.map(
              MultiSided.Unique.apply: Section[Element] => MultiSided[
                Section[Element]
              ]
            )
        }

      val result =
        Using(
          progressRecording.newSession(
            label = "Post-alignment merge processing:",
            maximumProgress = 1
          )(initialProgress = 0)
        ) { progressRecordingSession =>
          val result = secondPassMergeResultsByPath
            .map(applySplices)
            .map(applySubstitutions)
            .map(resolveSections) -> moveDestinationsReport
          progressRecordingSession.upTo(1)
          result
        }.get

      result
    end merge
  end extension
end SectionedCodeExtension
