package com.sageserpent.kineticmerge.core

import cats.collections.{AvlSet, DisjointSets}
import cats.data.State
import cats.syntax.flatMap.catsSyntaxFlatMapOps
import cats.{Eq, Foldable, Order}
import com.sageserpent.kineticmerge.core
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult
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
import com.sageserpent.kineticmerge.core.MoveExplorationMergeResult.{
  FileDeletionContext,
  Recording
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

  private final case class OneSidedEditsAndDeletions[Item](
      // Keyed by `baseElement` -> `(unchangedOppositeSideElement,
      // replacementElements)`.
      // Deletions carry an empty `replacementElements` sequence. Once
      // `moveDestinationsReport.sources` is known, confirmed move sources are
      // filtered out so only genuinely stationary edits and deletions stop
      // splice boundary scanning.
      leftEditsOrDeletionsByBase: Map[Item, (Item, IndexedSeq[Item])],
      rightEditsOrDeletionsByBase: Map[Item, (Item, IndexedSeq[Item])]
  ):
    def combine(
        that: OneSidedEditsAndDeletions[Item]
    ): OneSidedEditsAndDeletions[Item] =
      OneSidedEditsAndDeletions(
        leftEditsOrDeletionsByBase =
          leftEditsOrDeletionsByBase concat that.leftEditsOrDeletionsByBase,
        rightEditsOrDeletionsByBase =
          rightEditsOrDeletionsByBase concat that.rightEditsOrDeletionsByBase
      )
  end OneSidedEditsAndDeletions

  private object OneSidedEditsAndDeletions:
    def empty[Item]: OneSidedEditsAndDeletions[Item] =
      OneSidedEditsAndDeletions(Map.empty, Map.empty)

    def mergeAlgebra[Item]: MergeAlgebra[OneSidedEditsAndDeletions, Item] =
      new MergeAlgebra.NoOp[OneSidedEditsAndDeletions, Item]:
        override def empty: OneSidedEditsAndDeletions[Item] =
          OneSidedEditsAndDeletions.empty

        override def leftDeletion(
            result: OneSidedEditsAndDeletions[Item],
            deletedBaseElement: Item,
            deletedRightElement: Item
        ): OneSidedEditsAndDeletions[Item] =
          result.copy(leftEditsOrDeletionsByBase =
            result.leftEditsOrDeletionsByBase.updated(
              deletedBaseElement,
              deletedRightElement -> IndexedSeq.empty
            )
          )

        override def leftEdit(
            result: OneSidedEditsAndDeletions[Item],
            editedBaseElement: Item,
            editedRightElement: Item,
            editElements: IndexedSeq[Item]
        ): OneSidedEditsAndDeletions[Item] =
          result.copy(leftEditsOrDeletionsByBase =
            result.leftEditsOrDeletionsByBase.updated(
              editedBaseElement,
              editedRightElement -> editElements
            )
          )

        override def rightDeletion(
            result: OneSidedEditsAndDeletions[Item],
            deletedBaseElement: Item,
            deletedLeftElement: Item
        ): OneSidedEditsAndDeletions[Item] =
          result.copy(rightEditsOrDeletionsByBase =
            result.rightEditsOrDeletionsByBase.updated(
              deletedBaseElement,
              deletedLeftElement -> IndexedSeq.empty
            )
          )

        override def rightEdit(
            result: OneSidedEditsAndDeletions[Item],
            editedBaseElement: Item,
            editedLeftElement: Item,
            editElements: IndexedSeq[Item]
        ): OneSidedEditsAndDeletions[Item] =
          result.copy(rightEditsOrDeletionsByBase =
            result.rightEditsOrDeletionsByBase.updated(
              editedBaseElement,
              editedLeftElement -> editElements
            )
          )
  end OneSidedEditsAndDeletions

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
            new MergeAlgebra.NoOp[MatchSequence, Section[Element]]:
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
        resolution: Resolution[Element]
    ): (
        Map[Path, MergeResult[Element]],
        MoveDestinationsReport[Section[Element]]
    ) =
      merge(minimumMoveSize = sectionedCode.minimumNonTinyMatchSize)

    def merge(minimumMoveSize: Int)(using
        progressRecording: ProgressRecording,
        resolution: Resolution[Element]
    ): (
        Map[Path, MergeResult[Element]],
        MoveDestinationsReport[Section[Element]]
    ) =
      require(0 <= minimumMoveSize)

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

      type FinalPassInput =
        Either[MergeResult[Section[Element]], Recording[Section[Element]]]

      case class AggregatedMoveExplorationResult(
          finalPassInputsByPath: Map[Path, FinalPassInput],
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
          rightPreservations: Set[Section[Element]],
          oneSidedEditsAndDeletions: OneSidedEditsAndDeletions[Section[Element]]
      ):
        def recordContentOfFileAddedOnLeft(
            path: Path,
            leftSections: IndexedSeq[Section[Element]]
        ): AggregatedMoveExplorationResult =
          this
            .focus(_.finalPassInputsByPath)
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
        ): AggregatedMoveExplorationResult =
          this
            .focus(_.finalPassInputsByPath)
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
        ): AggregatedMoveExplorationResult =
          this
            .focus(_.speculativeMigrationsBySource)
            .modify(
              _ ++ baseSections.map(
                _ -> SpeculativeContentMigration.FileDeletion()
              )
            )

        def aggregate(
            path: Path,
            moveExplorationMergeResult: MoveExplorationMergeResult[
              Section[Element]
            ],
            perPathOneSidedEditsAndDeletions: OneSidedEditsAndDeletions[
              Section[Element]
            ]
        ): AggregatedMoveExplorationResult =
          this
            .focus(_.finalPassInputsByPath)
            .modify(
              _ + (path -> Right(
                moveExplorationMergeResult.recording
              ))
            )
            .focus(_.speculativeMigrationsBySource)
            .modify(
              _ concat moveExplorationMergeResult.speculativeMigrationsBySource
            )
            .focus(_.speculativeMoveDestinations)
            .modify(
              _ union moveExplorationMergeResult.speculativeMoveDestinations
            )
            .focus(_.basePreservations)
            .modify(_ union moveExplorationMergeResult.basePreservations)
            .focus(_.leftPreservations)
            .modify(_ union moveExplorationMergeResult.leftPreservations)
            .focus(_.rightPreservations)
            .modify(_ union moveExplorationMergeResult.rightPreservations)
            .focus(_.oneSidedEditsAndDeletions)
            .modify(_ `combine` perPathOneSidedEditsAndDeletions)
      end AggregatedMoveExplorationResult

      object AggregatedMoveExplorationResult:
        def empty: AggregatedMoveExplorationResult =
          AggregatedMoveExplorationResult(
            finalPassInputsByPath = Map.empty,
            speculativeMigrationsBySource = Map.empty,
            speculativeMoveDestinations = Set.empty,
            basePreservations = Set.empty,
            leftPreservations = Set.empty,
            rightPreservations = Set.empty,
            oneSidedEditsAndDeletions = OneSidedEditsAndDeletions.empty
          )
      end AggregatedMoveExplorationResult

      enum PerPathMoveExplorationResult:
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
            moveExplorationMergeResult: MoveExplorationMergeResult[
              Section[Element]
            ],
            oneSidedEditsAndDeletions: OneSidedEditsAndDeletions[
              Section[Element]
            ]
        )
      end PerPathMoveExplorationResult

      val orderedPaths = paths.toVector

      val perPathResults: IndexedSeq[PerPathMoveExplorationResult] =
        if orderedPaths.isEmpty then Vector.empty
        else
          Using(
            progressRecording.newSession(
              label = "Files merged:",
              maximumProgress = orderedPaths.size
            )(initialProgress = 0)
          ) { progressRecordingSession =>
            var filesCompleted = 0

            def mergePath(path: Path): PerPathMoveExplorationResult =
              // Per-path merges run concurrently across files, so suppress
              // nested progress sessions inside workers and report aggregate
              // file completion on the single top-level session above.
              given ProgressRecording = SilentProgressRecording

              val base  = sectionedCode.base.get(path).map(_.sections)
              val left  = sectionedCode.left.get(path).map(_.sections)
              val right = sectionedCode.right.get(path).map(_.sections)

              def explorePath(
                  fileDeletionContext: FileDeletionContext
              ): PerPathMoveExplorationResult.Merged =
                val (
                  moveExplorationMergeResult,
                  perPathOneSidedEditsAndDeletions
                ) =
                  longestCommonSubsequenceOf(path).mergeUsing(
                    mergeAlgebra = MoveExplorationMergeResult
                      .mergeAlgebra[Section[Element]](
                        fileDeletionContext = fileDeletionContext
                      )
                      .product(
                        OneSidedEditsAndDeletions.mergeAlgebra[Section[Element]]
                      ),
                    label = s"Sections merged:"
                  )

                PerPathMoveExplorationResult.Merged(
                  path,
                  moveExplorationMergeResult,
                  perPathOneSidedEditsAndDeletions
                )
              end explorePath

              val result =
                (base, left, right) match
                  case (None, Some(leftSections), None) =>
                    PerPathMoveExplorationResult.AddedOnLeft(path, leftSections)
                  case (None, None, Some(rightSections)) =>
                    PerPathMoveExplorationResult.AddedOnRight(
                      path,
                      rightSections
                    )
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
                    PerPathMoveExplorationResult.DeletedOnLeftAndRight(
                      baseSections
                    )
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
                    explorePath(fileDeletionContext = FileDeletionContext.None)
                  case (Some(_), None, Some(_)) =>
                    // The file has disappeared on the left side. That may
                    // indicate a simple deletion of the file, or may be a
                    // renaming on the left.

                    // Merge with fake empty content on the left...
                    explorePath(fileDeletionContext = FileDeletionContext.Left)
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
                    explorePath(fileDeletionContext = FileDeletionContext.None)
                  case (Some(_), Some(_), None) =>
                    // The file has disappeared on the right side. That may
                    // indicate a simple deletion of the file, or may be a
                    // renaming on the right.

                    // Merge with fake empty content on the right...
                    explorePath(fileDeletionContext = FileDeletionContext.Right)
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
                    explorePath(fileDeletionContext = FileDeletionContext.None)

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

      val AggregatedMoveExplorationResult(
        finalPassInputsByPath,
        speculativeMigrationsBySource,
        speculativeMoveDestinations,
        basePreservations,
        leftPreservations,
        rightPreservations,
        oneSidedEditsAndDeletions
      ) =
        perPathResults.foldLeft(AggregatedMoveExplorationResult.empty) {
          case (
                partialMergeResult,
                PerPathMoveExplorationResult.AddedOnLeft(path, leftSections)
              ) =>
            partialMergeResult.recordContentOfFileAddedOnLeft(
              path,
              leftSections
            )
          case (
                partialMergeResult,
                PerPathMoveExplorationResult.AddedOnRight(path, rightSections)
              ) =>
            partialMergeResult.recordContentOfFileAddedOnRight(
              path,
              rightSections
            )
          case (
                partialMergeResult,
                PerPathMoveExplorationResult.DeletedOnLeftAndRight(baseSections)
              ) =>
            partialMergeResult.recordContentOfFileDeletedOnLeftAndRight(
              baseSections
            )
          case (
                partialMergeResult,
                PerPathMoveExplorationResult.Merged(
                  path,
                  moveExplorationMergeResult,
                  perPathOneSidedEditsAndDeletions
                )
              ) =>
            partialMergeResult.aggregate(
              path,
              moveExplorationMergeResult,
              perPathOneSidedEditsAndDeletions
            )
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

      val effectiveMinimumMoveSize =
        minimumMoveSize max sectionedCode.minimumNonTinyMatchSize

      def isMoveEligible(
          aMatch: Match[Section[Element]],
          destinationSide: MoveDestinationSide
      ): Boolean =
        aMatch.size >= effectiveMinimumMoveSize || {
          val group =
            sectionedCode.groupsOfParallelMatches(
              sectionedCode.parallelMatchesGroupIdsByMatch(aMatch)
            )
          group.exists { companion =>
            val participatesOnDestinationSide = destinationSide match
              case MoveDestinationSide.Left =>
                companion.leftContribution.isDefined
              case MoveDestinationSide.Right =>
                companion.rightContribution.isDefined
            participatesOnDestinationSide &&
            companion.size >= effectiveMinimumMoveSize
          }
        }
      end isMoveEligible

      val moveEvaluation @ MoveEvaluation(
        moveDestinationsReport,
        migratedEditSuppressions,
        substitutionsByDestination,
        anchoredMoves
      ) =
        MoveDestinationsReport.evaluateSpeculativeSourcesAndDestinations(
          speculativeMigrationsBySource,
          speculativeMoveDestinations
        )(matchesFor, isMoveEligible)

      logger.debug(s"Move evaluation: ${pprintCustomised(moveEvaluation)}.")

      val sourceAnchors           = anchoredMoves.map(_.sourceAnchor)
      val (leftMoves, rightMoves) =
        anchoredMoves.partition(
          _.moveDestinationSide == MoveDestinationSide.Left
        )
      val moveDestinationAnchorsOnLeft  = leftMoves.map(_.moveDestinationAnchor)
      val moveDestinationAnchorsOnRight =
        rightMoves.map(_.moveDestinationAnchor)
      val oppositeSideAnchorsOnLeft =
        rightMoves.flatMap(_.oppositeSideAnchor.boundaryElements)
      val oppositeSideAnchorsOnRight =
        leftMoves.flatMap(_.oppositeSideAnchor.boundaryElements)
      val anchorsOnLeft =
        moveDestinationAnchorsOnLeft union oppositeSideAnchorsOnLeft
      val anchorsOnRight =
        moveDestinationAnchorsOnRight union oppositeSideAnchorsOnRight
      val moveDestinationAnchors =
        moveDestinationAnchorsOnLeft union moveDestinationAnchorsOnRight

      // Stationary one-sided edits and deletions (excluding confirmed move
      // sources) are analogous to stationary preservations for moves in the
      // opposite direction: they are already resolved at their stationary
      // locations and must stop splice scanning on `base`, the move-destination
      // side, and (for edits) the opposite side.
      def stationaryStoppingSets(
          editsOrDeletionsByBase: Map[
            Section[Element],
            (Section[Element], IndexedSeq[Section[Element]])
          ]
      ): (Set[Section[Element]], Set[Section[Element]], Set[Section[Element]]) =
        val baseElements        = Set.newBuilder[Section[Element]]
        val unchangedElements   = Set.newBuilder[Section[Element]]
        val replacementElements = Set.newBuilder[Section[Element]]
        editsOrDeletionsByBase.foreach {
          case (baseElement, (unchangedElement, editElements))
              if !moveDestinationsReport.sources.contains(baseElement) =>
            baseElements += baseElement
            unchangedElements += unchangedElement
            replacementElements ++= editElements
          case _ =>
        }
        (
          baseElements.result(),
          unchangedElements.result(),
          replacementElements.result()
        )
      end stationaryStoppingSets

      val (
        stationaryRightEditsOrDeletionsOnBase,
        stationaryRightEditsOrDeletionsOnLeft,
        stationaryRightEditsOnRight
      ) = stationaryStoppingSets(
        oneSidedEditsAndDeletions.rightEditsOrDeletionsByBase
      )
      val (
        stationaryLeftEditsOrDeletionsOnBase,
        stationaryLeftEditsOrDeletionsOnRight,
        stationaryLeftEditsOnLeft
      ) = stationaryStoppingSets(
        oneSidedEditsAndDeletions.leftEditsOrDeletionsByBase
      )

      given sectionOrdering: Ordering[Section[Element]] =
        summon[Order[Section[Element]]].toOrdering

      def representativeSection(
          multiSided: MultiSided[Section[Element]]
      ): Section[Element] =
        multiSided match
          case MultiSided.Unique(section)       => section
          case MultiSided.Coincident(left, _)   => left
          case MultiSided.Preserved(base, _, _) => base

      def deduplicateWhenPossible(
          first: MultiSided[Section[Element]],
          second: MultiSided[Section[Element]]
      ): Option[MultiSided[Section[Element]]] =
        Option.when(
          sectionOrdering.equiv(
            representativeSection(first),
            representativeSection(second)
          )
        ) {
          (first, second) match
            case (preserved: MultiSided.Preserved[Section[Element]], _) =>
              preserved
            case (_, preserved: MultiSided.Preserved[Section[Element]]) =>
              preserved
            case (coincident: MultiSided.Coincident[Section[Element]], _) =>
              coincident
            case (_, coincident: MultiSided.Coincident[Section[Element]]) =>
              coincident
            case _ => first
        }

      def deduplicateMergeResults(
          candidates: IterableOnce[MultiSidedMergeResult[Section[Element]]]
      ): Vector[MultiSidedMergeResult[Section[Element]]] =
        given Ordering[MultiSidedMergeResult[Section[Element]]] =
          Order[MultiSidedMergeResult[Section[Element]]].toOrdering
        SortedSet
          .from(candidates)
          .foldLeft(
            Vector.empty[MultiSidedMergeResult[Section[Element]]]
          ) { (acc, candidate) =>
            acc.indices.iterator
              .flatMap(index =>
                acc(index)
                  .fuseWith(candidate)(deduplicateWhenPossible)
                  .map(index -> _)
              )
              .nextOption() match
              case Some((index, fused)) => acc.updated(index, fused)
              case None                 => acc :+ candidate
          }
      end deduplicateMergeResults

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
          moveDestinationSide: MoveDestinationSide,
          sourceAnchor: Section[Element],
          anchoringSense: AnchoringSense
      ): IndexedSeq[Section[Element]] =
        val file =
          sectionedCode.base(sectionedCode.basePathFor(sourceAnchor))

        val stationaryOpposingEditsOrDeletions = moveDestinationSide match
          case MoveDestinationSide.Left => stationaryRightEditsOrDeletionsOnBase
          case MoveDestinationSide.Right => stationaryLeftEditsOrDeletionsOnBase

        def selection(
            candidates: IndexedSeqView[Section[Element]]
        ): IndexedSeq[Section[Element]] =
          candidates.takeWhile { candidate =>
            val isNotStationaryPreservation =
              !basePreservations.contains(candidate)
            val isNotAnchor =
              !sourceAnchors.contains(candidate)
            val isNotStationaryOpposingEditOrDeletion =
              !stationaryOpposingEditsOrDeletions.contains(candidate)

            isNotStationaryPreservation &&
            isNotAnchor &&
            isNotStationaryOpposingEditOrDeletion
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
          anchoringSense: AnchoringSense,
          isIntraFileMove: Boolean,
          blockedMoveDestinationAnchors: Set[Section[Element]] = Set.empty
      ): IndexedSeq[Section[Element]] =
        val (
          file,
          preservations,
          coincidentInsertionsOrEdits,
          anchorsOnOppositeSide,
          oppositeSideAnchorsOnOppositeSide,
          moveDestinationAnchorsOnOppositeSide,
          stationaryOpposingEdits
        ) =
          moveDestinationSide match
            case MoveDestinationSide.Left =>
              (
                sectionedCode.right(
                  sectionedCode.rightPathFor(
                    oppositeSideAnchor.boundaryElements.head
                  )
                ),
                rightPreservations,
                coincidentInsertionsOrEditsOnRight,
                anchorsOnRight,
                oppositeSideAnchorsOnRight,
                moveDestinationAnchorsOnRight,
                stationaryRightEditsOnRight
              )
            case MoveDestinationSide.Right =>
              (
                sectionedCode.left(
                  sectionedCode.leftPathFor(
                    oppositeSideAnchor.boundaryElements.head
                  )
                ),
                leftPreservations,
                coincidentInsertionsOrEditsOnLeft,
                anchorsOnLeft,
                oppositeSideAnchorsOnLeft,
                moveDestinationAnchorsOnLeft,
                stationaryLeftEditsOnLeft
              )

        // For an intra-file move, stop at all anchors on the opposite side
        // (including move destination anchors of opposing moves, which already
        // have their own home in the same file). For an inter-file move (e.g. a
        // file rename), allow the scan to pass through unblocked move
        // destination anchors so opposing moves landing in the vacated file are
        // forwarded across, stopping only at opposite-side anchors and any move
        // destination anchors blocked to break a mutual suppression cycle.
        val stoppingAnchors =
          if isIntraFileMove then anchorsOnOppositeSide
          else
            val cycleBreakingMoveDestinationAnchors =
              blockedMoveDestinationAnchors intersect moveDestinationAnchorsOnOppositeSide
            oppositeSideAnchorsOnOppositeSide union cycleBreakingMoveDestinationAnchors

        def selection(
            candidates: IndexedSeqView[Section[Element]]
        ): IndexedSeq[Section[Element]] = candidates.takeWhile { candidate =>
          val isNotStationaryPreservation =
            !preservations.contains(candidate)
          val isNotAnchor =
            !stoppingAnchors.contains(candidate)
          val isNotCoincidentInsertionOrEdit =
            !coincidentInsertionsOrEdits.contains(candidate)
          val isNotStationaryOpposingEdit =
            !stationaryOpposingEdits.contains(candidate)

          isNotStationaryPreservation &&
          isNotAnchor &&
          isNotCoincidentInsertionOrEdit &&
          isNotStationaryOpposingEdit
        }.toIndexedSeq

        oppositeSideAnchor match
          case OppositeSideAnchor.Plain(element) =>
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
          case OppositeSideAnchor.OnlyOneInMigratedEdit(element) =>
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
          case OppositeSideAnchor.AtLeastTwoInMigratedEdit(
                firstElement,
                lastElement
              ) =>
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
        end match
      end anchoredContentFromOppositeSide

      def anchoredContentFromMoveDestinationSide(
          moveDestinationSide: MoveDestinationSide,
          moveDestinationAnchor: Section[Element],
          anchoringSense: AnchoringSense
      ): IndexedSeq[Section[Element]] =
        val (
          file,
          preservations,
          coincidentInsertionsOrEdits,
          stoppingAnchors,
          stationaryOpposingEditsOrDeletions
        ) =
          moveDestinationSide match
            case MoveDestinationSide.Left =>
              (
                sectionedCode.left(
                  sectionedCode.leftPathFor(moveDestinationAnchor)
                ),
                leftPreservations,
                coincidentInsertionsOrEditsOnLeft,
                anchorsOnLeft,
                stationaryRightEditsOrDeletionsOnLeft
              )
            case MoveDestinationSide.Right =>
              (
                sectionedCode.right(
                  sectionedCode.rightPathFor(moveDestinationAnchor)
                ),
                rightPreservations,
                coincidentInsertionsOrEditsOnRight,
                anchorsOnRight,
                stationaryLeftEditsOrDeletionsOnRight
              )

        def selection(
            candidates: IndexedSeqView[Section[Element]]
        ): IndexedSeq[Section[Element]] = candidates.takeWhile { candidate =>
          val isNotStationaryPreservation =
            !preservations.contains(candidate)
          val isNotAnchor =
            !stoppingAnchors.contains(candidate)
          val isNotCoincidentInsertionOrEdit =
            !coincidentInsertionsOrEdits.contains(candidate)
          val isNotStationaryOpposingEditOrDeletion =
            !stationaryOpposingEditsOrDeletions.contains(candidate)

          isNotStationaryPreservation &&
          isNotAnchor &&
          isNotCoincidentInsertionOrEdit &&
          isNotStationaryOpposingEditOrDeletion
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
      end anchoredContentFromMoveDestinationSide

      val fileDeletedConflictSources: Set[Section[Element]] =
        speculativeMigrationsBySource.collect {
          case (
                source,
                SpeculativeContentMigration.Conflict(
                  leftContent,
                  _,
                  FileDeletionContext.Left
                )
              ) if leftContent.isEmpty =>
            source
          case (
                source,
                SpeculativeContentMigration.Conflict(
                  _,
                  rightContent,
                  FileDeletionContext.Right
                )
              ) if rightContent.isEmpty =>
            source
        }.toSet

      val moveAwareMergeAlgebra =
        new MoveAwareMergeAlgebra(
          migratedEditSuppressions = migratedEditSuppressions,
          suppressedDeletionSources =
            moveDestinationsReport.sources union fileDeletedConflictSources
        )

      val finalPassMergeAlgebra =
        moveAwareMergeAlgebra.product(
          Resolution.CoincidentBaseProvenance.mergeAlgebra
        )

      def spliceMerge(
          moveDestinationSide: MoveDestinationSide,
          anchoredContentFromSource: IndexedSeq[Section[Element]],
          anchoredContentFromOppositeSide: IndexedSeq[Section[Element]],
          anchoredContentFromMoveDestinationSide: IndexedSeq[Section[Element]]
      ): (
          MultiSidedMergeResult[Section[Element]],
          Resolution.CoincidentBaseProvenance[Section[Element]]
      ) =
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
            mergeOf(mergeAlgebra = finalPassMergeAlgebra)(
              base = anchoredContentFromSource,
              left = anchoredContentFromMoveDestinationSide,
              right = anchoredContentFromOppositeSide,
              label = "Splice merge to left destination:"
            )
          case MoveDestinationSide.Right =>
            mergeOf(mergeAlgebra = finalPassMergeAlgebra)(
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

      def computeSplicesAndSuppressions(
          blockedMoveDestinationAnchors: Set[Section[Element]]
      ): (
          MultiDict[
            (Section[Element], AnchoringSense),
            MultiSidedMergeResult[Section[Element]]
          ],
          MultiDict[Section[Element], Section[Element]],
          Resolution.CoincidentBaseProvenance[Section[Element]]
      ) =
        anchoredMovesByParallelMatchesGroupId.values.foldLeft(
          (
            MultiDict.empty[(Section[Element], AnchoringSense), MergeResult[
              MultiSided[Section[Element]]
            ]],
            MultiDict.empty[Section[Element], Section[Element]],
            Resolution.CoincidentBaseProvenance.empty[Section[Element]]
          )
        ) {
          case (
                (
                  initialKeyedSplices,
                  initialSuppressionsByAnchor,
                  initialProvenance
                ),
                groupMoves
              ) =>
            require(groupMoves.nonEmpty)

            val firstMove = groupMoves.head
            val lastMove  = groupMoves.last

            def isIntraFileMove(move: AnchoredMove[Section[Element]]): Boolean =
              val sourcePath      = sectionedCode.basePathFor(move.sourceAnchor)
              val destinationPath = move.moveDestinationSide match
                case MoveDestinationSide.Left =>
                  sectionedCode.leftPathFor(move.moveDestinationAnchor)
                case MoveDestinationSide.Right =>
                  sectionedCode.rightPathFor(move.moveDestinationAnchor)
              sourcePath == destinationPath
            end isIntraFileMove

            // 1. Boundary splice preceding the first move in the group
            val precedingSourceForFirst =
              anchoredContentFromSource(
                firstMove.moveDestinationSide,
                firstMove.sourceAnchor,
                AnchoringSense.Successor
              )
            val precedingOppositeForFirst =
              anchoredContentFromOppositeSide(
                firstMove.moveDestinationSide,
                firstMove.oppositeSideAnchor,
                AnchoringSense.Successor,
                isIntraFileMove = isIntraFileMove(firstMove),
                blockedMoveDestinationAnchors = blockedMoveDestinationAnchors
              )
            val precedingDestinationForFirst =
              anchoredContentFromMoveDestinationSide(
                firstMove.moveDestinationSide,
                firstMove.moveDestinationAnchor,
                AnchoringSense.Successor
              )

            val (precedingSpliceForFirst, precedingProvenanceForFirst) =
              spliceMerge(
                firstMove.moveDestinationSide,
                precedingSourceForFirst,
                precedingOppositeForFirst,
                precedingDestinationForFirst
              )

            val firstPrecedingSuppressions =
              (precedingOppositeForFirst ++ precedingDestinationForFirst).toSet

            val splicesWithFirst =
              if precedingSpliceForFirst.isEmpty then initialKeyedSplices
              else
                initialKeyedSplices.add(
                  firstMove.moveDestinationAnchor -> AnchoringSense.Successor,
                  precedingSpliceForFirst
                )

            val suppressionsWithFirst =
              firstPrecedingSuppressions.foldLeft(initialSuppressionsByAnchor)(
                (acc, suppressed) =>
                  acc.add(firstMove.moveDestinationAnchor, suppressed)
              )

            val provenanceWithFirst =
              initialProvenance.combine(precedingProvenanceForFirst)

            // 2. Intermediate splices between adjacent moves in the group
            val (
              splicesWithIntermediates,
              suppressionsWithIntermediates,
              provenanceWithIntermediates
            ) =
              groupMoves
                .zip(groupMoves.tail)
                .foldLeft(
                  (
                    splicesWithFirst,
                    suppressionsWithFirst,
                    provenanceWithFirst
                  )
                ) {
                  case (
                        (
                          partialSplices,
                          partialSuppressionsByAnchor,
                          partialProvenance
                        ),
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

                    val (intermediateSplice, intermediateProvenance) =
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

                    val nextSuppressionsByAnchor =
                      intermediateSuppressions.foldLeft(
                        partialSuppressionsByAnchor
                      )((acc, suppressed) =>
                        acc.add(successorMove.moveDestinationAnchor, suppressed)
                      )

                    (
                      nextSplices,
                      nextSuppressionsByAnchor,
                      partialProvenance.combine(intermediateProvenance)
                    )
                }

            // 3. Boundary splice succeeding the last move in the group
            val succeedingSourceForLast =
              anchoredContentFromSource(
                lastMove.moveDestinationSide,
                lastMove.sourceAnchor,
                AnchoringSense.Predecessor
              )
            val succeedingOppositeForLast =
              anchoredContentFromOppositeSide(
                lastMove.moveDestinationSide,
                lastMove.oppositeSideAnchor,
                AnchoringSense.Predecessor,
                isIntraFileMove = isIntraFileMove(lastMove),
                blockedMoveDestinationAnchors = blockedMoveDestinationAnchors
              )
            val succeedingDestinationForLast =
              anchoredContentFromMoveDestinationSide(
                lastMove.moveDestinationSide,
                lastMove.moveDestinationAnchor,
                AnchoringSense.Predecessor
              )

            val (succeedingSpliceForLast, succeedingProvenanceForLast) =
              spliceMerge(
                lastMove.moveDestinationSide,
                succeedingSourceForLast,
                succeedingOppositeForLast,
                succeedingDestinationForLast
              )

            val lastSucceedingSuppressions =
              (succeedingOppositeForLast ++ succeedingDestinationForLast).toSet

            val splicesWithLast =
              if succeedingSpliceForLast.isEmpty then splicesWithIntermediates
              else
                splicesWithIntermediates.add(
                  lastMove.moveDestinationAnchor -> AnchoringSense.Predecessor,
                  succeedingSpliceForLast
                )

            val suppressionsWithLast =
              lastSucceedingSuppressions.foldLeft(
                suppressionsWithIntermediates
              )((acc, suppressed) =>
                acc.add(lastMove.moveDestinationAnchor, suppressed)
              )

            val provenanceWithLast =
              provenanceWithIntermediates.combine(succeedingProvenanceForLast)

            (splicesWithLast, suppressionsWithLast, provenanceWithLast)
        }
      end computeSplicesAndSuppressions

      def cyclicSuppressedAnchorsIn(
          suppressionsByAnchor: MultiDict[Section[Element], Section[Element]]
      ): Set[Section[Element]] =
        val suppressedAnchors =
          moveDestinationAnchors intersect suppressionsByAnchor.values.toSet
        if suppressedAnchors.isEmpty then Set.empty
        else
          val unsuppressedAnchors =
            moveDestinationAnchors diff suppressedAnchors

          @tailrec
          def reachableAnchors(
              frontier: Set[Section[Element]],
              visited: Set[Section[Element]]
          ): Set[Section[Element]] =
            if frontier.isEmpty then visited
            else
              val next = frontier
                .flatMap(anchor =>
                  suppressionsByAnchor
                    .get(anchor)
                    .intersect(moveDestinationAnchors)
                )
                .diff(visited)
              reachableAnchors(next, visited union next)

          val reachableFromUnsuppressed =
            reachableAnchors(unsuppressedAnchors, unsuppressedAnchors)

          suppressedAnchors diff reachableFromUnsuppressed
        end if
      end cyclicSuppressedAnchorsIn

      // A move destination anchor may legitimately appear in another anchor's
      // splice suppressions when it is forwarded across a move (e.g. an edit
      // or intra-file move forwarded through a file rename). Guard against a
      // mutual suppression cycle among move destination anchors with no
      // unsuppressed root by stopping opposite-side boundary scans at cyclic
      // anchors and recomputing splices; any remaining cycle (e.g. via
      // intermediate splices) is broken without suppressing those anchors.
      @tailrec
      def resolveAcyclicSplices(
          blockedMoveDestinationAnchors: Set[Section[Element]]
      ): (
          MultiDict[
            (Section[Element], AnchoringSense),
            MultiSidedMergeResult[Section[Element]]
          ],
          MultiDict[Section[Element], Section[Element]],
          Resolution.CoincidentBaseProvenance[Section[Element]],
          Set[Section[Element]]
      ) =
        val (splices, suppressionsByAnchor, provenance) =
          computeSplicesAndSuppressions(blockedMoveDestinationAnchors)
        val cyclic       = cyclicSuppressedAnchorsIn(suppressionsByAnchor)
        val newlyBlocked = cyclic diff blockedMoveDestinationAnchors
        if newlyBlocked.isEmpty then
          (splices, suppressionsByAnchor, provenance, cyclic)
        else
          resolveAcyclicSplices(
            blockedMoveDestinationAnchors union newlyBlocked
          )
        end if
      end resolveAcyclicSplices

      val (
        splicesByAnchoredMoveDestination: MultiDict[
          (Section[Element], AnchoringSense),
          MultiSidedMergeResult[Section[Element]]
        ],
        suppressionsByAnchor: MultiDict[Section[Element], Section[Element]],
        spliceProvenance: Resolution.CoincidentBaseProvenance[Section[Element]],
        cyclicSuppressedAnchors: Set[Section[Element]]
      ) = resolveAcyclicSplices(Set.empty)

      val spliceMigrationSuppressions: Set[Section[Element]] =
        suppressionsByAnchor.values.toSet diff cyclicSuppressedAnchors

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

        def filterOutSuppressions(
            target: MultiSidedMergeResult[Section[Element]],
            suppressions: Set[Section[Element]]
        ): MultiSidedMergeResult[Section[Element]] =
          if suppressions.isEmpty then target
          else
            target.filterNot {
              case MultiSided.Unique(section) =>
                suppressions.contains(section)
              case MultiSided.Preserved(_, leftSection, rightSection) =>
                suppressions.contains(leftSection) || suppressions.contains(
                  rightSection
                )
              case _ => false
            }

        val withSuppressions =
          filterOutSuppressions(mergeResult, spliceMigrationSuppressions)

        // Insert the splices....

        // Plan:
        // 1. Any anchored splice should be placed right next to the anchor.
        // 2. When multiple distinct splices converge on an anchor, preserve
        // them in a convergence.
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
              case MergeResult.Segment.Convergence(alternatives) =>
                val resolvedAlternatives = deduplicateMergeResults(
                  alternatives.iterator.map(
                    attemptLastMinuteResolutionViaContextOfContributions(
                      _,
                      anchoringSense
                    )
                  )
                )
                val resolvedConvergence =
                  MergeResult.fromConvergence(resolvedAlternatives)
                anchoringSense match
                  case AnchoringSense.Predecessor =>
                    mergeResult.init ++ resolvedConvergence
                  case AnchoringSense.Successor =>
                    resolvedConvergence ++ mergeResult.tail
                end match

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

        given Order[SplicedItem] with
          private def tag(item: SplicedItem): Int = item match
            case _: SplicedItem.SectionItem      => 0
            case _: SplicedItem.PrecedingSplice  => 1
            case _: SplicedItem.SucceedingSplice => 2
            case _: SplicedItem.ReconciledSplice => 3

          override def compare(x: SplicedItem, y: SplicedItem): Int =
            val tagCmp = Integer.compare(tag(x), tag(y))
            if tagCmp != 0 then tagCmp
            else
              (x, y) match
                case (
                      SplicedItem.SectionItem(s1),
                      SplicedItem.SectionItem(s2)
                    ) =>
                  Order[MultiSided[Section[Element]]].compare(s1, s2)
                case (
                      SplicedItem.PrecedingSplice(sp1, amb1, _),
                      SplicedItem.PrecedingSplice(sp2, amb2, _)
                    ) =>
                  val ambCmp = java.lang.Boolean.compare(amb1, amb2)
                  if ambCmp != 0 then ambCmp
                  else
                    Order[MultiSidedMergeResult[Section[Element]]]
                      .compare(sp1, sp2)
                  end if
                case (
                      SplicedItem.SucceedingSplice(sp1, amb1, _),
                      SplicedItem.SucceedingSplice(sp2, amb2, _)
                    ) =>
                  val ambCmp = java.lang.Boolean.compare(amb1, amb2)
                  if ambCmp != 0 then ambCmp
                  else
                    Order[MultiSidedMergeResult[Section[Element]]]
                      .compare(sp1, sp2)
                  end if
                case (
                      SplicedItem.ReconciledSplice(sp1, _),
                      SplicedItem.ReconciledSplice(sp2, _)
                    ) =>
                  Order[MultiSidedMergeResult[Section[Element]]]
                    .compare(sp1, sp2)
                case _ => 0
            end if
          end compare
        end given

        def belongsToFile(
            section: Section[Element],
            file: File[Element]
        ): Boolean =
          file.searchByStartOffset(section.startOffset) match
            case Searching.Found(idx) => file.sections(idx) == section
            case _                    => false

        def isPurelyFromDestinationFile(
            splice: MultiSidedMergeResult[Section[Element]],
            destinationFile: File[Element]
        ): Boolean =
          splice match
            case FullyMerged(items) =>
              items.nonEmpty && items.forall {
                case MultiSided.Unique(section) =>
                  belongsToFile(section, destinationFile)
                case _ => false
              }
            case _ => false

        def expandWithAnchoredSplices(
            section: MultiSided[Section[Element]],
            anchorsToExpand: Set[Section[Element]],
            anchorsNotToReemitInSplices: Set[Section[Element]]
        ): Seq[SplicedItem] =
          def stripReemittedAnchors(
              splice: MultiSidedMergeResult[Section[Element]]
          ): Option[MultiSidedMergeResult[Section[Element]]] =
            val stripped =
              filterOutSuppressions(splice, anchorsNotToReemitInSplices)
            Option.when(stripped.nonEmpty)(stripped)
          end stripReemittedAnchors

          def singleAnchorSplice(
              candidateAnchorDestination: Section[Element],
              sense: AnchoringSense
          ): Option[MultiSidedMergeResult[Section[Element]]] =
            val spliceAlternatives =
              splicesByAnchoredMoveDestination.get(
                candidateAnchorDestination -> sense
              )

            if spliceAlternatives.nonEmpty then
              val uniqueSplices = deduplicateMergeResults(spliceAlternatives)

              assume(uniqueSplices.nonEmpty)

              val strippedSplices = deduplicateMergeResults(
                uniqueSplices.flatMap(stripReemittedAnchors)
              )

              strippedSplices match
                case Seq()       => None
                case Seq(splice) =>
                  val (anchorRole, spliceRole) = sense match
                    case AnchoringSense.Successor => "succeeding" -> "preceding"
                    case AnchoringSense.Predecessor =>
                      "preceding" -> "following"
                  logger.debug(
                    s"Encountered $anchorRole anchor destination: ${pprintCustomised(candidateAnchorDestination)} with associated $spliceRole migration splice: ${pprintCustomised(splice)}."
                  )

                  Some(splice)
                case _ =>
                  val (position, label) = sense match
                    case AnchoringSense.Successor => "before" -> "PRE-INSERTED"
                    case AnchoringSense.Predecessor =>
                      "after" -> "POST-INSERTION"
                  logger.info(
                    s"""
                           |Multiple potential splices $position destination: $candidateAnchorDestination,
                           |these are:
                           |${strippedSplices
                        .map(splice => s"$label: $splice")
                        .zipWithIndex
                        .map((splice, index) => s"${1 + index}. $splice")
                        .mkString("\n")}
                           |Emitting a convergence containing all candidate splices.
                           |If these are from ambiguous matches of anchor text with the destination,
                           |consider setting the command line parameter `--minimum-ambiguous-match-size` to something larger than ${candidateAnchorDestination.size}.
                            """.stripMargin
                  )

                  Some(MergeResult.fromConvergence(strippedSplices))
              end match
            else None
            end if
          end singleAnchorSplice

          def emitSplicedItems(
              precedingSplice: Option[MultiSidedMergeResult[Section[Element]]],
              succeedingSplice: Option[MultiSidedMergeResult[Section[Element]]],
              anchorIsAmbiguous: Boolean
          ): Seq[SplicedItem] =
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
          end emitSplicedItems

          section match
            case MultiSided.Unique(candidateAnchorDestination) =>
              val precedingSplice =
                singleAnchorSplice(
                  candidateAnchorDestination,
                  AnchoringSense.Successor
                )
              val succeedingSplice =
                singleAnchorSplice(
                  candidateAnchorDestination,
                  AnchoringSense.Predecessor
                )
              val anchorIsAmbiguous =
                moveDestinationsReport.ambiguous.contains(
                  candidateAnchorDestination
                )

              emitSplicedItems(
                precedingSplice,
                succeedingSplice,
                anchorIsAmbiguous
              )

            case MultiSided.Coincident(leftCandidate, rightCandidate) =>
              def combinedCoincidentSplice(
                  sense: AnchoringSense
              ): Option[MultiSidedMergeResult[Section[Element]]] =
                val spliceFromLeftMove =
                  if anchorsToExpand.contains(leftCandidate) then
                    singleAnchorSplice(leftCandidate, sense)
                  else None
                val spliceFromRightMove =
                  if anchorsToExpand.contains(rightCandidate) then
                    singleAnchorSplice(rightCandidate, sense)
                  else None

                (spliceFromLeftMove, spliceFromRightMove) match
                  case (None, None)           => None
                  case (Some(spL), None)      => Some(spL)
                  case (None, Some(spR))      => Some(spR)
                  case (Some(spL), Some(spR)) =>
                    val leftDestFile = sectionedCode.left(
                      sectionedCode.leftPathFor(leftCandidate)
                    )
                    val rightDestFile = sectionedCode.right(
                      sectionedCode.rightPathFor(rightCandidate)
                    )
                    // Normally `spL` carries right-side changes migrated along
                    // a left move and `spR` carries left-side changes migrated
                    // along a right move. If both splices merely echo
                    // destination-side context from their respective files,
                    // keep
                    // `spL` on the left and `spR` on the right to preserve the
                    // destination file's side orientation.
                    val (leftArm, rightArm) =
                      if isPurelyFromDestinationFile(spL, leftDestFile) &&
                        isPurelyFromDestinationFile(spR, rightDestFile)
                      then spL -> spR
                      else spR -> spL

                    val combined = MergeResult.fromConflict(
                      base = MergeResult.empty[MultiSided[Section[Element]]],
                      left = leftArm,
                      right = rightArm
                    )
                    Option.when(combined.nonEmpty)(combined)
                end match
              end combinedCoincidentSplice

              val precedingSplice =
                combinedCoincidentSplice(AnchoringSense.Successor)
              val succeedingSplice =
                combinedCoincidentSplice(AnchoringSense.Predecessor)
              val anchorIsAmbiguous =
                moveDestinationsReport.ambiguous.contains(leftCandidate) ||
                  moveDestinationsReport.ambiguous.contains(rightCandidate)

              emitSplicedItems(
                precedingSplice,
                succeedingSplice,
                anchorIsAmbiguous
              )

            case _ =>
              Vector(SplicedItem.SectionItem(section))
          end match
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

        val anchorsWithSplices: Set[Section[Element]] =
          splicesByAnchoredMoveDestination.keySet.map(_._1).toSet

        def unexpandedAnchorsIn(
            target: MultiSidedMergeResult[Section[Element]],
            previouslyExpandedAnchors: Set[Section[Element]]
        ): Set[Section[Element]] =
          def isUnexpandedAnchor(candidate: Section[Element]): Boolean =
            !previouslyExpandedAnchors.contains(candidate) &&
              anchorsWithSplices.contains(candidate)

          val (found, _) =
            target.innerFlatMapAccumulate(Set.empty[Section[Element]]) {
              case (acc, section @ MultiSided.Unique(candidate))
                  if isUnexpandedAnchor(candidate) =>
                (acc + candidate) -> Vector(section)
              case (
                    acc,
                    section @ MultiSided.Coincident(
                      leftCandidate,
                      rightCandidate
                    )
                  ) =>
                val withLeft =
                  if isUnexpandedAnchor(leftCandidate) then acc + leftCandidate
                  else acc
                val withBoth =
                  if isUnexpandedAnchor(rightCandidate) then
                    withLeft + rightCandidate
                  else withLeft
                withBoth -> Vector(section)
              case (acc, section) =>
                acc -> Vector(section)
            }
          found
        end unexpandedAnchorsIn

        @tailrec
        def insertSplices(
            currentMergeResult: MultiSidedMergeResult[Section[Element]],
            previouslyExpandedAnchors: Set[Section[Element]]
        ): MultiSidedMergeResult[Section[Element]] =
          val anchorsToExpand =
            unexpandedAnchorsIn(currentMergeResult, previouslyExpandedAnchors)

          if anchorsToExpand.isEmpty then currentMergeResult
          else
            // For subsequent passes (expanding anchors that were forwarded
            // inside an earlier pass's splice), strip any sections that belong
            // to the newly expanded anchors' own splice suppressions so
            // adjacent content swept up by the outer forwarding splice is
            // cleanly replaced by the forwarded anchor's own splice rather than
            // duplicated.
            val preparedMergeResult =
              if previouslyExpandedAnchors.isEmpty then currentMergeResult
              else
                val allProtectedAnchors =
                  previouslyExpandedAnchors union anchorsToExpand
                val forwardedSuppressions =
                  (anchorsToExpand.flatMap(
                    suppressionsByAnchor.get
                  ) intersect spliceMigrationSuppressions) diff allProtectedAnchors
                filterOutSuppressions(currentMergeResult, forwardedSuppressions)

            val anchorsNotToReemitInSplices =
              cyclicSuppressedAnchors union previouslyExpandedAnchors union anchorsToExpand

            val expanded = preparedMergeResult
              .innerFlatMap {
                case section @ MultiSided.Unique(candidate)
                    if anchorsToExpand.contains(candidate) =>
                  expandWithAnchoredSplices(
                    section,
                    anchorsToExpand,
                    anchorsNotToReemitInSplices
                  )
                case section @ MultiSided.Coincident(
                      leftCandidate,
                      rightCandidate
                    )
                    if anchorsToExpand.contains(leftCandidate) ||
                      anchorsToExpand.contains(rightCandidate) =>
                  expandWithAnchoredSplices(
                    section,
                    anchorsToExpand,
                    anchorsNotToReemitInSplices
                  )
                case section =>
                  Vector(SplicedItem.SectionItem(section))
              }
              .reconcileAdjacent(reconcileAdjacentSplices)
              .flatMap(expandSplicedItem)

            insertSplices(
              expanded,
              previouslyExpandedAnchors union anchorsToExpand
            )
          end if
        end insertSplices

        path -> insertSplices(
          withSuppressions,
          previouslyExpandedAnchors = Set.empty
        )
      end applySplices

      def applySubstitutions(
          path: Path,
          mergeResult: MultiSidedMergeResult[Section[Element]]
      ): (Path, MultiSidedMergeResult[Section[Element]]) =
        def resolveSubstitutionPool(
            targetForLogging: MultiSided[Section[Element]],
            substitutions: collection.Set[Seq[MultiSided[Section[Element]]]],
            fallback: MultiSidedMergeResult[Section[Element]]
        ): MultiSidedMergeResult[Section[Element]] =
          if substitutions.nonEmpty then
            val uniqueSubstitutions = deduplicateMergeResults(
              substitutions.iterator.map(MergeResult.fromSeq)
            )

            assume(uniqueSubstitutions.nonEmpty)

            uniqueSubstitutions match
              case Seq(substitution) =>
                if substitution.isEmpty then
                  logger.debug(
                    s"Applying migrated deletion to move destination: ${pprintCustomised(targetForLogging)}."
                  )
                else if !Eq[MultiSidedMergeResult[Section[Element]]]
                    .eqv(substitution, fallback)
                then
                  logger.debug(
                    s"Applying migrated edit into ${pprintCustomised(substitution)} to move destination: ${pprintCustomised(targetForLogging)}."
                  )
                end if

                substitution

              case _ =>
                logger.info(
                  s"""
                     |Multiple potential changes migrated to destination: $targetForLogging,
                     |these are:
                     |${uniqueSubstitutions
                      .map(change =>
                        if change.isEmpty then "DELETION"
                        else s"EDIT: $change"
                      )
                      .zipWithIndex
                      .map((change, index) => s"${1 + index}. $change")
                      .mkString("\n")}
                     |Emitting a convergence containing all candidate changes.
                     |If these are from ambiguous matches of text with the destination,
                     |consider setting the command line parameter `--minimum-ambiguous-match-size` to something larger than ${targetForLogging.size}.
                            """.stripMargin
                )

                MergeResult.fromConvergence(uniqueSubstitutions)
            end match
          else fallback
          end if
        end resolveSubstitutionPool

        def substituteFor(
            section: MultiSided[Section[Element]]
        ): MultiSidedMergeResult[Section[Element]] =
          section match
            case coincident @ MultiSided.Coincident(leftDest, rightDest) =>
              val coincidentSubstitutions =
                substitutionsByDestination.get(coincident)
              // Changes from the right side migrate along a left move to
              // `leftDest`, and changes from the left side migrate along a
              // right move to `rightDest`.
              val rightMigratedSubstitutions =
                substitutionsByDestination.get(MultiSided.Unique(leftDest))
              val leftMigratedSubstitutions =
                substitutionsByDestination.get(MultiSided.Unique(rightDest))

              if rightMigratedSubstitutions.isEmpty && leftMigratedSubstitutions.isEmpty
              then
                resolveSubstitutionPool(
                  coincident,
                  coincidentSubstitutions,
                  fallback = MergeResult.of(coincident)
                )
              else
                val coincidentResolvedOpt =
                  Option.when(coincidentSubstitutions.nonEmpty)(
                    resolveSubstitutionPool(
                      coincident,
                      coincidentSubstitutions,
                      fallback = MergeResult.of(coincident)
                    )
                  )

                val defaultBaseResult =
                  coincidentResolvedOpt.getOrElse(
                    MergeResult.of[MultiSided[Section[Element]]](coincident)
                  )

                val leftPool =
                  coincidentSubstitutions.toSet union leftMigratedSubstitutions.toSet
                val rightPool =
                  coincidentSubstitutions.toSet union rightMigratedSubstitutions.toSet

                val leftResult =
                  resolveSubstitutionPool(
                    coincident,
                    leftPool,
                    fallback = defaultBaseResult
                  )
                val rightResult =
                  resolveSubstitutionPool(
                    coincident,
                    rightPool,
                    fallback = defaultBaseResult
                  )

                // An unedited one-sided move yields `MultiSided.Preserved`,
                // which is content-equivalent to `coincident` even though
                // `Eq[MultiSided]` distinguishes `Coincident` from `Preserved`.
                // Prefer an unedited `Preserved` as the conflict base so a
                // one-sided edit resolves cleanly right away.
                def isUneditedPreserved(
                    candidate: MultiSidedMergeResult[Section[Element]]
                ): Boolean =
                  candidate match
                    case FullyMerged(Seq(MultiSided.Preserved(_, _, _))) => true
                    case _ => false

                val baseResult =
                  if coincidentResolvedOpt.isDefined then defaultBaseResult
                  else if isUneditedPreserved(leftResult) then leftResult
                  else if isUneditedPreserved(rightResult) then rightResult
                  else defaultBaseResult

                MergeResult.fromConflict(
                  base = baseResult,
                  left = leftResult,
                  right = rightResult
                )
              end if

            case _ =>
              resolveSubstitutionPool(
                section,
                substitutionsByDestination.get(section),
                fallback = MergeResult.of(section)
              )
        end substituteFor

        @tailrec
        def substituteThroughSections(
            currentMergeResult: MultiSidedMergeResult[Section[Element]],
            previouslyAppliedSubstitutions: Set[
              MultiSidedMergeResult[Section[Element]]
            ]
        ): MultiSidedMergeResult[Section[Element]] =
          val (
            (_, previouslyAppliedSubstitutionsWithLatestAdded),
            withLatestRoundOfSubstitutions
          ) = currentMergeResult.flatMapAccumulate(
            Set.empty[MultiSidedMergeResult[Section[Element]]] ->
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
                  ) -> MergeResult.empty[MultiSided[Section[Element]]]
                else
                  (
                    Set(substitution),
                    previouslyAppliedSubstitutionsPartialUpdate + substitution
                  ) -> substitution
              else state -> MergeResult.of(section)
              end if
          }

          if currentMergeResult != withLatestRoundOfSubstitutions then
            // Keep repeating passes of substitution in case we have forwarded
            // edits or deletions. For a detailed example of this in operation,
            // see: https://github.com/sageserpent-open/kineticMerge/issues/205.
            substituteThroughSections(
              withLatestRoundOfSubstitutions,
              previouslyAppliedSubstitutionsWithLatestAdded
            )
          else withLatestRoundOfSubstitutions
          end if
        end substituteThroughSections

        path -> substituteThroughSections(
          mergeResult,
          previouslyAppliedSubstitutions = Set.empty
        )
      end applySubstitutions

      val (
        finalPassMergeResultsByPath: Map[Path, MultiSidedMergeResult[
          Section[Element]
        ]],
        finalPassProvenance: Resolution.CoincidentBaseProvenance[Section[
          Element
        ]]
      ) =
        finalPassInputsByPath.foldLeft(
          Map.empty[Path, MultiSidedMergeResult[Section[Element]]] ->
            Resolution.CoincidentBaseProvenance.empty[Section[Element]]
        ) {
          case ((accResults, accProvenance), (path, Right(recording))) =>
            val (playedBack, pathProvenance) =
              recording.playback(finalPassMergeAlgebra)
            (accResults + (path -> playedBack)) ->
              accProvenance.combine(pathProvenance)
          case ((accResults, accProvenance), (path, Left(fullyMerged))) =>
            val uniqueResult = fullyMerged.map(
              MultiSided.Unique.apply: Section[Element] => MultiSided[
                Section[Element]
              ]
            )
            (accResults + (path -> uniqueResult)) -> accProvenance
        }

      val combinedProvenance =
        finalPassProvenance.combine(spliceProvenance)

      def resolveSections(
          path: Path,
          mergeResult: MultiSidedMergeResult[Section[Element]]
      ): (Path, MergeResult[Element]) =
        path -> resolution.resolve(
          mergeResult.innerFlatMap(
            Resolution.expandSection(_, combinedProvenance)
          )
        )
      end resolveSections

      val result =
        Using(
          progressRecording.newSession(
            label = "Post-alignment merge processing:",
            maximumProgress = 1
          )(initialProgress = 0)
        ) { progressRecordingSession =>
          val result = finalPassMergeResultsByPath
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
