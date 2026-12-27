package com.sageserpent.kineticmerge.core

import alleycats.std.set.given
import cats.collections.{Diet, DisjointSets, Range as CatsInclusiveRange}
import cats.implicits.catsKernelOrderingForOrder
import cats.instances.seq.*
import cats.kernel.Order
import cats.syntax.all.*
import cats.{Eq, Order}
import com.google.common.hash.{Funnel, HashFunction, PrimitiveSink}
import com.sageserpent.kineticmerge
import com.sageserpent.kineticmerge.core
import com.sageserpent.kineticmerge.core.MatchAnalysis.*
import com.typesafe.scalalogging.StrictLogging

import scala.annotation.tailrec
import scala.collection.decorators.mapDecorator
import scala.collection.immutable.{
  MultiDict,
  SortedMultiDict,
  SortedMultiSet,
  SortedSet
}
import scala.collection.parallel.CollectionConverters.*
import scala.collection.{immutable, mutable}
import scala.util.Using

trait MatchAnalysis[Path, Element]:
  def withAllMatchesOfAtLeastTheSureFireWindowSize: MatchAnalysis[Path, Element]

  def withAllSmallFryMatches: MatchAnalysis[Path, Element]

  def reconcileOverlappingMatches(
      enabled: Boolean
  ): MatchAnalysis[Path, Element]

  def parallelMatchesOnly: MatchAnalysis[Path, Element]

  def withBoundarySplitDuplicateAllSidesMatches: MatchAnalysis[Path, Element]

  def withSubsumedDuplicateAllSidesMatches: MatchAnalysis[Path, Element]

  def reconcileSubsumingMatches: MatchAnalysis[Path, Element]

  def withAbuttingDuplicatePairwiseMatches: MatchAnalysis[Path, Element]

  def groupsOfParallelMatches
      : Map[ParallelMatchesGroupId, SortedSet[GenericMatch[Element]]]

  def withTinyMatches: MatchAnalysis[Path, Element]

  def baseSections: Set[Section[Element]]

  def leftSections: Set[Section[Element]]

  def rightSections: Set[Section[Element]]

  def sectionsAndTheirMatches: MatchedSections[Element]

  def parallelMatchesGroupIdsByMatch: ParallelMatchesGroupIdsByMatch[Element]

  def minimumNonTinyMatchSize: Int

  def matches: Set[GenericMatch[Element]] =
    sectionsAndTheirMatches.values.toSet
end MatchAnalysis

object MatchAnalysis extends StrictLogging:
  type GenericMatch[Element]    = Match[Section[Element]]
  type MatchedSections[Element] =
    MultiDict[Section[Element], GenericMatch[Element]]

  type ParallelMatchesGroupId = Int

  type ParallelMatchesGroupIdsByMatch[Element] =
    Map[GenericMatch[Element], ParallelMatchesGroupId]

  private final val EmptyFingerprintSlot: Long = -1L

  private inline def mixFingerprint(key: Long): Int =
    val h = (key ^ (key >>> 33)) * 0xff51afd7ed558ccdL
    ((h ^ (h >>> 33)) & 0x7fffffffL).toInt
  end mixFingerprint

  private def tableCapacityFor(expectedSize: Long): Int =
    val clamped =
      if expectedSize <= 8L then 16
      else if expectedSize >= (1L << 19) then 1 << 20
      else
        val doubled = (expectedSize << 1).toInt
        val highest = Integer.highestOneBit(doubled)
        if highest == doubled then doubled else highest << 1
    clamped
  end tableCapacityFor

  private def filledLongArray(size: Int, value: Long): Array[Long] =
    val arr = new Array[Long](size)
    java.util.Arrays.fill(arr, value)
    arr
  end filledLongArray

  private def filledIntArray(size: Int, value: Int): Array[Int] =
    val arr = new Array[Int](size)
    java.util.Arrays.fill(arr, value)
    arr
  end filledIntArray

  private final class FingerprintHashSet(initialCapacity: Int):
    private var table: Array[Long] =
      filledLongArray(initialCapacity, EmptyFingerprintSlot)
    private var mask: Int      = initialCapacity - 1
    private var threshold: Int = initialCapacity >>> 1
    private var _size: Int     = 0

    def size: Int        = _size
    def isEmpty: Boolean = _size == 0

    def add(key: Long): Boolean =
      var slot    = mixFingerprint(key) & mask
      var current = table(slot)
      while current != EmptyFingerprintSlot do
        if current == key then return false
        slot = (slot + 1) & mask
        current = table(slot)
      end while
      table(slot) = key
      _size += 1
      if _size >= threshold then rehash()
      true
    end add

    def contains(key: Long): Boolean =
      var slot    = mixFingerprint(key) & mask
      var current = table(slot)
      while current != EmptyFingerprintSlot do
        if current == key then return true
        slot = (slot + 1) & mask
        current = table(slot)
      end while
      false
    end contains

    def foreach(f: Long => Unit): Unit =
      val arr = table
      var i   = 0
      while i < arr.length do
        val k = arr(i)
        if k != EmptyFingerprintSlot then f(k)
        i += 1
      end while
    end foreach

    private def rehash(): Unit =
      val oldTable    = table
      val newCapacity = oldTable.length << 1
      val newTable    = filledLongArray(newCapacity, EmptyFingerprintSlot)
      val newMask     = newCapacity - 1
      var i           = 0
      while i < oldTable.length do
        val k = oldTable(i)
        if k != EmptyFingerprintSlot then
          var slot = mixFingerprint(k) & newMask
          while newTable(slot) != EmptyFingerprintSlot do
            slot = (slot + 1) & newMask
          end while
          newTable(slot) = k
        end if
        i += 1
      end while
      table = newTable
      mask = newMask
      threshold = newCapacity >>> 1
    end rehash
  end FingerprintHashSet

  private final class MatchedFingerprintIndex(initialCapacity: Int):
    private var keys: Array[Long] =
      filledLongArray(initialCapacity, EmptyFingerprintSlot)
    private var ids: Array[Int] = new Array[Int](initialCapacity)
    private var mask: Int       = initialCapacity - 1
    private var threshold: Int  = initialCapacity >>> 1
    private var _size: Int      = 0

    def size: Int        = _size
    def isEmpty: Boolean = _size == 0

    def putIfAbsent(key: Long): Int =
      var slot    = mixFingerprint(key) & mask
      var current = keys(slot)
      while current != EmptyFingerprintSlot do
        if current == key then return ids(slot)
        slot = (slot + 1) & mask
        current = keys(slot)
      end while
      val assignedId = _size
      keys(slot) = key
      ids(slot) = assignedId
      _size += 1
      if _size >= threshold then rehash()
      assignedId
    end putIfAbsent

    def getOrMinusOne(key: Long): Int =
      var slot    = mixFingerprint(key) & mask
      var current = keys(slot)
      while current != EmptyFingerprintSlot do
        if current == key then return ids(slot)
        slot = (slot + 1) & mask
        current = keys(slot)
      end while
      -1
    end getOrMinusOne

    private def rehash(): Unit =
      val oldKeys     = keys
      val oldIds      = ids
      val newCapacity = oldKeys.length << 1
      val newKeys     = filledLongArray(newCapacity, EmptyFingerprintSlot)
      val newIds      = new Array[Int](newCapacity)
      val newMask     = newCapacity - 1
      var i           = 0
      while i < oldKeys.length do
        val k = oldKeys(i)
        if k != EmptyFingerprintSlot then
          var slot = mixFingerprint(k) & newMask
          while newKeys(slot) != EmptyFingerprintSlot do
            slot = (slot + 1) & newMask
          end while
          newKeys(slot) = k
          newIds(slot) = oldIds(i)
        end if
        i += 1
      end while
      keys = newKeys
      ids = newIds
      mask = newMask
      threshold = newCapacity >>> 1
    end rehash
  end MatchedFingerprintIndex

  private final class PackedOccurrences(
      matchCount: Int,
      initialLocCapacity: Int
  ):
    def this(matchCount: Int) = this(matchCount, math.max(16, matchCount))

    val heads: Array[Int]       = filledIntArray(matchCount, -1)
    var packedLocs: Array[Long] =
      new Array[Long](math.max(16, initialLocCapacity))
    var nexts: Array[Int] = new Array[Int](packedLocs.length)
    var count: Int        = 0

    def add(matchId: Int, fileId: Int, startOffset: Int): Unit =
      addPacked(matchId, (fileId.toLong << 32) | (startOffset & 0xffffffffL))

    def addPacked(matchId: Int, packedLoc: Long): Unit =
      if count == packedLocs.length then
        val newLength = packedLocs.length << 1
        packedLocs = java.util.Arrays.copyOf(packedLocs, newLength)
        nexts = java.util.Arrays.copyOf(nexts, newLength)
      end if
      packedLocs(count) = packedLoc
      nexts(count) = heads(matchId)
      heads(matchId) = count
      count += 1
    end addPacked
  end PackedOccurrences

  private final class LongBuffer(initialCapacity: Int):
    var values: Array[Long] = new Array[Long](initialCapacity)
    var size: Int           = 0

    def add(value: Long): Unit =
      if size == values.length then
        values = java.util.Arrays.copyOf(values, values.length << 1)
      end if
      values(size) = value
      size += 1
    end add
  end LongBuffer

  private final class LongPairBuffer(initialCapacity: Int):
    var fps: Array[Long]        = new Array[Long](initialCapacity)
    var packedLocs: Array[Long] = new Array[Long](initialCapacity)
    var size: Int               = 0

    def add(fp: Long, packedLoc: Long): Unit =
      if size == fps.length then
        val newLength = fps.length << 1
        fps = java.util.Arrays.copyOf(fps, newLength)
        packedLocs = java.util.Arrays.copyOf(packedLocs, newLength)
      end if
      fps(size) = fp
      packedLocs(size) = packedLoc
      size += 1
    end add
  end LongPairBuffer

  private final class EligibleRanges(
      val fileIds: Array[Int],
      val starts: Array[Int],
      val lastStartOffsets: Array[Int],
      val rangeCount: Int,
      val totalWindows: Long
  )

  private trait InternalMatchAnalysis[Path, Element]
      extends MatchAnalysis[Path, Element]:
    def recoverResidualAllSidesMatchesForSide(
        targetSideIndex: Int,
        initialUnmatchedForTarget: Map[Path, Diet[Int]],
        minimumRunSize: Int
    ): Set[Match.AllSides[Section[Element]]]
  end InternalMatchAnalysis

  /** Analyse matches between the sources of {@code base}, {@code left} and
    * {@code right}.
    *
    * @param baseSources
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
    *   A [[MatchAnalysis]] that contains a breakdown into [[GenericMatch]]
    *   instances.
    */
  def emptyInContextOf[Path, Element: {Eq, Funnel}](
      baseSources: Sources[Path, Element],
      leftSources: Sources[Path, Element],
      rightSources: Sources[Path, Element]
  )(configuration: AbstractConfiguration)(using
      hashFunction: HashFunction
  ): MatchAnalysis[Path, Element] =
    emptyInternalInContextOf(baseSources, leftSources, rightSources)(
      configuration
    )

  private def emptyInternalInContextOf[Path, Element: {Eq, Funnel}](
      baseSources: Sources[Path, Element],
      leftSources: Sources[Path, Element],
      rightSources: Sources[Path, Element]
  )(configuration: AbstractConfiguration)(using
      hashFunction: HashFunction
  ): InternalMatchAnalysis[Path, Element] =
    // Yes, this entire method could be moved into `AbstractConfiguration`, but
    // the level of indentation of quite a lot of code would be increased.
    // Anyway, it's only configuration, after all - performing the analysis
    // belongs to the companion object for `MatchAnalysis`.
    import configuration.*

    val newline = "\n"

    val baseSizesByPath = baseSources.filesByPath.map { case (path, file) =>
      path -> file.size
    }

    logger.debug(
      s"Analysis considering base paths:\n\n${baseSizesByPath.mkString(newline)}\n"
    )

    val leftSizesByPath = leftSources.filesByPath.map { case (path, file) =>
      path -> file.size
    }

    logger.debug(
      s"Analysis considering left paths:\n\n${leftSizesByPath.mkString(newline)}\n"
    )

    val rightSizesByPath = rightSources.filesByPath.map { case (path, file) =>
      path -> file.size
    }

    logger.debug(
      s"Analysis considering right paths:\n\n${rightSizesByPath.mkString(newline)}\n"
    )

    val fileSizes = SortedMultiSet.from(
      baseSizesByPath.values ++ leftSizesByPath.values ++ rightSizesByPath.values
    )

    val potentialEntireFileMatchSizesInAscendingOrder =
      fileSizes.occurrences.collect {
        case (size, count) if 1 < count => size
      }.toVector

    val totalContentSize = fileSizes.sum

    val minimumNonEmptyFileSizeAcrossAllFilesOverAllSides =
      fileSizes.dropWhile(0 == _).headOption.getOrElse(0)

    // The penultimate largest file size from the three sides is the largest
    // potential match size - because a match has to span at least two sides.
    val maximumPossibleMatchSize =
      Seq(
        baseSizesByPath.values.maxOption,
        leftSizesByPath.values.maxOption,
        rightSizesByPath.values.maxOption
      ).flatten
        .sorted(using Ordering[Int].reverse)
        .take(2)
        .lastOption
        .getOrElse(0)

    def thresholdSizeForMatching(fileSize: Int) =
      (thresholdSizeFractionForMatching * fileSize).floor.toInt

    // This is the minimum window size that would be allowed in *some* file
    // across the sources.
    val minimumWindowSizeAcrossAllFilesOverAllSides =
      maximumPossibleMatchSize min (minimumMatchSize max thresholdSizeForMatching(
        minimumNonEmptyFileSizeAcrossAllFilesOverAllSides
      ))

    val maximumFileSizeAcrossAllFilesOverAllSides =
      fileSizes.lastOption.getOrElse(0)

    // This is the minimum window size that would be allowed in *all* files
    // across the sources.
    val minimumSureFireWindowSizeAcrossAllFilesOverAllSides =
      maximumPossibleMatchSize min (minimumMatchSize max thresholdSizeForMatching(
        maximumFileSizeAcrossAllFilesOverAllSides
      ))

    logger.debug(
      s"Minimum match window size across all files over all sides: $minimumWindowSizeAcrossAllFilesOverAllSides."
    )
    logger.debug(
      s"Minimum sure-fire match window size across all files over all sides: $minimumSureFireWindowSizeAcrossAllFilesOverAllSides."
    )
    logger.debug(
      s"Maximum match window size across all files over all sides: $maximumPossibleMatchSize."
    )
    logger.debug(
      s"File sizes across all files over all sides: $fileSizes."
    )

    assume(
      minimumWindowSizeAcrossAllFilesOverAllSides <= minimumSureFireWindowSizeAcrossAllFilesOverAllSides
    )
    assume(
      minimumSureFireWindowSizeAcrossAllFilesOverAllSides <= maximumPossibleMatchSize
    )

    type PairwiseMatch = Match.BaseAndLeft[Section[Element]] |
      Match.BaseAndRight[Section[Element]] |
      Match.LeftAndRight[Section[Element]]

    type DependentMatchType[MatchType <: GenericMatch[Element]] =
      MatchType match
        case GenericMatch[Element] => GenericMatch[Element]
        case PairwiseMatch         => PairwiseMatch

    type SectionsSeen = com.sageserpent.kineticmerge.core.SectionsSeen[Element]

    type FingerprintedInclusions = Diet[Int]

    val tiebreakContentSamplingLimit = 5

    val elementEq: Eq[Element]         = summon[Eq[Element]]
    val elementFunnel: Funnel[Element] = summon[Funnel[Element]]

    final class PrecomputedSide(
        val sources: Sources[Path, Element],
        val paths: IndexedSeq[Path],
        val fileSizes: Array[Int],
        val contents: Array[IndexedSeq[Element]],
        val prefixHashes: Array[RollingHash.PrefixHashes]
    ):
      val fileCount: Int                       = paths.size
      lazy val fileIndexByPath: Map[Path, Int] = paths.zipWithIndex.toMap
    end PrecomputedSide

    def precomputeSide(
        sources: Sources[Path, Element]
    ): PrecomputedSide =
      val use32BitHashes = hashFunction.bits <= 32

      def prefixHashesFor(
          content: IndexedSeq[Element]
      ): RollingHash.PrefixHashes =
        val size    = content.size
        val builder = new RollingHash.PrefixHashes.Builder(size)
        var index   = 0
        while index < size do
          val hashCode = hashFunction
            .newHasher()
            .putObject(content(index), elementFunnel)
            .hash()
          if use32BitHashes then builder.pushInt(hashCode.asInt())
          else
            builder.pushResidue(
              RollingHash.reduceLongModPrime(hashCode.asLong())
            )
          end if
          index += 1
        end while
        builder.result()
      end prefixHashesFor

      val entries   = sources.filesByPath.toVector
      val fileCount = entries.size
      val paths     = entries.map(_._1)
      val fileSizes = new Array[Int](fileCount)
      val contents  = new Array[IndexedSeq[Element]](fileCount)
      var i         = 0
      while i < fileCount do
        val file = entries(i)._2
        fileSizes(i) = file.size
        contents(i) = file.content
        i += 1
      end while

      val prefixHashes: Array[RollingHash.PrefixHashes] =
        if totalContentSize >= 4096 then
          (0 until fileCount).par
            .map(idx => prefixHashesFor(contents(idx)))
            .toArray
        else
          val arr = new Array[RollingHash.PrefixHashes](fileCount)
          var j   = 0
          while j < fileCount do
            arr(j) = prefixHashesFor(contents(j))
            j += 1
          end while
          arr
      end prefixHashes

      new PrecomputedSide(sources, paths, fileSizes, contents, prefixHashes)
    end precomputeSide

    val baseSide: PrecomputedSide  = precomputeSide(baseSources)
    val leftSide: PrecomputedSide  = precomputeSide(leftSources)
    val rightSide: PrecomputedSide = precomputeSide(rightSources)

    extension (message: String)
      def labelled: String =
        if configuration.label.nonEmpty then
          s"${configuration.label} - ${message.headOption.fold(ifEmpty = message)(_.toLower +: message.tail)}"
        else message
    end extension

    object MatchesAndTheirSections:
      lazy val empty: MatchesAndTheirSections = MatchesAndTheirSections(
        baseSectionsByPath = Map.empty,
        leftSectionsByPath = Map.empty,
        rightSectionsByPath = Map.empty,
        sectionsAndTheirMatches = MultiDict.empty,
        baseFingerprintedInclusionsByPath =
          fingerprintedInclusionsByPath(baseSources),
        leftFingerprintedInclusionsByPath =
          fingerprintedInclusionsByPath(leftSources),
        rightFingerprintedInclusionsByPath =
          fingerprintedInclusionsByPath(rightSources)
      )

      extension (aMatch: GenericMatch[Element])
        def slice(relativeStartOffset: Int, size: Int): GenericMatch[Element] =
          aMatch match
            case Match.AllSides(baseSection, leftSection, rightSection) =>
              Match.AllSides(
                sectionSlice(
                  baseSources,
                  baseSection
                )(relativeStartOffset, size),
                sectionSlice(
                  leftSources,
                  leftSection
                )(relativeStartOffset, size),
                sectionSlice(
                  rightSources,
                  rightSection
                )(relativeStartOffset, size)
              )
            case Match.BaseAndLeft(baseSection, leftSection) =>
              Match.BaseAndLeft(
                sectionSlice(
                  baseSources,
                  baseSection
                )(relativeStartOffset, size),
                sectionSlice(
                  leftSources,
                  leftSection
                )(relativeStartOffset, size)
              )
            case Match.BaseAndRight(baseSection, rightSection) =>
              Match.BaseAndRight(
                sectionSlice(
                  baseSources,
                  baseSection
                )(relativeStartOffset, size),
                sectionSlice(
                  rightSources,
                  rightSection
                )(relativeStartOffset, size)
              )
            case Match.LeftAndRight(leftSection, rightSection) =>
              Match.LeftAndRight(
                sectionSlice(
                  leftSources,
                  leftSection
                )(relativeStartOffset, size),
                sectionSlice(
                  rightSources,
                  rightSection
                )(relativeStartOffset, size)
              )

        def stableOrderingKey: (
            Option[(Int, Int, Int)],
            Option[(Int, Int, Int)],
            Option[(Int, Int, Int)]
        ) =
          def stableOrderingKey(sources: Sources[Path, Element])(
              section: Section[Element]
          ) = (
            sources.pathFor(section).hashCode,
            section.startOffset,
            section.size
          )

          (
            aMatch.baseContribution.map(
              stableOrderingKey(baseSources)(_)
            ),
            aMatch.leftContribution.map(
              stableOrderingKey(leftSources)(_)
            ),
            aMatch.rightContribution.map(
              stableOrderingKey(rightSources)(_)
            )
          )
        end stableOrderingKey
      end extension

      def sectionSlice(
          sources: Sources[Path, Element],
          section: Section[Element]
      )(
          relativeStartOffset: Int,
          size: Int
      ): Section[Element] =
        sources.section(sources.pathFor(section))(
          section.startOffset + relativeStartOffset,
          size
        )

      given Ordering[BiteEdge] = Ordering.fromLessThan {
        case (
              BiteEdge.Start(startOffset),
              BiteEdge.End(onePastEndOffset)
            ) =>
          // Bites should have positive width, so that way a start comes
          // strictly before the end of its bite.
          startOffset < onePastEndOffset
        case (
              BiteEdge.End(onePastEndOffset),
              BiteEdge.Start(startOffset)
            ) =>
          // If two bites abut, then the end position of the preceding bite
          // will be equal to the start position of the following bite.
          onePastEndOffset <= startOffset
        case (
              BiteEdge.Start(firstStartOffset),
              BiteEdge.Start(secondStartOffset)
            ) =>
          // Bites should have positive width, so this is a strict equality.
          firstStartOffset < secondStartOffset
        case (
              BiteEdge.End(firstOnePastEndOffset),
              BiteEdge.End(secondOnePastEndOffset)
            ) =>
          // Bites should have positive width, so this is a strict equality.
          firstOnePastEndOffset < secondOnePastEndOffset
      }

      private def fingerprintedInclusionsByPath(
          sources: Sources[Path, Element]
      ): Map[Path, FingerprintedInclusions] = sources.filesByPath.collect {
        case (path, file) if 0 < file.size =>
          // To start with, any non-empty file is completely covered by one
          // fingerprinted inclusion.
          path -> Diet.fromRange(
            CatsInclusiveRange(start = 0, end = file.size - 1)
          )
      }

      private def knockOutFromFingerprintedInclusions(
          sources: Sources[Path, Element],
          fingerprintedInclusionsByPath: Map[Path, FingerprintedInclusions]
      )(
          knockedOut: Section[Element]
      ): Map[Path, FingerprintedInclusions] =
        val path = sources.pathFor(knockedOut)

        fingerprintedInclusionsByPath.updatedWith(path)(
          _.map(
            _.removeRange(
              CatsInclusiveRange(
                start = knockedOut.startOffset,
                end = knockedOut.onePastEndOffset - 1
              )
            )
          )
        )
      end knockOutFromFingerprintedInclusions

      private def reinstateInFingerprintedInclusions(
          sources: Sources[Path, Element],
          fingerprintedInclusionsByPath: Map[Path, FingerprintedInclusions]
      )(
          reinstated: Section[Element]
      ): Map[Path, FingerprintedInclusions] =
        val path = sources.pathFor(reinstated)

        fingerprintedInclusionsByPath.updatedWith(path)(
          _.map(
            _.addRange(
              CatsInclusiveRange(
                start = reinstated.startOffset,
                end = reinstated.onePastEndOffset - 1
              )
            )
          )
        )
      end reinstateInFingerprintedInclusions

      private final def withAllMatches(
          matchesAndTheirSections: MatchesAndTheirSections,
          looseExclusiveUpperBoundOnMaximumMatchSize: Int
      )(using
          progressRecordingSession: ProgressRecordingSession,
          matchSearchingContext: MatchSearchingContext
      ): MatchesAndTheirSections =
        import matchSearchingContext.*

        // Essentially a binary chop algorithm, but using
        // `fallbackImprovedState` to track the best solution.
        @tailrec
        def keepTryingToImproveThis(
            bestMatchSize: Int,
            looseExclusiveUpperBoundOnMaximumMatchSize: Int,
            guessAtOptimalMatchSize: Option[Int],
            fallbackImprovedState: MatchesAndTheirSections,
            pathInclusions: PathInclusions
        ): MatchesAndTheirSections =
          require(
            bestMatchSize < looseExclusiveUpperBoundOnMaximumMatchSize
          )

          guessAtOptimalMatchSize.foreach(guess =>
            require(looseExclusiveUpperBoundOnMaximumMatchSize > guess)
          )

          if 1 + bestMatchSize < looseExclusiveUpperBoundOnMaximumMatchSize
          then
            // There is at least one candidate window size greater than
            // `bestMatchSize`...
            val candidateWindowSize = guessAtOptimalMatchSize
              .getOrElse {
                val potentialEntireFileMatchSize =
                  val potentialMatchSizeIndex =
                    potentialEntireFileMatchSizesInAscendingOrder
                      .search(looseExclusiveUpperBoundOnMaximumMatchSize)
                      .insertionPoint - 1

                  Option
                    .when(0 <= potentialMatchSizeIndex)(
                      potentialEntireFileMatchSizesInAscendingOrder(
                        potentialMatchSizeIndex
                      )
                    )
                    .filter(_ >= bestMatchSize)
                end potentialEntireFileMatchSize

                val bisectedSize =
                  (bestMatchSize + looseExclusiveUpperBoundOnMaximumMatchSize) / 2
                potentialEntireFileMatchSize.fold(ifEmpty = bisectedSize)(
                  _ max bisectedSize
                )
              }

            val MatchingResult(
              stateAfterTryingCandidate,
              numberOfMatchesForTheGivenWindowSize,
              estimatedWindowSizeForOptimalMatch,
              pathInclusionsAfterTryingCandidate
            ) = matchesAndTheirSections.matchesForWindowSize(
              candidateWindowSize,
              pathInclusions,
              thresholdSize,
              discoveryMode
            )

            estimatedWindowSizeForOptimalMatch match
              case None =>
                // Failed to improve the match size, try again with the
                // contracted upper bound.
                keepTryingToImproveThis(
                  bestMatchSize = bestMatchSize,
                  looseExclusiveUpperBoundOnMaximumMatchSize =
                    candidateWindowSize,
                  guessAtOptimalMatchSize = None,
                  fallbackImprovedState = fallbackImprovedState,
                  pathInclusions = pathInclusions
                )
              case Some(estimate)
                  if estimate == candidateWindowSize || 1 == numberOfMatchesForTheGivenWindowSize =>
                // Found the optimal solution; try searching for the next
                // lowest optimal size. NOTE: this won't pick up multiple
                // distinct optimal matches, see below.
                logger.debug(
                  s"Search has found an optimal match at window size: $candidateWindowSize, number of matches is: $numberOfMatchesForTheGivenWindowSize, restarting search to look for smaller matches."
                )
                progressRecordingSession.upTo(candidateWindowSize)
                withAllMatches(
                  stateAfterTryingCandidate,
                  looseExclusiveUpperBoundOnMaximumMatchSize =
                    candidateWindowSize
                )
              case Some(estimate) =>
                // We have an improvement, move the lower bound up and note
                // the improved state.

                if looseExclusiveUpperBoundOnMaximumMatchSize > estimate then
                  logger.debug(
                    s"Search has found an improved match at window size: $candidateWindowSize, number of matches is: $numberOfMatchesForTheGivenWindowSize, looking for a more optimal match with estimated window size of: $estimate."
                  )
                  keepTryingToImproveThis(
                    bestMatchSize = candidateWindowSize,
                    looseExclusiveUpperBoundOnMaximumMatchSize,
                    guessAtOptimalMatchSize = Some(estimate),
                    fallbackImprovedState = stateAfterTryingCandidate,
                    pathInclusions = pathInclusionsAfterTryingCandidate
                  )
                else
                  logger.debug(
                    s"Search has found an improved match at window size: $candidateWindowSize, number of matches is: $numberOfMatchesForTheGivenWindowSize, looking for a more optimal match."
                  )
                  keepTryingToImproveThis(
                    bestMatchSize = candidateWindowSize,
                    looseExclusiveUpperBoundOnMaximumMatchSize,
                    guessAtOptimalMatchSize = None,
                    fallbackImprovedState = stateAfterTryingCandidate,
                    pathInclusions = pathInclusionsAfterTryingCandidate
                  )
                end if
            end match
          else if minimumMatchSizeConsidered == looseExclusiveUpperBoundOnMaximumMatchSize
          then
            // There is nowhere left to search.
            logger.debug(
              s"Search for matches whose size is no less than: $minimumMatchSizeConsidered has terminated; results are:\n${pprintCustomised(fallbackImprovedState)}"
            )
            progressRecordingSession.upTo(minimumMatchSizeConsidered)
            fallbackImprovedState
          else
            // The optimal matches are in the fallback improved state; try
            // searching for the next lowest optimal size. This is necessary
            // as we may have *multiple* distinct optimal matches at a given
            // window size.
            logger.debug(
              s"Search has found optimal matches at window size: $bestMatchSize, restarting search to look for smaller matches."
            )
            progressRecordingSession.upTo(bestMatchSize)
            withAllMatches(
              fallbackImprovedState,
              looseExclusiveUpperBoundOnMaximumMatchSize = bestMatchSize
            )
          end if
        end keepTryingToImproveThis

        keepTryingToImproveThis(
          bestMatchSize = minimumMatchSizeConsidered - 1,
          looseExclusiveUpperBoundOnMaximumMatchSize,
          guessAtOptimalMatchSize = None,
          fallbackImprovedState = matchesAndTheirSections,
          pathInclusions = PathInclusions.all
        )
      end withAllMatches

      // NOTE: this is partially applied in the class so that it means: "is
      // there anything on the given side that subsumes `section`".
      private def subsumes(
          side: Sources[Path, Element],
          sectionsByPath: Map[Path, SectionsSeen]
      )(section: Section[Element]): Boolean =
        sectionsByPath
          .get(side.pathFor(section))
          .fold(ifEmpty = false)(
            _.existsStrictlyIncluding(
              section.startOffset,
              section.onePastEndOffset
            )(_ => true)
          )
      end subsumes

      private def subsumingPairwiseMatchesIncludingTriviallySubsuming(
          sectionsAndTheirMatches: MatchedSections[Element]
      )(
          side: Sources[Path, Element],
          sectionsByPath: Map[Path, SectionsSeen]
      )(section: Section[Element]): Set[PairwiseMatch] =
        subsumingMatches(sectionsAndTheirMatches)(
          side,
          sectionsByPath
        )(section, includeTrivialSubsumption = true)
          .collect {
            case baseAndLeft: Match.BaseAndLeft[Section[Element]] =>
              baseAndLeft: PairwiseMatch
            case baseAndRight: Match.BaseAndRight[Section[Element]] =>
              baseAndRight: PairwiseMatch
            case leftAndRight: Match.LeftAndRight[Section[Element]] =>
              leftAndRight: PairwiseMatch
          }
      end subsumingPairwiseMatchesIncludingTriviallySubsuming

      private def subsumingMatches(
          sectionsAndTheirMatches: MatchedSections[Element]
      )(
          side: Sources[Path, Element],
          sectionsByPath: Map[Path, SectionsSeen]
      )(
          section: Section[Element],
          includeTrivialSubsumption: Boolean
      ): Set[GenericMatch[Element]] =
        val trivialSubsumptionSize = section.size

        sectionsByPath
          .get(side.pathFor(section))
          .fold(ifEmpty = Set.empty)(
            _.filterIncludes(section.closedOpenInterval)
              // NOTE: convert to a set at this point as we expect sections to
              // be duplicated when involved in ambiguous matches.
              .toSet
              .filter(
                includeTrivialSubsumption || trivialSubsumptionSize < _.size
              )
              .flatMap(sectionsAndTheirMatches.get)
          )
      end subsumingMatches

      // NOTE: this is partially applied in the class so that it means: "is
      // there anything on the given side that overlaps or is subsumed by
      // `section`".
      private def overlapsOrIsSubsumedBy(
          side: Sources[Path, Element],
          sectionsByPath: Map[Path, SectionsSeen]
      )(section: Section[Element]): Boolean =
        sectionsByPath
          .get(side.pathFor(section))
          .fold(ifEmpty = false)(
            _.existsOverlapsOrIsSubsumedBy(
              section.startOffset,
              section.onePastEndOffset
            )
          )
      end overlapsOrIsSubsumedBy

      private def including(
          side: Sources[Path, Element],
          sectionsByPath: Map[Path, SectionsSeen]
      )(
          section: Section[Element]
      ): Map[Path, SectionsSeen] =
        sectionsByPath.updatedWith(
          side.pathFor(section)
        ) {
          case Some(sections) =>
            // Allow the same section to be added more than once, on behalf of
            // ambiguous matches.
            Some(sections + section)
          case None =>
            Some(SectionsSeen.empty[Element] + section)
        }
      end including

      private def excluding(
          side: Sources[Path, Element],
          sectionsByPath: Map[Path, SectionsSeen]
      )(
          section: Section[Element]
      ): Map[Path, SectionsSeen] =
        sectionsByPath.updatedWith(
          side.pathFor(section)
        ) {
          case Some(sections) =>
            // Allow the same section to be removed more than once, on behalf of
            // ambiguous matches.
            val withoutSection = sections - section
            Option.unless(withoutSection.isEmpty)(withoutSection)
          case None => None
        }
      end excluding

      // When the window size used to calculate matches is lower than the
      // optimal match size, overlapping matches will be made that cover the
      // elements of the optimal match. Estimate the size of the optimal match
      // by coalescing the overlaps.
      private def estimateOptimalMatchSize(
          matches: collection.Set[GenericMatch[Element]]
      ): Option[Int] =
        val (baseSections, leftSections, rightSections) = matches.toSeq.map {
          case Match.AllSides(baseSection, leftSection, rightSection) =>
            (Some(baseSection), Some(leftSection), Some(rightSection))
          case Match.BaseAndLeft(baseSection, leftSection) =>
            (Some(baseSection), Some(leftSection), None)
          case Match.BaseAndRight(baseSection, rightSection) =>
            (Some(baseSection), None, Some(rightSection))
          case Match.LeftAndRight(leftSection, rightSection) =>
            (None, Some(leftSection), Some(rightSection))

        }.unzip3

        def sectionsGroupedByPathAndSorted(
            sources: Sources[Path, Element],
            sections: Seq[Section[Element]]
        ) =
          sections
            .groupBy(sources.pathFor)
            .map((_, sharingTheSamePath) =>
              sharingTheSamePath.sortBy(_.startOffset)
            )

        val sectionGroupsForAllPathsAcrossAllSides =
          sectionsGroupedByPathAndSorted(
            baseSources,
            baseSections.flatten
          ) ++ sectionsGroupedByPathAndSorted(
            leftSources,
            leftSections.flatten
          ) ++ sectionsGroupedByPathAndSorted(
            rightSources,
            rightSections.flatten
          )

        sectionGroupsForAllPathsAcrossAllSides
          .flatMap(maximumSizeOfCoalescedSections)
          .maxOption
      end estimateOptimalMatchSize

      // Coalesces runs of overlapping sections together and reports the size of
      // the largest coalescence.
      private def maximumSizeOfCoalescedSections(
          sectionsInOrderOfStartOffset: Seq[Section[Element]]
      ): Option[Int] =
        case class PutativeCoalescence(
            startOffset: Int,
            onePastEndOffset: Int
        )

        @tailrec
        def maximumSizeOfCoalescedSections(
            sections: Seq[Section[Element]],
            putativeCoalescence: Option[PutativeCoalescence],
            partialResult: Option[Int]
        ): Option[Int] =
          if sections.isEmpty then
            (partialResult ++ putativeCoalescence.map {
              case PutativeCoalescence(startOffset, onePastEndIndex) =>
                onePastEndIndex - startOffset
            }).maxOption
          else
            val head = sections.head

            putativeCoalescence match
              case Some(
                    PutativeCoalescence(startOffset, onePastEndOffset)
                  ) =>
                assume(head.startOffset >= startOffset)

                if head.startOffset > onePastEndOffset then
                  // The head section neither overlaps nor abuts the
                  // putative coalescence, so tally the size of the now
                  // finalised coalescence and start a new one that
                  // encompasses just the head section.
                  val size = onePastEndOffset - startOffset

                  maximumSizeOfCoalescedSections(
                    sections.tail,
                    putativeCoalescence = Some(
                      PutativeCoalescence(
                        head.startOffset,
                        head.onePastEndOffset
                      )
                    ),
                    partialResult =
                      partialResult.map(_ max size).orElse(Some(size))
                  )
                else
                  // The head section extends the putative coalescence.
                  maximumSizeOfCoalescedSections(
                    sections.tail,
                    putativeCoalescence = Some(
                      PutativeCoalescence(
                        startOffset,
                        head.onePastEndOffset max onePastEndOffset
                      )
                    ),
                    partialResult = partialResult
                  )
                end if

              case None =>
                // Start a new putative coalescence that encompasses just
                // the head section.
                maximumSizeOfCoalescedSections(
                  sections.tail,
                  putativeCoalescence = Some(
                    PutativeCoalescence(
                      head.startOffset,
                      head.onePastEndOffset
                    )
                  ),
                  partialResult = partialResult
                )
            end match
          end if
        end maximumSizeOfCoalescedSections

        maximumSizeOfCoalescedSections(
          sectionsInOrderOfStartOffset,
          putativeCoalescence = None,
          partialResult = None
        )
      end maximumSizeOfCoalescedSections

      private def fragmentsOf[MatchType <: GenericMatch[Element]](
          matchesToBeEaten: MultiDict[
            MatchType,
            (Match[Section[Element]], BiteEdge, BiteEdge)
          ]
      ): Set[DependentMatchType[MatchType]] =
        matchesToBeEaten.sets.flatMap { case (matchBeingBittenInto, bites) =>
          val matchesBySortedBiteEdge = SortedMultiDict.from(bites.flatMap {
            case (bitingMatch, biteStart, biteEnd) =>
              Seq(biteStart -> bitingMatch, biteEnd -> bitingMatch)
          })

          val sortedBiteEdges = matchesBySortedBiteEdge.keySet

          val fragmentsFromMatch =
            sortedBiteEdges.eatIntoMatch(
              matchBeingBittenInto,
              matchesBySortedBiteEdge
            )

          logger.debug(
            s"Eating into match:\n${pprintCustomised(matchBeingBittenInto)} on behalf of matches:\n${pprintCustomised(bites)}, resulting in fragments:\n${pprintCustomised(fragmentsFromMatch)}"
          )

          fragmentsFromMatch
        }.toSet

      // There are contracts buried in the implementation that require the bite
      // edges to be sorted in terms of their offsets and not exceed the
      // boundaries of the match's sections.
      extension (biteEdges: collection.Set[BiteEdge])
        private def eatIntoMatch[MatchType <: GenericMatch[Element]](
            aMatch: MatchType,
            matchesByBiteEdge: collection.MultiDict[
              BiteEdge,
              GenericMatch[Element]
            ]
        ): Vector[DependentMatchType[MatchType]] =
          // NOTE: here we work with zero-relative offsets from the start of the
          // meal, thus we can work directly with the offsets from the bite
          // edges.

          trait FragmentFactory:
            def apply(
                mealStartOffsetRelativeToMeal: Int,
                size: Int
            ): DependentMatchType[MatchType]
          end FragmentFactory

          val (sectionSize: Int, fragmentFactory: FragmentFactory) =
            aMatch match
              case Match.AllSides(baseSection, leftSection, rightSection) =>
                (
                  baseSection.size,
                  new FragmentFactory:
                    override def apply(
                        mealStartOffsetRelativeToMeal: Int,
                        size: Int
                    ): DependentMatchType[MatchType] = Match.AllSides(
                      sectionSlice(baseSources, baseSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      ),
                      sectionSlice(leftSources, leftSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      ),
                      sectionSlice(rightSources, rightSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      )
                    )
                )
              case Match.BaseAndLeft(baseSection, leftSection) =>
                (
                  baseSection.size,
                  new FragmentFactory:
                    override def apply(
                        mealStartOffsetRelativeToMeal: Int,
                        size: Int
                    ): DependentMatchType[MatchType] = Match.BaseAndLeft(
                      sectionSlice(baseSources, baseSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      ),
                      sectionSlice(leftSources, leftSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      )
                    )
                )
              case Match.BaseAndRight(baseSection, rightSection) =>
                (
                  baseSection.size,
                  new FragmentFactory:
                    override def apply(
                        mealStartOffsetRelativeToMeal: Int,
                        size: Int
                    ): DependentMatchType[MatchType] = Match.BaseAndRight(
                      sectionSlice(baseSources, baseSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      ),
                      sectionSlice(rightSources, rightSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      )
                    )
                )
              case Match.LeftAndRight(leftSection, rightSection) =>
                (
                  leftSection.size,
                  new FragmentFactory:
                    override def apply(
                        mealStartOffsetRelativeToMeal: Int,
                        size: Int
                    ): DependentMatchType[MatchType] = Match.LeftAndRight(
                      sectionSlice(leftSources, leftSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      ),
                      sectionSlice(rightSources, rightSection)(
                        mealStartOffsetRelativeToMeal,
                        size
                      )
                    )
                )

          case class RecursionState(
              mealStartOffsetRelativeToMeal: Int,
              biteDepth: Int,
              remainingBiteEdges: Seq[BiteEdge],
              fragments: Vector[DependentMatchType[MatchType]]
          ):
            @tailrec
            final def biteEdgeStep: Vector[DependentMatchType[MatchType]] =
              remainingBiteEdges match
                case Seq() =>
                  require(0 == biteDepth)

                  if sectionSize > mealStartOffsetRelativeToMeal then
                    val size = sectionSize - mealStartOffsetRelativeToMeal

                    val fragment =
                      fragmentFactory(mealStartOffsetRelativeToMeal, size)

                    fragments.appended(fragment)
                  else fragments
                  end if

                case Seq(
                      biteEdge @ BiteEdge.Start(startOffsetRelativeToMeal),
                      tail*
                    ) =>
                  require(
                    startOffsetRelativeToMeal >= mealStartOffsetRelativeToMeal
                  )
                  require(sectionSize > startOffsetRelativeToMeal)

                  val matchesFromSucceedingBite =
                    matchesByBiteEdge.get(biteEdge)

                  val updatedFragments =
                    if 0 == biteDepth && startOffsetRelativeToMeal > mealStartOffsetRelativeToMeal
                    then
                      val size =
                        startOffsetRelativeToMeal - mealStartOffsetRelativeToMeal

                      val fragment =
                        fragmentFactory(mealStartOffsetRelativeToMeal, size)

                      fragments.appended(fragment)
                    else fragments

                  this
                    .copy(
                      mealStartOffsetRelativeToMeal = startOffsetRelativeToMeal,
                      biteDepth =
                        // NOTE: have to account for the bites originating
                        // from a *set* of keys into a multi-dictionary. May
                        // have starting bite edge colliding whereas the
                        // balancing ending bite edges are distinct.
                        matchesFromSucceedingBite.size + biteDepth,
                      remainingBiteEdges = tail,
                      fragments = updatedFragments
                    )
                    .biteEdgeStep

                case Seq(
                      biteEdge @ BiteEdge.End(onePastEndOffsetRelativeToMeal),
                      tail*
                    ) =>
                  assume(0 < biteDepth)

                  require(
                    mealStartOffsetRelativeToMeal <= onePastEndOffsetRelativeToMeal
                  )
                  require(onePastEndOffsetRelativeToMeal <= sectionSize)

                  val matchesFromBite = matchesByBiteEdge.get(biteEdge)

                  this
                    .copy(
                      mealStartOffsetRelativeToMeal =
                        onePastEndOffsetRelativeToMeal,
                      biteDepth =
                        // NOTE: have to account for the bites originating
                        // from a *set* of keys into a multi-dictionary. May
                        // have starting bite edge distinct whereas the
                        // balancing ending bite edges collide.
                        biteDepth - matchesFromBite.size,
                      remainingBiteEdges = tail,
                      fragments = fragments
                    )
                    .biteEdgeStep
              end match
            end biteEdgeStep
          end RecursionState

          RecursionState(
            mealStartOffsetRelativeToMeal = 0,
            biteDepth = 0,
            remainingBiteEdges = biteEdges.toSeq,
            fragments = Vector.empty
          ).biteEdgeStep
        end eatIntoMatch

      end extension

      trait PathInclusions:
        def isIncludedOnBase(basePath: Path): Boolean

        def isIncludedOnLeft(leftPath: Path): Boolean

        def isIncludedOnRight(rightPath: Path): Boolean
      end PathInclusions

      enum MatchDiscoveryMode:
        case All, AllSidesOnly, PairwiseOnly
      end MatchDiscoveryMode

      trait MatchSearchingContext:
        val minimumMatchSizeConsidered: Int
        def thresholdSize(fileSize: Int): Int
        def discoveryMode: MatchDiscoveryMode = MatchDiscoveryMode.All
      end MatchSearchingContext

      enum BiteEdge:
        case Start(startOffsetRelativeToMeal: Int)
        case End(onePastEndOffsetRelativeToMeal: Int)
      end BiteEdge

      case class MatchingResult(
          matchesAndTheirSections: MatchesAndTheirSections,
          numberOfMatchesForTheGivenWindowSize: Int,
          estimatedWindowSizeForOptimalMatch: Option[Int],
          pathInclusions: PathInclusions
      )

      object PathInclusions:
        val all: PathInclusions = new PathInclusions:
          override def isIncludedOnBase(
              basePath: Path
          ): Boolean = true

          override def isIncludedOnLeft(
              leftPath: Path
          ): Boolean = true

          override def isIncludedOnRight(
              rightPath: Path
          ): Boolean = true
      end PathInclusions

    end MatchesAndTheirSections

    case class MatchesAndTheirSections(
        baseSectionsByPath: Map[Path, SectionsSeen],
        leftSectionsByPath: Map[Path, SectionsSeen],
        rightSectionsByPath: Map[Path, SectionsSeen],
        sectionsAndTheirMatches: MatchedSections[Element],
        baseFingerprintedInclusionsByPath: Map[Path, FingerprintedInclusions],
        leftFingerprintedInclusionsByPath: Map[Path, FingerprintedInclusions],
        rightFingerprintedInclusionsByPath: Map[Path, FingerprintedInclusions]
    ) extends InternalMatchAnalysis[Path, Element]:
      import MatchesAndTheirSections.*

      override def minimumNonTinyMatchSize: Int =
        minimumWindowSizeAcrossAllFilesOverAllSides

      private val baseSubsumes: Section[Element] => Boolean =
        subsumes(baseSources, baseSectionsByPath)
      private val leftSubsumes: Section[Element] => Boolean =
        subsumes(leftSources, leftSectionsByPath)
      private val rightSubsumes: Section[Element] => Boolean =
        subsumes(rightSources, rightSectionsByPath)
      private val baseOverlapsOrIsSubsumedBy: Section[Element] => Boolean =
        overlapsOrIsSubsumedBy(baseSources, baseSectionsByPath)
      private val leftOverlapsOrIsSubsumedBy: Section[Element] => Boolean =
        overlapsOrIsSubsumedBy(leftSources, leftSectionsByPath)
      private val rightOverlapsOrIsSubsumedBy: Section[Element] => Boolean =
        overlapsOrIsSubsumedBy(rightSources, rightSectionsByPath)
      private val baseIncluding: Section[Element] => Map[Path, SectionsSeen] =
        including(baseSources, baseSectionsByPath)
      private val leftIncluding: Section[Element] => Map[Path, SectionsSeen] =
        including(leftSources, leftSectionsByPath)
      private val rightIncluding: Section[Element] => Map[Path, SectionsSeen] =
        including(rightSources, rightSectionsByPath)
      private val baseExcluding: Section[Element] => Map[Path, SectionsSeen] =
        excluding(baseSources, baseSectionsByPath)
      private val leftExcluding: Section[Element] => Map[Path, SectionsSeen] =
        excluding(leftSources, leftSectionsByPath)
      private val rightExcluding: Section[Element] => Map[Path, SectionsSeen] =
        excluding(rightSources, rightSectionsByPath)
      private val knockOutFromBaseFingerprintedInclusions
          : Section[Element] => Map[Path, FingerprintedInclusions] =
        knockOutFromFingerprintedInclusions(
          baseSources,
          baseFingerprintedInclusionsByPath
        )
      private val knockOutFromLeftFingerprintedInclusions
          : Section[Element] => Map[Path, FingerprintedInclusions] =
        knockOutFromFingerprintedInclusions(
          leftSources,
          leftFingerprintedInclusionsByPath
        )
      private val knockOutFromRightFingerprintedInclusions
          : Section[Element] => Map[Path, FingerprintedInclusions] =
        knockOutFromFingerprintedInclusions(
          rightSources,
          rightFingerprintedInclusionsByPath
        )
      private val reinstateInBaseFingerprintedInclusions
          : Section[Element] => Map[Path, FingerprintedInclusions] =
        reinstateInFingerprintedInclusions(
          baseSources,
          baseFingerprintedInclusionsByPath
        )
      private val reinstateInLeftFingerprintedInclusions
          : Section[Element] => Map[Path, FingerprintedInclusions] =
        reinstateInFingerprintedInclusions(
          leftSources,
          leftFingerprintedInclusionsByPath
        )
      private val reinstateInRightFingerprintedInclusions
          : Section[Element] => Map[Path, FingerprintedInclusions] =
        reinstateInFingerprintedInclusions(
          rightSources,
          rightFingerprintedInclusionsByPath
        )

      def baseSections: Set[Section[Element]] =
        baseSectionsByPath.values.flatMap(_.iterator).toSet

      def leftSections: Set[Section[Element]] =
        leftSectionsByPath.values.flatMap(_.iterator).toSet

      def rightSections: Set[Section[Element]] =
        rightSectionsByPath.values.flatMap(_.iterator).toSet

      def withAllMatchesOfAtLeastTheSureFireWindowSize
          : MatchesAndTheirSections =
        val sessionLabel =
          "All sure-fire matches found so far down to size:".labelled

        val finalSessionLabel =
          "All sure-fire matches found working down from size:".labelled

        if 0 < maximumPossibleMatchSize then
          Using(
            progressRecording.newSession(
              label = sessionLabel,
              maximumProgress = maximumPossibleMatchSize,
              finalLabel = Some(finalSessionLabel)
            )(initialProgress = maximumPossibleMatchSize)
          ) { progressRecordingSession =>
            given MatchSearchingContext =
              new MatchSearchingContext:
                override val minimumMatchSizeConsidered: Int =
                  minimumSureFireWindowSizeAcrossAllFilesOverAllSides
                override def thresholdSize(fileSize: Int): Int =
                  thresholdSizeForMatching(fileSize)

            withAllMatches(
              matchesAndTheirSections = this,
              looseExclusiveUpperBoundOnMaximumMatchSize =
                1 + maximumPossibleMatchSize
            )(using progressRecordingSession)
          }.get
        else this
        end if
      end withAllMatchesOfAtLeastTheSureFireWindowSize

      override def recoverResidualAllSidesMatchesForSide(
          targetSideIndex: Int,
          initialUnmatchedForTarget: Map[Path, FingerprintedInclusions],
          minimumRunSize: Int
      ): Set[Match.AllSides[Section[Element]]] =
        val fullBase =
          MatchesAndTheirSections.empty.baseFingerprintedInclusionsByPath
        val fullLeft =
          MatchesAndTheirSections.empty.leftFingerprintedInclusionsByPath
        val fullRight =
          MatchesAndTheirSections.empty.rightFingerprintedInclusionsByPath

        def makeScratch(
            unmatched: Map[Path, FingerprintedInclusions]
        ): MatchesAndTheirSections =
          targetSideIndex match
            case 0 =>
              MatchesAndTheirSections.empty.copy(
                baseFingerprintedInclusionsByPath = unmatched,
                leftFingerprintedInclusionsByPath = fullLeft,
                rightFingerprintedInclusionsByPath = fullRight
              )
            case 1 =>
              MatchesAndTheirSections.empty.copy(
                baseFingerprintedInclusionsByPath = fullBase,
                leftFingerprintedInclusionsByPath = unmatched,
                rightFingerprintedInclusionsByPath = fullRight
              )
            case _ =>
              MatchesAndTheirSections.empty.copy(
                baseFingerprintedInclusionsByPath = fullBase,
                leftFingerprintedInclusionsByPath = fullLeft,
                rightFingerprintedInclusionsByPath = unmatched
              )

        def extractRemaining(
            state: MatchesAndTheirSections
        ): Map[Path, FingerprintedInclusions] =
          targetSideIndex match
            case 0 => state.baseFingerprintedInclusionsByPath
            case 1 => state.leftFingerprintedInclusionsByPath
            case _ => state.rightFingerprintedInclusionsByPath

        def hasEligibleSpan(
            inclusionsByPath: Map[Path, FingerprintedInclusions]
        ): Boolean =
          inclusionsByPath.valuesIterator.exists(
            _.toIterator.exists(r => r.end - r.start + 1 >= minimumRunSize)
          )

        @tailrec
        def collectResidualMatches(
            unmatched: Map[Path, FingerprintedInclusions],
            accumulated: Set[Match.AllSides[Section[Element]]]
        ): Set[Match.AllSides[Section[Element]]] =
          if minimumRunSize > maximumPossibleMatchSize ||
            !hasEligibleSpan(unmatched)
          then accumulated
          else
            val found =
              given MatchSearchingContext =
                new MatchSearchingContext:
                  override val minimumMatchSizeConsidered: Int =
                    minimumRunSize
                  override def thresholdSize(fileSize: Int): Int =
                    minimumRunSize
                  override def discoveryMode: MatchDiscoveryMode =
                    MatchDiscoveryMode.AllSidesOnly

              Using(
                SilentProgressRecording.newSession(
                  label = "",
                  maximumProgress = maximumPossibleMatchSize,
                  finalLabel = None
                )(initialProgress = maximumPossibleMatchSize)
              ) { progressRecordingSession =>
                withAllMatches(
                  matchesAndTheirSections = makeScratch(unmatched),
                  looseExclusiveUpperBoundOnMaximumMatchSize =
                    1 + maximumPossibleMatchSize
                )(using progressRecordingSession)
              }.get
            end found

            val foundAllSides = found.matches.collect {
              case m: Match.AllSides[Section[Element]] => m
            }

            if foundAllSides.isEmpty then accumulated
            else
              collectResidualMatches(
                extractRemaining(found),
                accumulated union foundAllSides
              )
            end if
        end collectResidualMatches

        collectResidualMatches(initialUnmatchedForTarget, Set.empty)
      end recoverResidualAllSidesMatchesForSide

      def withAllSmallFryMatches: MatchesAndTheirSections =
        if minimumSureFireWindowSizeAcrossAllFilesOverAllSides > minimumWindowSizeAcrossAllFilesOverAllSides
        then
          val maximumSmallFryWindowSize =
            minimumSureFireWindowSizeAcrossAllFilesOverAllSides - 1

          val sessionLabel =
            "All small-fry matches found so far down to size:".labelled

          val finalSessionLabel =
            "All small-fry matches found working down from size:".labelled

          Using(
            progressRecording.newSession(
              label = sessionLabel,
              maximumProgress = maximumSmallFryWindowSize,
              finalLabel = Some(finalSessionLabel)
            )(initialProgress = maximumSmallFryWindowSize)
          ) { progressRecordingSession =>
            withAllSmallFryMatches(maximumSmallFryWindowSize)(using
              progressRecordingSession
            )
          }.get
        else this
      end withAllSmallFryMatches

      def withTinyMatches: MatchesAndTheirSections =
        val minimumTinyMatchSize = 1

        if minimumTinyMatchSize < minimumWindowSizeAcrossAllFilesOverAllSides
        then
          // Pass 1: discover tiny all-sides matches using `this`'s existing
          // `FingerprintedInclusions`, which knocks out existing all-sides
          // matches while intentionally leaving pairwise matches
          // un-knocked-out (consistent with sure-fire and small-fry discovery).
          // That allows tiny all-sides matches subsumed by larger pairwise
          // matches to be found and carved out by `reconcileSubsumingMatches`.
          val emptyWithExistingAllSidesKnockedOut =
            MatchesAndTheirSections.empty.copy(
              baseFingerprintedInclusionsByPath =
                this.baseFingerprintedInclusionsByPath,
              leftFingerprintedInclusionsByPath =
                this.leftFingerprintedInclusionsByPath,
              rightFingerprintedInclusionsByPath =
                this.rightFingerprintedInclusionsByPath
            )

          val sessionLabel =
            "All tiny matches found so far down to size:".labelled

          val finalSessionLabel =
            "All tiny matches found working down from size:".labelled

          val tinyMatches = Using(
            progressRecording.newSession(
              label = sessionLabel,
              maximumProgress = minimumWindowSizeAcrossAllFilesOverAllSides,
              finalLabel = Some(finalSessionLabel)
            )(initialProgress = minimumWindowSizeAcrossAllFilesOverAllSides)
          ) { progressRecordingSession =>
            val withTinyAllSides =
              given MatchSearchingContext =
                new MatchSearchingContext:
                  override val minimumMatchSizeConsidered: Int =
                    minimumTinyMatchSize
                  override def thresholdSize(fileSize: Int): Int =
                    minimumTinyMatchSize
                  override def discoveryMode: MatchDiscoveryMode =
                    MatchDiscoveryMode.AllSidesOnly

              withAllMatches(
                matchesAndTheirSections = emptyWithExistingAllSidesKnockedOut,
                looseExclusiveUpperBoundOnMaximumMatchSize =
                  minimumWindowSizeAcrossAllFilesOverAllSides
              )(using progressRecordingSession)
            end withTinyAllSides

            // Pass 2: discover tiny pairwise matches after knocking out
            // existing pairwise matches (so tiny pairwise matches do not
            // rediscover pieces of larger pairwise matches); any tiny all-sides
            // matches found in Pass 1 are already knocked out in
            // `withTinyAllSides`.
            val withExistingPairwiseAlsoKnockedOut =
              sectionsAndTheirMatches.values.foldLeft(withTinyAllSides) {
                case (
                      partialResult,
                      Match.BaseAndLeft(baseSection, leftSection)
                    ) =>
                  partialResult.copy(
                    baseFingerprintedInclusionsByPath =
                      partialResult.knockOutFromBaseFingerprintedInclusions(
                        baseSection
                      ),
                    leftFingerprintedInclusionsByPath =
                      partialResult.knockOutFromLeftFingerprintedInclusions(
                        leftSection
                      )
                  )
                case (
                      partialResult,
                      Match.BaseAndRight(baseSection, rightSection)
                    ) =>
                  partialResult.copy(
                    baseFingerprintedInclusionsByPath =
                      partialResult.knockOutFromBaseFingerprintedInclusions(
                        baseSection
                      ),
                    rightFingerprintedInclusionsByPath =
                      partialResult.knockOutFromRightFingerprintedInclusions(
                        rightSection
                      )
                  )
                case (
                      partialResult,
                      Match.LeftAndRight(leftSection, rightSection)
                    ) =>
                  partialResult.copy(
                    leftFingerprintedInclusionsByPath =
                      partialResult.knockOutFromLeftFingerprintedInclusions(
                        leftSection
                      ),
                    rightFingerprintedInclusionsByPath =
                      partialResult.knockOutFromRightFingerprintedInclusions(
                        rightSection
                      )
                  )
                case (partialResult, _) => partialResult
              }
            end withExistingPairwiseAlsoKnockedOut

            given MatchSearchingContext =
              new MatchSearchingContext:
                override val minimumMatchSizeConsidered: Int =
                  minimumTinyMatchSize
                override def thresholdSize(fileSize: Int): Int =
                  minimumTinyMatchSize
                override def discoveryMode: MatchDiscoveryMode =
                  MatchDiscoveryMode.PairwiseOnly

            withAllMatches(
              matchesAndTheirSections = withExistingPairwiseAlsoKnockedOut,
              looseExclusiveUpperBoundOnMaximumMatchSize =
                minimumWindowSizeAcrossAllFilesOverAllSides
            )(using progressRecordingSession)
          }.get.purgedOfOverlappingOrSubsumedMatches.matches

          this.withMatches(tinyMatches)
        else this
        end if
      end withTinyMatches

      private def purgedOfOverlappingOrSubsumedMatches
          : MatchesAndTheirSections =
        def overlapsWithOrIsSubsumedBySomethingElse(
            aMatch: GenericMatch[Element]
        ): Boolean =
          aMatch match
            case Match.AllSides(baseSection, leftSection, rightSection) =>
              baseOverlapsOrIsSubsumedBy(baseSection) ||
              leftOverlapsOrIsSubsumedBy(
                leftSection
              ) || rightOverlapsOrIsSubsumedBy(rightSection)
            case Match.BaseAndLeft(baseSection, leftSection) =>
              baseOverlapsOrIsSubsumedBy(baseSection) ||
              leftOverlapsOrIsSubsumedBy(
                leftSection
              )
            case Match.BaseAndRight(baseSection, rightSection) =>
              baseOverlapsOrIsSubsumedBy(
                baseSection
              ) || rightOverlapsOrIsSubsumedBy(rightSection)
            case Match.LeftAndRight(leftSection, rightSection) =>
              leftOverlapsOrIsSubsumedBy(
                leftSection
              ) || rightOverlapsOrIsSubsumedBy(rightSection)

        this.withoutTheseMatches(
          this.matches.filter(overlapsWithOrIsSubsumedBySomethingElse)
        )
      end purgedOfOverlappingOrSubsumedMatches

      private def withoutTheseMatches(
          matches: Iterable[GenericMatch[Element]]
      ): MatchesAndTheirSections =
        matches.foldLeft(this) {
          case (
                matchesAndTheirSections,
                allSides @ Match.AllSides(
                  baseSection,
                  leftSection,
                  rightSection
                )
              ) =>
            matchesAndTheirSections.copy(
              baseSectionsByPath =
                matchesAndTheirSections.baseExcluding(baseSection),
              leftSectionsByPath =
                matchesAndTheirSections.leftExcluding(leftSection),
              rightSectionsByPath =
                matchesAndTheirSections.rightExcluding(rightSection),
              sectionsAndTheirMatches =
                matchesAndTheirSections.sectionsAndTheirMatches
                  .remove(baseSection, allSides)
                  .remove(leftSection, allSides)
                  .remove(rightSection, allSides),
              baseFingerprintedInclusionsByPath =
                matchesAndTheirSections.reinstateInBaseFingerprintedInclusions(
                  baseSection
                ),
              leftFingerprintedInclusionsByPath =
                matchesAndTheirSections.reinstateInLeftFingerprintedInclusions(
                  leftSection
                ),
              rightFingerprintedInclusionsByPath =
                matchesAndTheirSections.reinstateInRightFingerprintedInclusions(
                  rightSection
                )
            )

          case (
                matchesAndTheirSections,
                baseAndLeft @ Match.BaseAndLeft(baseSection, leftSection)
              ) =>
            matchesAndTheirSections.copy(
              baseSectionsByPath =
                matchesAndTheirSections.baseExcluding(baseSection),
              leftSectionsByPath =
                matchesAndTheirSections.leftExcluding(leftSection),
              sectionsAndTheirMatches =
                matchesAndTheirSections.sectionsAndTheirMatches
                  .remove(baseSection, baseAndLeft)
                  .remove(leftSection, baseAndLeft)
            )

          case (
                matchesAndTheirSections,
                baseAndRight @ Match.BaseAndRight(baseSection, rightSection)
              ) =>
            matchesAndTheirSections.copy(
              baseSectionsByPath =
                matchesAndTheirSections.baseExcluding(baseSection),
              rightSectionsByPath =
                matchesAndTheirSections.rightExcluding(rightSection),
              sectionsAndTheirMatches =
                matchesAndTheirSections.sectionsAndTheirMatches
                  .remove(baseSection, baseAndRight)
                  .remove(rightSection, baseAndRight)
            )

          case (
                matchesAndTheirSections,
                leftAndRight @ Match.LeftAndRight(leftSection, rightSection)
              ) =>
            matchesAndTheirSections.copy(
              leftSectionsByPath =
                matchesAndTheirSections.leftExcluding(leftSection),
              rightSectionsByPath =
                matchesAndTheirSections.rightExcluding(rightSection),
              sectionsAndTheirMatches =
                matchesAndTheirSections.sectionsAndTheirMatches
                  .remove(leftSection, leftAndRight)
                  .remove(rightSection, leftAndRight)
            )
        }
      end withoutTheseMatches

      private def contains(aMatch: GenericMatch[Element]): Boolean =
        val matches = aMatch match
          case Match.AllSides(baseElement, _, _) =>
            sectionsAndTheirMatches.get(baseElement)
          case Match.BaseAndLeft(baseElement, _) =>
            sectionsAndTheirMatches.get(baseElement)
          case Match.BaseAndRight(baseElement, _) =>
            sectionsAndTheirMatches.get(baseElement)
          case Match.LeftAndRight(leftElement, _) =>
            sectionsAndTheirMatches.get(leftElement)

        matches.contains(aMatch)
      end contains

      private def withMatch(
          aMatch: GenericMatch[Element]
      ): MatchesAndTheirSections =
        require(!contains(aMatch))

        aMatch match
          case Match.AllSides(baseSection, leftSection, rightSection) =>
            copy(
              baseSectionsByPath = baseIncluding(baseSection),
              leftSectionsByPath = leftIncluding(leftSection),
              rightSectionsByPath = rightIncluding(rightSection),
              sectionsAndTheirMatches =
                sectionsAndTheirMatches + (baseSection -> aMatch) + (leftSection -> aMatch) + (rightSection -> aMatch),
              baseFingerprintedInclusionsByPath =
                knockOutFromBaseFingerprintedInclusions(baseSection),
              leftFingerprintedInclusionsByPath =
                knockOutFromLeftFingerprintedInclusions(leftSection),
              rightFingerprintedInclusionsByPath =
                knockOutFromRightFingerprintedInclusions(rightSection)
            )
          case baseAndLeft @ Match.BaseAndLeft(baseSection, leftSection) =>
            copy(
              baseSectionsByPath = baseIncluding(baseSection),
              leftSectionsByPath = leftIncluding(leftSection),
              sectionsAndTheirMatches =
                sectionsAndTheirMatches + (baseSection -> aMatch) + (leftSection -> aMatch)
            )
          case baseAndRight @ Match.BaseAndRight(baseSection, rightSection) =>
            copy(
              baseSectionsByPath = baseIncluding(baseSection),
              rightSectionsByPath = rightIncluding(rightSection),
              sectionsAndTheirMatches =
                sectionsAndTheirMatches + (baseSection -> aMatch) + (rightSection -> aMatch)
            )
          case leftAndRight @ Match.LeftAndRight(leftSection, rightSection) =>
            copy(
              leftSectionsByPath = leftIncluding(leftSection),
              rightSectionsByPath = rightIncluding(rightSection),
              sectionsAndTheirMatches =
                sectionsAndTheirMatches + (leftSection -> aMatch) + (rightSection -> aMatch)
            )
        end match
      end withMatch

      def reconcileSubsumingMatches: MatchesAndTheirSections =
        val matches = this.matches

        val sessionLabel =
          "Checking for subsumption, number of matches remaining:".labelled

        val finalSessionLabel =
          "Number of matches reconciled to eliminate subsumption:".labelled

        val outcome =
          Using(
            progressRecording.newSession(
              label = sessionLabel,
              maximumProgress = matches.size,
              finalLabel = Some(finalSessionLabel)
            )(initialProgress = matches.size)
          ) { progressRecordingSession =>
            @tailrec
            def reconcileUsing(
                allSidesMatches: Set[Match.AllSides[Section[Element]]]
            ): MatchesAndTheirSections =
              val pairwiseMatchesToBeEaten: MultiDict[
                PairwiseMatch,
                (GenericMatch[Element], BiteEdge, BiteEdge)
              ] =
                MultiDict.from(
                  allSidesMatches.flatMap(allSides =>
                    pairwiseMatchesSubsumingOnBothSidesWithBiteEdges(allSides)
                      .map { case (pairwiseMatch, biteStart, biteEnd) =>
                        pairwiseMatch -> (allSides, biteStart, biteEnd)
                      }
                  )
                )

              val fragments =
                fragmentsOf(pairwiseMatchesToBeEaten).diff(matches)

              val takingFragmentationIntoAccount =
                withoutTheseMatches(pairwiseMatchesToBeEaten.keySet)
                  .withMatches(fragments)

              // NOTE: prefer `traverse` + `flatten` to `flatTraverse` as it
              // manages flattening `Option` values into an enclosing `Set`
              // nicely. The same holds a bit later on too.
              val paredDownMatches = matches
                .flatMap(
                  takingFragmentationIntoAccount.pareDownOrSuppressCompletely
                )
                .diff(
                  pairwiseMatchesToBeEaten.keySet
                    .asInstanceOf[Set[GenericMatch[Element]]]
                )

              val paredDownAllSidesMatches = paredDownMatches.collect {
                case allSides: Match.AllSides[Section[Element]] => allSides
              }

              // NOTE: `pareDownOrSuppressCompletely` does not create
              // modified all-sides matches, it always pares down to either
              // a pairwise match or nothing at all. Advantage is taken of
              // this when the state is reset above for each recursion step
              // - we don't have to enrol the group ids for any modified
              // all-sides matches.
              assume(paredDownAllSidesMatches.subsetOf(allSidesMatches))

              if paredDownAllSidesMatches == allSidesMatches then
                // See note above.
                val paredDownFragments = fragments.flatMap(
                  takingFragmentationIntoAccount.pareDownOrSuppressCompletely
                )
                val rebuilt =
                  MatchesAndTheirSections.empty.withMatches(
                    paredDownMatches union paredDownFragments
                  )

                val reconciled = rebuilt.cleanUpPairwiseMatches

                reconciled.checkInvariant()
                reconciled.reconciliationPostcondition()

                progressRecordingSession.upTo(amount = 0)

                reconciled
              else
                progressRecordingSession.upTo(paredDownMatches.size)
                reconcileUsing(paredDownAllSidesMatches)
              end if
            end reconcileUsing

            reconcileUsing(matches.collect {
              case allSides: Match.AllSides[Section[Element]] => allSides
            })
          }

        // NOTE: do this and not a refutable pattern match so that any assertion
        // failures propagate out cleanly - it makes debugging a lot easier.
        val reconciled = outcome.get

        logger.debug(
          s"Groups of parallel matches after reconciliation:\n${pprintCustomised(reconciled.groupsOfParallelMatches)}"
        )

        reconciled
      end reconcileSubsumingMatches

      lazy val groupsOfParallelMatches: Map[ParallelMatchesGroupId, SortedSet[
        GenericMatch[Element]
      ]] =
        type PrecedingAndSucceedingMatch =
          (GenericMatch[Element], GenericMatch[Element])
        type PrecedingAndSucceedingMatchPairs = Set[PrecedingAndSucceedingMatch]

        def precedingAndSucceedingMatchPairsFrom(
            sectionsByPath: Map[Path, SectionsSeen],
            startOffsetFrom: GenericMatch[Element] => Int
        ): PrecedingAndSucceedingMatchPairs =
          case class FollowingMatchDiscoveryState(
              precedingAndSucceedingMatchPairs: PrecedingAndSucceedingMatchPairs,
              precedingMatchesFromPriorIteration: collection.Set[GenericMatch[
                Element
              ]]
          ):
            def step(section: Section[Element]): FollowingMatchDiscoveryState =
              val succeedingMatches = sectionsAndTheirMatches.get(section)

              val cartesianProduct =
                for
                  predecessor <- precedingMatchesFromPriorIteration
                  successor   <- succeedingMatches
                  if startOffsetFrom(predecessor) < startOffsetFrom(successor)
                yield predecessor -> successor

              FollowingMatchDiscoveryState(
                precedingAndSucceedingMatchPairs =
                  precedingAndSucceedingMatchPairs `union` cartesianProduct,
                precedingMatchesFromPriorIteration = succeedingMatches
              )
            end step
          end FollowingMatchDiscoveryState

          object FollowingMatchDiscoveryState:

            def initial(): FollowingMatchDiscoveryState =
              FollowingMatchDiscoveryState(
                precedingAndSucceedingMatchPairs = Set.empty,
                precedingMatchesFromPriorIteration = Set.empty
              )
          end FollowingMatchDiscoveryState

          sectionsByPath
            .map((_, sectionsSeen) =>
              sectionsSeen.iterator.distinct
                .foldLeft(FollowingMatchDiscoveryState.initial())(_ `step` _)
                .precedingAndSucceedingMatchPairs
            )
            .foldLeft(Set.empty: PrecedingAndSucceedingMatchPairs)(
              _ union _
            )
        end precedingAndSucceedingMatchPairsFrom

        val basePrecedingAndSucceedingMatchPairs =
          precedingAndSucceedingMatchPairsFrom(
            baseSectionsByPath,
            startOffsetFrom = _.baseContribution.get.startOffset
          )

        val leftPrecedingAndSucceedingMatchPairs =
          precedingAndSucceedingMatchPairsFrom(
            leftSectionsByPath,
            startOffsetFrom = _.leftContribution.get.startOffset
          )

        val rightPrecedingAndSucceedingMatchPairs =
          precedingAndSucceedingMatchPairsFrom(
            rightSectionsByPath,
            startOffsetFrom = _.rightContribution.get.startOffset
          )

        val precedingAndSucceedingMatchPairsAcrossBaseAndLeft =
          basePrecedingAndSucceedingMatchPairs `intersect` leftPrecedingAndSucceedingMatchPairs

        val precedingAndSucceedingMatchPairsAcrossBaseAndRight =
          basePrecedingAndSucceedingMatchPairs `intersect` rightPrecedingAndSucceedingMatchPairs

        val precedingAndSucceedingMatchPairsAcrossLeftAndRight =
          leftPrecedingAndSucceedingMatchPairs `intersect` rightPrecedingAndSucceedingMatchPairs

        val precedingAndSucceedingParallelAllSidesMatchPairs =
          precedingAndSucceedingMatchPairsAcrossBaseAndLeft `intersect` precedingAndSucceedingMatchPairsAcrossBaseAndRight

        precedingAndSucceedingParallelAllSidesMatchPairs.foreach {
          case (predecessor, successor) =>
            assume(predecessor.isAnAllSidesMatch && successor.isAnAllSidesMatch)
        }

        // Use this predicate to filter out pairs of all-sides matches from
        // two-sided intersections; such pairs are either genuine parallel match
        // pairs, in which case they already belong to
        // `precedingAndSucceedingParallelAllSidesMatchPairs`, or are
        // incomplete across all three sides and are thus invalid as parallel
        // candidates.
        def invalidAsParallelMatchesAcrossJustTwoSides(
            predecessor: GenericMatch[Element],
            successor: GenericMatch[Element]
        ): Boolean =
          predecessor.isAnAllSidesMatch && successor.isAnAllSidesMatch

        val precedingAndSucceedingParallelMatchPairsAcrossJustTwoSides =
          (precedingAndSucceedingMatchPairsAcrossBaseAndLeft
            `union` precedingAndSucceedingMatchPairsAcrossBaseAndRight
            `union` precedingAndSucceedingMatchPairsAcrossLeftAndRight)
            .filterNot(invalidAsParallelMatchesAcrossJustTwoSides)

        val (
          potentialParallelBridgingPairs,
          precedingAndSucceedingParallelPairwiseMatchPairs
        ) =
          precedingAndSucceedingParallelMatchPairsAcrossJustTwoSides.partition {
            case (predecessor, successor) =>
              predecessor.isAnAllSidesMatch != successor.isAnAllSidesMatch
          }

        precedingAndSucceedingParallelPairwiseMatchPairs.foreach {
          case (predecessor, successor) =>
            assume(
              !predecessor.isAnAllSidesMatch && !successor.isAnAllSidesMatch
            )
        }

        // NOTE: we regard the pairwise match in a bridging pair as being either
        // a sink / source of potentially converging / diverging chains of
        // parallel all-sides matches, respectively.
        val (sinkBridges, sourceBridges) =
          potentialParallelBridgingPairs.partition(_._1.isAnAllSidesMatch)

        val groups =
          val unificationWorkflow =
            for
              _ <- precedingAndSucceedingParallelAllSidesMatchPairs
                .traverseVoid { case (predecessor, successor) =>
                  DisjointSets.union(predecessor, successor)
                }
              _ <- precedingAndSucceedingParallelPairwiseMatchPairs
                .traverseVoid { case (predecessor, successor) =>
                  DisjointSets.union(predecessor, successor)
                }

              labelledSinkPredecessors <- sinkBridges.toSeq
                .traverse { case (predecessor, sink) =>
                  DisjointSets.find(sink).map(_.get -> predecessor)
                }
                .map(MultiDict.from)
              labelledSourceSuccessors <- sourceBridges.toSeq
                .traverse { case (source, successor) =>
                  DisjointSets.find(source).map(_.get -> successor)
                }
                .map(MultiDict.from)

              alignedSinksAndSources =
                labelledSinkPredecessors.sets.mergeByKey(
                  labelledSourceSuccessors.sets
                )

              isolatedSinks = alignedSinksAndSources.collect {
                case (sink, (Some(sinkPredecessors), None)) =>
                  sink -> sinkPredecessors
              }
              isolatedSources = alignedSinksAndSources.collect {
                case (source, (None, Some(sourceSuccessors))) =>
                  source -> sourceSuccessors
              }
              sandwiches = alignedSinksAndSources.collect {
                case (
                      sandwichFilling,
                      (
                        Some(sandwichFillingPredecessors),
                        Some(sandwichFillingSuccessors)
                      )
                    ) =>
                  // A valid sandwich has the predecessor match directly leading
                  // to the successor match on the side missing from the
                  // pairwise sandwich filling match.
                  sandwichFilling -> ((sandwichFilling: @unchecked) match
                    case _: Match.BaseAndLeft[?] =>
                      for
                        case predecessor: Match.AllSides[Section[Element]] <-
                          sandwichFillingPredecessors
                        case successor: Match.AllSides[Section[Element]] <-
                          sandwichFillingSuccessors
                        if rightPrecedingAndSucceedingMatchPairs.contains(
                          predecessor -> successor
                        )
                      yield (predecessor, successor)
                    case _: Match.BaseAndRight[?] =>
                      for
                        case predecessor: Match.AllSides[Section[Element]] <-
                          sandwichFillingPredecessors
                        case successor: Match.AllSides[Section[Element]] <-
                          sandwichFillingSuccessors
                        if leftPrecedingAndSucceedingMatchPairs.contains(
                          predecessor -> successor
                        )
                      yield (predecessor, successor)
                    case _: Match.LeftAndRight[?] =>
                      for
                        case predecessor: Match.AllSides[Section[Element]] <-
                          sandwichFillingPredecessors
                        case successor: Match.AllSides[Section[Element]] <-
                          sandwichFillingSuccessors
                        if basePrecedingAndSucceedingMatchPairs.contains(
                          predecessor -> successor
                        )
                      yield (predecessor, successor))
              }

              vettedSinks = isolatedSinks.toSeq.collect {
                case (sink, predecessors) if 1 == predecessors.size =>
                  (predecessors.head, sink)
              }
              vettedSources = isolatedSources.toSeq.collect {
                case (source, successors) if 1 == successors.size =>
                  (source, successors.head)
              }
              vettedSandwiches = sandwiches.toSeq.collect {
                case (sandwichFilling, predecessorAndSuccessorPairs)
                    if 1 == predecessorAndSuccessorPairs.size =>
                  predecessorAndSuccessorPairs.head match
                    case (predecessor, successor) =>
                      (predecessor, sandwichFilling, successor)
              }

              _ <- vettedSinks.traverseVoid(DisjointSets.union)
              _ <- vettedSources.traverseVoid(DisjointSets.union)
              _ <- vettedSandwiches.traverseVoid {
                case (predecessor, sandwichFilling, successor) =>
                  DisjointSets.union(
                    predecessor,
                    sandwichFilling
                  ) >> DisjointSets.union(sandwichFilling, successor)
              }

              result <- DisjointSets.toSets
            yield result

          given Order[GenericMatch[Element]] = Order.by(_.stableOrderingKey)
          unificationWorkflow
            .runA(DisjointSets(matches.toSeq*))
            .value
            .toList
            .map(_._2.toList.toSet)
            .toSet
        end groups

        given unsafeOrderingValidOnlyForParallelMatches
            : Ordering[GenericMatch[Element]] with
          override def compare(
              x: GenericMatch[Element],
              y: GenericMatch[Element]
          ): Int =
            (startOffsetOnLeft(x), startOffsetOnLeft(y)) match
              case (Some(xLeftStartOffset), Some(yLeftStartOffset)) =>
                Ordering[Int].compare(xLeftStartOffset, yLeftStartOffset)
              case _ =>
                (startOffsetOnRight(x), startOffsetOnRight(y)) match
                  case (Some(xRightStartOffset), Some(yRightStartOffset)) =>
                    Ordering[Int].compare(
                      xRightStartOffset,
                      yRightStartOffset
                    )
                  case _ =>
                    ((
                      startOffsetOnBase(x),
                      startOffsetOnBase(y)
                    ): @unchecked) match
                      case (Some(xBaseStartOffset), Some(yBaseStartOffset)) =>
                        Ordering[Int].compare(
                          xBaseStartOffset,
                          yBaseStartOffset
                        )
        end unsafeOrderingValidOnlyForParallelMatches

        val result = groups.zipWithIndex.map { case (group, groupId) =>
          groupId -> SortedSet.from(group)
        }.toMap

        {
          // Check that the groups are consistent with `matches` - this is
          // really a self-check of the ordering.
          val flattenedGroups = result.values
            .map(_.toSeq)
            .reduceOption(_ ++ _)
            .fold(ifEmpty = Set.empty)(_.toSet)

          assume(
            matches == flattenedGroups,
            s"""Mismatch between `groupsOfParallelMatches` and the underlying matches.
               |Flattened groups minus underlying matches: ${pprintCustomised(
                flattenedGroups diff matches
              )}.
               |Underlying matches minus flattened groups: ${pprintCustomised(
                matches diff flattenedGroups
              )}.
               |""".stripMargin
          )
        }

        result
      end groupsOfParallelMatches

      lazy val parallelMatchesGroupIdsByMatch
          : ParallelMatchesGroupIdsByMatch[Element] =
        val groupedByMatches = MultiDict.from(
          groupsOfParallelMatches.toSeq.flatMap { case (groupId, group) =>
            group.toSeq.map(_ -> groupId)
          }
        )

        groupedByMatches.sets.foreach { case (aMatch, groupIds) =>
          assume(groupIds.nonEmpty)
          assert(
            1 == groupIds.size,
            s"Found a match: ${pprintCustomised(aMatch)} with more than one associated group id: ${pprintCustomised(groupIds)}."
          )
        }

        groupedByMatches.toMap
      end parallelMatchesGroupIdsByMatch

      private def duplicateAllSidesAnchorsBy(
          allSidesMatches: Set[Match.AllSides[Section[Element]]]
      )(
          groupKey: Match.AllSides[Section[Element]] => (
              Section[Element],
              Section[Element]
          )
      ): Vector[Match.AllSides[Section[Element]]] =
        allSidesMatches
          .groupBy(groupKey)
          .values
          .collect { case group if group.size >= 2 => group }
          .flatten
          .toVector

      def withBoundarySplitDuplicateAllSidesMatches: MatchesAndTheirSections =
        def findLongestEdgeInGap(
            sourceSide: PrecomputedSide,
            sourceFileId: Int,
            sourceStart: Int,
            sourceSize: Int,
            targetSide: PrecomputedSide,
            targetFileId: Int,
            gapStart: Int,
            gapEndInclusive: Int,
            minSize: Int,
            matchPrefix: Boolean
        ): Option[(Int, Int)] =
          val gapLength = gapEndInclusive - gapStart + 1
          if minSize <= 0 || minSize > sourceSize || minSize > gapLength then
            None
          else
            val scale = RollingHash.powModPrime(RollingHash.scale, minSize)
            val sourceProbePos =
              if matchPrefix then sourceStart
              else sourceStart + sourceSize - minSize
            val sourceFp = sourceSide
              .prefixHashes(sourceFileId)
              .fingerprint(sourceProbePos, minSize, scale)
            val sourceContent = sourceSide.contents(sourceFileId)
            val targetContent = targetSide.contents(targetFileId)
            val targetHashes  = targetSide.prefixHashes(targetFileId)
            val lastStart     = gapEndInclusive - minSize + 1
            var bestPos       = -1
            var bestLen       = 0
            var pos           = gapStart
            while pos <= lastStart do
              if targetHashes.fingerprint(pos, minSize, scale) == sourceFp then
                if matchPrefix then
                  val maxLen = math.min(sourceSize, gapEndInclusive - pos + 1)
                  var k      = 0
                  while k < maxLen && elementEq.eqv(
                      sourceContent(sourceStart + k),
                      targetContent(pos + k)
                    )
                  do k += 1
                  end while
                  if k >= minSize && k > bestLen then
                    bestLen = k
                    bestPos = pos
                  end if
                else
                  val endPos = pos + minSize
                  val maxLen = math.min(sourceSize, endPos - gapStart)
                  var k      = 0
                  while k < maxLen && elementEq.eqv(
                      sourceContent(sourceStart + sourceSize - 1 - k),
                      targetContent(endPos - 1 - k)
                    )
                  do k += 1
                  end while
                  if k >= minSize && k > bestLen then
                    bestLen = k
                    bestPos = endPos - k
                  end if
                end if
              end if
              pos += 1
            end while
            Option.when(bestPos >= 0)((bestPos, bestLen))
          end if
        end findLongestEdgeInGap

        case class SideView(
            side: PrecomputedSide,
            ordered: Map[Path, IndexedSeq[Section[Element]]],
            index: Map[Section[Element], (Path, Int)]
        )

        def tryOneStep(
            state: MatchesAndTheirSections
        ): Option[MatchesAndTheirSections] =
          val allSidesMatches = state.matches.collect {
            case m: Match.AllSides[Section[Element]] => m
          }

          if allSidesMatches.size < 2 then None
          else
            val duplicatesOnRight = duplicateAllSidesAnchorsBy(allSidesMatches)(
              m => (m.baseElement, m.leftElement)
            )
            val duplicatesOnLeft = duplicateAllSidesAnchorsBy(allSidesMatches)(
              m => (m.baseElement, m.rightElement)
            )
            val duplicatesOnBase = duplicateAllSidesAnchorsBy(allSidesMatches)(
              m => (m.leftElement, m.rightElement)
            )

            if duplicatesOnRight.isEmpty &&
              duplicatesOnLeft.isEmpty &&
              duplicatesOnBase.isEmpty
            then None
            else
              // Index sections strictly over `AllSides` matches so pairwise
              // ghost outlines never interpose in adjacency or window bounds.
              def sideViewFor(
                  side: PrecomputedSide,
                  sections: Iterable[Section[Element]]
              ): SideView =
                val ordered = sections.toSet
                  .groupBy(side.sources.pathFor)
                  .map { case (path, pathSections) =>
                    path -> pathSections.toIndexedSeq.sortBy(_.startOffset)
                  }
                val index = ordered.flatMap { case (path, pathSections) =>
                  pathSections.zipWithIndex.map { case (section, idx) =>
                    section -> (path, idx)
                  }
                }
                SideView(side, ordered, index)
              end sideViewFor

              val baseView =
                sideViewFor(baseSide, allSidesMatches.map(_.baseElement))
              val leftView =
                sideViewFor(leftSide, allSidesMatches.map(_.leftElement))
              val rightView =
                sideViewFor(rightSide, allSidesMatches.map(_.rightElement))

              def trySide(
                  duplicateAnchorMatches: Vector[
                    Match.AllSides[Section[Element]]
                  ],
                  other1: SideView,
                  other2: SideView,
                  target: SideView,
                  targetInclusions: Map[Path, FingerprintedInclusions],
                  extractTriple: Match.AllSides[Section[Element]] => (
                      Section[Element],
                      Section[Element],
                      Section[Element]
                  ),
                  buildAllSides: (
                      Section[Element],
                      Section[Element],
                      Section[Element]
                  ) => Match.AllSides[Section[Element]]
              ): Option[MatchesAndTheirSections] =
                def tryDirection(
                    m: Match.AllSides[Section[Element]],
                    isTrailing: Boolean
                ): Option[MatchesAndTheirSections] =
                  val (o1, o2, tgt)     = extractTriple(m)
                  val (o1Path, o1Idx)   = other1.index(o1)
                  val (o2Path, o2Idx)   = other2.index(o2)
                  val (tgtPath, tgtIdx) = target.index(tgt)

                  val o1Seq  = other1.ordered(o1Path)
                  val o2Seq  = other2.ordered(o2Path)
                  val tgtSeq = target.ordered(tgtPath)

                  val o1FileId  = other1.side.fileIndexByPath(o1Path)
                  val o2FileId  = other2.side.fileIndexByPath(o2Path)
                  val tgtFileId = target.side.fileIndexByPath(tgtPath)

                  val minValidSize =
                    1 max minimumMatchSize max
                      thresholdSizeForMatching(
                        other1.side.fileSizes(o1FileId)
                      ) max
                      thresholdSizeForMatching(
                        other2.side.fileSizes(o2FileId)
                      ) max
                      thresholdSizeForMatching(
                        target.side.fileSizes(tgtFileId)
                      )

                  val delta = if isTrailing then 1 else -1

                  // Skip over any intervening tiny AllSides sections smaller
                  // than `minValidSize` so they do not block reaching the next
                  // splittable section.
                  @tailrec
                  def findAdjacentIndex(
                      idx1: Int,
                      idx2: Int
                  ): Option[(Int, Int)] =
                    if idx1 < 0 || idx1 >= o1Seq.size ||
                      idx2 < 0 || idx2 >= o2Seq.size
                    then None
                    else
                      val s1        = o1Seq(idx1)
                      val s2        = o2Seq(idx2)
                      val s1Matches = state.sectionsAndTheirMatches.get(s1)
                      val s2Matches = state.sectionsAndTheirMatches.get(s2)
                      if s1Matches.isEmpty || s1Matches != s2Matches ||
                        !s1Matches.forall(_.isAnAllSidesMatch)
                      then None
                      else if s1.size < minValidSize then
                        findAdjacentIndex(idx1 + delta, idx2 + delta)
                      else Some((idx1, idx2))
                      end if

                  findAdjacentIndex(o1Idx + delta, o2Idx + delta).flatMap {
                    case (o1AdjIdx, o2AdjIdx) =>
                      val o1Adj = o1Seq(o1AdjIdx)
                      val o2Adj = o2Seq(o2AdjIdx)

                      val o1AdjMatches =
                        state.sectionsAndTheirMatches.get(o1Adj)

                      val adjAllSides =
                        o1AdjMatches.collect {
                          case am: Match.AllSides[Section[Element]] => am
                        }

                      val thirdSidesExclusiveToAdj = adjAllSides.forall { am =>
                        val third = extractTriple(am)._3
                        state.sectionsAndTheirMatches
                          .get(third)
                          .subsetOf(o1AdjMatches)
                      }

                      val alreadyPresentOnTarget =
                        val tgtAdjIdx = tgtIdx + delta
                        tgtAdjIdx >= 0 && tgtAdjIdx < tgtSeq.size &&
                        adjAllSides.exists { am =>
                          extractTriple(am)._3 == tgtSeq(tgtAdjIdx)
                        }
                      end alreadyPresentOnTarget

                      if !thirdSidesExclusiveToAdj || alreadyPresentOnTarget ||
                        adjAllSides.size + 1 > ambiguousMatchesThreshold
                      then None
                      else
                        val (windowStart, windowEndExclusive) =
                          if isTrailing then
                            val nextStart =
                              if tgtIdx + 1 < tgtSeq.size then
                                tgtSeq(tgtIdx + 1).startOffset
                              else target.side.fileSizes(tgtFileId)
                            (tgt.onePastEndOffset, nextStart)
                          else
                            val prevEnd =
                              if tgtIdx > 0 then
                                tgtSeq(tgtIdx - 1).onePastEndOffset
                              else 0
                            (prevEnd, tgt.startOffset)

                        if windowEndExclusive - windowStart < minValidSize then
                          None
                        else
                          val gapsInWindow =
                            targetInclusions
                              .get(tgtPath)
                              .fold(Iterator.empty[CatsInclusiveRange[Int]])(
                                _.toIterator
                              )
                              .flatMap { range =>
                                val s = math.max(range.start, windowStart)
                                val e =
                                  math.min(range.end, windowEndExclusive - 1)
                                Option.when(e - s + 1 >= minValidSize)((s, e))
                              }
                              .toVector

                          def bestEdgeMatch(
                              matchPrefix: Boolean
                          ): Option[(Int, Int, Boolean)] =
                            gapsInWindow
                              .flatMap { case (s, e) =>
                                findLongestEdgeInGap(
                                  sourceSide = other1.side,
                                  sourceFileId = o1FileId,
                                  sourceStart = o1Adj.startOffset,
                                  sourceSize = o1Adj.size,
                                  targetSide = target.side,
                                  targetFileId = tgtFileId,
                                  gapStart = s,
                                  gapEndInclusive = e,
                                  minSize = minValidSize,
                                  matchPrefix = matchPrefix
                                )
                              }
                              .maxByOption(_._2)
                              .map { case (pos, len) =>
                                (pos, len, matchPrefix)
                              }

                          // Primary direction matches the abutting edge; the
                          // opposite-edge fallback lets extension step across
                          // an in-section edit on the duplicate copy.
                          val bestMatch =
                            bestEdgeMatch(matchPrefix = isTrailing)
                              .orElse(bestEdgeMatch(matchPrefix = !isTrailing))

                          bestMatch.map {
                            case (matchPos, matchLen, matchedAsPrefix) =>
                              val newTargetSection =
                                target.side.sources.section(tgtPath)(
                                  matchPos,
                                  matchLen
                                )
                              if matchLen == o1Adj.size then
                                state.withMatch(
                                  buildAllSides(o1Adj, o2Adj, newTargetSection)
                                )
                              else
                                val remainderLen = o1Adj.size - matchLen
                                val (matchRelStart, remRelStart) =
                                  if matchedAsPrefix then (0, matchLen)
                                  else (remainderLen, 0)
                                val splitExisting = adjAllSides.flatMap { am =>
                                  Seq(
                                    am.slice(matchRelStart, matchLen),
                                    am.slice(remRelStart, remainderLen)
                                  )
                                }
                                val newO1 = sectionSlice(
                                  other1.side.sources,
                                  o1Adj
                                )(matchRelStart, matchLen)
                                val newO2 = sectionSlice(
                                  other2.side.sources,
                                  o2Adj
                                )(matchRelStart, matchLen)
                                val newMatch =
                                  buildAllSides(newO1, newO2, newTargetSection)
                                state
                                  .withoutTheseMatches(adjAllSides)
                                  .withMatches(splitExisting.toSet + newMatch)
                              end if
                          }
                        end if
                      end if
                  }
                end tryDirection

                duplicateAnchorMatches.iterator
                  .flatMap { m =>
                    tryDirection(m, isTrailing = true)
                      .orElse(tryDirection(m, isTrailing = false))
                  }
                  .nextOption()
              end trySide

              trySide(
                duplicatesOnRight,
                other1 = baseView,
                other2 = leftView,
                target = rightView,
                targetInclusions = state.rightFingerprintedInclusionsByPath,
                extractTriple =
                  m => (m.baseElement, m.leftElement, m.rightElement),
                buildAllSides = (b, l, r) => Match.AllSides(b, l, r)
              ).orElse(
                trySide(
                  duplicatesOnLeft,
                  other1 = baseView,
                  other2 = rightView,
                  target = leftView,
                  targetInclusions = state.leftFingerprintedInclusionsByPath,
                  extractTriple =
                    m => (m.baseElement, m.rightElement, m.leftElement),
                  buildAllSides = (b, r, l) => Match.AllSides(b, l, r)
                )
              ).orElse(
                trySide(
                  duplicatesOnBase,
                  other1 = leftView,
                  other2 = rightView,
                  target = baseView,
                  targetInclusions = state.baseFingerprintedInclusionsByPath,
                  extractTriple =
                    m => (m.leftElement, m.rightElement, m.baseElement),
                  buildAllSides = (l, r, b) => Match.AllSides(b, l, r)
                )
              )
            end if
          end if
        end tryOneStep

        @tailrec
        def extendBoundaries(
            state: MatchesAndTheirSections,
            modified: Boolean
        ): MatchesAndTheirSections =
          tryOneStep(state) match
            case Some(next) => extendBoundaries(next, modified = true)
            case None       =>
              if modified then state.checkInvariant()
              state

        extendBoundaries(this, modified = false)
      end withBoundarySplitDuplicateAllSidesMatches

      def withSubsumedDuplicateAllSidesMatches: MatchesAndTheirSections =
        if ambiguousMatchesThreshold < 2 ||
          minimumAmbiguousMatchSize <= minimumMatchSize
        then this
        else
          val allSidesMatches = matches.collect {
            case m: Match.AllSides[Section[Element]] => m
          }

          if allSidesMatches.size < 2 then this
          else
            val duplicateGroupsOnLeft =
              allSidesMatches
                .groupBy(m => (m.baseElement, m.rightElement))
                .values
                .filter(_.size >= 2)
                .toVector
            val duplicateGroupsOnRight =
              allSidesMatches
                .groupBy(m => (m.baseElement, m.leftElement))
                .values
                .filter(_.size >= 2)
                .toVector

            if duplicateGroupsOnLeft.isEmpty && duplicateGroupsOnRight.isEmpty
            then this
            else
              def findLongestUniqueMatch(
                  baseFileId: Int,
                  bStart: Int,
                  bEnd: Int,
                  otherSide: PrecomputedSide,
                  otherFileId: Int,
                  oStart: Int,
                  oEnd: Int,
                  minSize: Int,
                  preferLowerOffset: Boolean
              ): Option[(Int, Int, Int)] =
                val bLen = bEnd - bStart
                val oLen = oEnd - oStart
                if minSize <= 0 || bLen < minSize || oLen < minSize then None
                else
                  val scale =
                    RollingHash.powModPrime(RollingHash.scale, minSize)
                  val baseHashes   = baseSide.prefixHashes(baseFileId)
                  val otherHashes  = otherSide.prefixHashes(otherFileId)
                  val baseContent  = baseSide.contents(baseFileId)
                  val otherContent = otherSide.contents(otherFileId)
                  val maxFanout    = (ambiguousMatchesThreshold max 4) * 4

                  // Index minSize-gram positions in the bounded base slice.
                  val basePosByFp =
                    mutable.HashMap.empty[Long, mutable.ArrayBuffer[Int]]
                  var bp = bStart
                  while bp <= bEnd - minSize do
                    val fp  = baseHashes.fingerprint(bp, minSize, scale)
                    val buf = basePosByFp.getOrElseUpdate(
                      fp,
                      new mutable.ArrayBuffer[Int](2)
                    )
                    if buf.size <= maxFanout then buf.addOne(bp)
                    bp += 1
                  end while

                  // Collect maximal matching runs between base and other
                  // slices.
                  val candidates = mutable.ArrayBuffer.empty[(Int, Int, Int)]
                  var op         = oStart
                  while op <= oEnd - minSize do
                    val fp = otherHashes.fingerprint(op, minSize, scale)
                    basePosByFp.get(fp).foreach { bPositions =>
                      if bPositions.size <= maxFanout then
                        var idx = 0
                        while idx < bPositions.size do
                          val bPos = bPositions(idx)
                          // Only start at left-maximal positions.
                          val canExtendLeft =
                            bPos > bStart && op > oStart &&
                              elementEq.eqv(
                                baseContent(bPos - 1),
                                otherContent(op - 1)
                              )
                          if !canExtendLeft then
                            val maxK = math.min(bEnd - bPos, oEnd - op)
                            var k    = 0
                            while k < maxK && elementEq.eqv(
                                baseContent(bPos + k),
                                otherContent(op + k)
                              )
                            do k += 1
                            end while
                            if k >= minSize then
                              candidates.addOne((bPos, op, k))
                            end if
                          end if
                          idx += 1
                        end while
                      end if
                    }
                    op += 1
                  end while

                  if candidates.isEmpty then None
                  else
                    // Sort longest first, then closest to the anchor.
                    val ordered = candidates.sortWith {
                      case ((b1, _, len1), (b2, _, len2)) =>
                        if len1 != len2 then len1 > len2
                        else if preferLowerOffset then b1 < b2
                        else b1 > b2
                    }

                    def isUniqueInSlice(
                        side: PrecomputedSide,
                        fileId: Int,
                        sliceStart: Int,
                        sliceEnd: Int,
                        matchPos: Int,
                        matchLen: Int
                    ): Boolean =
                      val content = side.contents(fileId)
                      val hashes  = side.prefixHashes(fileId)
                      val mScale  =
                        RollingHash.powModPrime(RollingHash.scale, matchLen)
                      val targetFp =
                        hashes.fingerprint(matchPos, matchLen, mScale)
                      var p     = sliceStart
                      var count = 0
                      while p <= sliceEnd - matchLen && count <= 1 do
                        if hashes.fingerprint(p, matchLen, mScale) == targetFp
                        then
                          var k     = 0
                          var equal = true
                          while k < matchLen && equal do
                            if !elementEq.eqv(
                                content(p + k),
                                content(matchPos + k)
                              )
                            then equal = false
                            end if
                            k += 1
                          end while
                          if equal then count += 1
                        end if
                        p += 1
                      end while
                      count == 1
                    end isUniqueInSlice

                    ordered.find { case (bPos, oPos, len) =>
                      isUniqueInSlice(
                        baseSide,
                        baseFileId,
                        bStart,
                        bEnd,
                        bPos,
                        len
                      ) &&
                      isUniqueInSlice(
                        otherSide,
                        otherFileId,
                        oStart,
                        oEnd,
                        oPos,
                        len
                      )
                    }
                  end if
                end if
              end findLongestUniqueMatch

              def collectMonotonicMatches(
                  baseFileId: Int,
                  bStart: Int,
                  bEnd: Int,
                  otherSide: PrecomputedSide,
                  otherFileId: Int,
                  oStart: Int,
                  oEnd: Int,
                  minSize: Int,
                  preferLowerOffset: Boolean,
                  out: mutable.ArrayBuffer[(Int, Int, Int)]
              ): Unit =
                findLongestUniqueMatch(
                  baseFileId,
                  bStart,
                  bEnd,
                  otherSide,
                  otherFileId,
                  oStart,
                  oEnd,
                  minSize,
                  preferLowerOffset
                ).foreach { case m @ (bPos, oPos, len) =>
                  out.addOne(m)
                  collectMonotonicMatches(
                    baseFileId,
                    bStart,
                    bPos,
                    otherSide,
                    otherFileId,
                    oStart,
                    oPos,
                    minSize,
                    preferLowerOffset,
                    out
                  )
                  collectMonotonicMatches(
                    baseFileId,
                    bPos + len,
                    bEnd,
                    otherSide,
                    otherFileId,
                    oPos + len,
                    oEnd,
                    minSize,
                    preferLowerOffset,
                    out
                  )
                }
              end collectMonotonicMatches

              case class AlignedOutline(
                  baseOutline: Section[Element],
                  targetOutline: Section[Element],
                  targetPath: Path,
                  targetFileId: Int
              )

              def recoverForDuplicateSide(
                  initialState: MatchesAndTheirSections,
                  anchorGroups: Vector[Set[Match.AllSides[Section[Element]]]],
                  targetSide: PrecomputedSide,
                  otherSide: PrecomputedSide,
                  extractTarget: Match.AllSides[Section[Element]] => Section[
                    Element
                  ],
                  extractOther: Match.AllSides[Section[Element]] => Section[
                    Element
                  ],
                  extractPairwise: GenericMatch[Element] => Option[
                    (Section[Element], Section[Element])
                  ],
                  targetSectionsByPathOf: MatchesAndTheirSections => Map[
                    Path,
                    SectionsSeen
                  ],
                  otherSectionsByPathOf: MatchesAndTheirSections => Map[
                    Path,
                    SectionsSeen
                  ],
                  targetInclusionsOf: MatchesAndTheirSections => Map[
                    Path,
                    FingerprintedInclusions
                  ],
                  otherInclusionsOf: MatchesAndTheirSections => Map[
                    Path,
                    FingerprintedInclusions
                  ],
                  buildAllSides: (
                      Section[Element],
                      Section[Element],
                      Section[Element]
                  ) => Match.AllSides[Section[Element]]
              ): MatchesAndTheirSections =
                anchorGroups.foldLeft(initialState) { (state, group) =>
                  val rep          = group.head
                  val baseSec      = rep.baseElement
                  val otherSec     = extractOther(rep)
                  val basePath     = baseSources.pathFor(baseSec)
                  val baseFileId   = baseSide.fileIndexByPath(basePath)
                  val otherPath    = otherSide.sources.pathFor(otherSec)
                  val otherFileId  = otherSide.fileIndexByPath(otherPath)
                  val otherFileLen = otherSide.fileSizes(otherFileId)

                  // Find pairwise ghost outlines enclosing `(baseSec,
                  // targetSec)`
                  // with exact offset alignment for each duplicate copy.
                  val basePairwiseCandidates: Vector[
                    (Section[Element], Section[Element])
                  ] =
                    state.baseSectionsByPath
                      .getOrElse(basePath, SectionsSeen.empty)
                      .filterIntersections(
                        (baseSec.startOffset, baseSec.onePastEndOffset)
                      )
                      .iterator
                      .filter(b =>
                        b.startOffset <= baseSec.startOffset &&
                          baseSec.onePastEndOffset <= b.onePastEndOffset
                      )
                      .flatMap(b => state.sectionsAndTheirMatches.get(b))
                      .flatMap(extractPairwise)
                      .toVector
                      .distinct

                  def recoverDirection(
                      currentState: MatchesAndTheirSections,
                      isTrailing: Boolean
                  ): MatchesAndTheirSections =
                    // For each anchor target copy, pick the aligned outline
                    // extending furthest in this direction.
                    val outlinesPerCopy: Vector[AlignedOutline] =
                      group.toVector.flatMap { anchor =>
                        val tgtSec   = extractTarget(anchor)
                        val tgtPath  = targetSide.sources.pathFor(tgtSec)
                        val matching = basePairwiseCandidates.collect {
                          case (bOut, tOut)
                              if targetSide.sources.pathFor(tOut) == tgtPath &&
                                tOut.startOffset <= tgtSec.startOffset &&
                                tgtSec.onePastEndOffset <= tOut.onePastEndOffset &&
                                (baseSec.startOffset - bOut.startOffset) ==
                                (tgtSec.startOffset - tOut.startOffset) =>
                            AlignedOutline(
                              bOut,
                              tOut,
                              tgtPath,
                              targetSide.fileIndexByPath(tgtPath)
                            )
                        }
                        if isTrailing then
                          matching.maxByOption(_.baseOutline.onePastEndOffset)
                        else matching.minByOption(_.baseOutline.startOffset)
                        end if
                      }

                    if outlinesPerCopy.size < 2 then currentState
                    else
                      val minValidBaseOther =
                        1 max minimumMatchSize max
                          thresholdSizeForMatching(
                            baseSide.fileSizes(baseFileId)
                          ) max
                          thresholdSizeForMatching(
                            otherSide.fileSizes(otherFileId)
                          )

                      val extending = outlinesPerCopy.filter { o =>
                        val extLen =
                          if isTrailing then
                            o.baseOutline.onePastEndOffset - baseSec.onePastEndOffset
                          else baseSec.startOffset - o.baseOutline.startOffset
                        val minForCopy =
                          minValidBaseOther max thresholdSizeForMatching(
                            targetSide.fileSizes(o.targetFileId)
                          )
                        extLen >= minForCopy
                      }

                      if extending.size < 2 ||
                        extending.size > ambiguousMatchesThreshold
                      then currentState
                      else
                        val minValidSize =
                          minValidBaseOther max
                            extending
                              .map(o =>
                                thresholdSizeForMatching(
                                  targetSide.fileSizes(o.targetFileId)
                                )
                              )
                              .max

                        def isAllSidesSection(s: Section[Element]): Boolean =
                          currentState.sectionsAndTheirMatches
                            .get(s)
                            .exists(_.isAnAllSidesMatch)

                        val baseAllSides =
                          currentState.baseSectionsByPath
                            .getOrElse(basePath, SectionsSeen.empty)
                            .iterator
                            .filter(isAllSidesSection)
                            .toVector

                        val otherAllSections =
                          otherSectionsByPathOf(currentState)
                            .getOrElse(otherPath, SectionsSeen.empty)
                            .iterator
                            .toVector

                        val (bGapStart, bGapEnd, oGapStart, oGapEnd) =
                          if isTrailing then
                            val rawBStart   = baseSec.onePastEndOffset
                            val outlineBEnd =
                              extending
                                .map(_.baseOutline.onePastEndOffset)
                                .min
                            val nextBaseAllSides =
                              baseAllSides
                                .filter(_.startOffset >= rawBStart)
                                .map(_.startOffset)
                                .minOption
                                .getOrElse(outlineBEnd)
                            val targetLimitedBEnd =
                              extending.map { o =>
                                val tAnchorEnd =
                                  o.targetOutline.startOffset +
                                    (rawBStart - o.baseOutline.startOffset)
                                val nextTgtAllSides =
                                  targetSectionsByPathOf(currentState)
                                    .getOrElse(
                                      o.targetPath,
                                      SectionsSeen.empty
                                    )
                                    .iterator
                                    .filter(s =>
                                      isAllSidesSection(s) &&
                                        s.startOffset >= tAnchorEnd
                                    )
                                    .map(_.startOffset)
                                    .minOption
                                    .getOrElse(o.targetOutline.onePastEndOffset)
                                rawBStart + (nextTgtAllSides - tAnchorEnd)
                              }.min

                            val rawOStart         = otherSec.onePastEndOffset
                            val nextOtherBlocking =
                              otherAllSections
                                .filter { s =>
                                  val subsumesAnchor =
                                    s.startOffset <= otherSec.startOffset &&
                                      otherSec.onePastEndOffset <= s.onePastEndOffset
                                  !subsumesAnchor && s.startOffset >= rawOStart
                                }
                                .map(_.startOffset)
                                .minOption
                                .getOrElse(otherFileLen)

                            (
                              rawBStart,
                              outlineBEnd min nextBaseAllSides min targetLimitedBEnd,
                              rawOStart,
                              nextOtherBlocking
                            )
                          else
                            val rawBEnd       = baseSec.startOffset
                            val outlineBStart =
                              extending.map(_.baseOutline.startOffset).max
                            val prevBaseAllSides =
                              baseAllSides
                                .filter(_.onePastEndOffset <= rawBEnd)
                                .map(_.onePastEndOffset)
                                .maxOption
                                .getOrElse(outlineBStart)
                            val targetLimitedBStart =
                              extending.map { o =>
                                val tAnchorStart =
                                  o.targetOutline.startOffset +
                                    (rawBEnd - o.baseOutline.startOffset)
                                val prevTgtAllSides =
                                  targetSectionsByPathOf(currentState)
                                    .getOrElse(
                                      o.targetPath,
                                      SectionsSeen.empty
                                    )
                                    .iterator
                                    .filter(s =>
                                      isAllSidesSection(s) &&
                                        s.onePastEndOffset <= tAnchorStart
                                    )
                                    .map(_.onePastEndOffset)
                                    .maxOption
                                    .getOrElse(o.targetOutline.startOffset)
                                rawBEnd - (tAnchorStart - prevTgtAllSides)
                              }.max

                            val rawOEnd           = otherSec.startOffset
                            val prevOtherBlocking =
                              otherAllSections
                                .filter { s =>
                                  val subsumesAnchor =
                                    s.startOffset <= otherSec.startOffset &&
                                      otherSec.onePastEndOffset <= s.onePastEndOffset
                                  !subsumesAnchor && s.onePastEndOffset <= rawOEnd
                                }
                                .map(_.onePastEndOffset)
                                .maxOption
                                .getOrElse(0)

                            (
                              outlineBStart max prevBaseAllSides max targetLimitedBStart,
                              rawBEnd,
                              prevOtherBlocking,
                              rawOEnd
                            )
                          end if
                        end val

                        if bGapEnd - bGapStart < minValidSize ||
                          oGapEnd - oGapStart < minValidSize
                        then currentState
                        else
                          val found =
                            mutable.ArrayBuffer.empty[(Int, Int, Int)]
                          collectMonotonicMatches(
                            baseFileId = baseFileId,
                            bStart = bGapStart,
                            bEnd = bGapEnd,
                            otherSide = otherSide,
                            otherFileId = otherFileId,
                            oStart = oGapStart,
                            oEnd = oGapEnd,
                            minSize = minValidSize,
                            preferLowerOffset = isTrailing,
                            out = found
                          )

                          if found.isEmpty then currentState
                          else
                            def rangeCoveredIn(
                                inclusionsByPath: Map[
                                  Path,
                                  FingerprintedInclusions
                                ],
                                path: Path,
                                start: Int,
                                len: Int
                            ): Boolean =
                              inclusionsByPath
                                .get(path)
                                .exists(
                                  _.containsRange(
                                    CatsInclusiveRange(start, start + len - 1)
                                  )
                                )

                            val newMatches = found.flatMap {
                              case (bOff, oOff, len) =>
                                val baseFree = rangeCoveredIn(
                                  currentState.baseFingerprintedInclusionsByPath,
                                  basePath,
                                  bOff,
                                  len
                                )
                                val otherFree = rangeCoveredIn(
                                  otherInclusionsOf(currentState),
                                  otherPath,
                                  oOff,
                                  len
                                )
                                val targetsFree = extending.forall { o =>
                                  val tOff =
                                    o.targetOutline.startOffset +
                                      (bOff - o.baseOutline.startOffset)
                                  rangeCoveredIn(
                                    targetInclusionsOf(currentState),
                                    o.targetPath,
                                    tOff,
                                    len
                                  )
                                }
                                if baseFree && otherFree && targetsFree then
                                  val bNew =
                                    baseSources.section(basePath)(bOff, len)
                                  val oNew =
                                    otherSide.sources.section(otherPath)(
                                      oOff,
                                      len
                                    )
                                  extending.map { o =>
                                    val tOff =
                                      o.targetOutline.startOffset +
                                        (bOff - o.baseOutline.startOffset)
                                    val tNew =
                                      targetSide.sources.section(o.targetPath)(
                                        tOff,
                                        len
                                      )
                                    buildAllSides(bNew, tNew, oNew)
                                  }
                                else Vector.empty
                                end if
                            }.toSet

                            if newMatches.isEmpty then currentState
                            else currentState.withMatches(newMatches)
                            end if
                          end if
                        end if
                      end if
                    end if
                  end recoverDirection

                  val afterTrailing = recoverDirection(state, isTrailing = true)
                  recoverDirection(afterTrailing, isTrailing = false)
                }
              end recoverForDuplicateSide

              val afterLeft = recoverForDuplicateSide(
                initialState = this,
                anchorGroups = duplicateGroupsOnLeft,
                targetSide = leftSide,
                otherSide = rightSide,
                extractTarget = _.leftElement,
                extractOther = _.rightElement,
                extractPairwise = {
                  case Match.BaseAndLeft(b, l) => Some((b, l))
                  case _                       => None
                },
                targetSectionsByPathOf = _.leftSectionsByPath,
                otherSectionsByPathOf = _.rightSectionsByPath,
                targetInclusionsOf = _.leftFingerprintedInclusionsByPath,
                otherInclusionsOf = _.rightFingerprintedInclusionsByPath,
                buildAllSides = (b, l, r) => Match.AllSides(b, l, r)
              )

              val afterBoth = recoverForDuplicateSide(
                initialState = afterLeft,
                anchorGroups = duplicateGroupsOnRight,
                targetSide = rightSide,
                otherSide = leftSide,
                extractTarget = _.rightElement,
                extractOther = _.leftElement,
                extractPairwise = {
                  case Match.BaseAndRight(b, r) => Some((b, r))
                  case _                        => None
                },
                targetSectionsByPathOf = _.rightSectionsByPath,
                otherSectionsByPathOf = _.leftSectionsByPath,
                targetInclusionsOf = _.rightFingerprintedInclusionsByPath,
                otherInclusionsOf = _.leftFingerprintedInclusionsByPath,
                buildAllSides = (b, r, l) => Match.AllSides(b, l, r)
              )

              if afterBoth eq this then this
              else
                afterBoth.checkInvariant()
                afterBoth
              end if
            end if
          end if
        end if
      end withSubsumedDuplicateAllSidesMatches

      def withAbuttingDuplicatePairwiseMatches: MatchesAndTheirSections =
        val allSidesMatches = matches.collect {
          case m: Match.AllSides[Section[Element]] => m
        }

        if allSidesMatches.size < 2 then this
        else
          val duplicatesOnRight = duplicateAllSidesAnchorsBy(allSidesMatches)(
            m => (m.baseElement, m.leftElement)
          )
          val duplicatesOnLeft = duplicateAllSidesAnchorsBy(allSidesMatches)(
            m => (m.baseElement, m.rightElement)
          )

          if duplicatesOnRight.isEmpty && duplicatesOnLeft.isEmpty then this
          else
            // Index base sections by (path, startOffset) and
            // (path, onePastEndOffset) for O(1) exact-abutment lookup.
            val baseByStart =
              baseSectionsByPath.flatMap { case (path, seen) =>
                seen.iterator.distinct.map(s => (path, s.startOffset) -> s)
              }
            val baseByEnd =
              baseSectionsByPath.flatMap { case (path, seen) =>
                seen.iterator.distinct.map(s => (path, s.onePastEndOffset) -> s)
              }

            def contentMatches(
                baseFileId: Int,
                baseStart: Int,
                size: Int,
                targetSide: PrecomputedSide,
                targetFileId: Int,
                targetStart: Int
            ): Boolean =
              val baseContent   = baseSide.contents(baseFileId)
              val targetContent = targetSide.contents(targetFileId)
              var i             = 0
              while i < size do
                if !elementEq.eqv(
                    baseContent(baseStart + i),
                    targetContent(targetStart + i)
                  )
                then return false
                end if
                i += 1
              end while
              true
            end contentMatches

            def recoverForSide(
                state: MatchesAndTheirSections,
                anchors: Vector[Match.AllSides[Section[Element]]],
                targetSide: PrecomputedSide,
                extractTarget: Match.AllSides[Section[Element]] => Section[
                  Element
                ],
                targetSectionsByPathOf: MatchesAndTheirSections => Map[
                  Path,
                  SectionsSeen
                ],
                isExpectedPairwiseKind: GenericMatch[Element] => Boolean,
                buildPairwise: (
                    Section[Element],
                    Section[Element]
                ) => GenericMatch[Element]
            ): MatchesAndTheirSections =
              anchors.foldLeft(state) { (currentState, anchor) =>
                val baseSec    = anchor.baseElement
                val basePath   = baseSources.pathFor(baseSec)
                val baseFileId = baseSide.fileIndexByPath(basePath)
                val tgtSec     = extractTarget(anchor)
                val tgtPath    = targetSide.sources.pathFor(tgtSec)
                val tgtFileId  = targetSide.fileIndexByPath(tgtPath)
                val tgtFileLen = targetSide.fileSizes(tgtFileId)

                def tryAbutting(
                    s: MatchesAndTheirSections,
                    baseAdjOpt: Option[Section[Element]],
                    isTrailing: Boolean
                ): MatchesAndTheirSections =
                  baseAdjOpt match
                    case None          => s
                    case Some(baseAdj) =>
                      val existingOnBase =
                        s.sectionsAndTheirMatches.get(baseAdj)
                      if existingOnBase.isEmpty ||
                        !existingOnBase.forall(isExpectedPairwiseKind) ||
                        existingOnBase.size + 1 > ambiguousMatchesThreshold
                      then s
                      else
                        val size      = baseAdj.size
                        val candStart =
                          if isTrailing then tgtSec.onePastEndOffset
                          else tgtSec.startOffset - size
                        val candEnd = candStart + size
                        if candStart < 0 || candEnd > tgtFileLen then s
                        else
                          val tgtSeen = targetSectionsByPathOf(s)
                            .getOrElse(tgtPath, SectionsSeen.empty)
                          val intersectsExisting =
                            tgtSeen
                              .filterIntersections((candStart, candEnd))
                              .nonEmpty
                          if intersectsExisting ||
                            !contentMatches(
                              baseFileId,
                              baseAdj.startOffset,
                              size,
                              targetSide,
                              tgtFileId,
                              candStart
                            )
                          then s
                          else
                            val newTargetSec =
                              targetSide.sources.section(tgtPath)(
                                candStart,
                                size
                              )
                            val newMatch = buildPairwise(baseAdj, newTargetSec)
                            if s.contains(newMatch) then s
                            else s.withMatch(newMatch)
                            end if
                          end if
                        end if
                      end if
                end tryAbutting

                val afterLeading = tryAbutting(
                  currentState,
                  baseByEnd.get((basePath, baseSec.startOffset)),
                  isTrailing = false
                )
                tryAbutting(
                  afterLeading,
                  baseByStart.get((basePath, baseSec.onePastEndOffset)),
                  isTrailing = true
                )
              }
            end recoverForSide

            val afterRight = recoverForSide(
              state = this,
              anchors = duplicatesOnRight,
              targetSide = rightSide,
              extractTarget = _.rightElement,
              targetSectionsByPathOf = _.rightSectionsByPath,
              isExpectedPairwiseKind = {
                case _: Match.BaseAndRight[?] => true
                case _                        => false
              },
              buildPairwise = (b, r) => Match.BaseAndRight(b, r)
            )

            val afterBoth = recoverForSide(
              state = afterRight,
              anchors = duplicatesOnLeft,
              targetSide = leftSide,
              extractTarget = _.leftElement,
              targetSectionsByPathOf = _.leftSectionsByPath,
              isExpectedPairwiseKind = {
                case _: Match.BaseAndLeft[?] => true
                case _                       => false
              },
              buildPairwise = (b, l) => Match.BaseAndLeft(b, l)
            )

            if afterBoth eq this then this
            else
              afterBoth.checkInvariant()
              afterBoth.reconciliationPostcondition()
              afterBoth
            end if
          end if
        end if
      end withAbuttingDuplicatePairwiseMatches

      def parallelMatchesOnly: MatchesAndTheirSections =
        // PLAN:

        // 1. Build up sources composed of matched sections concatenated
        // together by path preserving their original order.

        val baseMatchedSections =
          sectionsAndTheirMatches.sets
            .map((key, values) => key -> values.head)
            .collect {
              case (section, Match.AllSides(baseSection, _, _))
                  if section == baseSection =>
                section
              case (section, Match.BaseAndLeft(baseSection, _))
                  if section == baseSection =>
                section
              case (section, Match.BaseAndRight(baseSection, _))
                  if section == baseSection =>
                section
            }

        val leftMatchedSections =
          sectionsAndTheirMatches.sets
            .map((key, values) => key -> values.head)
            .collect {
              case (section, Match.AllSides(_, leftSection, _))
                  if section == leftSection =>
                section
              case (section, Match.BaseAndLeft(_, leftSection))
                  if section == leftSection =>
                section
              case (section, Match.LeftAndRight(leftSection, _))
                  if section == leftSection =>
                section
            }

        val rightMatchedSections =
          sectionsAndTheirMatches.sets
            .map((key, values) => key -> values.head)
            .collect {
              case (section, Match.AllSides(_, _, rightSection))
                  if section == rightSection =>
                section
              case (section, Match.BaseAndRight(_, rightSection))
                  if section == rightSection =>
                section
              case (section, Match.LeftAndRight(_, rightSection))
                  if section == rightSection =>
                section
            }

        case class MetaMatchContentSources(
            override val contentsByPath: Map[Path, IndexedSeq[
              Section[Element]
            ]],
            override val label: String
        ) extends MappedContentSources[Path, Section[Element]]

        def sourcesForMetaMatching(label: String)(
            sources: Sources[Path, Element],
            matchedSections: Iterable[Section[Element]]
        ) = MetaMatchContentSources(
          contentsByPath = matchedSections
            .groupBy(sources.pathFor)
            .map((path, sections) =>
              path -> sections.toIndexedSeq
                .sortBy(section =>
                  // NOTE: use the negative of the section size as a tiebreaker
                  // if more than one section has the same start offset. This
                  // makes sure that a subsuming section comes *before* any
                  // sections that it might subsume, so it can't interpose
                  // itself within what would have been a run of parallel
                  // subsumed sections; that way we don't accidentally split
                  // what should be larger meta-matches. That can occur when the
                  // subsuming section is contributed by a larger pairwise match
                  // that subsumes several all-sides matches, and the first
                  // all-sides match aligns with the start of the pairwise
                  // match. The test
                  // `SectionedCodeExtensionTest.codeMotionAmbiguousWithAPreservation`
                  // has an example of this.
                  section.startOffset -> -section.size
                )
            ),
          label = label
        )

        val baseSourcesForMetaMatching =
          sourcesForMetaMatching("meta-base")(
            baseSources,
            baseMatchedSections
          )
        val leftSourcesForMetaMatching =
          sourcesForMetaMatching("meta-left")(
            leftSources,
            leftMatchedSections
          )
        val rightSourcesForMetaMatching =
          sourcesForMetaMatching("meta-right")(
            rightSources,
            rightMatchedSections
          )

        // 2. Apply `MatchAnalysis.of` to these sections, using the
        // potential match key of the section to underpin equality and
        // hashing.

        object metaMatchConfiguration extends AbstractConfiguration:
          override val minimumMatchSize: Int                    = 1
          override val thresholdSizeFractionForMatching: Double = 0
          override val minimumAmbiguousMatchSize: Int           = 1
          override val ambiguousMatchesThreshold: Int           = Int.MaxValue
          override val progressRecording: ProgressRecording     =
            configuration.progressRecording
          override val label: String = "Meta-match analysis"
        end metaMatchConfiguration

        given Eq[Section[Element]] = Eq.by(_.content: Seq[Element])

        given Funnel[Section[Element]] with
          override def funnel(
              from: Section[Element],
              into: PrimitiveSink
          ): Unit =
            from.content.foreach(summon[Funnel[Element]].funnel(_, into))

        end given

        // Stage 1: primary meta-matching on the combined meta-sources
        // (preserving pairwise sections as structural barriers between
        // AllSides runs and generating pairwise matches for uncovered pairs).
        val metaMatchAnalysis = emptyInContextOf(
          baseSourcesForMetaMatching,
          leftSourcesForMetaMatching,
          rightSourcesForMetaMatching
        )(metaMatchConfiguration).withAllMatchesOfAtLeastTheSureFireWindowSize

        val metaMatches = metaMatchAnalysis.matches

        // 3. The resulting meta-matches provide parallel sequences of sections
        // that are unzipped to yield corresponding all-sides and pairwise
        // matches.

        // NOTE: because meta-matching starts with matched *sections* and
        // ignores gaps, we have to guard against sections that would have
        // formed the sides of a suppressed outer match making a second attempt
        // at building a match.
        val backTranslatedStage1Matches = metaMatches
          .flatMap {
            case Match.AllSides(
                  baseMetaSection,
                  leftMetaSection,
                  rightMetaSection
                ) =>
              (baseMetaSection.content `lazyZip` leftMetaSection.content `lazyZip` rightMetaSection.content)
                .collect {
                  case (baseSection, leftSection, rightSection)
                      if !isSubsumedNonTriviallyByAnAllSidesMatch(
                        baseSection,
                        leftSection,
                        rightSection
                      ) =>
                    Match.AllSides(baseSection, leftSection, rightSection)
                }
            case Match.BaseAndLeft(baseMetaSection, leftMetaSection) =>
              (baseMetaSection.content `lazyZip` leftMetaSection.content)
                .collect {
                  case (baseSection, leftSection)
                      if !isSubsumedNonTriviallyByAMatchOnTheBaseAndLeft(
                        baseSection,
                        leftSection
                      ) =>
                    Match.BaseAndLeft(baseSection, leftSection)
                }
            case Match.BaseAndRight(baseMetaSection, rightMetaSection) =>
              (baseMetaSection.content `lazyZip` rightMetaSection.content)
                .collect {
                  case (baseSection, rightSection)
                      if !isSubsumedNonTriviallyByAMatchOnTheBaseAndRight(
                        baseSection,
                        rightSection
                      ) =>
                    Match.BaseAndRight(baseSection, rightSection)
                }
            case Match.LeftAndRight(leftMetaSection, rightMetaSection) =>
              (leftMetaSection.content `lazyZip` rightMetaSection.content)
                .collect {
                  case (leftSection, rightSection)
                      if !isSubsumedNonTriviallyByAMatchOnTheLeftAndRight(
                        leftSection,
                        rightSection
                      ) =>
                    Match.LeftAndRight(leftSection, rightSection)
                }
          }

        // Stage 2: when ambiguous AllSides matches exist, recover residual
        // 1-to-2+ duplicate runs of >= 2 AllSides sections left uncovered by
        // Stage 1, operating on AllSides-only meta-sources so pairwise ghost
        // outlines do not split duplicate AllSides runs.
        val hasAmbiguousAllSidesMatches: Boolean =
          sectionsAndTheirMatches.sets.valuesIterator.exists {
            matchesForSection =>
              var allSidesCount = 0
              val iter          = matchesForSection.iterator
              while iter.hasNext && allSidesCount < 2 do
                if iter.next().isAnAllSidesMatch then allSidesCount += 1
              end while
              allSidesCount >= 2
          }

        val recoveredDuplicateAllSidesMatches: Set[GenericMatch[Element]] =
          if !hasAmbiguousAllSidesMatches then Set.empty
          else
            val minimumDuplicateRunSize = 2

            val stage1AllSides = backTranslatedStage1Matches.collect {
              case m: Match.AllSides[Section[Element]] => m
            }
            val coveredBase  = stage1AllSides.map(_.baseElement)
            val coveredLeft  = stage1AllSides.map(_.leftElement)
            val coveredRight = stage1AllSides.map(_.rightElement)

            val stage1BaseLeftPairs =
              stage1AllSides.map(m => (m.baseElement, m.leftElement))
            val stage1BaseRightPairs =
              stage1AllSides.map(m => (m.baseElement, m.rightElement))
            val stage1LeftRightPairs =
              stage1AllSides.map(m => (m.leftElement, m.rightElement))

            def orderedAllSidesByPath(
                sources: Sources[Path, Element],
                predicate: (Section[Element], GenericMatch[Element]) => Boolean
            ): Map[Path, IndexedSeq[Section[Element]]] =
              sectionsAndTheirMatches.sets
                .collect {
                  case (section, values)
                      if values.exists(m => predicate(section, m)) =>
                    section
                }
                .groupBy(sources.pathFor)
                .map { case (path, sections) =>
                  path -> sections.toIndexedSeq.sortBy(_.startOffset)
                }

            val baseAllSidesByPath = orderedAllSidesByPath(
              baseSources,
              {
                case (section, Match.AllSides(baseSection, _, _)) =>
                  section == baseSection
                case _ => false
              }
            )
            val leftAllSidesByPath = orderedAllSidesByPath(
              leftSources,
              {
                case (section, Match.AllSides(_, leftSection, _)) =>
                  section == leftSection
                case _ => false
              }
            )
            val rightAllSidesByPath = orderedAllSidesByPath(
              rightSources,
              {
                case (section, Match.AllSides(_, _, rightSection)) =>
                  section == rightSection
                case _ => false
              }
            )

            def unmatchedInclusionsFor(
                allSidesByPath: Map[Path, IndexedSeq[Section[Element]]],
                coveredSections: Set[Section[Element]]
            ): (Map[Path, FingerprintedInclusions], Boolean) =
              var anyEligibleRun = false
              val dietByPath     = allSidesByPath.map { case (path, sections) =>
                var diet = Diet.empty[Int]
                var i    = 0
                while i < sections.size do
                  if !coveredSections.contains(sections(i)) then
                    val runStart = i
                    while i + 1 < sections.size &&
                      !coveredSections.contains(sections(i + 1))
                    do i += 1
                    end while
                    if i - runStart + 1 >= minimumDuplicateRunSize then
                      anyEligibleRun = true
                    end if
                    diet = diet.addRange(CatsInclusiveRange(runStart, i))
                  end if
                  i += 1
                end while
                path -> diet
              }
              (dietByPath, anyEligibleRun)
            end unmatchedInclusionsFor

            val (baseUnmatched, baseHasEligible) =
              unmatchedInclusionsFor(baseAllSidesByPath, coveredBase)
            val (leftUnmatched, leftHasEligible) =
              unmatchedInclusionsFor(leftAllSidesByPath, coveredLeft)
            val (rightUnmatched, rightHasEligible) =
              unmatchedInclusionsFor(rightAllSidesByPath, coveredRight)

            if !baseHasEligible && !leftHasEligible && !rightHasEligible then
              Set.empty
            else
              object residualMetaConfiguration extends AbstractConfiguration:
                override val minimumMatchSize: Int = minimumDuplicateRunSize
                override val thresholdSizeFractionForMatching: Double = 0
                override val minimumAmbiguousMatchSize: Int           = 1
                override val ambiguousMatchesThreshold: Int       = Int.MaxValue
                override val progressRecording: ProgressRecording =
                  SilentProgressRecording
                override val label: String = ""
              end residualMetaConfiguration

              val residualAnalysis = emptyInternalInContextOf(
                MetaMatchContentSources(
                  baseAllSidesByPath,
                  "residual-meta-base"
                ),
                MetaMatchContentSources(
                  leftAllSidesByPath,
                  "residual-meta-left"
                ),
                MetaMatchContentSources(
                  rightAllSidesByPath,
                  "residual-meta-right"
                )
              )(residualMetaConfiguration)

              def recoverForSide(
                  targetSideIndex: Int,
                  unmatchedForTarget: Map[Path, FingerprintedInclusions],
                  hasEligibleRun: Boolean,
                  isStage1Paired: (
                      Section[Element],
                      Section[Element],
                      Section[Element]
                  ) => Boolean
              ): Set[GenericMatch[Element]] =
                if !hasEligibleRun then Set.empty
                else
                  residualAnalysis
                    .recoverResidualAllSidesMatchesForSide(
                      targetSideIndex = targetSideIndex,
                      initialUnmatchedForTarget = unmatchedForTarget,
                      minimumRunSize = minimumDuplicateRunSize
                    )
                    .flatMap { case Match.AllSides(pB, pL, pR) =>
                      val triples =
                        pB.content `lazyZip` pL.content `lazyZip` pR.content
                      if triples.forall(isStage1Paired) then
                        triples.collect {
                          case (bSec, lSec, rSec)
                              if !isSubsumedNonTriviallyByAnAllSidesMatch(
                                bSec,
                                lSec,
                                rSec
                              ) =>
                            Match.AllSides(bSec, lSec, rSec)
                        }
                      else Seq.empty
                      end if
                    }

              recoverForSide(
                targetSideIndex = 0,
                unmatchedForTarget = baseUnmatched,
                hasEligibleRun = baseHasEligible,
                isStage1Paired =
                  (_, l, r) => stage1LeftRightPairs.contains((l, r))
              ) union recoverForSide(
                targetSideIndex = 1,
                unmatchedForTarget = leftUnmatched,
                hasEligibleRun = leftHasEligible,
                isStage1Paired =
                  (b, _, r) => stage1BaseRightPairs.contains((b, r))
              ) union recoverForSide(
                targetSideIndex = 2,
                unmatchedForTarget = rightUnmatched,
                hasEligibleRun = rightHasEligible,
                isStage1Paired =
                  (b, l, _) => stage1BaseLeftPairs.contains((b, l))
              )
            end if
          end if
        end recoveredDuplicateAllSidesMatches

        val backTranslatedParallelMatches =
          backTranslatedStage1Matches union recoveredDuplicateAllSidesMatches

        // NOTE: need to build a new instance of `MatchesAndTheirSections` for
        // the back-translated matches, because the thinning out of ambiguous
        // matches performed by the meta-matching and back translation above
        // means there are new opportunities for matches to be generated - while
        // the vast majority of these are redundant pairwise matches, there are
        // some that are vital to capture things such as moves with migrated
        // edits / deletions - the test
        // `SectionedCodeExtensionTest.codeMotionAmbiguousWithAPreservation` has
        // an example of this.
        val backTranslatedMatchesAndTheirSections =
          MatchesAndTheirSections.empty.withMatches(
            backTranslatedParallelMatches
          )

        val result =
          backTranslatedMatchesAndTheirSections.cleanUpPairwiseMatches

        result.checkInvariant()

        result
      end parallelMatchesOnly

      private def isSubsumedNonTriviallyByAnAllSidesMatch(
          baseSection: Section[Element],
          leftSection: Section[Element],
          rightSection: Section[Element]
      ) =
        val subsumingOnBase =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            baseSources,
            baseSectionsByPath
          )(
            baseSection,
            includeTrivialSubsumption = false
          )

        val subsumingOnLeft =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            leftSources,
            leftSectionsByPath
          )(
            leftSection,
            includeTrivialSubsumption = false
          )

        val subsumingOnRight =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            rightSources,
            rightSectionsByPath
          )(
            rightSection,
            includeTrivialSubsumption = false
          )

        (subsumingOnBase intersect subsumingOnLeft intersect subsumingOnRight).nonEmpty
      end isSubsumedNonTriviallyByAnAllSidesMatch

      private def isSubsumedNonTriviallyByAMatchOnTheLeftAndRight(
          leftSection: Section[Element],
          rightSection: Section[Element]
      ) =
        val subsumingOnLeft =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            leftSources,
            leftSectionsByPath
          )(
            leftSection,
            includeTrivialSubsumption = false
          )

        val subsumingOnRight =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            rightSources,
            rightSectionsByPath
          )(
            rightSection,
            includeTrivialSubsumption = false
          )

        (subsumingOnLeft intersect subsumingOnRight).nonEmpty
      end isSubsumedNonTriviallyByAMatchOnTheLeftAndRight

      private def isSubsumedNonTriviallyByAMatchOnTheBaseAndRight(
          baseSection: Section[Element],
          rightSection: Section[Element]
      ) =
        val subsumingOnBase =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            baseSources,
            baseSectionsByPath
          )(
            baseSection,
            includeTrivialSubsumption = false
          )

        val subsumingOnRight =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            rightSources,
            rightSectionsByPath
          )(
            rightSection,
            includeTrivialSubsumption = false
          )

        (subsumingOnBase intersect subsumingOnRight).nonEmpty
      end isSubsumedNonTriviallyByAMatchOnTheBaseAndRight

      private def isSubsumedNonTriviallyByAMatchOnTheBaseAndLeft(
          baseSection: Section[Element],
          leftSection: Section[Element]
      ) =
        val subsumingOnBase =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            baseSources,
            baseSectionsByPath
          )(
            baseSection,
            includeTrivialSubsumption = false
          )

        val subsumingOnLeft =
          subsumingMatches(
            sectionsAndTheirMatches
          )(
            leftSources,
            leftSectionsByPath
          )(
            leftSection,
            includeTrivialSubsumption = false
          )

        (subsumingOnBase intersect subsumingOnLeft).nonEmpty
      end isSubsumedNonTriviallyByAMatchOnTheBaseAndLeft

      private def withMatches(
          matches: Iterable[GenericMatch[Element]]
      ): MatchesAndTheirSections =
        matches.foldLeft(this)(_ `withMatch` _)

      private def withMatches(
          matches: Set[GenericMatch[Element]],
          haveTrimmedMatches: Boolean
      ): MatchingResult =
        val updatedMatchesAndTheirSections =
          withMatches(matches)

        val pathInclusions =
          if !haveTrimmedMatches then
            case class PathInclusionsImplementation(
                basePaths: Set[Path],
                leftPaths: Set[Path],
                rightPaths: Set[Path]
            ) extends PathInclusions:
              override def isIncludedOnBase(basePath: Path): Boolean =
                basePaths.contains(basePath)

              override def isIncludedOnLeft(leftPath: Path): Boolean =
                leftPaths.contains(leftPath)

              override def isIncludedOnRight(rightPath: Path): Boolean =
                rightPaths.contains(rightPath)

              def addPathOnBaseFor(
                  baseSection: Section[Element]
              ): PathInclusionsImplementation =
                copy(basePaths = basePaths + baseSources.pathFor(baseSection))
              def addPathOnLeftFor(
                  leftSection: Section[Element]
              ): PathInclusionsImplementation =
                copy(leftPaths = leftPaths + leftSources.pathFor(leftSection))
              def addPathOnRightFor(
                  rightSection: Section[Element]
              ): PathInclusionsImplementation =
                copy(rightPaths =
                  rightPaths + rightSources.pathFor(rightSection)
                )
            end PathInclusionsImplementation

            matches.foldLeft(
              PathInclusionsImplementation(Set.empty, Set.empty, Set.empty)
            )((partialPathInclusions, aMatch) =>
              aMatch match
                case Match.AllSides(baseSection, leftSection, rightSection) =>
                  partialPathInclusions
                    .addPathOnBaseFor(baseSection)
                    .addPathOnLeftFor(leftSection)
                    .addPathOnRightFor(rightSection)
                case Match.BaseAndLeft(baseSection, leftSection) =>
                  partialPathInclusions
                    .addPathOnBaseFor(baseSection)
                    .addPathOnLeftFor(leftSection)
                case Match.BaseAndRight(baseSection, rightSection) =>
                  partialPathInclusions
                    .addPathOnBaseFor(baseSection)
                    .addPathOnRightFor(rightSection)
                case Match.LeftAndRight(leftSection, rightSection) =>
                  partialPathInclusions
                    .addPathOnLeftFor(leftSection)
                    .addPathOnRightFor(rightSection)
            )
          else PathInclusions.all

        MatchingResult(
          matchesAndTheirSections = updatedMatchesAndTheirSections,
          numberOfMatchesForTheGivenWindowSize = matches.size,
          estimatedWindowSizeForOptimalMatch =
            estimateOptimalMatchSize(matches),
          pathInclusions = pathInclusions
        )
      end withMatches

      private def cleanUpPairwiseMatches: MatchesAndTheirSections =
        val redundantMatches: mutable.Set[PairwiseMatch] = mutable.Set.empty
        val allSidesMatchesForAddition
            : mutable.Set[Match.AllSides[Section[Element]]] = mutable.Set.empty

        matches.foreach {
          case baseAndLeft @ Match.BaseAndLeft(baseSection, leftSection)
              if !redundantMatches.contains(baseAndLeft) =>
            val matchesSharingBaseSection =
              sectionsAndTheirMatches.get(baseSection)
            val matchesSharingLeftSection =
              sectionsAndTheirMatches.get(leftSection)
            val matchIsEclipsedByExistingAllSidesMatch =
              matchesSharingBaseSection
                .intersect(matchesSharingLeftSection)
                .exists(_.isAnAllSidesMatch)

            if matchIsEclipsedByExistingAllSidesMatch then
              redundantMatches.add(baseAndLeft)
            else
              var baseAndLeftIsRedundant: Boolean = false
              val rightSectionsToCompleteAllSidesMatches
                  : mutable.Buffer[Section[Element]] = mutable.Buffer.empty

              (matchesSharingBaseSection union matchesSharingLeftSection)
                .foreach {
                  case Match.AllSides(_, _, rightSection) =>
                    baseAndLeftIsRedundant = true
                    rightSectionsToCompleteAllSidesMatches.append(rightSection)

                  case baseAndRight @ Match.BaseAndRight(_, rightSection) =>
                    baseAndLeftIsRedundant = true
                    redundantMatches.add(baseAndRight)
                    rightSectionsToCompleteAllSidesMatches.append(rightSection)

                  case leftAndRight @ Match.LeftAndRight(_, rightSection) =>
                    baseAndLeftIsRedundant = true
                    redundantMatches.add(leftAndRight)
                    rightSectionsToCompleteAllSidesMatches.append(rightSection)
                  case _ =>
                }

              if baseAndLeftIsRedundant then redundantMatches.add(baseAndLeft)

              rightSectionsToCompleteAllSidesMatches.foreach { rightSection =>
                allSidesMatchesForAddition.add(
                  Match.AllSides(
                    baseSection,
                    leftSection,
                    rightSection
                  )
                )
              }
            end if

          case baseAndRight @ Match.BaseAndRight(baseSection, rightSection)
              if !redundantMatches.contains(baseAndRight) =>
            val matchesSharingBaseSection =
              sectionsAndTheirMatches.get(baseSection)
            val matchesSharingRightSection =
              sectionsAndTheirMatches.get(rightSection)
            val matchIsEclipsedByExistingAllSidesMatch =
              matchesSharingBaseSection
                .intersect(matchesSharingRightSection)
                .exists(_.isAnAllSidesMatch)

            if matchIsEclipsedByExistingAllSidesMatch then
              redundantMatches.add(baseAndRight)
            else
              var baseAndRightIsRedundant: Boolean = false
              val leftSectionsToCompleteAllSidesMatches
                  : mutable.Buffer[Section[Element]] = mutable.Buffer.empty

              (matchesSharingBaseSection union matchesSharingRightSection)
                .foreach {
                  case Match.AllSides(_, leftSection, _) =>
                    baseAndRightIsRedundant = true
                    leftSectionsToCompleteAllSidesMatches.append(leftSection)

                  case baseAndLeft @ Match.BaseAndLeft(_, leftSection) =>
                    baseAndRightIsRedundant = true
                    redundantMatches.add(baseAndLeft)
                    leftSectionsToCompleteAllSidesMatches.append(leftSection)

                  case leftAndRight @ Match.LeftAndRight(leftSection, _) =>
                    baseAndRightIsRedundant = true
                    redundantMatches.add(leftAndRight)
                    leftSectionsToCompleteAllSidesMatches.append(leftSection)

                  case _ =>
                }

              if baseAndRightIsRedundant then redundantMatches.add(baseAndRight)

              leftSectionsToCompleteAllSidesMatches.foreach { leftSection =>
                allSidesMatchesForAddition.add(
                  Match.AllSides(
                    baseSection,
                    leftSection,
                    rightSection
                  )
                )
              }
            end if

          case leftAndRight @ Match.LeftAndRight(leftSection, rightSection)
              if !redundantMatches.contains(leftAndRight) =>
            val matchesSharingLeftSection =
              sectionsAndTheirMatches.get(leftSection)
            val matchesSharingRightSection =
              sectionsAndTheirMatches.get(rightSection)
            val matchIsEclipsedByExistingAllSidesMatch =
              matchesSharingLeftSection
                .intersect(matchesSharingRightSection)
                .exists(_.isAnAllSidesMatch)

            if matchIsEclipsedByExistingAllSidesMatch then
              redundantMatches.add(leftAndRight)
            else
              var leftAndRightIsRedundant: Boolean = false
              val baseSectionsToCompleteAllSidesMatches
                  : mutable.Buffer[Section[Element]] = mutable.Buffer.empty

              (matchesSharingLeftSection union matchesSharingRightSection)
                .foreach {
                  case Match.AllSides(baseSection, _, _) =>
                    leftAndRightIsRedundant = true
                    baseSectionsToCompleteAllSidesMatches.append(baseSection)

                  case baseAndLeft @ Match.BaseAndLeft(baseSection, _) =>
                    leftAndRightIsRedundant = true
                    redundantMatches.add(baseAndLeft)
                    baseSectionsToCompleteAllSidesMatches.append(baseSection)

                  case baseAndRight @ Match.BaseAndRight(baseSection, _) =>
                    leftAndRightIsRedundant = true
                    redundantMatches.add(baseAndRight)
                    baseSectionsToCompleteAllSidesMatches.append(baseSection)

                  case _ =>
                }

              if leftAndRightIsRedundant then redundantMatches.add(leftAndRight)

              baseSectionsToCompleteAllSidesMatches.foreach { baseSection =>
                allSidesMatchesForAddition.add(
                  Match.AllSides(
                    baseSection,
                    leftSection,
                    rightSection
                  )
                )
              }
            end if

          case _ =>
        }

        if redundantMatches.nonEmpty then
          logger.debug(
            s"Removing redundant pairwise matches:\n${pprintCustomised(redundantMatches)} as their sections also belong to all-sides matches."
          )
        end if

        if allSidesMatchesForAddition.nonEmpty then
          logger.debug(
            s"Adding all-sides matches:\n${pprintCustomised(allSidesMatchesForAddition)} as they are implied by redundant pairwise matches."
          )
        end if

        withoutTheseMatches(redundantMatches).withMatches(
          allSidesMatchesForAddition
        )
      end cleanUpPairwiseMatches

      def reconcileOverlappingMatches(
          enabled: Boolean
      ): MatchesAndTheirSections =
        val matches = this.matches

        logger.debug(
          s"Reconciling matches:\n${pprintCustomised(matches)}"
        )

        val sessionLabel =
          "Checking for overlaps, number of matches remaining:".labelled

        val finalSessionLabel =
          "Number of matches reconciled to eliminate overlaps:".labelled

        val outcome =
          Using(
            progressRecording.newSession(
              label = sessionLabel,
              maximumProgress = matches.size,
              finalLabel = Some(finalSessionLabel)
            )(initialProgress = matches.size)
          ) { progressRecordingSession =>
            @tailrec
            def reconcileUsing(
                remainingMatchesAndTheirSections: MatchesAndTheirSections
            ): MatchesAndTheirSections =
              val matches = remainingMatchesAndTheirSections.matches

              val (unsplitMatchesWithoutOverlaps, splits) = matches
                .map(
                  remainingMatchesAndTheirSections.hiveOffNonOverlappedMatchFrom
                )
                .partitionMap(identity)

              progressRecordingSession.upTo(splits.size)

              def overlappingMatches =
                matches diff unsplitMatchesWithoutOverlaps

              if splits.isEmpty then
                remainingMatchesAndTheirSections.checkInvariant()

                remainingMatchesAndTheirSections
              else
                if !enabled then
                  // NASTY HACK: throwing an exception right in the middle of
                  // pristine monadic code. Read 'em and weep!
                  throw new AdmissibleFailure(
                    s"""Overlapping matches found: ${pprintCustomised(
                        overlappingMatches
                      )}.
                       |Consider setting the command line parameter `--minimum-match-size` to something larger than ${overlappingMatches.map {
                        case Match.AllSides(baseSection, _, _) =>
                          baseSection.size
                        case Match.BaseAndLeft(baseSection, _) =>
                          baseSection.size
                        case Match.BaseAndRight(baseSection, _) =>
                          baseSection.size
                        case Match.LeftAndRight(leftSection, _) =>
                          leftSection.size
                      }.min}.
                       |""".stripMargin
                  )
                end if

                val hivedOffMatches =
                  splits.flatMap(_.hivedOffNonOverlappedMatch)
                val remainingContestedMatches =
                  splits.flatMap(_.remainingContestedMatches)

                val withoutOverlaps =
                  remainingMatchesAndTheirSections.withoutTheseMatches(
                    overlappingMatches
                  )

                val withSplitsReintroduced =
                  withoutOverlaps.withMatches(
                    (hivedOffMatches `union` remainingContestedMatches)
                      .filterNot(
                        withoutOverlaps.contains
                      ) // TODO: is there any point in separating the hived off and contested matches in `HivedOffNonOverlappedMatchResult`?
                  )

                val refined =
                  withSplitsReintroduced.cleanUpPairwiseMatches

                reconcileUsing(refined)
              end if
            end reconcileUsing

            reconcileUsing(this)
          }

        // NOTE: do this and not a refutable pattern match so that any exception
        // can propagate through, specifically an `AdmissibleException` thrown
        // if reconciliation is disabled.
        val reconciled = outcome.get

        reconciled

      end reconcileOverlappingMatches

      private def startOffsetOnBase(
          aMatch: GenericMatch[Element]
      ): Option[Int] =
        aMatch.baseContribution.map(_.startOffset)

      private def startOffsetOnLeft(
          aMatch: GenericMatch[Element]
      ): Option[Int] =
        aMatch.leftContribution.map(_.startOffset)

      private def startOffsetOnRight(
          aMatch: GenericMatch[Element]
      ): Option[Int] =
        aMatch.rightContribution.map(_.startOffset)

      private def checkParallelMatchesGroups(): Unit =
        if parallelMatchesGroupIdsByMatch.nonEmpty then
          // The parallel matches groups should correspond to all the matches
          // and vice versa...
          assert(
            parallelMatchesGroupIdsByMatch.keySet == matches,
            s"""
               |If groups of parallel matches have been discovered, they should cover the overall population of matches exactly.
               |Parallel matches group keys minus those from the match set: ${pprintCustomised(
                parallelMatchesGroupIdsByMatch.keySet diff matches
              )}.
               |Match set minus those from parallel matches group keys: ${pprintCustomised(
                matches diff parallelMatchesGroupIdsByMatch.keySet
              )}.""".stripMargin
          )

          // Each group's matched sections on each side should lie on the same
          // path, given that they come from parallel matches. Furthermore,
          // those sections should occur in an order that is consistent with
          // those from the other sides - they can't 'cross-over' when we jump
          // from one side to another.
          parallelMatchesGroupIdsByMatch.toSeq
            .groupBy(_._2)
            .foreach { case (groupId, group) =>
              val matchesInGroup = group.map(_._1)

              assert(matchesInGroup.nonEmpty)

              case class SidePerspective(path: Path, startOffset: Int)

              case class MatchSynopsis(
                  base: Option[SidePerspective],
                  left: Option[SidePerspective],
                  right: Option[SidePerspective]
              )

              object MatchSynopsis:
                def apply(aMatch: GenericMatch[Element]): MatchSynopsis =
                  MatchSynopsis(
                    base = (pathOnBase(aMatch), startOffsetOnBase(aMatch))
                      .mapN(SidePerspective.apply),
                    left = (pathOnLeft(aMatch), startOffsetOnLeft(aMatch))
                      .mapN(SidePerspective.apply),
                    right = (pathOnRight(aMatch), startOffsetOnRight(aMatch))
                      .mapN(SidePerspective.apply)
                  )
              end MatchSynopsis

              val basePaths = matchesInGroup.flatMap(pathOnBase).toSet
              assert(
                basePaths.size <= 1,
                s"""Base paths for group $groupId of parallel matches should be the same,
                   |but vary: $basePaths.
                   |Matches are: ${pprintCustomised(
                    matchesInGroup.map(MatchSynopsis.apply)
                  )}""".stripMargin
              )

              val leftPaths = matchesInGroup.flatMap(pathOnLeft).toSet
              assert(
                leftPaths.size <= 1,
                s"""Left paths for group $groupId of parallel matches should be the same,
                   |but vary: $leftPaths.
                   |Matches are: ${pprintCustomised(
                    matchesInGroup.map(MatchSynopsis.apply)
                  )}""".stripMargin
              )

              val rightPaths = matchesInGroup.flatMap(pathOnRight).toSet
              assert(
                rightPaths.size <= 1,
                s"""Right paths for group $groupId of parallel matches should be the same,
                   |but vary: $rightPaths.
                   |Matches are: ${pprintCustomised(
                    matchesInGroup.map(MatchSynopsis.apply)
                  )}""".stripMargin
              )

              def checkOrderIsConsistentAcrossSides(
                  firstSide: String,
                  secondSide: String,
                  firstSideStartOffset: GenericMatch[Element] => Option[Int],
                  secondSideStartOffset: GenericMatch[Element] => Option[Int]
              ): Unit =
                extension (matches: Seq[GenericMatch[Element]])
                  private def sortWhereRelevantBy(
                      startOffsetOf: GenericMatch[Element] => Option[Int]
                  ): Seq[GenericMatch[Element]] =
                    val result = matches
                      .flatMap(aMatch =>
                        startOffsetOf(aMatch)
                          .map(offset => aMatch -> offset)
                      )
                      .sortBy(_._2)
                      .map(_._1)

                    // While we're here, let's confirm that the offsets actually
                    // *increase* within the group.
                    if result.nonEmpty then
                      result.zip(result.tail).foreach {
                        case (predecessor, successor) =>
                          (
                            startOffsetOf(predecessor),
                            startOffsetOf(successor)
                          ) match
                            case (
                                  Some(predecessorStartOffset),
                                  Some(successorStartOffset)
                                ) =>
                              assert(
                                predecessorStartOffset < successorStartOffset,
                                s"Found matches ${pprintCustomised(predecessor -> successor)} in group $groupId whose start offsets collide."
                              )
                            case _ =>
                      }
                    end if

                    result

                end extension

                // NOTE: in the next two bindings, we have to sort first
                // according to the other side's perspective. This is to avoid
                // situations where several matches happen to have the same
                // start offset on one side but different offsets on the other.
                // As sorting is stable, that could lead to the side with
                // colliding offsets having the 'wrong' initial order that would
                // be preserved by the sort. Tip of the hat to Jules for
                // spotting the pitfall in the first place.

                val matchesOrderedFromFirstSidePerspective =
                  matchesInGroup
                    .sortWhereRelevantBy(secondSideStartOffset)
                    .sortWhereRelevantBy(firstSideStartOffset)

                val matchesOrderedFromSecondSidePerspective =
                  matchesInGroup
                    .sortWhereRelevantBy(firstSideStartOffset)
                    .sortWhereRelevantBy(secondSideStartOffset)

                val commonMatches =
                  matchesOrderedFromFirstSidePerspective.toSet intersect matchesOrderedFromSecondSidePerspective.toSet

                val commonMatchesOrderedFromFirstSidePerspective =
                  matchesOrderedFromFirstSidePerspective.filter(
                    commonMatches.contains
                  )
                val commonMatchesOrderedFromSecondSidePerspective =
                  matchesOrderedFromSecondSidePerspective.filter(
                    commonMatches.contains
                  )

                assert(
                  commonMatchesOrderedFromFirstSidePerspective == commonMatchesOrderedFromSecondSidePerspective,
                  s"""
                     |In group $groupId, expected a consistent ordering of matches relevant to the sides $firstSide and $secondSide,
                     |on the $firstSide they are:
                     |${pprintCustomised(
                      commonMatchesOrderedFromFirstSidePerspective.map(
                        MatchSynopsis.apply
                      )
                    )}
                     |and on the $secondSide they are:
                     |${pprintCustomised(
                      commonMatchesOrderedFromSecondSidePerspective.map(
                        MatchSynopsis.apply
                      )
                    )}
                     |""".stripMargin
                )
              end checkOrderIsConsistentAcrossSides

              checkOrderIsConsistentAcrossSides(
                "base",
                "left",
                startOffsetOnBase,
                startOffsetOnLeft
              )
              checkOrderIsConsistentAcrossSides(
                "base",
                "right",
                startOffsetOnBase,
                startOffsetOnRight
              )
              checkOrderIsConsistentAcrossSides(
                "left",
                "right",
                startOffsetOnLeft,
                startOffsetOnRight
              )
            }

          // Finally, looking through the paths on each side, the matched
          // sections should be associated with parallel matches group ids so
          // that following matched sections don't exhibit gaps in the
          // associated group ids - in other words, groups may overlap or nest
          // each other on a given side, but they can't have 'alien' matches
          // split them up into separate pieces.
          def checkGroupsAreNotSplitByAlienMatches(
              sectionsByPath: Map[Path, SectionsSeen]
          ): Unit =
            sectionsByPath.foreach { case (path, sectionsSeen) =>
              val affiliatedGroupIds =
                mutable.Set.empty[ParallelMatchesGroupId]
              val affiliatedSectionsByGroupId =
                mutable.Map.empty[ParallelMatchesGroupId, mutable.ListBuffer[
                  Section[Element]
                ]]
              val followingSectionsByDisappearedGroupId =
                mutable.Map.empty[ParallelMatchesGroupId, mutable.ListBuffer[
                  Section[Element]
                ]]
              val alienGroupSectionsBySplitGroupId =
                mutable.Map.empty[ParallelMatchesGroupId, mutable.ListBuffer[
                  Section[Element]
                ]]

              def groupIdsFor(
                  section: Section[Element]
              ): collection.Set[ParallelMatchesGroupId] =
                sectionsAndTheirMatches
                  .get(section)
                  .map(parallelMatchesGroupIdsByMatch)

              def groupIdAndMatchPairsFor(
                  section: Section[Element]
              ): collection.Set[
                (ParallelMatchesGroupId, GenericMatch[Element])
              ] =
                sectionsAndTheirMatches
                  .get(section)
                  .map(aMatch =>
                    parallelMatchesGroupIdsByMatch(aMatch) -> aMatch
                  )

              sectionsSeen.iterator.distinct.foreach { section =>
                val groupIds = groupIdsFor(section)

                val reappearingGroupIds = groupIds.intersect(
                  followingSectionsByDisappearedGroupId.keySet
                )

                reappearingGroupIds.foreach { reappearingGroupId =>
                  followingSectionsByDisappearedGroupId
                    .remove(
                      reappearingGroupId
                    )
                    .foreach {
                      alienGroupSectionsBySplitGroupId.addOne(
                        reappearingGroupId,
                        _
                      )
                    }
                }

                val disappearingGroupIds = affiliatedGroupIds.diff(groupIds)

                disappearingGroupIds.foreach { disappearingGroupId =>
                  affiliatedGroupIds.remove(disappearingGroupId)
                  followingSectionsByDisappearedGroupId.addOne(
                    disappearingGroupId,
                    mutable.ListBuffer.empty
                  )
                }
                followingSectionsByDisappearedGroupId.foreach {
                  case (disappearedGroupId, followingSections) =>
                    followingSections.append(section)
                }

                groupIds.foreach { groupId =>
                  affiliatedGroupIds.addOne(groupId)
                  affiliatedSectionsByGroupId.updateWith(groupId)(sections =>
                    Some(
                      sections
                        .getOrElse(mutable.ListBuffer.empty)
                        .append(section)
                    )
                  )
                }
              }

              assert(
                alienGroupSectionsBySplitGroupId.isEmpty,
                s"""Split groups found on path $path, these are: ${pprintCustomised(
                    alienGroupSectionsBySplitGroupId.map(
                      (splitGroupId, sections) =>
                        splitGroupId -> sections
                          .map(groupIdsFor)
                          .reduce(_ union _)
                    )
                  )}.
                   |Breakdown of section affiliations is as follows:
                   |${pprintCustomised(
                    alienGroupSectionsBySplitGroupId.map(
                      (splitGroupId, sections) =>
                        splitGroupId ->
                          affiliatedSectionsByGroupId(splitGroupId).toSeq
                            .concat(
                              sections
                            )
                            .sortBy(_.startOffset)
                            .map(section =>
                              (
                                section,
                                groupIdAndMatchPairsFor(section)
                              )
                            )
                    )
                  )}
                   |""".stripMargin
              )
            }

          checkGroupsAreNotSplitByAlienMatches(baseSectionsByPath)
          checkGroupsAreNotSplitByAlienMatches(leftSectionsByPath)
          checkGroupsAreNotSplitByAlienMatches(rightSectionsByPath)
        end if
      end checkParallelMatchesGroups

      private def reconciliationPostcondition(): Unit =
        baseSectionsByPath.values.flatMap(_.iterator).foreach { baseSection =>
          assert(!baseSubsumes(baseSection))
        }
        leftSectionsByPath.values.flatMap(_.iterator).foreach { leftSection =>
          assert(!leftSubsumes(leftSection))
        }
        rightSectionsByPath.values.flatMap(_.iterator).foreach { rightSection =>
          assert(!rightSubsumes(rightSection))
        }

        // No match should be redundant - i.e. no match should involve sections
        // that all belong to another match. This goes without saying for
        // all-sides matches, as any redundancy would imply equivalent
        // all-sides matches being associated with the same sections - this
        // isn't allowed by a `MultiDict` instance. The same applies for
        // pairwise matches of the same kind; pairwise matches of different
        // kinds can't make each other redundant.
        // What we have to watch out for are pairwise matches having *both*
        // sections also belonging to an all-sides match. Note that it *is*
        // legitimate to have a pairwise match sharing just one section with an
        // all-sides match; they are just ambiguous matches.

        val matchesBySectionPairs =
          matches.foldLeft(
            MultiDict.empty[(Section[Element], Section[Element]), Match[
              Section[Element]
            ]]
          )((matchesBySectionPairs, aMatch) =>
            aMatch match
              case Match.AllSides(baseSection, leftSection, rightSection) =>
                matchesBySectionPairs + ((
                  baseSection,
                  leftSection
                ) -> aMatch) + ((baseSection, rightSection) -> aMatch) + ((
                  leftSection,
                  rightSection
                ) -> aMatch)
              case Match.BaseAndLeft(baseSection, leftSection) =>
                matchesBySectionPairs + ((
                  baseSection,
                  leftSection
                ) -> aMatch)
              case Match.BaseAndRight(baseSection, rightSection) =>
                matchesBySectionPairs + ((
                  baseSection,
                  rightSection
                ) -> aMatch)
              case Match.LeftAndRight(leftSection, rightSection) =>
                matchesBySectionPairs + ((
                  leftSection,
                  rightSection
                ) -> aMatch)
          )

        matchesBySectionPairs.keySet.foreach { sectionPair =>
          val matches = matchesBySectionPairs.get(sectionPair)

          val (allSides, pairwiseMatches) =
            matches.partition(_.isAnAllSidesMatch)

          if allSides.nonEmpty then
            assert(
              pairwiseMatches.isEmpty,
              s"Found redundancy between pairwise matches: ${pprintCustomised(pairwiseMatches)} and an all-sides match in: ${pprintCustomised(allSides)}."
            )
          end if
        }

        checkParallelMatchesGroups()
      end reconciliationPostcondition

      private def pathOnBase(aMatch: GenericMatch[Element]): Option[Path] =
        aMatch match
          case Match.AllSides(baseSection, _, _) =>
            Some(baseSources.pathFor(baseSection))
          case Match.BaseAndLeft(baseSection, _) =>
            Some(baseSources.pathFor(baseSection))
          case Match.BaseAndRight(baseSection, _) =>
            Some(baseSources.pathFor(baseSection))
          case _ => None

      private def pathOnLeft(aMatch: GenericMatch[Element]): Option[Path] =
        aMatch match
          case Match.AllSides(_, leftSection, _) =>
            Some(leftSources.pathFor(leftSection))
          case Match.BaseAndLeft(_, leftSection) =>
            Some(leftSources.pathFor(leftSection))
          case Match.LeftAndRight(leftSection, _) =>
            Some(leftSources.pathFor(leftSection))
          case _ => None

      private def pathOnRight(aMatch: GenericMatch[Element]): Option[Path] =
        aMatch match
          case Match.AllSides(_, _, rightSection) =>
            Some(rightSources.pathFor(rightSection))
          case Match.BaseAndRight(_, rightSection) =>
            Some(rightSources.pathFor(rightSection))
          case Match.LeftAndRight(_, rightSection) =>
            Some(rightSources.pathFor(rightSection))
          case _ => None

      private def checkInvariant(): Unit =
        // Check that the breakdown of sections by path on each side is
        // consistent with `sectionsAndTheirMatches`...

        // We expect to tally either two lots of a given pairwise match or three
        // lots of a given all-sides match; we therefore scale the
        // raw multiplicities of the section to take this into account.
        val multiplicityScaleSubdivisibleByTwoOrThree = 6

        val multiplicityScaleDividedIntoAThirdForEachSideOfAnAllSidesMatch =
          multiplicityScaleSubdivisibleByTwoOrThree / 3

        val multiplicityScaleDividedIntoAHalfForEachSideOfAPairwiseMatch =
          multiplicityScaleSubdivisibleByTwoOrThree / 2

        // NOTE: we have to take into account the duplication of sections due to
        // ambiguous matches sharing the same section on a given side, so we
        // count the duplicates.

        val baseSectionMultiplicities = baseSectionsByPath.values
          .flatMap(_.iterator)
          .groupBy(identity)
          .map((section, group) =>
            section -> multiplicityScaleSubdivisibleByTwoOrThree * group.size
          )

        val leftSectionMultiplicities = leftSectionsByPath.values
          .flatMap(_.iterator)
          .groupBy(identity)
          .map((section, group) =>
            section -> multiplicityScaleSubdivisibleByTwoOrThree * group.size
          )

        val rightSectionMultiplicities = rightSectionsByPath.values
          .flatMap(_.iterator)
          .groupBy(identity)
          .map((section, group) =>
            section -> multiplicityScaleSubdivisibleByTwoOrThree * group.size
          )

        val tallyAllSides: Option[Int] => Option[Int] = {
          case Some(multiplicity) =>
            // Once we've accounted for the multiplicity, remove the entry.
            Option.unless(
              multiplicityScaleDividedIntoAThirdForEachSideOfAnAllSidesMatch == multiplicity
            )(
              multiplicity - multiplicityScaleDividedIntoAThirdForEachSideOfAnAllSidesMatch
            )
          // If we have an occurrence and there is no entry, start a negative
          // count.
          case None =>
            Some(
              -multiplicityScaleDividedIntoAThirdForEachSideOfAnAllSidesMatch
            )
        }

        val tallyPairwise: Option[Int] => Option[Int] = {
          case Some(multiplicity) =>
            // Once we've accounted for the multiplicity, remove the entry.
            Option.unless(
              multiplicityScaleDividedIntoAHalfForEachSideOfAPairwiseMatch == multiplicity
            )(
              multiplicity - multiplicityScaleDividedIntoAHalfForEachSideOfAPairwiseMatch
            )
          // If we have an occurrence and there is no entry, start a negative
          // count.
          case None =>
            Some(-multiplicityScaleDividedIntoAHalfForEachSideOfAPairwiseMatch)
        }

        // Here, we go through all the sections, not knowing what side they
        // belong to and tally the multiplicity contributions across the
        // relevant sides for the corresponding matches. This is why we scale
        // the multiplicities - we expect to revisit the same match from the POV
        // of each of its sides' sections; this has to be taken into account in
        // the tally.
        val (
          unbalancedBaseSectionMultiplicities,
          unbalancedLeftSectionMultiplicities,
          unbalancedRightSectionMultiplicities
        ) = sectionsAndTheirMatches.values.foldLeft(
          (
            baseSectionMultiplicities,
            leftSectionMultiplicities,
            rightSectionMultiplicities
          )
        ) {
          case (
                (
                  baseSectionMultiplicities,
                  leftSectionMultiplicities,
                  rightSectionMultiplicities
                ),
                aMatch
              ) =>
            aMatch match
              case Match.AllSides(
                    baseSection,
                    leftSection,
                    rightSection
                  ) =>
                (
                  baseSectionMultiplicities.updatedWith(baseSection)(
                    tallyAllSides
                  ),
                  leftSectionMultiplicities.updatedWith(leftSection)(
                    tallyAllSides
                  ),
                  rightSectionMultiplicities.updatedWith(rightSection)(
                    tallyAllSides
                  )
                )
              case Match.BaseAndLeft(
                    baseSection,
                    leftSection
                  ) =>
                (
                  baseSectionMultiplicities.updatedWith(baseSection)(
                    tallyPairwise
                  ),
                  leftSectionMultiplicities.updatedWith(leftSection)(
                    tallyPairwise
                  ),
                  rightSectionMultiplicities
                )
              case Match.BaseAndRight(
                    baseSection,
                    rightSection
                  ) =>
                (
                  baseSectionMultiplicities.updatedWith(baseSection)(
                    tallyPairwise
                  ),
                  leftSectionMultiplicities,
                  rightSectionMultiplicities.updatedWith(rightSection)(
                    tallyPairwise
                  )
                )
              case Match.LeftAndRight(
                    leftSection,
                    rightSection
                  ) =>
                (
                  baseSectionMultiplicities,
                  leftSectionMultiplicities.updatedWith(leftSection)(
                    tallyPairwise
                  ),
                  rightSectionMultiplicities.updatedWith(rightSection)(
                    tallyPairwise
                  )
                )
        }

        assert(
          unbalancedBaseSectionMultiplicities.isEmpty,
          s"Found unbalanced base section multiplicities, these are:\n${pprintCustomised(unbalancedBaseSectionMultiplicities)}"
        )
        assert(
          unbalancedLeftSectionMultiplicities.isEmpty,
          s"Found unbalanced left section multiplicities, these are:\n${pprintCustomised(unbalancedLeftSectionMultiplicities)}"
        )
        assert(
          unbalancedRightSectionMultiplicities.isEmpty,
          s"Found unbalanced right section multiplicities, these are:\n${pprintCustomised(unbalancedRightSectionMultiplicities)}"
        )

        // Make sure that we don't have combinations of different kinds of
        // pairwise matches that would be equivalent to all-sides matches...

        sectionsAndTheirMatches.sets.foreach {
          case (section, ambiguousMatchesSharingTheSameSection) =>
            val pairwiseMatches =
              ambiguousMatchesSharingTheSameSection.filter(!_.isAnAllSidesMatch)
            val pairwiseMatchKinds = pairwiseMatches.map(_.ordinal)
            assert(
              2 > pairwiseMatchKinds.size,
              s"Found at least two pairwise ambiguous matches of different kinds sharing the same section: ${pprintCustomised(section)} amongst: ${pprintCustomised(pairwiseMatches)}"
            )
        }
      end checkInvariant

      private def pareDownOrSuppressCompletely[MatchType <: GenericMatch[
        Element
      ]](
          aMatch: MatchType
      ): Option[DependentMatchType[MatchType]] =
        // NOTE: one thing to watch out is when fragments resulting from
        // larger pairwise matches being eaten into collide with equivalent
        // pairwise matches found by fingerprint matching. This can take the
        // form of the fragments coming first due to larger all-sides matches,
        // or the pairwise matches from fingerprint matching can be followed
        // by fragmentation if the all-sides eating into the larger pairwise
        // matches also come from the same fingerprinting that yielded the
        // pairwise matching. Intercepting this here addresses both cases. {
        aMatch match
          case Match.AllSides(baseSection, leftSection, rightSection) =>
            val trivialSubsumptionSize = baseSection.size

            val subsumingOnBase =
              subsumingMatches(
                sectionsAndTheirMatches
              )(
                baseSources,
                baseSectionsByPath
              )(
                baseSection,
                includeTrivialSubsumption = false
              )

            val subsumingOnLeft =
              subsumingMatches(
                sectionsAndTheirMatches
              )(
                leftSources,
                leftSectionsByPath
              )(
                leftSection,
                includeTrivialSubsumption = false
              )

            val subsumingOnRight =
              subsumingMatches(
                sectionsAndTheirMatches
              )(
                rightSources,
                rightSectionsByPath
              )(
                rightSection,
                includeTrivialSubsumption = false
              )

            val allSidesSubsumingOnLeft =
              subsumingOnLeft.filter(_.isAnAllSidesMatch)
            val allSidesSubsumingOnRight =
              subsumingOnRight.filter(_.isAnAllSidesMatch)
            val allSidesSubsumingOnBase =
              subsumingOnBase.filter(_.isAnAllSidesMatch)

            val subsumedByAnAllSidesMatchOnMoreThanOneSide =
              (allSidesSubsumingOnLeft intersect allSidesSubsumingOnRight).nonEmpty
                || (allSidesSubsumingOnBase intersect allSidesSubsumingOnLeft).nonEmpty
                || (allSidesSubsumingOnBase intersect allSidesSubsumingOnRight).nonEmpty

            if !subsumedByAnAllSidesMatchOnMoreThanOneSide then
              val subsumedBySomeMatchOnJustTheBase =
                (subsumingOnBase diff (subsumingOnLeft union subsumingOnRight)).nonEmpty
              val subsumedBySomeMatchOnJustTheLeft =
                (subsumingOnLeft diff (subsumingOnBase union subsumingOnRight)).nonEmpty
              val subsumedBySomeMatchOnJustTheRight =
                (subsumingOnRight diff (subsumingOnBase union subsumingOnLeft)).nonEmpty

              // NOTE: an all-sides match could be subsumed by *some* match on
              // just one side for two or three sides; they would be
              // *different* matches, each doing a one-sided subsumption.
              (
                subsumedBySomeMatchOnJustTheBase,
                subsumedBySomeMatchOnJustTheLeft,
                subsumedBySomeMatchOnJustTheRight
              ) match
                case (false, false, false) =>
                  Option.unless(
                    baseSubsumes(baseSection) || leftSubsumes(
                      leftSection
                    ) || rightSubsumes(rightSection)
                  )(aMatch)
                case (true, false, false) =>
                  Option.unless(
                    leftSubsumes(leftSection) || rightSubsumes(
                      rightSection
                    )
                  )(Match.LeftAndRight(leftSection, rightSection))
                case (false, true, false) =>
                  Option.unless(
                    baseSubsumes(baseSection) || rightSubsumes(
                      rightSection
                    )
                  )(Match.BaseAndRight(baseSection, rightSection))
                case (false, false, true) =>
                  Option.unless(
                    baseSubsumes(baseSection) || leftSubsumes(
                      leftSection
                    )
                  )(Match.BaseAndLeft(baseSection, leftSection))
                case _ => None
              end match
            else None
            end if

          case Match.BaseAndLeft(baseSection, leftSection) =>
            Option.unless(
              baseSubsumes(baseSection) || leftSubsumes(
                leftSection
              )
            )(aMatch)

          case Match.BaseAndRight(baseSection, rightSection) =>
            Option.unless(
              baseSubsumes(baseSection) || rightSubsumes(
                rightSection
              )
            )(aMatch)

          case Match.LeftAndRight(leftSection, rightSection) =>
            Option.unless(
              leftSubsumes(leftSection) || rightSubsumes(
                rightSection
              )
            )(aMatch)

          case _ => None
      end pareDownOrSuppressCompletely

      private def pairwiseMatchesSubsumingOnBothSidesWithBiteEdges(
          allSides: Match.AllSides[Section[Element]]
      ): Set[(PairwiseMatch, BiteEdge, BiteEdge)] =
        val subsumingOnBase =
          subsumingPairwiseMatchesIncludingTriviallySubsuming(
            sectionsAndTheirMatches
          )(
            baseSources,
            baseSectionsByPath
          )(
            allSides.baseElement
          )
        val subsumingOnLeft =
          subsumingPairwiseMatchesIncludingTriviallySubsuming(
            sectionsAndTheirMatches
          )(
            leftSources,
            leftSectionsByPath
          )(
            allSides.leftElement
          )
        val subsumingOnRight =
          subsumingPairwiseMatchesIncludingTriviallySubsuming(
            sectionsAndTheirMatches
          )(
            rightSources,
            rightSectionsByPath
          )(
            allSides.rightElement
          )

        // NOTE: we have to be mindful that a pairwise match may have multiple
        // sites where the same content can be matched by a smaller all-sides
        // match that is ambiguous. That can lead to the biting all-sides match
        // being a 'cross-over', where the two sides are misaligned - each side
        // of the all-sides match refers to a different site in the pairwise
        // match.
        // NOTE: the above can also take place when only one of several
        // potential ambiguous matches isn't suppressed elsewhere - in which
        // case *no* fragmentation may occur. That leaves the misaligned
        // all-sides match hanging around with the larger pairwise match still
        // subsuming it, so it is left to `pareDownOrSuppressCompletely` to sort
        // that out later on.
        (subsumingOnBase intersect subsumingOnLeft).flatMap {
          case subsuming: Match.BaseAndLeft[Section[Element]] =>
            val offsetRelativeToSubsumingOnBaseSide =
              allSides.baseElement.startOffset - subsuming.baseElement.startOffset
            val offsetRelativeToSubsumingOnLeftSide =
              allSides.leftElement.startOffset - subsuming.leftElement.startOffset

            Option.when(
              offsetRelativeToSubsumingOnBaseSide == offsetRelativeToSubsumingOnLeftSide
            )(
              subsuming,
              BiteEdge.Start(startOffsetRelativeToMeal =
                offsetRelativeToSubsumingOnBaseSide
              ),
              BiteEdge.End(onePastEndOffsetRelativeToMeal =
                allSides.baseElement.onePastEndOffset - subsuming.baseElement.startOffset
              )
            )
          case _ => None
        } union (subsumingOnBase intersect subsumingOnRight).flatMap {
          case subsuming: Match.BaseAndRight[Section[Element]] =>
            val offsetRelativeToSubsumingOnBaseSide =
              allSides.baseElement.startOffset - subsuming.baseElement.startOffset
            val offsetRelativeToSubsumingOnRightSide =
              allSides.rightElement.startOffset - subsuming.rightElement.startOffset

            Option.when(
              offsetRelativeToSubsumingOnBaseSide == offsetRelativeToSubsumingOnRightSide
            )(
              subsuming,
              BiteEdge.Start(startOffsetRelativeToMeal =
                offsetRelativeToSubsumingOnBaseSide
              ),
              BiteEdge.End(onePastEndOffsetRelativeToMeal =
                allSides.baseElement.onePastEndOffset - subsuming.baseElement.startOffset
              )
            )
          case _ => None
        } union (subsumingOnLeft intersect subsumingOnRight).flatMap {
          case subsuming: Match.LeftAndRight[Section[Element]] =>
            val offsetRelativeToSubsumingOnLeftSide =
              allSides.leftElement.startOffset - subsuming.leftElement.startOffset
            val offsetRelativeToSubsumingOnRightSide =
              allSides.rightElement.startOffset - subsuming.rightElement.startOffset

            Option.when(
              offsetRelativeToSubsumingOnLeftSide == offsetRelativeToSubsumingOnRightSide
            )(
              subsuming,
              BiteEdge.Start(startOffsetRelativeToMeal =
                offsetRelativeToSubsumingOnLeftSide
              ),
              BiteEdge.End(onePastEndOffsetRelativeToMeal =
                allSides.leftElement.onePastEndOffset - subsuming.leftElement.startOffset
              )
            )
          case _ => None
        }
      end pairwiseMatchesSubsumingOnBothSidesWithBiteEdges

      private def hiveOffNonOverlappedMatchFrom(
          aMatch: GenericMatch[Element]
      ): Either[
        GenericMatch[Element], /* Original match if not split. */
        HivedOffNonOverlappedMatchResult
      ] =
        enum Encroachment:
          def startToLeftAndEndToRight: Either[Int, Int] =
            this match
              case OnTheStart(advancingRelativeStartOffset) =>
                Left(advancingRelativeStartOffset)
              case OnTheEnd(limitingRelativeEndOffset) =>
                Right(limitingRelativeEndOffset)

          case OnTheStart(advancingRelativeStartOffset: Int)
          case OnTheEnd(limitingRelativeEndOffset: Int)
        end Encroachment

        def encroachments(
            side: Sources[Path, Element],
            sectionsByPath: Map[Path, SectionsSeen]
        )(
            section: Section[Element]
        ): Iterable[Encroachment] =
          sectionsByPath
            .get(side.pathFor(section))
            .fold(ifEmpty = Set.empty)(
              _.filterIntersections(section.closedOpenInterval)
                // Subsuming sections are considered to intersect by
                // `SectionsSeen.filterIntersections`, so collect with a nuanced
                // predicate.
                // NOTE: this is a strict overlap, so if the candidate section
                // is equivalent to `section`, it isn't considered to be a
                // degenerate overlap. This is important, because the calling
                // logic in `reconcileOverlappingMatches` needs to both
                // completely hive off matches from overlaps *and* trim the
                // overlaps down to ambiguous matches, so we expect to see
                // equivalent sections belonging to multiple ambiguous matches.
                .collect {
                  case candidateSection
                      if candidateSection.startOffset > section.startOffset && candidateSection.onePastEndOffset > section.onePastEndOffset =>
                    // The overlapping `candidateSection` extends up to or past
                    // the end of `section`, so this encroaches on the end.
                    Encroachment.OnTheEnd(
                      candidateSection.startOffset - section.startOffset
                    )
                  case candidateSection
                      if candidateSection.startOffset < section.startOffset && candidateSection.onePastEndOffset < section.onePastEndOffset =>
                    // The overlapping `candidateSection` extends back to or
                    // before the start of `section`, so this encroaches on the
                    // start.
                    Encroachment.OnTheStart(
                      candidateSection.onePastEndOffset - section.startOffset
                    )
                }
            )
        end encroachments

        val baseEncroachments =
          aMatch.baseContribution.fold(ifEmpty = Seq.empty)(
            encroachments(
              baseSources,
              baseSectionsByPath
            )
          )
        val leftEncroachments =
          aMatch.leftContribution.fold(ifEmpty = Seq.empty)(
            encroachments(
              leftSources,
              leftSectionsByPath
            )
          )
        val rightEncroachments =
          aMatch.rightContribution.fold(ifEmpty = Seq.empty)(
            encroachments(
              rightSources,
              rightSectionsByPath
            )
          )

        val overallEncroachments =
          baseEncroachments ++ leftEncroachments ++ rightEncroachments

        val (
          advancingRelativeStartOffsets,
          advancingRelativeOnePastEndOffsets
        ) =
          overallEncroachments.partitionMap(_.startToLeftAndEndToRight)

        val relativeStartOffsetToHiveOffFrom =
          advancingRelativeStartOffsets.maxOption

        val relativeOnePastEndOffsetToHiveOffTo =
          advancingRelativeOnePastEndOffsets.minOption

        (
          relativeStartOffsetToHiveOffFrom,
          relativeOnePastEndOffsetToHiveOffTo
        ) match
          case (None, None)                      => Left(aMatch)
          case (Some(relativeStartOffset), None) =>
            val remainingContestedMatch =
              aMatch.slice(relativeStartOffset = 0, size = relativeStartOffset)
            val hivedOffMatch = aMatch.slice(
              relativeStartOffset = relativeStartOffset,
              size = aMatch.size - relativeStartOffset
            )

            Right(
              new HivedOffNonOverlappedMatchResult:
                def hivedOffNonOverlappedMatch: Option[GenericMatch[Element]] =
                  Some(hivedOffMatch)
                def remainingContestedMatches: Seq[GenericMatch[Element]] =
                  Seq(remainingContestedMatch)
            )
          case (None, Some(relativeOnePastEndOffset)) =>
            val hivedOffMatch = aMatch.slice(
              relativeStartOffset = 0,
              size = relativeOnePastEndOffset
            )
            val remainingContestedMatch = aMatch.slice(
              relativeStartOffset = relativeOnePastEndOffset,
              size = aMatch.size - relativeOnePastEndOffset
            )

            Right(
              new HivedOffNonOverlappedMatchResult:
                def hivedOffNonOverlappedMatch: Option[GenericMatch[Element]] =
                  Some(hivedOffMatch)
                def remainingContestedMatches: Seq[GenericMatch[Element]] =
                  Seq(remainingContestedMatch)
            )
          case (Some(relativeStartOffset), Some(relativeOnePastEndOffset)) =>
            val leadingRemainingContestedMatch =
              aMatch.slice(relativeStartOffset = 0, size = relativeStartOffset)
            val hivedOffMatch =
              Option.when(relativeStartOffset < relativeOnePastEndOffset)(
                aMatch.slice(
                  relativeStartOffset = relativeStartOffset,
                  size = relativeOnePastEndOffset - relativeStartOffset
                )
              )
            val trailingRemainingContestedMatch = aMatch.slice(
              relativeStartOffset = relativeOnePastEndOffset,
              size = aMatch.size - relativeOnePastEndOffset
            )

            Right(
              new HivedOffNonOverlappedMatchResult:
                def hivedOffNonOverlappedMatch: Option[GenericMatch[Element]] =
                  hivedOffMatch
                def remainingContestedMatches: Seq[GenericMatch[Element]] =
                  Seq(
                    leadingRemainingContestedMatch,
                    trailingRemainingContestedMatch
                  )
            )
        end match
      end hiveOffNonOverlappedMatchFrom

      @tailrec
      private final def withAllSmallFryMatches(
          candidateWindowSize: Int
      )(using
          progressRecordingSession: ProgressRecordingSession
      ): MatchesAndTheirSections =
        require(
          minimumWindowSizeAcrossAllFilesOverAllSides until minimumSureFireWindowSizeAcrossAllFilesOverAllSides contains candidateWindowSize
        )

        // We will be exploring the small-fry window sizes below
        // `minimumSureFireWindowSizeAcrossAllFilesOverAllSides`; in this
        // situation, sizes below per-file thresholds lead to no matches, this
        // leads to gaps in validity as a size exceeds the largest match it
        // could participate in, but fails to meet the next highest per-file
        // threshold. Consequently, don't bother checking whether any matches
        // were found - instead, plod linearly down each window size.
        val MatchingResult(
          stateAfterTryingCandidate,
          numberOfMatchesForTheGivenWindowSize,
          _,
          _
        ) =
          this.matchesForWindowSize(
            candidateWindowSize,
            PathInclusions.all,
            thresholdSizeForMatching
          )

        if candidateWindowSize > minimumWindowSizeAcrossAllFilesOverAllSides
        then
          if 0 < numberOfMatchesForTheGivenWindowSize then
            logger.debug(
              s"Search has found a match at window size: $candidateWindowSize, number of matches is: $numberOfMatchesForTheGivenWindowSize, continuing to look for smaller matches."
            )
          end if
          progressRecordingSession.upTo(candidateWindowSize)

          stateAfterTryingCandidate.withAllSmallFryMatches(candidateWindowSize =
            candidateWindowSize - 1
          )
        else
          if 0 < numberOfMatchesForTheGivenWindowSize then
            logger.debug(
              s"Search has found a match at window size: $minimumWindowSizeAcrossAllFilesOverAllSides, number of matches is: $numberOfMatchesForTheGivenWindowSize, search for matches whose size is less than the sure-fire match window size of: $minimumSureFireWindowSizeAcrossAllFilesOverAllSides has terminated; results are:\n${pprintCustomised(stateAfterTryingCandidate)}"
            )
          else
            logger.debug(
              s"Search for matches whose size is less than the sure-fire match window size of: $minimumSureFireWindowSizeAcrossAllFilesOverAllSides has terminated at minimum window size: $minimumWindowSizeAcrossAllFilesOverAllSides; results are:\n${pprintCustomised(stateAfterTryingCandidate)}"
            )
          end if
          progressRecordingSession.upTo(
            minimumWindowSizeAcrossAllFilesOverAllSides
          )

          stateAfterTryingCandidate
        end if
      end withAllSmallFryMatches

      private def matchesForWindowSize(
          windowSize: Int,
          pathInclusions: PathInclusions,
          thresholdSize: Int => Int,
          discoveryMode: MatchDiscoveryMode = MatchDiscoveryMode.All
      ): MatchingResult =
        require(0 < windowSize)

        val allowAmbiguousMatches =
          minimumAmbiguousMatchSize <= windowSize

        val maximumNumberOfMatchesSharingContent =
          if !allowAmbiguousMatches then 1
          else ambiguousMatchesThreshold

        assume(1 <= maximumNumberOfMatchesSharingContent)

        val scaleToWindowSize: Long =
          RollingHash.powModPrime(RollingHash.scale, windowSize)

        def collectEligibleRanges(
            side: PrecomputedSide,
            pathIsIncluded: Path => Boolean,
            fingerprintedInclusionsByPath: Map[Path, FingerprintedInclusions]
        ): EligibleRanges =
          val fileIdsBuf    = mutable.ArrayBuffer.empty[Int]
          val startsBuf     = mutable.ArrayBuffer.empty[Int]
          val lastStartsBuf = mutable.ArrayBuffer.empty[Int]
          var totalWindows  = 0L
          var fileId        = 0
          while fileId < side.fileCount do
            val fileSize = side.fileSizes(fileId)
            if windowSize <= fileSize && thresholdSize(fileSize) <= windowSize
            then
              val path = side.paths(fileId)
              if pathIsIncluded(path) then
                val inclusions = fingerprintedInclusionsByPath(path).toIterator
                while inclusions.hasNext do
                  val inclusion = inclusions.next()
                  val lastStart = inclusion.end - windowSize + 1
                  if inclusion.start <= lastStart then
                    fileIdsBuf.addOne(fileId)
                    startsBuf.addOne(inclusion.start)
                    lastStartsBuf.addOne(lastStart)
                    totalWindows += (lastStart - inclusion.start + 1).toLong
                  end if
                end while
              end if
            end if
            fileId += 1
          end while
          new EligibleRanges(
            fileIds = fileIdsBuf.toArray,
            starts = startsBuf.toArray,
            lastStartOffsets = lastStartsBuf.toArray,
            rangeCount = fileIdsBuf.size,
            totalWindows = totalWindows
          )
        end collectEligibleRanges

        val baseRanges = collectEligibleRanges(
          baseSide,
          pathInclusions.isIncludedOnBase,
          baseFingerprintedInclusionsByPath
        )
        val leftRanges = collectEligibleRanges(
          leftSide,
          pathInclusions.isIncludedOnLeft,
          leftFingerprintedInclusionsByPath
        )
        val rightRanges = collectEligibleRanges(
          rightSide,
          pathInclusions.isIncludedOnRight,
          rightFingerprintedInclusionsByPath
        )

        val nonEmptySides =
          (if baseRanges.totalWindows > 0L then 1 else 0) +
            (if leftRanges.totalWindows > 0L then 1 else 0) +
            (if rightRanges.totalWindows > 0L then 1 else 0)

        val minimumNonEmptySides =
          if discoveryMode == MatchDiscoveryMode.AllSidesOnly then 3 else 2

        if nonEmptySides < minimumNonEmptySides then
          return MatchingResult(
            matchesAndTheirSections = this,
            numberOfMatchesForTheGivenWindowSize = 0,
            estimatedWindowSizeForOptimalMatch = None,
            pathInclusions = PathInclusions.all
          )
        end if

        def buildFingerprintSet(
            side: PrecomputedSide,
            ranges: EligibleRanges
        ): FingerprintHashSet =
          val set =
            new FingerprintHashSet(tableCapacityFor(ranges.totalWindows))
          var r = 0
          while r < ranges.rangeCount do
            val prefixHashes = side.prefixHashes(ranges.fileIds(r))
            var pos          = ranges.starts(r)
            val lastStart    = ranges.lastStartOffsets(r)
            while pos <= lastStart do
              set.add(
                prefixHashes.fingerprint(pos, windowSize, scaleToWindowSize)
              )
              pos += 1
            end while
            r += 1
          end while
          set
        end buildFingerprintSet

        // Sort the three sides by window count so we never insert the largest
        // side's non-matching fingerprints into a hash table, and never re-scan
        // the largest side during occurrence collection.
        val sidesOrdered = Array(
          (0, baseSide, baseRanges),
          (1, leftSide, leftRanges),
          (2, rightSide, rightRanges)
        ).sortBy(_._3.totalWindows)

        val (smallestIdx, smallestSide, smallestRanges) = sidesOrdered(0)
        val (middleIdx, middleSide, middleRanges)       = sidesOrdered(1)
        val (largestIdx, largestSide, largestRanges)    = sidesOrdered(2)

        def probeLargestRangeAgainstOne(
            r: Int,
            setA: FingerprintHashSet
        ): LongPairBuffer =
          val fileId       = largestRanges.fileIds(r)
          val prefixHashes = largestSide.prefixHashes(fileId)
          val fileIdBits   = fileId.toLong << 32
          var pos          = largestRanges.starts(r)
          val lastStart    = largestRanges.lastStartOffsets(r)
          val buf          = new LongPairBuffer(16)
          while pos <= lastStart do
            val fp =
              prefixHashes.fingerprint(pos, windowSize, scaleToWindowSize)
            if setA.contains(fp) then
              buf.add(fp, fileIdBits | (pos & 0xffffffffL))
            end if
            pos += 1
          end while
          buf
        end probeLargestRangeAgainstOne

        def probeLargestRangeAgainstTwo(
            r: Int,
            setA: FingerprintHashSet,
            setB: FingerprintHashSet
        ): LongPairBuffer =
          val fileId       = largestRanges.fileIds(r)
          val prefixHashes = largestSide.prefixHashes(fileId)
          val fileIdBits   = fileId.toLong << 32
          var pos          = largestRanges.starts(r)
          val lastStart    = largestRanges.lastStartOffsets(r)
          val buf          = new LongPairBuffer(16)
          while pos <= lastStart do
            val fp =
              prefixHashes.fingerprint(pos, windowSize, scaleToWindowSize)
            if setA.contains(fp) || setB.contains(fp) then
              buf.add(fp, fileIdBits | (pos & 0xffffffffL))
            end if
            pos += 1
          end while
          buf
        end probeLargestRangeAgainstTwo

        val (smHits: LongBuffer, largestHitBufs: Array[LongPairBuffer]) =
          if smallestRanges.totalWindows == 0L then
            val middleSet = buildFingerprintSet(middleSide, middleRanges)
            val hits      =
              if largestRanges.totalWindows >= 4096L && largestRanges.rangeCount > 1
              then
                (0 until largestRanges.rangeCount).par
                  .map(r => probeLargestRangeAgainstOne(r, middleSet))
                  .toArray
              else
                val single = new LongPairBuffer(16)
                var r      = 0
                while r < largestRanges.rangeCount do
                  val fileId       = largestRanges.fileIds(r)
                  val prefixHashes = largestSide.prefixHashes(fileId)
                  val fileIdBits   = fileId.toLong << 32
                  var pos          = largestRanges.starts(r)
                  val lastStart    = largestRanges.lastStartOffsets(r)
                  while pos <= lastStart do
                    val fp =
                      prefixHashes.fingerprint(
                        pos,
                        windowSize,
                        scaleToWindowSize
                      )
                    if middleSet.contains(fp) then
                      single.add(fp, fileIdBits | (pos & 0xffffffffL))
                    end if
                    pos += 1
                  end while
                  r += 1
                end while
                Array(single)
            (new LongBuffer(1), hits)
          else
            val (smallestSet, middleSet) =
              if smallestRanges.totalWindows + middleRanges.totalWindows >= 4096L
              then
                val sets = Vector(
                  (smallestSide, smallestRanges),
                  (middleSide, middleRanges)
                ).par.map((s, r) => buildFingerprintSet(s, r)).seq
                (sets(0), sets(1))
              else
                (
                  buildFingerprintSet(smallestSide, smallestRanges),
                  buildFingerprintSet(middleSide, middleRanges)
                )

            val sm = new LongBuffer(16)
            smallestSet.foreach { fp =>
              if middleSet.contains(fp) then sm.add(fp)
            }

            val hits =
              if largestRanges.totalWindows >= 4096L && largestRanges.rangeCount > 1
              then
                (0 until largestRanges.rangeCount).par
                  .map(r =>
                    probeLargestRangeAgainstTwo(r, smallestSet, middleSet)
                  )
                  .toArray
              else
                val single = new LongPairBuffer(16)
                var r      = 0
                while r < largestRanges.rangeCount do
                  val fileId       = largestRanges.fileIds(r)
                  val prefixHashes = largestSide.prefixHashes(fileId)
                  val fileIdBits   = fileId.toLong << 32
                  var pos          = largestRanges.starts(r)
                  val lastStart    = largestRanges.lastStartOffsets(r)
                  while pos <= lastStart do
                    val fp =
                      prefixHashes.fingerprint(
                        pos,
                        windowSize,
                        scaleToWindowSize
                      )
                    if smallestSet.contains(fp) || middleSet.contains(fp) then
                      single.add(fp, fileIdBits | (pos & 0xffffffffL))
                    end if
                    pos += 1
                  end while
                  r += 1
                end while
                Array(single)
            (sm, hits)
          end if
        end val

        var totalLargestHits = 0
        var biHit            = 0
        while biHit < largestHitBufs.size do
          totalLargestHits += largestHitBufs(biHit).size
          biHit += 1
        end while

        val totalCandidateHits = smHits.size.toLong + totalLargestHits.toLong
        if totalCandidateHits == 0L then
          return MatchingResult(
            matchesAndTheirSections = this,
            numberOfMatchesForTheGivenWindowSize = 0,
            estimatedWindowSizeForOptimalMatch = None,
            pathInclusions = PathInclusions.all
          )
        end if

        val matchedFpIndex = new MatchedFingerprintIndex(
          tableCapacityFor(totalCandidateHits)
        )

        var smi = 0
        while smi < smHits.size do
          matchedFpIndex.putIfAbsent(smHits.values(smi))
          smi += 1
        end while

        biHit = 0
        while biHit < largestHitBufs.size do
          val buf = largestHitBufs(biHit)
          val fps = buf.fps
          val n   = buf.size
          var j   = 0
          while j < n do
            fps(j) = matchedFpIndex.putIfAbsent(fps(j)).toLong
            j += 1
          end while
          biHit += 1
        end while

        val matchCount = matchedFpIndex.size

        def collectOccurrences(
            side: PrecomputedSide,
            ranges: EligibleRanges
        ): PackedOccurrences =
          val occurrences = new PackedOccurrences(matchCount)
          var r           = 0
          while r < ranges.rangeCount do
            val fileId       = ranges.fileIds(r)
            val prefixHashes = side.prefixHashes(fileId)
            var pos          = ranges.starts(r)
            val lastStart    = ranges.lastStartOffsets(r)
            while pos <= lastStart do
              val fp =
                prefixHashes.fingerprint(pos, windowSize, scaleToWindowSize)
              val matchId = matchedFpIndex.getOrMinusOne(fp)
              if matchId >= 0 then occurrences.add(matchId, fileId, pos)
              pos += 1
            end while
            r += 1
          end while
          occurrences
        end collectOccurrences

        def buildLargestOccurrences(): PackedOccurrences =
          val occurrences =
            new PackedOccurrences(matchCount, totalLargestHits)
          var bi = 0
          while bi < largestHitBufs.size do
            val buf  = largestHitBufs(bi)
            val ids  = buf.fps
            val locs = buf.packedLocs
            val n    = buf.size
            var j    = 0
            while j < n do
              occurrences.addPacked(ids(j).toInt, locs(j))
              j += 1
            end while
            bi += 1
          end while
          occurrences
        end buildLargestOccurrences

        val occsBySideIndex = new Array[PackedOccurrences](3)

        if smallestRanges.totalWindows == 0L then
          occsBySideIndex(smallestIdx) = new PackedOccurrences(matchCount, 0)
          if middleRanges.totalWindows + totalLargestHits.toLong >= 4096L then
            val tasks = Vector(0, 1).par.map {
              case 0 => collectOccurrences(middleSide, middleRanges)
              case _ => buildLargestOccurrences()
            }.seq
            occsBySideIndex(middleIdx) = tasks(0)
            occsBySideIndex(largestIdx) = tasks(1)
          else
            occsBySideIndex(middleIdx) =
              collectOccurrences(middleSide, middleRanges)
            occsBySideIndex(largestIdx) = buildLargestOccurrences()
          end if
        else if smallestRanges.totalWindows + middleRanges.totalWindows + totalLargestHits.toLong >= 4096L
        then
          val tasks = Vector(0, 1, 2).par.map {
            case 0 => collectOccurrences(smallestSide, smallestRanges)
            case 1 => collectOccurrences(middleSide, middleRanges)
            case _ => buildLargestOccurrences()
          }.seq
          occsBySideIndex(smallestIdx) = tasks(0)
          occsBySideIndex(middleIdx) = tasks(1)
          occsBySideIndex(largestIdx) = tasks(2)
        else
          occsBySideIndex(smallestIdx) =
            collectOccurrences(smallestSide, smallestRanges)
          occsBySideIndex(middleIdx) =
            collectOccurrences(middleSide, middleRanges)
          occsBySideIndex(largestIdx) = buildLargestOccurrences()
        end if

        val baseOccs  = occsBySideIndex(0)
        val leftOccs  = occsBySideIndex(1)
        val rightOccs = occsBySideIndex(2)

        val sampleLimit = windowSize min tiebreakContentSamplingLimit

        def prefixEqual(
            sideA: PrecomputedSide,
            packedA: Long,
            sideB: PrecomputedSide,
            packedB: Long
        ): Boolean =
          val contentA = sideA.contents((packedA >>> 32).toInt)
          val offsetA  = packedA.toInt
          val contentB = sideB.contents((packedB >>> 32).toInt)
          val offsetB  = packedB.toInt
          var i        = 0
          while i < sampleLimit do
            if !elementEq.eqv(contentA(offsetA + i), contentB(offsetB + i))
            then return false
            end if
            i += 1
          end while
          true
        end prefixEqual

        def sectionsSeenArrayFor(
            side: PrecomputedSide,
            sectionsByPath: Map[Path, SectionsSeen]
        ): Array[SectionsSeen] =
          val arr = new Array[SectionsSeen](side.fileCount)
          var i   = 0
          while i < side.fileCount do
            arr(i) = sectionsByPath.getOrElse(side.paths(i), SectionsSeen.empty)
            i += 1
          end while
          arr
        end sectionsSeenArrayFor

        val baseSeenByFileId =
          sectionsSeenArrayFor(baseSide, baseSectionsByPath)
        val leftSeenByFileId =
          sectionsSeenArrayFor(leftSide, leftSectionsByPath)
        val rightSeenByFileId =
          sectionsSeenArrayFor(rightSide, rightSectionsByPath)

        def overlaps(
            seenByFileId: Array[SectionsSeen],
            fileId: Int,
            offset: Int
        ): Boolean =
          seenByFileId(fileId).existsIntersectsWithoutStrictlySubsuming(
            offset,
            offset + windowSize
          )

        final class PairwiseSubsumptionCache(fileCountA: Int):
          private val fileIdBs: Array[Int] =
            val arr = new Array[Int](fileCountA)
            java.util.Arrays.fill(arr, -1)
            arr
          end fileIdBs
          private val startAs: Array[Int] = new Array[Int](fileCountA)
          private val endAs: Array[Int]   = new Array[Int](fileCountA)
          private val startBs: Array[Int] = new Array[Int](fileCountA)
          private val endBs: Array[Int]   = new Array[Int](fileCountA)

          def covers(
              fA: Int,
              offsetA: Int,
              onePastEndA: Int,
              fB: Int,
              offsetB: Int,
              onePastEndB: Int
          ): Boolean =
            fileIdBs(fA) == fB &&
              startAs(fA) <= offsetA && endAs(fA) >= onePastEndA &&
              startBs(fA) <= offsetB && endBs(fA) >= onePastEndB

          def update(
              fA: Int,
              sA: Int,
              eA: Int,
              fB: Int,
              sB: Int,
              eB: Int
          ): Unit =
            fileIdBs(fA) = fB
            startAs(fA) = sA
            endAs(fA) = eA
            startBs(fA) = sB
            endBs(fA) = eB
          end update
        end PairwiseSubsumptionCache

        final class MatchChunkState:
          val baseAndLeftCache =
            new PairwiseSubsumptionCache(baseSide.fileCount)
          val baseAndRightCache =
            new PairwiseSubsumptionCache(baseSide.fileCount)
          val leftAndRightCache =
            new PairwiseSubsumptionCache(leftSide.fileCount)
          val accumulatedMatches = mutable.Set.empty[GenericMatch[Element]]
          var haveTrimmedMatches = false
        end MatchChunkState

        def isSubsumedAllSides(
            baseFileId: Int,
            baseOffset: Int,
            leftFileId: Int,
            leftOffset: Int,
            rightFileId: Int,
            rightOffset: Int
        ): Boolean =
          val baseSeen = baseSeenByFileId(baseFileId)
          if baseSeen.isEmpty then false
          else
            val leftSeen = leftSeenByFileId(leftFileId)
            if leftSeen.isEmpty then false
            else
              val rightSeen = rightSeenByFileId(rightFileId)
              if rightSeen.isEmpty then false
              else
                val baseOnePastEnd  = baseOffset + windowSize
                val leftOnePastEnd  = leftOffset + windowSize
                val rightOnePastEnd = rightOffset + windowSize
                val basePath        = baseSide.paths(baseFileId)
                val leftPath        = leftSide.paths(leftFileId)
                val rightPath       = rightSide.paths(rightFileId)

                if baseSeen.size <= leftSeen.size && baseSeen.size <= rightSeen.size
                then
                  baseSeen.existsStrictlyIncluding(baseOffset, baseOnePastEnd) {
                    baseCandidate =>
                      sectionsAndTheirMatches.get(baseCandidate).exists {
                        case Match.AllSides(_, leftCandidate, rightCandidate) =>
                          leftSources.pathFor(leftCandidate) == leftPath &&
                          leftCandidate.startOffset <= leftOffset &&
                          leftCandidate.onePastEndOffset >= leftOnePastEnd &&
                          rightSources.pathFor(rightCandidate) == rightPath &&
                          rightCandidate.startOffset <= rightOffset &&
                          rightCandidate.onePastEndOffset >= rightOnePastEnd
                        case _ => false
                      }
                  }
                else if leftSeen.size <= rightSeen.size then
                  leftSeen.existsStrictlyIncluding(leftOffset, leftOnePastEnd) {
                    leftCandidate =>
                      sectionsAndTheirMatches.get(leftCandidate).exists {
                        case Match.AllSides(baseCandidate, _, rightCandidate) =>
                          baseSources.pathFor(baseCandidate) == basePath &&
                          baseCandidate.startOffset <= baseOffset &&
                          baseCandidate.onePastEndOffset >= baseOnePastEnd &&
                          rightSources.pathFor(rightCandidate) == rightPath &&
                          rightCandidate.startOffset <= rightOffset &&
                          rightCandidate.onePastEndOffset >= rightOnePastEnd
                        case _ => false
                      }
                  }
                else
                  rightSeen.existsStrictlyIncluding(
                    rightOffset,
                    rightOnePastEnd
                  ) { rightCandidate =>
                    sectionsAndTheirMatches.get(rightCandidate).exists {
                      case Match.AllSides(baseCandidate, leftCandidate, _) =>
                        baseSources.pathFor(baseCandidate) == basePath &&
                        baseCandidate.startOffset <= baseOffset &&
                        baseCandidate.onePastEndOffset >= baseOnePastEnd &&
                        leftSources.pathFor(leftCandidate) == leftPath &&
                        leftCandidate.startOffset <= leftOffset &&
                        leftCandidate.onePastEndOffset >= leftOnePastEnd
                      case _ => false
                    }
                  }
                end if
              end if
            end if
          end if
        end isSubsumedAllSides

        def isSubsumedBaseAndLeft(
            baseFileId: Int,
            baseOffset: Int,
            leftFileId: Int,
            leftOffset: Int,
            baseAndLeftCache: PairwiseSubsumptionCache
        ): Boolean =
          val baseOnePastEnd = baseOffset + windowSize
          val leftOnePastEnd = leftOffset + windowSize
          if baseAndLeftCache.covers(
              baseFileId,
              baseOffset,
              baseOnePastEnd,
              leftFileId,
              leftOffset,
              leftOnePastEnd
            )
          then return true
          end if
          val baseSeen = baseSeenByFileId(baseFileId)
          if baseSeen.isEmpty then false
          else
            val leftSeen = leftSeenByFileId(leftFileId)
            if leftSeen.isEmpty then false
            else if baseSeen.size <= leftSeen.size then
              val leftPath = leftSide.paths(leftFileId)
              baseSeen.existsStrictlyIncluding(baseOffset, baseOnePastEnd) {
                baseCandidate =>
                  sectionsAndTheirMatches.get(baseCandidate).exists {
                    case Match.AllSides(_, leftCandidate, _)
                        if leftSources.pathFor(leftCandidate) == leftPath &&
                          leftCandidate.startOffset <= leftOffset &&
                          leftCandidate.onePastEndOffset >= leftOnePastEnd =>
                      baseAndLeftCache.update(
                        baseFileId,
                        baseCandidate.startOffset,
                        baseCandidate.onePastEndOffset,
                        leftFileId,
                        leftCandidate.startOffset,
                        leftCandidate.onePastEndOffset
                      )
                      true
                    case Match.BaseAndLeft(_, leftCandidate)
                        if leftSources.pathFor(leftCandidate) == leftPath &&
                          leftCandidate.startOffset <= leftOffset &&
                          leftCandidate.onePastEndOffset >= leftOnePastEnd =>
                      baseAndLeftCache.update(
                        baseFileId,
                        baseCandidate.startOffset,
                        baseCandidate.onePastEndOffset,
                        leftFileId,
                        leftCandidate.startOffset,
                        leftCandidate.onePastEndOffset
                      )
                      true
                    case _ => false
                  }
              }
            else
              val basePath = baseSide.paths(baseFileId)
              leftSeen.existsStrictlyIncluding(leftOffset, leftOnePastEnd) {
                leftCandidate =>
                  sectionsAndTheirMatches.get(leftCandidate).exists {
                    case Match.AllSides(baseCandidate, _, _)
                        if baseSources.pathFor(baseCandidate) == basePath &&
                          baseCandidate.startOffset <= baseOffset &&
                          baseCandidate.onePastEndOffset >= baseOnePastEnd =>
                      baseAndLeftCache.update(
                        baseFileId,
                        baseCandidate.startOffset,
                        baseCandidate.onePastEndOffset,
                        leftFileId,
                        leftCandidate.startOffset,
                        leftCandidate.onePastEndOffset
                      )
                      true
                    case Match.BaseAndLeft(baseCandidate, _)
                        if baseSources.pathFor(baseCandidate) == basePath &&
                          baseCandidate.startOffset <= baseOffset &&
                          baseCandidate.onePastEndOffset >= baseOnePastEnd =>
                      baseAndLeftCache.update(
                        baseFileId,
                        baseCandidate.startOffset,
                        baseCandidate.onePastEndOffset,
                        leftFileId,
                        leftCandidate.startOffset,
                        leftCandidate.onePastEndOffset
                      )
                      true
                    case _ => false
                  }
              }
            end if
          end if
        end isSubsumedBaseAndLeft

        def isSubsumedBaseAndRight(
            baseFileId: Int,
            baseOffset: Int,
            rightFileId: Int,
            rightOffset: Int,
            baseAndRightCache: PairwiseSubsumptionCache
        ): Boolean =
          val baseOnePastEnd  = baseOffset + windowSize
          val rightOnePastEnd = rightOffset + windowSize
          if baseAndRightCache.covers(
              baseFileId,
              baseOffset,
              baseOnePastEnd,
              rightFileId,
              rightOffset,
              rightOnePastEnd
            )
          then return true
          end if
          val baseSeen = baseSeenByFileId(baseFileId)
          if baseSeen.isEmpty then false
          else
            val rightSeen = rightSeenByFileId(rightFileId)
            if rightSeen.isEmpty then false
            else if baseSeen.size <= rightSeen.size then
              val rightPath = rightSide.paths(rightFileId)
              baseSeen.existsStrictlyIncluding(baseOffset, baseOnePastEnd) {
                baseCandidate =>
                  sectionsAndTheirMatches.get(baseCandidate).exists {
                    case Match.AllSides(_, _, rightCandidate)
                        if rightSources.pathFor(rightCandidate) == rightPath &&
                          rightCandidate.startOffset <= rightOffset &&
                          rightCandidate.onePastEndOffset >= rightOnePastEnd =>
                      baseAndRightCache.update(
                        baseFileId,
                        baseCandidate.startOffset,
                        baseCandidate.onePastEndOffset,
                        rightFileId,
                        rightCandidate.startOffset,
                        rightCandidate.onePastEndOffset
                      )
                      true
                    case Match.BaseAndRight(_, rightCandidate)
                        if rightSources.pathFor(rightCandidate) == rightPath &&
                          rightCandidate.startOffset <= rightOffset &&
                          rightCandidate.onePastEndOffset >= rightOnePastEnd =>
                      baseAndRightCache.update(
                        baseFileId,
                        baseCandidate.startOffset,
                        baseCandidate.onePastEndOffset,
                        rightFileId,
                        rightCandidate.startOffset,
                        rightCandidate.onePastEndOffset
                      )
                      true
                    case _ => false
                  }
              }
            else
              val basePath = baseSide.paths(baseFileId)
              rightSeen.existsStrictlyIncluding(rightOffset, rightOnePastEnd) {
                rightCandidate =>
                  sectionsAndTheirMatches.get(rightCandidate).exists {
                    case Match.AllSides(baseCandidate, _, _)
                        if baseSources.pathFor(baseCandidate) == basePath &&
                          baseCandidate.startOffset <= baseOffset &&
                          baseCandidate.onePastEndOffset >= baseOnePastEnd =>
                      baseAndRightCache.update(
                        baseFileId,
                        baseCandidate.startOffset,
                        baseCandidate.onePastEndOffset,
                        rightFileId,
                        rightCandidate.startOffset,
                        rightCandidate.onePastEndOffset
                      )
                      true
                    case Match.BaseAndRight(baseCandidate, _)
                        if baseSources.pathFor(baseCandidate) == basePath &&
                          baseCandidate.startOffset <= baseOffset &&
                          baseCandidate.onePastEndOffset >= baseOnePastEnd =>
                      baseAndRightCache.update(
                        baseFileId,
                        baseCandidate.startOffset,
                        baseCandidate.onePastEndOffset,
                        rightFileId,
                        rightCandidate.startOffset,
                        rightCandidate.onePastEndOffset
                      )
                      true
                    case _ => false
                  }
              }
            end if
          end if
        end isSubsumedBaseAndRight

        def isSubsumedLeftAndRight(
            leftFileId: Int,
            leftOffset: Int,
            rightFileId: Int,
            rightOffset: Int,
            leftAndRightCache: PairwiseSubsumptionCache
        ): Boolean =
          val leftOnePastEnd  = leftOffset + windowSize
          val rightOnePastEnd = rightOffset + windowSize
          if leftAndRightCache.covers(
              leftFileId,
              leftOffset,
              leftOnePastEnd,
              rightFileId,
              rightOffset,
              rightOnePastEnd
            )
          then return true
          end if
          val leftSeen = leftSeenByFileId(leftFileId)
          if leftSeen.isEmpty then false
          else
            val rightSeen = rightSeenByFileId(rightFileId)
            if rightSeen.isEmpty then false
            else if leftSeen.size <= rightSeen.size then
              val rightPath = rightSide.paths(rightFileId)
              leftSeen.existsStrictlyIncluding(leftOffset, leftOnePastEnd) {
                leftCandidate =>
                  sectionsAndTheirMatches.get(leftCandidate).exists {
                    case Match.AllSides(_, _, rightCandidate)
                        if rightSources.pathFor(rightCandidate) == rightPath &&
                          rightCandidate.startOffset <= rightOffset &&
                          rightCandidate.onePastEndOffset >= rightOnePastEnd =>
                      leftAndRightCache.update(
                        leftFileId,
                        leftCandidate.startOffset,
                        leftCandidate.onePastEndOffset,
                        rightFileId,
                        rightCandidate.startOffset,
                        rightCandidate.onePastEndOffset
                      )
                      true
                    case Match.LeftAndRight(_, rightCandidate)
                        if rightSources.pathFor(rightCandidate) == rightPath &&
                          rightCandidate.startOffset <= rightOffset &&
                          rightCandidate.onePastEndOffset >= rightOnePastEnd =>
                      leftAndRightCache.update(
                        leftFileId,
                        leftCandidate.startOffset,
                        leftCandidate.onePastEndOffset,
                        rightFileId,
                        rightCandidate.startOffset,
                        rightCandidate.onePastEndOffset
                      )
                      true
                    case _ => false
                  }
              }
            else
              val leftPath = leftSide.paths(leftFileId)
              rightSeen.existsStrictlyIncluding(rightOffset, rightOnePastEnd) {
                rightCandidate =>
                  sectionsAndTheirMatches.get(rightCandidate).exists {
                    case Match.AllSides(_, leftCandidate, _)
                        if leftSources.pathFor(leftCandidate) == leftPath &&
                          leftCandidate.startOffset <= leftOffset &&
                          leftCandidate.onePastEndOffset >= leftOnePastEnd =>
                      leftAndRightCache.update(
                        leftFileId,
                        leftCandidate.startOffset,
                        leftCandidate.onePastEndOffset,
                        rightFileId,
                        rightCandidate.startOffset,
                        rightCandidate.onePastEndOffset
                      )
                      true
                    case Match.LeftAndRight(leftCandidate, _)
                        if leftSources.pathFor(leftCandidate) == leftPath &&
                          leftCandidate.startOffset <= leftOffset &&
                          leftCandidate.onePastEndOffset >= leftOnePastEnd =>
                      leftAndRightCache.update(
                        leftFileId,
                        leftCandidate.startOffset,
                        leftCandidate.onePastEndOffset,
                        rightFileId,
                        rightCandidate.startOffset,
                        rightCandidate.onePastEndOffset
                      )
                      true
                    case _ => false
                  }
              }
            end if
          end if
        end isSubsumedLeftAndRight

        def allPacked(
            occs: PackedOccurrences,
            head: Int
        ): mutable.ArrayBuffer[Long] =
          val result = mutable.ArrayBuffer.empty[Long]
          var node   = head
          while node >= 0 do
            result.addOne(occs.packedLocs(node))
            node = occs.nexts(node)
          end while
          result
        end allPacked

        def filterNonOverlappingPacked(
            seenByFileId: Array[SectionsSeen],
            packedBuf: mutable.ArrayBuffer[Long]
        ): mutable.ArrayBuffer[Long] =
          val result = mutable.ArrayBuffer.empty[Long]
          var i      = 0
          while i < packedBuf.size do
            val packed = packedBuf(i)
            val fileId = (packed >>> 32).toInt
            val offset = packed.toInt
            if !overlaps(seenByFileId, fileId, offset) then
              result.addOne(packed)
            end if
            i += 1
          end while
          result
        end filterNonOverlappingPacked

        def nonOverlappingPacked(
            seenByFileId: Array[SectionsSeen],
            occs: PackedOccurrences,
            head: Int
        ): mutable.ArrayBuffer[Long] =
          val result = mutable.ArrayBuffer.empty[Long]
          var node   = head
          while node >= 0 do
            val packed = occs.packedLocs(node)
            val fileId = (packed >>> 32).toInt
            val offset = packed.toInt
            if !overlaps(seenByFileId, fileId, offset) then
              result.addOne(packed)
            end if
            node = occs.nexts(node)
          end while
          result
        end nonOverlappingPacked

        def sectionFromPacked(
            side: PrecomputedSide,
            packed: Long
        ): Section[Element] =
          side.sources.section(side.paths((packed >>> 32).toInt))(
            packed.toInt,
            windowSize
          )

        def emitAllSidesPacked(
            filteredBase: mutable.ArrayBuffer[Long],
            filteredLeft: mutable.ArrayBuffer[Long],
            filteredRight: mutable.ArrayBuffer[Long],
            state: MatchChunkState
        ): Unit =
          if filteredBase.isEmpty || filteredLeft.isEmpty || filteredRight.isEmpty
          then return
          end if

          val permitted = new mutable.ArrayBuffer[
            Match.AllSides[Section[Element]]
          ](maximumNumberOfMatchesSharingContent min 16)

          var bi = 0
          while bi < filteredBase.size do
            val basePacked = filteredBase(bi)
            val baseFileId = (basePacked >>> 32).toInt
            val baseOffset = basePacked.toInt
            var li         = 0
            while li < filteredLeft.size do
              val leftPacked = filteredLeft(li)
              val leftFileId = (leftPacked >>> 32).toInt
              val leftOffset = leftPacked.toInt
              var ri         = 0
              while ri < filteredRight.size do
                val rightPacked = filteredRight(ri)
                val rightFileId = (rightPacked >>> 32).toInt
                val rightOffset = rightPacked.toInt
                if !isSubsumedAllSides(
                    baseFileId,
                    baseOffset,
                    leftFileId,
                    leftOffset,
                    rightFileId,
                    rightOffset
                  )
                then
                  if permitted.size < maximumNumberOfMatchesSharingContent then
                    permitted.addOne(
                      Match.AllSides(
                        sectionFromPacked(baseSide, basePacked),
                        sectionFromPacked(leftSide, leftPacked),
                        sectionFromPacked(rightSide, rightPacked)
                      )
                    )
                  else
                    logger.warn(
                      s"Discarding ambiguous all-sides matches of content: ${pprintCustomised(permitted.head.baseElement.content)} as there are more than $maximumNumberOfMatchesSharingContent matches."
                    )
                    state.haveTrimmedMatches = true
                    return
                end if
                ri += 1
              end while
              li += 1
            end while
            bi += 1
          end while

          state.accumulatedMatches.addAll(permitted)
        end emitAllSidesPacked

        def emitBaseAndLeftPacked(
            filteredBase: mutable.ArrayBuffer[Long],
            filteredLeft: mutable.ArrayBuffer[Long],
            state: MatchChunkState
        ): Unit =
          if filteredBase.isEmpty || filteredLeft.isEmpty then return
          end if

          val permitted = new mutable.ArrayBuffer[
            Match.BaseAndLeft[Section[Element]]
          ](maximumNumberOfMatchesSharingContent min 16)

          var bi = 0
          while bi < filteredBase.size do
            val basePacked = filteredBase(bi)
            val baseFileId = (basePacked >>> 32).toInt
            val baseOffset = basePacked.toInt
            var li         = 0
            while li < filteredLeft.size do
              val leftPacked = filteredLeft(li)
              val leftFileId = (leftPacked >>> 32).toInt
              val leftOffset = leftPacked.toInt
              if !isSubsumedBaseAndLeft(
                  baseFileId,
                  baseOffset,
                  leftFileId,
                  leftOffset,
                  state.baseAndLeftCache
                )
              then
                if permitted.size < maximumNumberOfMatchesSharingContent then
                  permitted.addOne(
                    Match.BaseAndLeft(
                      sectionFromPacked(baseSide, basePacked),
                      sectionFromPacked(leftSide, leftPacked)
                    )
                  )
                else
                  logger.warn(
                    s"Discarding ambiguous base-left matches of content: ${pprintCustomised(permitted.head.baseElement.content)} as there are more than $maximumNumberOfMatchesSharingContent matches."
                  )
                  state.haveTrimmedMatches = true
                  return
              end if
              li += 1
            end while
            bi += 1
          end while

          state.accumulatedMatches.addAll(permitted)
        end emitBaseAndLeftPacked

        def emitBaseAndRightPacked(
            filteredBase: mutable.ArrayBuffer[Long],
            filteredRight: mutable.ArrayBuffer[Long],
            state: MatchChunkState
        ): Unit =
          if filteredBase.isEmpty || filteredRight.isEmpty then return
          end if

          val permitted = new mutable.ArrayBuffer[
            Match.BaseAndRight[Section[Element]]
          ](maximumNumberOfMatchesSharingContent min 16)

          var bi = 0
          while bi < filteredBase.size do
            val basePacked = filteredBase(bi)
            val baseFileId = (basePacked >>> 32).toInt
            val baseOffset = basePacked.toInt
            var ri         = 0
            while ri < filteredRight.size do
              val rightPacked = filteredRight(ri)
              val rightFileId = (rightPacked >>> 32).toInt
              val rightOffset = rightPacked.toInt
              if !isSubsumedBaseAndRight(
                  baseFileId,
                  baseOffset,
                  rightFileId,
                  rightOffset,
                  state.baseAndRightCache
                )
              then
                if permitted.size < maximumNumberOfMatchesSharingContent then
                  permitted.addOne(
                    Match.BaseAndRight(
                      sectionFromPacked(baseSide, basePacked),
                      sectionFromPacked(rightSide, rightPacked)
                    )
                  )
                else
                  logger.warn(
                    s"Discarding ambiguous base-right matches of content: ${pprintCustomised(permitted.head.baseElement.content)} as there are more than $maximumNumberOfMatchesSharingContent matches."
                  )
                  state.haveTrimmedMatches = true
                  return
              end if
              ri += 1
            end while
            bi += 1
          end while

          state.accumulatedMatches.addAll(permitted)
        end emitBaseAndRightPacked

        def emitLeftAndRightPacked(
            filteredLeft: mutable.ArrayBuffer[Long],
            filteredRight: mutable.ArrayBuffer[Long],
            state: MatchChunkState
        ): Unit =
          if filteredLeft.isEmpty || filteredRight.isEmpty then return
          end if

          val permitted = new mutable.ArrayBuffer[
            Match.LeftAndRight[Section[Element]]
          ](maximumNumberOfMatchesSharingContent min 16)

          var li = 0
          while li < filteredLeft.size do
            val leftPacked = filteredLeft(li)
            val leftFileId = (leftPacked >>> 32).toInt
            val leftOffset = leftPacked.toInt
            var ri         = 0
            while ri < filteredRight.size do
              val rightPacked = filteredRight(ri)
              val rightFileId = (rightPacked >>> 32).toInt
              val rightOffset = rightPacked.toInt
              if !isSubsumedLeftAndRight(
                  leftFileId,
                  leftOffset,
                  rightFileId,
                  rightOffset,
                  state.leftAndRightCache
                )
              then
                if permitted.size < maximumNumberOfMatchesSharingContent then
                  permitted.addOne(
                    Match.LeftAndRight(
                      sectionFromPacked(leftSide, leftPacked),
                      sectionFromPacked(rightSide, rightPacked)
                    )
                  )
                else
                  logger.warn(
                    s"Discarding ambiguous left-right matches of content: ${pprintCustomised(permitted.head.leftElement.content)} as there are more than $maximumNumberOfMatchesSharingContent matches."
                  )
                  state.haveTrimmedMatches = true
                  return
              end if
              ri += 1
            end while
            li += 1
          end while

          state.accumulatedMatches.addAll(permitted)
        end emitLeftAndRightPacked

        def emitWithCollisionResolution(
            baseHead: Int,
            leftHead: Int,
            rightHead: Int,
            state: MatchChunkState
        ): Unit =
          final class CollisionBucket(
              val repSide: PrecomputedSide,
              val repPacked: Long
          ):
            val base  = mutable.ArrayBuffer.empty[Long]
            val left  = mutable.ArrayBuffer.empty[Long]
            val right = mutable.ArrayBuffer.empty[Long]
          end CollisionBucket

          val buckets = mutable.ArrayBuffer.empty[CollisionBucket]

          def addToBucket(
              side: PrecomputedSide,
              occs: PackedOccurrences,
              head: Int,
              target: CollisionBucket => mutable.ArrayBuffer[Long]
          ): Unit =
            var node = head
            while node >= 0 do
              val packed = occs.packedLocs(node)
              var bi     = 0
              var found  = false
              while bi < buckets.size && !found do
                val bucket = buckets(bi)
                if prefixEqual(side, packed, bucket.repSide, bucket.repPacked)
                then
                  target(bucket).addOne(packed)
                  found = true
                end if
                bi += 1
              end while
              if !found then
                val bucket = new CollisionBucket(side, packed)
                target(bucket).addOne(packed)
                buckets.addOne(bucket)
              end if
              node = occs.nexts(node)
            end while
          end addToBucket

          addToBucket(baseSide, baseOccs, baseHead, _.base)
          addToBucket(leftSide, leftOccs, leftHead, _.left)
          addToBucket(rightSide, rightOccs, rightHead, _.right)

          var bi = 0
          while bi < buckets.size do
            val b = buckets(bi)
            if b.base.nonEmpty && b.left.nonEmpty && b.right.nonEmpty then
              if discoveryMode != MatchDiscoveryMode.PairwiseOnly then
                emitAllSidesPacked(b.base, b.left, b.right, state)
              end if
            else if discoveryMode != MatchDiscoveryMode.AllSidesOnly then
              if b.base.nonEmpty && b.left.nonEmpty then
                val fb = filterNonOverlappingPacked(baseSeenByFileId, b.base)
                if fb.nonEmpty then
                  val fl = filterNonOverlappingPacked(leftSeenByFileId, b.left)
                  if fl.nonEmpty then emitBaseAndLeftPacked(fb, fl, state)
                  end if
                end if
              else if b.base.nonEmpty && b.right.nonEmpty then
                val fb = filterNonOverlappingPacked(baseSeenByFileId, b.base)
                if fb.nonEmpty then
                  val fr =
                    filterNonOverlappingPacked(rightSeenByFileId, b.right)
                  if fr.nonEmpty then emitBaseAndRightPacked(fb, fr, state)
                  end if
                end if
              else if b.left.nonEmpty && b.right.nonEmpty then
                val fl = filterNonOverlappingPacked(leftSeenByFileId, b.left)
                if fl.nonEmpty then
                  val fr =
                    filterNonOverlappingPacked(rightSeenByFileId, b.right)
                  if fr.nonEmpty then emitLeftAndRightPacked(fl, fr, state)
                  end if
                end if
              end if
            end if
            bi += 1
          end while
        end emitWithCollisionResolution

        def evaluateMatchIdRange(
            startMatchId: Int,
            endMatchId: Int
        ): MatchChunkState =
          val state   = new MatchChunkState
          var matchId = startMatchId
          while matchId < endMatchId do
            val baseHead  = baseOccs.heads(matchId)
            val leftHead  = leftOccs.heads(matchId)
            val rightHead = rightOccs.heads(matchId)

            // Ultra-fast 1-vs-1 pairwise paths: check subsumption first (hits
            // the per-fileId cache in O(1) to short-circuit both overlap treap
            // walks), then overlap, *before* prefix token comparison or Section
            // allocation.
            if baseHead >= 0 && leftHead < 0 && rightHead >= 0 &&
              baseOccs.nexts(baseHead) < 0 && rightOccs.nexts(rightHead) < 0
            then
              if discoveryMode != MatchDiscoveryMode.AllSidesOnly then
                val basePacked  = baseOccs.packedLocs(baseHead)
                val rightPacked = rightOccs.packedLocs(rightHead)
                val baseFileId  = (basePacked >>> 32).toInt
                val baseOffset  = basePacked.toInt
                val rightFileId = (rightPacked >>> 32).toInt
                val rightOffset = rightPacked.toInt
                if !isSubsumedBaseAndRight(
                    baseFileId,
                    baseOffset,
                    rightFileId,
                    rightOffset,
                    state.baseAndRightCache
                  ) &&
                  !overlaps(baseSeenByFileId, baseFileId, baseOffset) &&
                  !overlaps(rightSeenByFileId, rightFileId, rightOffset) &&
                  prefixEqual(baseSide, basePacked, rightSide, rightPacked)
                then
                  state.accumulatedMatches.addOne(
                    Match.BaseAndRight(
                      sectionFromPacked(baseSide, basePacked),
                      sectionFromPacked(rightSide, rightPacked)
                    )
                  )
                end if
              end if
            else if baseHead >= 0 && leftHead >= 0 && rightHead < 0 &&
              baseOccs.nexts(baseHead) < 0 && leftOccs.nexts(leftHead) < 0
            then
              if discoveryMode != MatchDiscoveryMode.AllSidesOnly then
                val basePacked = baseOccs.packedLocs(baseHead)
                val leftPacked = leftOccs.packedLocs(leftHead)
                val baseFileId = (basePacked >>> 32).toInt
                val baseOffset = basePacked.toInt
                val leftFileId = (leftPacked >>> 32).toInt
                val leftOffset = leftPacked.toInt
                if !isSubsumedBaseAndLeft(
                    baseFileId,
                    baseOffset,
                    leftFileId,
                    leftOffset,
                    state.baseAndLeftCache
                  ) &&
                  !overlaps(baseSeenByFileId, baseFileId, baseOffset) &&
                  !overlaps(leftSeenByFileId, leftFileId, leftOffset) &&
                  prefixEqual(baseSide, basePacked, leftSide, leftPacked)
                then
                  state.accumulatedMatches.addOne(
                    Match.BaseAndLeft(
                      sectionFromPacked(baseSide, basePacked),
                      sectionFromPacked(leftSide, leftPacked)
                    )
                  )
                end if
              end if
            else if baseHead < 0 && leftHead >= 0 && rightHead >= 0 &&
              leftOccs.nexts(leftHead) < 0 && rightOccs.nexts(rightHead) < 0
            then
              if discoveryMode != MatchDiscoveryMode.AllSidesOnly then
                val leftPacked  = leftOccs.packedLocs(leftHead)
                val rightPacked = rightOccs.packedLocs(rightHead)
                val leftFileId  = (leftPacked >>> 32).toInt
                val leftOffset  = leftPacked.toInt
                val rightFileId = (rightPacked >>> 32).toInt
                val rightOffset = rightPacked.toInt
                if !isSubsumedLeftAndRight(
                    leftFileId,
                    leftOffset,
                    rightFileId,
                    rightOffset,
                    state.leftAndRightCache
                  ) &&
                  !overlaps(leftSeenByFileId, leftFileId, leftOffset) &&
                  !overlaps(rightSeenByFileId, rightFileId, rightOffset) &&
                  prefixEqual(leftSide, leftPacked, rightSide, rightPacked)
                then
                  state.accumulatedMatches.addOne(
                    Match.LeftAndRight(
                      sectionFromPacked(leftSide, leftPacked),
                      sectionFromPacked(rightSide, rightPacked)
                    )
                  )
                end if
              end if
            else if baseHead >= 0 && leftHead >= 0 && rightHead >= 0 &&
              baseOccs.nexts(baseHead) < 0 && leftOccs.nexts(leftHead) < 0 &&
              rightOccs.nexts(rightHead) < 0
            then
              val basePacked  = baseOccs.packedLocs(baseHead)
              val leftPacked  = leftOccs.packedLocs(leftHead)
              val rightPacked = rightOccs.packedLocs(rightHead)
              if prefixEqual(baseSide, basePacked, leftSide, leftPacked) &&
                prefixEqual(baseSide, basePacked, rightSide, rightPacked)
              then
                if discoveryMode != MatchDiscoveryMode.PairwiseOnly then
                  val baseFileId  = (basePacked >>> 32).toInt
                  val baseOffset  = basePacked.toInt
                  val leftFileId  = (leftPacked >>> 32).toInt
                  val leftOffset  = leftPacked.toInt
                  val rightFileId = (rightPacked >>> 32).toInt
                  val rightOffset = rightPacked.toInt
                  // Do not block candidate `AllSides` matches on partial
                  // overlaps with previously discovered pairwise matches: every
                  // existing `AllSides` match has already knocked out its
                  // ranges from `FingerprintedInclusions`, and any surviving
                  // overlap with a pairwise match is reconciled later by
                  // `reconcileOverlappingMatches` /
                  // `reconcileSubsumingMatches`.
                  if !isSubsumedAllSides(
                      baseFileId,
                      baseOffset,
                      leftFileId,
                      leftOffset,
                      rightFileId,
                      rightOffset
                    )
                  then
                    state.accumulatedMatches.addOne(
                      Match.AllSides(
                        sectionFromPacked(baseSide, basePacked),
                        sectionFromPacked(leftSide, leftPacked),
                        sectionFromPacked(rightSide, rightPacked)
                      )
                    )
                  end if
                end if
              else
                emitWithCollisionResolution(
                  baseHead,
                  leftHead,
                  rightHead,
                  state
                )
              end if
            else
              val (repSide, repPacked) =
                if baseHead >= 0 then (baseSide, baseOccs.packedLocs(baseHead))
                else (leftSide, leftOccs.packedLocs(leftHead))

              var allAgree = true

              var node = if baseHead >= 0 then baseOccs.nexts(baseHead) else -1
              while node >= 0 && allAgree do
                if !prefixEqual(
                    baseSide,
                    baseOccs.packedLocs(node),
                    repSide,
                    repPacked
                  )
                then allAgree = false
                end if
                node = baseOccs.nexts(node)
              end while

              node =
                if baseHead >= 0 then leftHead
                else if leftHead >= 0 then leftOccs.nexts(leftHead)
                else -1
              while node >= 0 && allAgree do
                if !prefixEqual(
                    leftSide,
                    leftOccs.packedLocs(node),
                    repSide,
                    repPacked
                  )
                then allAgree = false
                end if
                node = leftOccs.nexts(node)
              end while

              node = rightHead
              while node >= 0 && allAgree do
                if !prefixEqual(
                    rightSide,
                    rightOccs.packedLocs(node),
                    repSide,
                    repPacked
                  )
                then allAgree = false
                end if
                node = rightOccs.nexts(node)
              end while

              if allAgree then
                if baseHead >= 0 && leftHead >= 0 && rightHead >= 0 then
                  if discoveryMode != MatchDiscoveryMode.PairwiseOnly then
                    val fb = allPacked(baseOccs, baseHead)
                    val fl = allPacked(leftOccs, leftHead)
                    val fr = allPacked(rightOccs, rightHead)
                    emitAllSidesPacked(fb, fl, fr, state)
                  end if
                else if discoveryMode != MatchDiscoveryMode.AllSidesOnly then
                  if baseHead >= 0 && leftHead >= 0 then
                    val fb = nonOverlappingPacked(
                      baseSeenByFileId,
                      baseOccs,
                      baseHead
                    )
                    if fb.nonEmpty then
                      val fl = nonOverlappingPacked(
                        leftSeenByFileId,
                        leftOccs,
                        leftHead
                      )
                      if fl.nonEmpty then emitBaseAndLeftPacked(fb, fl, state)
                      end if
                    end if
                  else if baseHead >= 0 && rightHead >= 0 then
                    val fb = nonOverlappingPacked(
                      baseSeenByFileId,
                      baseOccs,
                      baseHead
                    )
                    if fb.nonEmpty then
                      val fr = nonOverlappingPacked(
                        rightSeenByFileId,
                        rightOccs,
                        rightHead
                      )
                      if fr.nonEmpty then emitBaseAndRightPacked(fb, fr, state)
                      end if
                    end if
                  else if leftHead >= 0 && rightHead >= 0 then
                    val fl = nonOverlappingPacked(
                      leftSeenByFileId,
                      leftOccs,
                      leftHead
                    )
                    if fl.nonEmpty then
                      val fr = nonOverlappingPacked(
                        rightSeenByFileId,
                        rightOccs,
                        rightHead
                      )
                      if fr.nonEmpty then emitLeftAndRightPacked(fl, fr, state)
                      end if
                    end if
                  end if
                end if
              else
                emitWithCollisionResolution(
                  baseHead,
                  leftHead,
                  rightHead,
                  state
                )
              end if
            end if

            matchId += 1
          end while
          state
        end evaluateMatchIdRange

        val (finalMatches, finalHaveTrimmedMatches) =
          if matchCount >= 2048 then
            val parallelism = math.min(
              Runtime.getRuntime.availableProcessors * 2,
              (matchCount + 1023) / 1024
            )
            val chunkSize = (matchCount + parallelism - 1) / parallelism
            val chunks    = (0 until parallelism).par.map { chunkIdx =>
              val start = chunkIdx * chunkSize
              val end   = math.min(start + chunkSize, matchCount)
              if start < end then evaluateMatchIdRange(start, end)
              else new MatchChunkState
              end if
            }.seq
            val merged     = mutable.Set.empty[GenericMatch[Element]]
            var anyTrimmed = false
            var ci         = 0
            while ci < chunks.size do
              val chunk = chunks(ci)
              merged.addAll(chunk.accumulatedMatches)
              if chunk.haveTrimmedMatches then anyTrimmed = true
              ci += 1
            end while
            (merged.toSet, anyTrimmed)
          else
            val single = evaluateMatchIdRange(0, matchCount)
            (single.accumulatedMatches.toSet, single.haveTrimmedMatches)
        end val

        withMatches(finalMatches, finalHaveTrimmedMatches)
      end matchesForWindowSize

      trait HivedOffNonOverlappedMatchResult:
        require(remainingContestedMatches.nonEmpty)

        def hivedOffNonOverlappedMatch: Option[GenericMatch[Element]]
        def remainingContestedMatches: Seq[GenericMatch[Element]]
      end HivedOffNonOverlappedMatchResult
    end MatchesAndTheirSections

    MatchesAndTheirSections.empty
  end emptyInternalInContextOf

  sealed trait AbstractConfiguration:
    val minimumMatchSize: Int
    val thresholdSizeFractionForMatching: Double
    val minimumAmbiguousMatchSize: Int
    val ambiguousMatchesThreshold: Int
    val progressRecording: ProgressRecording
    val label: String
  end AbstractConfiguration

  class AdmissibleFailure(message: String) extends RuntimeException(message)

  /** @param minimumMatchSize
    * @param thresholdSizeFractionForMatching
    *   A section's size must be at least this fraction of its containing file's
    *   size to qualify for matching.
    * @param minimumAmbiguousMatchSize
    * @param ambiguousMatchesThreshold
    *   The maximum number of ambiguous matches that may refer to the same
    *   content. If the threshold is exceeded, that content results in no
    *   matches at all.
    * @param progressRecording
    *   Used to record progress during matching.
    */
  case class Configuration(
      minimumMatchSize: Int,
      thresholdSizeFractionForMatching: Double,
      minimumAmbiguousMatchSize: Int,
      ambiguousMatchesThreshold: Int,
      progressRecording: ProgressRecording = NoProgressRecording,
      label: String = ""
  ) extends AbstractConfiguration:
    // TODO: why would `minimumMatchSize` be zero?
    require(0 <= minimumMatchSize)
    require(0 <= thresholdSizeFractionForMatching)
    require(1 >= thresholdSizeFractionForMatching)
    require(0 <= minimumAmbiguousMatchSize)
    require(1 <= ambiguousMatchesThreshold)
  end Configuration
end MatchAnalysis
