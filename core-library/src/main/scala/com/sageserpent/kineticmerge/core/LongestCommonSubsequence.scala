package com.sageserpent.kineticmerge.core

import cats.derived.*
import cats.{Eq, Functor, Order}
import com.sageserpent.kineticmerge.core.LongestCommonSubsequence.{
  CommonSubsequenceSize,
  Contribution
}
import monocle.syntax.all.*

import scala.util.Using

case class LongestCommonSubsequence[Element] private (
    base: IndexedSeq[Contribution[Element]],
    left: IndexedSeq[Contribution[Element]],
    right: IndexedSeq[Contribution[Element]],
    commonSubsequenceSize: CommonSubsequenceSize,
    commonToLeftAndRightOnlySize: CommonSubsequenceSize,
    commonToBaseAndLeftOnlySize: CommonSubsequenceSize,
    commonToBaseAndRightOnlySize: CommonSubsequenceSize
):
  def addBaseDifference(
      baseElement: Element
  ): LongestCommonSubsequence[Element] =
    this
      .focus(_.base)
      .modify(_ :+ Contribution.Difference(baseElement))
  def addLeftDifference(
      leftElement: Element
  ): LongestCommonSubsequence[Element] =
    this
      .focus(_.left)
      .modify(_ :+ Contribution.Difference(leftElement))
  def addRightDifference(
      rightElement: Element
  ): LongestCommonSubsequence[Element] =
    this
      .focus(_.right)
      .modify(_ :+ Contribution.Difference(rightElement))

  def addCommonBaseAndLeft(
      baseElement: Element,
      leftElement: Element
  )(elementSize: Element => Int): LongestCommonSubsequence[Element] =
    this
      .focus(_.base)
      .modify(
        _ :+ Contribution.CommonToBaseAndLeftOnly(baseElement)
      )
      .focus(_.left)
      .modify(
        _ :+ Contribution.CommonToBaseAndLeftOnly(leftElement)
      )
      .focus(_.commonToBaseAndLeftOnlySize)
      .modify(
        _.addCostOfASingleContribution(
          elementSize(baseElement) max elementSize(leftElement)
        )
      )

  def addCommonBaseAndRight(
      baseElement: Element,
      rightElement: Element
  )(elementSize: Element => Int): LongestCommonSubsequence[Element] =
    this
      .focus(_.base)
      .modify(
        _ :+ Contribution.CommonToBaseAndRightOnly(baseElement)
      )
      .focus(_.right)
      .modify(
        _ :+ Contribution.CommonToBaseAndRightOnly(rightElement)
      )
      .focus(_.commonToBaseAndRightOnlySize)
      .modify(
        _.addCostOfASingleContribution(
          elementSize(baseElement) max elementSize(rightElement)
        )
      )

  def addCommonLeftAndRight(
      leftElement: Element,
      rightElement: Element
  )(elementSize: Element => Int): LongestCommonSubsequence[Element] =
    this
      .focus(_.left)
      .modify(
        _ :+ Contribution.CommonToLeftAndRightOnly(leftElement)
      )
      .focus(_.right)
      .modify(
        _ :+ Contribution.CommonToLeftAndRightOnly(rightElement)
      )
      .focus(_.commonToLeftAndRightOnlySize)
      .modify(
        _.addCostOfASingleContribution(
          elementSize(leftElement) max elementSize(rightElement)
        )
      )

  def addCommon(
      baseElement: Element,
      leftElement: Element,
      rightElement: Element
  )(elementSize: Element => Int): LongestCommonSubsequence[Element] =
    this
      .focus(_.base)
      .modify(_ :+ Contribution.Common(baseElement))
      .focus(_.left)
      .modify(_ :+ Contribution.Common(leftElement))
      .focus(_.right)
      .modify(_ :+ Contribution.Common(rightElement))
      .focus(_.commonSubsequenceSize)
      .modify(
        _.addCostOfASingleContribution(
          elementSize(baseElement) max elementSize(leftElement) max elementSize(
            rightElement
          )
        )
      )

  def concat(
      that: LongestCommonSubsequence[Element]
  ): LongestCommonSubsequence[Element] =
    LongestCommonSubsequence(
      base = this.base ++ that.base,
      left = this.left ++ that.left,
      right = this.right ++ that.right,
      commonSubsequenceSize =
        this.commonSubsequenceSize `plus` that.commonSubsequenceSize,
      commonToLeftAndRightOnlySize =
        this.commonToLeftAndRightOnlySize `plus` that.commonToLeftAndRightOnlySize,
      commonToBaseAndLeftOnlySize =
        this.commonToBaseAndLeftOnlySize `plus` that.commonToBaseAndLeftOnlySize,
      commonToBaseAndRightOnlySize =
        this.commonToBaseAndRightOnlySize `plus` that.commonToBaseAndRightOnlySize
    )

  def reverse: LongestCommonSubsequence[Element] =
    this.copy(base = base.reverse, left = left.reverse, right = right.reverse)

  def size: (CommonSubsequenceSize, CommonSubsequenceSize) =
    commonSubsequenceSize -> (commonToLeftAndRightOnlySize `plus` commonToBaseAndLeftOnlySize `plus` commonToBaseAndRightOnlySize)

  // TODO: this is for testing only, but attempting to define it in test code as
  // an extension runs afoul of the private constructor.
  def mirror: LongestCommonSubsequence[Element] =
    def reflect(contributions: IndexedSeq[Contribution[Element]]) =
      contributions.map {
        case Contribution.CommonToBaseAndLeftOnly(element) =>
          Contribution.CommonToBaseAndRightOnly(element)
        case Contribution.CommonToBaseAndRightOnly(element) =>
          Contribution.CommonToBaseAndLeftOnly(element)
        case otherwise => otherwise
      }

    copy(
      base = reflect(base),
      left = reflect(right),
      right = reflect(left),
      commonToBaseAndLeftOnlySize = commonToBaseAndRightOnlySize,
      commonToBaseAndRightOnlySize = commonToBaseAndLeftOnlySize
    )
  end mirror
end LongestCommonSubsequence

object LongestCommonSubsequence:

  private object DpPrimitives:
    /** Compact 1-byte DP backtracking decision (`Array[Array[Choice]]` erases
      * to `byte[][]`, using 1 byte per cell with no GC write barriers in the
      * O(N^3) loop). Strictly opaque outside [[DpPrimitives]] so rogue
      * integer/byte values cannot be constructed or stored.
      */
    opaque type Choice = Byte

    object Choice:
      private final val DropBaseCode: Byte     = 0
      private final val DropLeftCode: Byte     = 1
      private final val DropRightCode: Byte    = 2
      private final val BaseAndLeftCode: Byte  = 3
      private final val BaseAndRightCode: Byte = 4
      private final val LeftAndRightCode: Byte = 5
      private final val AlignAllCode: Byte     = 6

      inline def DropBase: Choice     = DropBaseCode
      inline def DropLeft: Choice     = DropLeftCode
      inline def DropRight: Choice    = DropRightCode
      inline def BaseAndLeft: Choice  = BaseAndLeftCode
      inline def BaseAndRight: Choice = BaseAndRightCode
      inline def LeftAndRight: Choice = LeftAndRightCode
      inline def AlignAll: Choice     = AlignAllCode

      inline def newArray(size: Int): Array[Choice] = new Array[Byte](size)
      inline def newPlaneTable(size: Int): Array[Array[Choice]] =
        new Array[Array[Byte]](size)

      extension (choice: Choice)
        inline def dispatch(
            onAlignAll: => Unit,
            onBaseAndLeft: => Unit,
            onBaseAndRight: => Unit,
            onLeftAndRight: => Unit,
            onDropBase: => Unit,
            onDropLeft: => Unit,
            onDropRight: => Unit
        ): Unit = (choice: Byte) match
          case AlignAllCode     => onAlignAll
          case BaseAndLeftCode  => onBaseAndLeft
          case BaseAndRightCode => onBaseAndRight
          case LeftAndRightCode => onLeftAndRight
          case DropBaseCode     => onDropBase
          case DropLeftCode     => onDropLeft
          case DropRightCode    => onDropRight
          case unexpected       =>
            throw new AssertionError(
              s"Unexpected LCS DP choice code $unexpected"
            )
      end extension
    end Choice

    /** 3-bit bitmask recording which input sides contain a given equivalence
      * class:
      *   - bit 0 (`1`): base
      *   - bit 1 (`2`): left
      *   - bit 2 (`4`): right
      */
    opaque type SideMask = Byte

    object SideMask:
      inline def Base: SideMask  = 1
      inline def Left: SideMask  = 2
      inline def Right: SideMask = 4

      inline def newArray(size: Int): Array[SideMask] = new Array[Byte](size)

      extension (mask: SideMask)
        inline def |(other: SideMask): SideMask = (mask | other).toByte
        inline def containsBase: Boolean        = (mask & Base) != 0
        inline def containsLeft: Boolean        = (mask & Left) != 0
        inline def containsRight: Boolean       = (mask & Right) != 0
      end extension
    end SideMask

    /** Packed 64-bit DP cell score:
      *   - upper 32 bits (`bits 63..32`): `commonElementSizeSum` (three-way
      *     matches)
      *   - lower 32 bits (`bits 31..0`): `pairwiseElementSizeSum` (two-way
      *     matches)
      *
      * Because both sums are non-negative `Int`s (`< 2^31`), lexicographic
      * comparison of `(commonSizeSum, pairwiseSizeSum)` is a single signed
      * `Long` comparison, and adding a non-negative pairwise size cannot carry
      * into bit 32.
      */
    opaque type PackedScore = Long

    object PackedScore:
      inline def zero: PackedScore = 0L

      inline def newArray(size: Int): Array[PackedScore] = new Array[Long](size)

      extension (score: PackedScore)
        inline def withCommonContribution(size: Int): PackedScore =
          score + (size.toLong << 32)
        inline def withPairwiseContribution(size: Int): PackedScore =
          score + size.toLong
        inline def >(that: PackedScore): Boolean         = score > that
        inline def >=(that: PackedScore): Boolean        = score >= that
        inline def isEqualTo(that: PackedScore): Boolean = score == that
      end extension
    end PackedScore

    /** Packed 6-bit first-element contribution scores for a backward DP cell
      * `(i, j, k)`:
      *   - bits 5..4 (`0x30`): score of `base(i)` (0=Diff, 1=PairwiseWithBase,
      *     3=Common)
      *   - bits 3..2 (`0x0c`): score of `left(j)` (0=Diff, 1=BaseAndLeft,
      *     2=LeftAndRight, 3=Common)
      *   - bits 1..0 (`0x03`): score of `right(k)` (0=Diff, 1=BaseAndRight,
      *     2=LeftAndRight, 3=Common)
      *
      * Enables O(1) index-ordered tie-breaking at `(i, j, k)` (preferring the
      * earliest index first, with `base > left > right` on equal indices)
      * without materialising or zipping candidate vectors.
      */
    opaque type FirstElementScores = Byte

    object FirstElementScores:
      private inline val BaseMask  = 0x30
      private inline val LeftMask  = 0x0c
      private inline val RightMask = 0x03

      inline def zero: FirstElementScores             = 0
      inline def alignAll: FirstElementScores         = 0x3f
      inline def baseAndLeftOnly: FirstElementScores  = 0x14
      inline def baseAndRightOnly: FirstElementScores = 0x11
      inline def leftAndRightOnly: FirstElementScores = 0x0a

      inline def newArray(size: Int): Array[FirstElementScores] =
        new Array[Byte](size)

      extension (scores: FirstElementScores)
        inline def baseScore: Int  = (scores >>> 4) & 3
        inline def leftScore: Int  = (scores >>> 2) & 3
        inline def rightScore: Int = scores & 3

        inline def droppingBase: FirstElementScores =
          (scores & (LeftMask | RightMask)).toByte
        inline def droppingLeft: FirstElementScores =
          (scores & (BaseMask | RightMask)).toByte
        inline def droppingRight: FirstElementScores =
          (scores & (BaseMask | LeftMask)).toByte

        inline def keepingBaseOnly: FirstElementScores =
          (scores & BaseMask).toByte
        inline def keepingLeftOnly: FirstElementScores =
          (scores & LeftMask).toByte
        inline def keepingRightOnly: FirstElementScores =
          (scores & RightMask).toByte

        inline def withBaseAndLeft: FirstElementScores =
          (baseAndLeftOnly | (scores & RightMask)).toByte
        inline def withBaseAndRight: FirstElementScores =
          (baseAndRightOnly | (scores & LeftMask)).toByte
        inline def withLeftAndRight: FirstElementScores =
          ((scores & BaseMask) | leftAndRightOnly).toByte

        // Kept non-inline so the cold tie-break branches don't bloat the DP
        // method's bytecode past HotSpot C2's 8,000-byte `HugeMethodLimit`.
        def isBetterThan(
            that: FirstElementScores,
            i: Int,
            j: Int,
            k: Int
        ): Boolean =
          if scores == that then false
          else
            val cb = scores.baseScore
            val cl = scores.leftScore
            val cr = scores.rightScore
            val bb = that.baseScore
            val bl = that.leftScore
            val br = that.rightScore
            if i <= j then
              if j <= k then
                if cb != bb then cb > bb
                else if cl != bl then cl > bl
                else cr > br
              else if i <= k then
                if cb != bb then cb > bb
                else if cr != br then cr > br
                else cl > bl
              else if cr != br then cr > br
              else if cb != bb then cb > bb
              else cl > bl
            else if i <= k then
              if cl != bl then cl > bl
              else if cb != bb then cb > bb
              else cr > br
            else if j <= k then
              if cl != bl then cl > bl
              else if cr != br then cr > br
              else cb > bb
            else if cr != br then cr > br
            else if cl != bl then cl > bl
            else cb > bb
            end if
          end if
        end isBetterThan

        def isBetterLeftRightThan(
            that: FirstElementScores,
            j: Int,
            k: Int
        ): Boolean =
          val cl = scores.leftScore
          val cr = scores.rightScore
          val bl = that.leftScore
          val br = that.rightScore
          if j <= k then if cl != bl then cl > bl else cr > br
          else if cr != br then cr > br
          else cl > bl
          end if
        end isBetterLeftRightThan

        def isBetterBaseRightThan(
            that: FirstElementScores,
            i: Int,
            k: Int
        ): Boolean =
          val cb = scores.baseScore
          val cr = scores.rightScore
          val bb = that.baseScore
          val br = that.rightScore
          if i <= k then if cb != bb then cb > bb else cr > br
          else if cr != br then cr > br
          else cb > bb
          end if
        end isBetterBaseRightThan

        def isBetterBaseLeftThan(
            that: FirstElementScores,
            i: Int,
            j: Int
        ): Boolean =
          val cb = scores.baseScore
          val cl = scores.leftScore
          val bb = that.baseScore
          val bl = that.leftScore
          if i <= j then if cb != bb then cb > bb else cl > bl
          else if cl != bl then cl > bl
          else cb > bb
          end if
        end isBetterBaseLeftThan
      end extension
    end FirstElementScores
  end DpPrimitives

  import DpPrimitives.{Choice, FirstElementScores, PackedScore, SideMask}

  def apply[Element: {Eq, Sized}](
      base: IndexedSeq[Contribution[Element]],
      left: IndexedSeq[Contribution[Element]],
      right: IndexedSeq[Contribution[Element]]
  ): LongestCommonSubsequence[Element] =
    // PLAN: go through the three sequences, looking for a side or sides that
    // have either a partially or fully common contribution (if more than one,
    // they should agree on the contribution kind and elements). Advance through
    // the other side or sides until the contributions are synchronised across
    // the relevant sides (this should take place and should not involve
    // skipping through other contributions).

    val equality = summon[Eq[Element]]
    val sized    = summon[Sized[Element]]

    val baseLen  = base.size
    val leftLen  = left.size
    val rightLen = right.size

    var baseIdx  = 0
    var leftIdx  = 0
    var rightIdx = 0

    var commonLen = 0
    var commonSum = 0
    var blLen     = 0
    var blSum     = 0
    var brLen     = 0
    var brSum     = 0
    var lrLen     = 0
    var lrSum     = 0

    def failure: Nothing =
      val baseHead  = if baseIdx < baseLen then Some(base(baseIdx)) else None
      val leftHead  = if leftIdx < leftLen then Some(left(leftIdx)) else None
      val rightHead =
        if rightIdx < rightLen then Some(right(rightIdx)) else None
      throw new IllegalArgumentException(
        s"""Failed to synchronise the three inputs while assembling the longest common subsequence.
           |Base head:
           |${pprintCustomised(baseHead)}
           |Left head:
           |${pprintCustomised(leftHead)}
           |Right head:
           |${pprintCustomised(rightHead)}
           |""".stripMargin
      )
    end failure

    while baseIdx < baseLen || leftIdx < leftLen || rightIdx < rightLen do
      if baseIdx < baseLen && base(baseIdx)
          .isInstanceOf[Contribution.Difference[?]]
      then baseIdx += 1
      else if leftIdx < leftLen && left(leftIdx)
          .isInstanceOf[Contribution.Difference[?]]
      then leftIdx += 1
      else if rightIdx < rightLen && right(rightIdx)
          .isInstanceOf[Contribution.Difference[?]]
      then rightIdx += 1
      else if baseIdx < baseLen && leftIdx < leftLen && rightIdx < rightLen then
        (base(baseIdx), left(leftIdx), right(rightIdx)) match
          case (
                Contribution.Common(baseElement),
                Contribution.Common(leftElement),
                Contribution.Common(rightElement)
              )
              if equality.eqv(baseElement, leftElement) && equality.eqv(
                baseElement,
                rightElement
              ) =>
            commonLen += 1
            commonSum += sized.sizeOf(baseElement) max sized.sizeOf(
              leftElement
            ) max sized.sizeOf(rightElement)
            baseIdx += 1
            leftIdx += 1
            rightIdx += 1
          case (
                _,
                Contribution.CommonToLeftAndRightOnly(leftElement),
                Contribution.CommonToLeftAndRightOnly(rightElement)
              ) if equality.eqv(leftElement, rightElement) =>
            lrLen += 1
            lrSum += sized.sizeOf(leftElement) max sized.sizeOf(rightElement)
            leftIdx += 1
            rightIdx += 1
          case (
                Contribution.CommonToBaseAndRightOnly(baseElement),
                _,
                Contribution.CommonToBaseAndRightOnly(rightElement)
              ) if equality.eqv(baseElement, rightElement) =>
            brLen += 1
            brSum += sized.sizeOf(baseElement) max sized.sizeOf(rightElement)
            baseIdx += 1
            rightIdx += 1
          case (
                Contribution.CommonToBaseAndLeftOnly(baseElement),
                Contribution.CommonToBaseAndLeftOnly(leftElement),
                _
              ) if equality.eqv(baseElement, leftElement) =>
            blLen += 1
            blSum += sized.sizeOf(baseElement) max sized.sizeOf(leftElement)
            baseIdx += 1
            leftIdx += 1
          case _ => failure
      else if leftIdx < leftLen && rightIdx < rightLen then
        (left(leftIdx), right(rightIdx)) match
          case (
                Contribution.CommonToLeftAndRightOnly(leftElement),
                Contribution.CommonToLeftAndRightOnly(rightElement)
              ) if equality.eqv(leftElement, rightElement) =>
            lrLen += 1
            lrSum += sized.sizeOf(leftElement) max sized.sizeOf(rightElement)
            leftIdx += 1
            rightIdx += 1
          case _ => failure
      else if baseIdx < baseLen && rightIdx < rightLen then
        (base(baseIdx), right(rightIdx)) match
          case (
                Contribution.CommonToBaseAndRightOnly(baseElement),
                Contribution.CommonToBaseAndRightOnly(rightElement)
              ) if equality.eqv(baseElement, rightElement) =>
            brLen += 1
            brSum += sized.sizeOf(baseElement) max sized.sizeOf(rightElement)
            baseIdx += 1
            rightIdx += 1
          case _ => failure
      else if baseIdx < baseLen && leftIdx < leftLen then
        (base(baseIdx), left(leftIdx)) match
          case (
                Contribution.CommonToBaseAndLeftOnly(baseElement),
                Contribution.CommonToBaseAndLeftOnly(leftElement)
              ) if equality.eqv(baseElement, leftElement) =>
            blLen += 1
            blSum += sized.sizeOf(baseElement) max sized.sizeOf(leftElement)
            baseIdx += 1
            leftIdx += 1
          case _ => failure
      else failure
      end if
    end while

    LongestCommonSubsequence(
      base = base,
      left = left,
      right = right,
      commonSubsequenceSize = CommonSubsequenceSize(commonLen, commonSum),
      commonToLeftAndRightOnlySize = CommonSubsequenceSize(lrLen, lrSum),
      commonToBaseAndLeftOnlySize = CommonSubsequenceSize(blLen, blSum),
      commonToBaseAndRightOnlySize = CommonSubsequenceSize(brLen, brSum)
    )
  end apply

  def defaultElementSize[Element](irrelevant: Element): Int = 1

  // NOTE: the plan *was* to remove this diagnostic utility once the dust had
  // settled on the ordering for `Block` used by `SectionedCodeExtension`, but
  // this has proven to be invaluable for teasing out bugs. It also adds hardly
  // any performance overhead in the tests or the manual benchmark, so this
  // comment serves as a gentle reminder not to be too hasty in removing the
  // consistency checks below.
  private final class EquivalenceIndex[Element: Order](
      base: IndexedSeq[Element],
      left: IndexedSeq[Element],
      right: IndexedSeq[Element]
  ):
    private val equality            = summon[Eq[Element]]
    private given Ordering[Element] = summon[Order[Element]].toOrdering

    private val totalElements = base.size + left.size + right.size
    private val idByElement   =
      scala.collection.mutable.TreeMap.empty[Element, Int]
    private val representativeById =
      scala.collection.mutable.ArrayBuffer.empty[Element]
    private val seenElements =
      val buf = scala.collection.mutable.ArrayBuffer.empty[Element]
      buf.sizeHint(totalElements)
      buf
    end seenElements
    private val sideMaskById = SideMask.newArray(totalElements)

    private def indexSide(
        elements: IndexedSeq[Element],
        sideBit: SideMask
    ): Array[Int] =
      val ids = new Array[Int](elements.size)
      var i   = 0
      while i < elements.size do
        val elem = elements(i)
        val id   = idByElement.get(elem) match
          case Some(existingId) =>
            val representative = representativeById(existingId)
            assert(
              equality.eqv(representative, elem),
              s"""Inconsistency between equivalence verdicts on ${pprintCustomised(
                  elem
                )}:
                 |order-based lookup matched ${pprintCustomised(
                  representative
                )},
                 |but equality says they are not equivalent.""".stripMargin
            )
            existingId
          case None =>
            assert(
              !seenElements.exists(equality.eqv(_, elem)),
              s"""Inconsistency between containment verdicts on ${pprintCustomised(
                  elem
                )}:
                 |order-based lookup found no match,
                 |whereas equality would find: ${pprintCustomised(
                  seenElements.find(equality.eqv(_, elem))
                )}
                 |Seen elements are: ${pprintCustomised(
                  seenElements
                )}""".stripMargin
            )
            val assigned = representativeById.size
            idByElement.update(elem, assigned)
            representativeById += elem
            assigned
        seenElements += elem
        sideMaskById(id) = sideMaskById(id) | sideBit
        ids(i) = id
        i += 1
      end while
      ids
    end indexSide

    val baseIds: Array[Int]  = indexSide(base, SideMask.Base)
    val leftIds: Array[Int]  = indexSide(left, SideMask.Left)
    val rightIds: Array[Int] = indexSide(right, SideMask.Right)

    inline def isInBase(id: Int): Boolean  = sideMaskById(id).containsBase
    inline def isInLeft(id: Int): Boolean  = sideMaskById(id).containsLeft
    inline def isInRight(id: Int): Boolean = sideMaskById(id).containsRight
  end EquivalenceIndex

  private def emptyLcs[Element]: LongestCommonSubsequence[Element] =
    LongestCommonSubsequence(
      base = IndexedSeq.empty,
      left = IndexedSeq.empty,
      right = IndexedSeq.empty,
      commonSubsequenceSize = CommonSubsequenceSize.zero,
      commonToLeftAndRightOnlySize = CommonSubsequenceSize.zero,
      commonToBaseAndLeftOnlySize = CommonSubsequenceSize.zero,
      commonToBaseAndRightOnlySize = CommonSubsequenceSize.zero
    )

  def of[Element: {Order, Sized}](
      base: IndexedSeq[Element],
      left: IndexedSeq[Element],
      right: IndexedSeq[Element],
      label: String = ""
  )(using
      progressRecording: ProgressRecording
  ): LongestCommonSubsequence[Element] =
    val equivalenceIndex = new EquivalenceIndex(base, left, right)

    optimisingForUnmatchableElementsFirst(
      base,
      left,
      right,
      equivalenceIndex
    )
  end of

  private def optimisingForUnmatchableElementsFirst[Element: Sized](
      base: IndexedSeq[Element],
      left: IndexedSeq[Element],
      right: IndexedSeq[Element],
      equivalenceIndex: EquivalenceIndex[Element]
  )(using
      progressRecording: ProgressRecording
  ): LongestCommonSubsequence[Element] =
    // PLAN: filter out elements that can't be matched at all with any element
    // on the other two sides - these will never align to make a common
    // contribution, so we avoid burdening prefix/suffix trimming or 3D DP
    // with them. Once the filtered LCS is calculated, merge it with difference
    // contributions from the leftover rejected elements.

    val baseIds  = equivalenceIndex.baseIds
    val leftIds  = equivalenceIndex.leftIds
    val rightIds = equivalenceIndex.rightIds

    val matchableBaseIndices =
      val builder = Vector.newBuilder[Int]
      var i       = 0
      while i < baseIds.length do
        val id = baseIds(i)
        if equivalenceIndex.isInLeft(id) || equivalenceIndex.isInRight(id) then
          builder += i
        end if
        i += 1
      end while
      builder.result()
    end matchableBaseIndices

    val matchableLeftIndices =
      val builder = Vector.newBuilder[Int]
      var i       = 0
      while i < leftIds.length do
        val id = leftIds(i)
        if equivalenceIndex.isInBase(id) || equivalenceIndex.isInRight(id) then
          builder += i
        end if
        i += 1
      end while
      builder.result()
    end matchableLeftIndices

    val matchableRightIndices =
      val builder = Vector.newBuilder[Int]
      var i       = 0
      while i < rightIds.length do
        val id = rightIds(i)
        if equivalenceIndex.isInBase(id) || equivalenceIndex.isInLeft(id) then
          builder += i
        end if
        i += 1
      end while
      builder.result()
    end matchableRightIndices

    if matchableBaseIndices.isEmpty && matchableLeftIndices.isEmpty && matchableRightIndices.isEmpty
    then
      LongestCommonSubsequence(
        base = base.map(Contribution.Difference.apply),
        left = left.map(Contribution.Difference.apply),
        right = right.map(Contribution.Difference.apply),
        commonSubsequenceSize = CommonSubsequenceSize.zero,
        commonToLeftAndRightOnlySize = CommonSubsequenceSize.zero,
        commonToBaseAndLeftOnlySize = CommonSubsequenceSize.zero,
        commonToBaseAndRightOnlySize = CommonSubsequenceSize.zero
      )
    else
      def filterIds(ids: Array[Int], indices: IndexedSeq[Int]): Array[Int] =
        val filtered = new Array[Int](indices.size)
        var i        = 0
        while i < indices.size do
          filtered(i) = ids(indices(i))
          i += 1
        end while
        filtered
      end filterIds

      val filteredBase     = matchableBaseIndices.map(base)
      val filteredLeft     = matchableLeftIndices.map(left)
      val filteredRight    = matchableRightIndices.map(right)
      val filteredBaseIds  = filterIds(baseIds, matchableBaseIndices)
      val filteredLeftIds  = filterIds(leftIds, matchableLeftIndices)
      val filteredRightIds = filterIds(rightIds, matchableRightIndices)

      val filteredLcs =
        optimisingForCommonAfficesFirst(
          filteredBase,
          filteredBaseIds,
          filteredLeft,
          filteredLeftIds,
          filteredRight,
          filteredRightIds,
          equivalenceIndex
        )

      def reconstruct(
          original: IndexedSeq[Element],
          matchableIndices: IndexedSeq[Int],
          filteredContributions: IndexedSeq[Contribution[Element]]
      ): IndexedSeq[Contribution[Element]] =
        val builder = IndexedSeq.newBuilder[Contribution[Element]]
        builder.sizeHint(original.size)
        var filteredIdx  = 0
        val numMatchable = matchableIndices.size
        for i <- original.indices do
          if filteredIdx < numMatchable && matchableIndices(filteredIdx) == i
          then
            builder += filteredContributions(filteredIdx)
            filteredIdx += 1
          else builder += Contribution.Difference(original(i))
        end for
        builder.result()
      end reconstruct

      LongestCommonSubsequence(
        base = reconstruct(base, matchableBaseIndices, filteredLcs.base),
        left = reconstruct(left, matchableLeftIndices, filteredLcs.left),
        right = reconstruct(right, matchableRightIndices, filteredLcs.right),
        commonSubsequenceSize = filteredLcs.commonSubsequenceSize,
        commonToLeftAndRightOnlySize = filteredLcs.commonToLeftAndRightOnlySize,
        commonToBaseAndLeftOnlySize = filteredLcs.commonToBaseAndLeftOnlySize,
        commonToBaseAndRightOnlySize = filteredLcs.commonToBaseAndRightOnlySize
      )
    end if
  end optimisingForUnmatchableElementsFirst

  private def optimisingForCommonAfficesFirst[Element: Sized](
      base: IndexedSeq[Element],
      baseIds: Array[Int],
      left: IndexedSeq[Element],
      leftIds: Array[Int],
      right: IndexedSeq[Element],
      rightIds: Array[Int],
      equivalenceIndex: EquivalenceIndex[Element]
  )(using
      progressRecording: ProgressRecording
  ): LongestCommonSubsequence[Element] =
    val sized = summon[Sized[Element]]

    // PLAN: trim off any common prefix and common suffix to avoid burdening the
    // core LCS calculation, taking into account pairwise matches as well as
    // three-way matches.

    def commonAffix(
        baseStart: Int,
        baseLen: Int,
        leftStart: Int,
        leftLen: Int,
        rightStart: Int,
        rightLen: Int,
        reverse: Boolean
    ): LongestCommonSubsequence[Element] =
      inline def sideIndex(start: Int, len: Int, offset: Int): Int =
        if reverse then start + len - 1 - offset else start + offset

      var baseOffset  = 0
      var leftOffset  = 0
      var rightOffset = 0
      var keepGoing   = true

      val baseBuilder  = Vector.newBuilder[Contribution[Element]]
      val leftBuilder  = Vector.newBuilder[Contribution[Element]]
      val rightBuilder = Vector.newBuilder[Contribution[Element]]
      var commonLen    = 0
      var commonSum    = 0
      var blLen        = 0
      var blSum        = 0
      var brLen        = 0
      var brSum        = 0
      var lrLen        = 0
      var lrSum        = 0

      while keepGoing do
        val hasBase  = baseOffset < baseLen
        val hasLeft  = leftOffset < leftLen
        val hasRight = rightOffset < rightLen

        if hasBase && hasLeft && hasRight then
          val bi  = sideIndex(baseStart, baseLen, baseOffset)
          val li  = sideIndex(leftStart, leftLen, leftOffset)
          val ri  = sideIndex(rightStart, rightLen, rightOffset)
          val bId = baseIds(bi)
          val lId = leftIds(li)
          val rId = rightIds(ri)

          if bId == lId && bId == rId then
            val b = base(bi)
            val l = left(li)
            val r = right(ri)
            baseBuilder += Contribution.Common(b)
            leftBuilder += Contribution.Common(l)
            rightBuilder += Contribution.Common(r)
            commonLen += 1
            commonSum += sized.sizeOf(b) max sized.sizeOf(l) max sized.sizeOf(r)
            baseOffset += 1
            leftOffset += 1
            rightOffset += 1
          else if bId == lId then
            if !equivalenceIndex.isInRight(bId) then
              val b = base(bi)
              val l = left(li)
              baseBuilder += Contribution.CommonToBaseAndLeftOnly(b)
              leftBuilder += Contribution.CommonToBaseAndLeftOnly(l)
              blLen += 1
              blSum += sized.sizeOf(b) max sized.sizeOf(l)
              baseOffset += 1
              leftOffset += 1
            else keepGoing = false
            end if
          else if bId == rId then
            if !equivalenceIndex.isInLeft(bId) then
              val b = base(bi)
              val r = right(ri)
              baseBuilder += Contribution.CommonToBaseAndRightOnly(b)
              rightBuilder += Contribution.CommonToBaseAndRightOnly(r)
              brLen += 1
              brSum += sized.sizeOf(b) max sized.sizeOf(r)
              baseOffset += 1
              rightOffset += 1
            else keepGoing = false
            end if
          else if lId == rId then
            if !equivalenceIndex.isInBase(lId) then
              val l = left(li)
              val r = right(ri)
              leftBuilder += Contribution.CommonToLeftAndRightOnly(l)
              rightBuilder += Contribution.CommonToLeftAndRightOnly(r)
              lrLen += 1
              lrSum += sized.sizeOf(l) max sized.sizeOf(r)
              leftOffset += 1
              rightOffset += 1
            else keepGoing = false
            end if
          else keepGoing = false
          end if
        else if hasBase && hasLeft then
          val bi  = sideIndex(baseStart, baseLen, baseOffset)
          val li  = sideIndex(leftStart, leftLen, leftOffset)
          val bId = baseIds(bi)

          if bId == leftIds(li) && !equivalenceIndex.isInRight(bId) then
            val b = base(bi)
            val l = left(li)
            baseBuilder += Contribution.CommonToBaseAndLeftOnly(b)
            leftBuilder += Contribution.CommonToBaseAndLeftOnly(l)
            blLen += 1
            blSum += sized.sizeOf(b) max sized.sizeOf(l)
            baseOffset += 1
            leftOffset += 1
          else keepGoing = false
          end if
        else if hasBase && hasRight then
          val bi  = sideIndex(baseStart, baseLen, baseOffset)
          val ri  = sideIndex(rightStart, rightLen, rightOffset)
          val bId = baseIds(bi)

          if bId == rightIds(ri) && !equivalenceIndex.isInLeft(bId) then
            val b = base(bi)
            val r = right(ri)
            baseBuilder += Contribution.CommonToBaseAndRightOnly(b)
            rightBuilder += Contribution.CommonToBaseAndRightOnly(r)
            brLen += 1
            brSum += sized.sizeOf(b) max sized.sizeOf(r)
            baseOffset += 1
            rightOffset += 1
          else keepGoing = false
          end if
        else if hasLeft && hasRight then
          val li  = sideIndex(leftStart, leftLen, leftOffset)
          val ri  = sideIndex(rightStart, rightLen, rightOffset)
          val lId = leftIds(li)

          if lId == rightIds(ri) && !equivalenceIndex.isInBase(lId) then
            val l = left(li)
            val r = right(ri)
            leftBuilder += Contribution.CommonToLeftAndRightOnly(l)
            rightBuilder += Contribution.CommonToLeftAndRightOnly(r)
            lrLen += 1
            lrSum += sized.sizeOf(l) max sized.sizeOf(r)
            leftOffset += 1
            rightOffset += 1
          else keepGoing = false
          end if
        else keepGoing = false
        end if
      end while

      LongestCommonSubsequence(
        base = baseBuilder.result(),
        left = leftBuilder.result(),
        right = rightBuilder.result(),
        commonSubsequenceSize = CommonSubsequenceSize(commonLen, commonSum),
        commonToLeftAndRightOnlySize = CommonSubsequenceSize(lrLen, lrSum),
        commonToBaseAndLeftOnlySize = CommonSubsequenceSize(blLen, blSum),
        commonToBaseAndRightOnlySize = CommonSubsequenceSize(brLen, brSum)
      )
    end commonAffix

    val prefixLcs = commonAffix(
      baseStart = 0,
      baseLen = base.size,
      leftStart = 0,
      leftLen = left.size,
      rightStart = 0,
      rightLen = right.size,
      reverse = false
    )

    val baseStartAfterPrefix  = prefixLcs.base.size
    val leftStartAfterPrefix  = prefixLcs.left.size
    val rightStartAfterPrefix = prefixLcs.right.size

    val suffixLcs = commonAffix(
      baseStart = baseStartAfterPrefix,
      baseLen = base.size - baseStartAfterPrefix,
      leftStart = leftStartAfterPrefix,
      leftLen = left.size - leftStartAfterPrefix,
      rightStart = rightStartAfterPrefix,
      rightLen = right.size - rightStartAfterPrefix,
      reverse = true
    ).reverse

    val trimmedBaseEnd  = base.size - suffixLcs.base.size
    val trimmedLeftEnd  = left.size - suffixLcs.left.size
    val trimmedRightEnd = right.size - suffixLcs.right.size

    val trimmedLcs =
      if baseStartAfterPrefix == trimmedBaseEnd && leftStartAfterPrefix == trimmedLeftEnd && rightStartAfterPrefix == trimmedRightEnd
      then emptyLcs[Element]
      else
        usingCoreDynamicProgrammingAlgorithm(
          base = base.slice(baseStartAfterPrefix, trimmedBaseEnd),
          baseIds = java.util.Arrays
            .copyOfRange(baseIds, baseStartAfterPrefix, trimmedBaseEnd),
          left = left.slice(leftStartAfterPrefix, trimmedLeftEnd),
          leftIds = java.util.Arrays
            .copyOfRange(leftIds, leftStartAfterPrefix, trimmedLeftEnd),
          right = right.slice(rightStartAfterPrefix, trimmedRightEnd),
          rightIds = java.util.Arrays
            .copyOfRange(rightIds, rightStartAfterPrefix, trimmedRightEnd)
        )
      end if
    end trimmedLcs

    prefixLcs.concat(trimmedLcs).concat(suffixLcs)
  end optimisingForCommonAfficesFirst

  private def usingCoreDynamicProgrammingAlgorithm[Element: Sized](
      base: IndexedSeq[Element],
      baseIds: Array[Int],
      left: IndexedSeq[Element],
      leftIds: Array[Int],
      right: IndexedSeq[Element],
      rightIds: Array[Int]
  )(using
      progressRecording: ProgressRecording
  ): LongestCommonSubsequence[Element] =
    val sized = summon[Sized[Element]]

    val baseSize  = base.size
    val leftSize  = left.size
    val rightSize = right.size

    def sizesFor(seq: IndexedSeq[Element]): Array[Int] =
      val sizes = new Array[Int](seq.size)
      var i     = 0
      while i < seq.size do
        val s = sized.sizeOf(seq(i))
        require(0 <= s, s"Element size must be non-negative, got $s")
        sizes(i) = s
        i += 1
      end while
      sizes
    end sizesFor

    val baseSizes  = sizesFor(base)
    val leftSizes  = sizesFor(left)
    val rightSizes = sizesFor(right)

    // Backward (suffix) primitive 3D DP:
    // - Each DP cell stores a `PackedScore` (64-bit `Long` packing
    //   `(commonElementSizeSum << 32) | pairwiseElementSizeSum`) so
    //   lexicographic comparison is a single signed `Long` comparison.
    // - Only two 2D score planes (`prevPlane` for `i + 1` and `currPlane` for
    //   `i`) are kept live, fitting comfortably in CPU cache.
    // - Backtracking decisions are stored compactly as 1-byte `Choice`s in
    //   `choices(i)(j * rightStride + k)`.
    // - Running backward means `(i, j, k)` is the earliest remaining position
    //   on all three sides. Tracking `FirstElementScores` in
    //   `prevFirst`/`currFirst` lets us resolve ties in O(1) by comparing the
    //   earliest index first (with `base > left > right` on equal indices),
    //   without materialising or zipping candidate vectors.
    val rightStride = rightSize + 1
    val planeSize   = (leftSize + 1) * rightStride

    val choices     = Choice.newPlaneTable(baseSize + 1)
    val maxProgress = 1 + (baseSize max leftSize max rightSize)

    Using(
      progressRecording.newSession(
        label = "Longest common subsequence swathes completed:",
        maximumProgress = maxProgress
      )(initialProgress = 0)
    ) { progressRecordingSession =>
      var prevPlane = PackedScore.newArray(planeSize)
      var currPlane = PackedScore.newArray(planeSize)
      var prevFirst = FirstElementScores.newArray(planeSize)
      var currFirst = FirstElementScores.newArray(planeSize)
      // Plane `i = baseSize` (base exhausted: 2-way LCS over `left` and
      // `right`).
      val lastChoices = Choice.newArray(planeSize)
      choices(baseSize) = lastChoices
      val lastRowOffset = leftSize * rightStride

      // `j = leftSize`, `k < rightSize`: only right remains.
      var k = rightSize - 1
      while k >= 0 do
        lastChoices(lastRowOffset + k) = Choice.DropRight
        k -= 1
      end while

      var j = leftSize - 1
      while j >= 0 do
        val rowOffset     = j * rightStride
        val nextRowOffset = rowOffset + rightStride
        val lId           = leftIds(j)
        val lSize         = leftSizes(j)

        // `k = rightSize`: only left remains.
        lastChoices(rowOffset + rightSize) = Choice.DropLeft

        k = rightSize - 1
        while k >= 0 do
          val idx        = rowOffset + k
          var bestScore  = currPlane(idx + 1)
          var bestChoice = Choice.DropRight
          var bestFirst  = currFirst(idx + 1).keepingLeftOnly

          val dropLeftScore = currPlane(nextRowOffset + k)
          val dropLeftFirst = currFirst(nextRowOffset + k).keepingRightOnly
          if dropLeftScore > bestScore ||
            (dropLeftScore.isEqualTo(bestScore) &&
              dropLeftFirst.isBetterLeftRightThan(bestFirst, j, k))
          then
            bestScore = dropLeftScore
            bestChoice = Choice.DropLeft
            bestFirst = dropLeftFirst
          end if

          if lId == rightIds(k) then
            val matchScore = currPlane(nextRowOffset + k + 1)
              .withPairwiseContribution(lSize max rightSizes(k))
            val matchFirst = FirstElementScores.leftAndRightOnly
            if matchScore > bestScore ||
              (matchScore.isEqualTo(bestScore) &&
                matchFirst.isBetterLeftRightThan(bestFirst, j, k))
            then
              bestScore = matchScore
              bestChoice = Choice.LeftAndRight
              bestFirst = matchFirst
            end if
          end if

          currPlane(idx) = bestScore
          currFirst(idx) = bestFirst
          lastChoices(idx) = bestChoice
          k -= 1
        end while
        j -= 1
      end while

      // Planes `i = baseSize - 1` down to `0`.
      var i = baseSize - 1
      while i >= 0 do
        val tmpPlane = prevPlane
        prevPlane = currPlane
        currPlane = tmpPlane

        val tmpFirst = prevFirst
        prevFirst = currFirst
        currFirst = tmpFirst

        val choicesPlane = Choice.newArray(planeSize)
        choices(i) = choicesPlane

        val bId   = baseIds(i)
        val bSize = baseSizes(i)

        // Row `j = leftSize` (left exhausted: 2-way LCS over `base` and
        // `right`).
        currPlane(lastRowOffset + rightSize) = PackedScore.zero
        currFirst(lastRowOffset + rightSize) = FirstElementScores.zero
        choicesPlane(lastRowOffset + rightSize) = Choice.DropBase

        k = rightSize - 1
        while k >= 0 do
          val idx           = lastRowOffset + k
          var bestScore     = currPlane(idx + 1)
          var bestChoice    = Choice.DropRight
          var bestFirst     = currFirst(idx + 1).keepingBaseOnly
          val dropBaseScore = prevPlane(idx)
          val dropBaseFirst = prevFirst(idx).keepingRightOnly
          if dropBaseScore > bestScore ||
            (dropBaseScore.isEqualTo(bestScore) &&
              dropBaseFirst.isBetterBaseRightThan(bestFirst, i, k))
          then
            bestScore = dropBaseScore
            bestChoice = Choice.DropBase
            bestFirst = dropBaseFirst
          end if
          if bId == rightIds(k) then
            val matchScore = prevPlane(idx + 1)
              .withPairwiseContribution(bSize max rightSizes(k))
            val matchFirst = FirstElementScores.baseAndRightOnly
            if matchScore > bestScore ||
              (matchScore.isEqualTo(bestScore) &&
                matchFirst.isBetterBaseRightThan(bestFirst, i, k))
            then
              bestScore = matchScore
              bestChoice = Choice.BaseAndRight
              bestFirst = matchFirst
            end if
          end if
          currPlane(idx) = bestScore
          currFirst(idx) = bestFirst
          choicesPlane(idx) = bestChoice
          k -= 1
        end while

        // Rows `j = leftSize - 1` down to `0`.
        j = leftSize - 1
        while j >= 0 do
          val rowOffset      = j * rightStride
          val nextRowOffset  = rowOffset + rightStride
          val lId            = leftIds(j)
          val lSize          = leftSizes(j)
          val baseEqualsLeft = bId == lId

          // Column `k = rightSize` (right exhausted: 2-way LCS over `base` and
          // `left`).
          val rightEdgeIdx  = rowOffset + rightSize
          var edgeBestScore = currPlane(nextRowOffset + rightSize)
          var edgeChoice    = Choice.DropLeft
          var edgeBestFirst =
            currFirst(nextRowOffset + rightSize).keepingBaseOnly
          val edgeDropBase  = prevPlane(rightEdgeIdx)
          val edgeDropFirst = prevFirst(rightEdgeIdx).keepingLeftOnly
          if edgeDropBase > edgeBestScore ||
            (edgeDropBase.isEqualTo(edgeBestScore) &&
              edgeDropFirst.isBetterBaseLeftThan(edgeBestFirst, i, j))
          then
            edgeBestScore = edgeDropBase
            edgeChoice = Choice.DropBase
            edgeBestFirst = edgeDropFirst
          end if
          if baseEqualsLeft then
            val matchScore = prevPlane(nextRowOffset + rightSize)
              .withPairwiseContribution(bSize max lSize)
            val matchFirst = FirstElementScores.baseAndLeftOnly
            if matchScore > edgeBestScore ||
              (matchScore.isEqualTo(edgeBestScore) &&
                matchFirst.isBetterBaseLeftThan(edgeBestFirst, i, j))
            then
              edgeBestScore = matchScore
              edgeChoice = Choice.BaseAndLeft
              edgeBestFirst = matchFirst
            end if
          end if
          currPlane(rightEdgeIdx) = edgeBestScore
          currFirst(rightEdgeIdx) = edgeBestFirst
          choicesPlane(rightEdgeIdx) = edgeChoice

          // Interior columns `k = rightSize - 1` down to `0`.
          if baseEqualsLeft then
            val baseLeftMaxSize = bSize max lSize
            k = rightSize - 1
            while k >= 0 do
              val idx        = rowOffset + k
              var bestScore  = currPlane(idx + 1)
              var bestChoice = Choice.DropRight
              var bestFirst  = currFirst(idx + 1).droppingRight

              val dropLeftScore = currPlane(nextRowOffset + k)
              if dropLeftScore >= bestScore then
                val dropLeftFirst = currFirst(nextRowOffset + k).droppingLeft
                if dropLeftScore > bestScore ||
                  dropLeftFirst.isBetterThan(bestFirst, i, j, k)
                then
                  bestScore = dropLeftScore
                  bestChoice = Choice.DropLeft
                  bestFirst = dropLeftFirst
                end if
              end if

              val dropBaseScore = prevPlane(idx)
              if dropBaseScore >= bestScore then
                val dropBaseFirst = prevFirst(idx).droppingBase
                if dropBaseScore > bestScore ||
                  dropBaseFirst.isBetterThan(bestFirst, i, j, k)
                then
                  bestScore = dropBaseScore
                  bestChoice = Choice.DropBase
                  bestFirst = dropBaseFirst
                end if
              end if

              val blScore = prevPlane(nextRowOffset + k)
                .withPairwiseContribution(baseLeftMaxSize)
              if blScore >= bestScore then
                val blFirst = prevFirst(nextRowOffset + k).withBaseAndLeft
                if blScore > bestScore ||
                  blFirst.isBetterThan(bestFirst, i, j, k)
                then
                  bestScore = blScore
                  bestChoice = Choice.BaseAndLeft
                  bestFirst = blFirst
                end if
              end if

              if rightIds(k) == bId then
                val rSize   = rightSizes(k)
                val brScore = prevPlane(idx + 1)
                  .withPairwiseContribution(bSize max rSize)
                if brScore >= bestScore then
                  val brFirst = prevFirst(idx + 1).withBaseAndRight
                  if brScore > bestScore ||
                    brFirst.isBetterThan(bestFirst, i, j, k)
                  then
                    bestScore = brScore
                    bestChoice = Choice.BaseAndRight
                    bestFirst = brFirst
                  end if
                end if

                val lrScore = currPlane(nextRowOffset + k + 1)
                  .withPairwiseContribution(lSize max rSize)
                if lrScore >= bestScore then
                  val lrFirst =
                    currFirst(nextRowOffset + k + 1).withLeftAndRight
                  if lrScore > bestScore ||
                    lrFirst.isBetterThan(bestFirst, i, j, k)
                  then
                    bestScore = lrScore
                    bestChoice = Choice.LeftAndRight
                    bestFirst = lrFirst
                  end if
                end if

                val allScore = prevPlane(nextRowOffset + k + 1)
                  .withCommonContribution(baseLeftMaxSize max rSize)
                if allScore >= bestScore then
                  val allFirst = FirstElementScores.alignAll
                  if allScore > bestScore ||
                    allFirst.isBetterThan(bestFirst, i, j, k)
                  then
                    bestScore = allScore
                    bestChoice = Choice.AlignAll
                    bestFirst = allFirst
                  end if
                end if
              end if

              currPlane(idx) = bestScore
              currFirst(idx) = bestFirst
              choicesPlane(idx) = bestChoice
              k -= 1
            end while
          else
            // `bId != lId`, so `AlignAll` and `BaseAndLeft` are impossible, and
            // `rightIds(k)` can equal at most one of `bId` or `lId`.
            k = rightSize - 1
            while k >= 0 do
              val idx        = rowOffset + k
              var bestScore  = currPlane(idx + 1)
              var bestChoice = Choice.DropRight
              var bestFirst  = currFirst(idx + 1).droppingRight

              val dropLeftScore = currPlane(nextRowOffset + k)
              if dropLeftScore >= bestScore then
                val dropLeftFirst = currFirst(nextRowOffset + k).droppingLeft
                if dropLeftScore > bestScore ||
                  dropLeftFirst.isBetterThan(bestFirst, i, j, k)
                then
                  bestScore = dropLeftScore
                  bestChoice = Choice.DropLeft
                  bestFirst = dropLeftFirst
                end if
              end if

              val dropBaseScore = prevPlane(idx)
              if dropBaseScore >= bestScore then
                val dropBaseFirst = prevFirst(idx).droppingBase
                if dropBaseScore > bestScore ||
                  dropBaseFirst.isBetterThan(bestFirst, i, j, k)
                then
                  bestScore = dropBaseScore
                  bestChoice = Choice.DropBase
                  bestFirst = dropBaseFirst
                end if
              end if

              val rId = rightIds(k)
              if rId == bId then
                val brScore = prevPlane(idx + 1)
                  .withPairwiseContribution(bSize max rightSizes(k))
                if brScore >= bestScore then
                  val brFirst = prevFirst(idx + 1).withBaseAndRight
                  if brScore > bestScore ||
                    brFirst.isBetterThan(bestFirst, i, j, k)
                  then
                    bestScore = brScore
                    bestChoice = Choice.BaseAndRight
                    bestFirst = brFirst
                  end if
                end if
              else if rId == lId then
                val lrScore = currPlane(nextRowOffset + k + 1)
                  .withPairwiseContribution(lSize max rightSizes(k))
                if lrScore >= bestScore then
                  val lrFirst =
                    currFirst(nextRowOffset + k + 1).withLeftAndRight
                  if lrScore > bestScore ||
                    lrFirst.isBetterThan(bestFirst, i, j, k)
                  then
                    bestScore = lrScore
                    bestChoice = Choice.LeftAndRight
                    bestFirst = lrFirst
                  end if
                end if
              end if

              currPlane(idx) = bestScore
              currFirst(idx) = bestFirst
              choicesPlane(idx) = bestChoice
              k -= 1
            end while
          end if

          j -= 1
        end while

        if baseSize > 0 then
          progressRecordingSession.upTo(
            ((baseSize - i).toLong * maxProgress / baseSize).toInt
          )
        end if
        i -= 1
      end while

      progressRecordingSession.upTo(maxProgress)
    }.get

    // Reconstruct the final LCS in a single forward pass from `(0, 0, 0)`.
    val baseBuilder = Vector.newBuilder[Contribution[Element]]
    baseBuilder.sizeHint(baseSize)
    val leftBuilder = Vector.newBuilder[Contribution[Element]]
    leftBuilder.sizeHint(leftSize)
    val rightBuilder = Vector.newBuilder[Contribution[Element]]
    rightBuilder.sizeHint(rightSize)

    var commonLen = 0
    var commonSum = 0
    var blLen     = 0
    var blSum     = 0
    var brLen     = 0
    var brSum     = 0
    var lrLen     = 0
    var lrSum     = 0

    var bi = 0
    var li = 0
    var ri = 0
    while bi < baseSize || li < leftSize || ri < rightSize do
      choices(bi)(li * rightStride + ri).dispatch(
        onAlignAll =
          baseBuilder += Contribution.Common(base(bi))
          leftBuilder += Contribution.Common(left(li))
          rightBuilder += Contribution.Common(right(ri))
          commonLen += 1
          commonSum += baseSizes(bi) max leftSizes(li) max rightSizes(ri)
          bi += 1
          li += 1
          ri += 1
        ,
        onBaseAndLeft =
          baseBuilder += Contribution.CommonToBaseAndLeftOnly(base(bi))
          leftBuilder += Contribution.CommonToBaseAndLeftOnly(left(li))
          blLen += 1
          blSum += baseSizes(bi) max leftSizes(li)
          bi += 1
          li += 1
        ,
        onBaseAndRight =
          baseBuilder += Contribution.CommonToBaseAndRightOnly(base(bi))
          rightBuilder += Contribution.CommonToBaseAndRightOnly(right(ri))
          brLen += 1
          brSum += baseSizes(bi) max rightSizes(ri)
          bi += 1
          ri += 1
        ,
        onLeftAndRight =
          leftBuilder += Contribution.CommonToLeftAndRightOnly(left(li))
          rightBuilder += Contribution.CommonToLeftAndRightOnly(right(ri))
          lrLen += 1
          lrSum += leftSizes(li) max rightSizes(ri)
          li += 1
          ri += 1
        ,
        onDropBase =
          baseBuilder += Contribution.Difference(base(bi))
          bi += 1
        ,
        onDropLeft =
          leftBuilder += Contribution.Difference(left(li))
          li += 1
        ,
        onDropRight =
          rightBuilder += Contribution.Difference(right(ri))
          ri += 1
      )
    end while

    LongestCommonSubsequence(
      base = baseBuilder.result(),
      left = leftBuilder.result(),
      right = rightBuilder.result(),
      commonSubsequenceSize = CommonSubsequenceSize(commonLen, commonSum),
      commonToLeftAndRightOnlySize = CommonSubsequenceSize(lrLen, lrSum),
      commonToBaseAndLeftOnlySize = CommonSubsequenceSize(blLen, blSum),
      commonToBaseAndRightOnlySize = CommonSubsequenceSize(brLen, brSum)
    )
  end usingCoreDynamicProgrammingAlgorithm

  trait Sized[Element]:
    def sizeOf(element: Element): Int
  end Sized

  /** @todo
    *   The parameter [[length]] needs review - its only use is by
    *   [[LongestCommonSubsequenceTest.theLongestCommonSubsequenceUnderpinsAllThreeResults]].
    *   It's great that said test passes, but could it be recast to not use this
    *   parameter?
    * @param length
    * @param elementSizeSum
    */
  case class CommonSubsequenceSize(
      length: Int,
      elementSizeSum: Int
  ):
    def addCostOfASingleContribution(size: Int): CommonSubsequenceSize = this
      .focus(_.length)
      .modify(1 + _)
      .focus(_.elementSizeSum)
      .modify(size + _)

    def plus(that: CommonSubsequenceSize): CommonSubsequenceSize =
      CommonSubsequenceSize(
        length = this.length + that.length,
        elementSizeSum = this.elementSizeSum + that.elementSizeSum
      )
  end CommonSubsequenceSize

  // TODO: this definition seems a bit strange - why not hoist `element` up into
  // the core enum constructor?
  enum Contribution[Element] derives Functor:
    case Common(
        element: Element
    )
    case Difference(
        element: Element
    )
    case CommonToBaseAndLeftOnly(
        element: Element
    )
    case CommonToBaseAndRightOnly(
        element: Element
    )
    case CommonToLeftAndRightOnly(
        element: Element
    )

    def element: Element

  end Contribution

  object CommonSubsequenceSize:
    val zero = CommonSubsequenceSize(length = 0, elementSizeSum = 0)
  end CommonSubsequenceSize
end LongestCommonSubsequence
