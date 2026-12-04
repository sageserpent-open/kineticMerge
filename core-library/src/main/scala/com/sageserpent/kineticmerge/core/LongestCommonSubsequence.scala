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

  private final val ChoiceDone: Byte         = 0
  private final val ChoiceDropBase: Byte     = 1
  private final val ChoiceDropLeft: Byte     = 2
  private final val ChoiceDropRight: Byte    = 3
  private final val ChoiceBaseAndLeft: Byte  = 4
  private final val ChoiceBaseAndRight: Byte = 5
  private final val ChoiceLeftAndRight: Byte = 6
  private final val ChoiceAlignAll: Byte     = 7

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

  // Bitmask flags recording which input sides contain a given equivalence
  // class.
  private final val SideBase: Byte  = 1
  private final val SideLeft: Byte  = 2
  private final val SideRight: Byte = 4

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
    private val sideMaskById = new Array[Byte](totalElements)

    private def indexSide(
        elements: IndexedSeq[Element],
        sideBit: Byte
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
        sideMaskById(id) = (sideMaskById(id) | sideBit).toByte
        ids(i) = id
        i += 1
      end while
      ids
    end indexSide

    val baseIds: Array[Int]  = indexSide(base, SideBase)
    val leftIds: Array[Int]  = indexSide(left, SideLeft)
    val rightIds: Array[Int] = indexSide(right, SideRight)

    inline def isInBase(id: Int): Boolean  = (sideMaskById(id) & SideBase) != 0
    inline def isInLeft(id: Int): Boolean  = (sideMaskById(id) & SideLeft) != 0
    inline def isInRight(id: Int): Boolean = (sideMaskById(id) & SideRight) != 0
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
    // - Each DP cell stores a packed 64-bit `Long` score:
    // (commonElementSizeSum.toLong << 32) | (pairwiseElementSizeSum.toLong &
    // 0xffffffffL)
    //   so lexicographic comparison of `(commonSizeSum, pairwiseSizeSum)` is a
    //   single signed `Long` comparison.
    // - Only two 2D score planes (`prevPlane` for `i + 1` and `currPlane` for
    //   `i`) are kept live, fitting comfortably in CPU cache.
    // - Backtracking decisions are stored compactly as 1 `Byte` per cell in
    //   `choices(i)(j * rightStride + k)`.
    // - Running backward means `(i, j, k)` is the earliest remaining position
    // on
    //   all three sides. Packing the contribution scores of `(base(i), left(j),
    //   right(k))` into 6 bits per cell in `prevFirst`/`currFirst` lets us
    //   resolve ties in O(1) by comparing the earliest index first (with
    //   base > left > right on equal indices), without materialising or zipping
    //   candidate vectors.
    val rightStride = rightSize + 1
    val planeSize   = (leftSize + 1) * rightStride

    val choices   = new Array[Array[Byte]](baseSize + 1)
    var prevPlane = new Array[Long](planeSize)
    var currPlane = new Array[Long](planeSize)
    var prevFirst = new Array[Byte](planeSize)
    var currFirst = new Array[Byte](planeSize)

    inline def isBetterFirstScore(
        candFirst: Int,
        bestFirst: Int,
        i: Int,
        j: Int,
        k: Int
    ): Boolean =
      if candFirst == bestFirst then false
      else
        val cb = (candFirst >>> 4) & 3
        val cl = (candFirst >>> 2) & 3
        val cr = candFirst & 3
        val bb = (bestFirst >>> 4) & 3
        val bl = (bestFirst >>> 2) & 3
        val br = bestFirst & 3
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
    end isBetterFirstScore

    val maxProgress = 1 + (baseSize max leftSize max rightSize)

    Using(
      progressRecording.newSession(
        label = "Longest common subsequence swathes completed:",
        maximumProgress = maxProgress
      )(initialProgress = 0)
    ) { progressRecordingSession =>
      // Plane `i = baseSize` (base exhausted: 2-way LCS over `left` and
      // `right`).
      val lastChoices = new Array[Byte](planeSize)
      choices(baseSize) = lastChoices
      val lastRowOffset = leftSize * rightStride
      lastChoices(lastRowOffset + rightSize) = ChoiceDone

      // `j = leftSize`, `k < rightSize`: only right remains.
      var k = rightSize - 1
      while k >= 0 do
        lastChoices(lastRowOffset + k) = ChoiceDropRight
        k -= 1
      end while

      var j = leftSize - 1
      while j >= 0 do
        val rowOffset     = j * rightStride
        val nextRowOffset = rowOffset + rightStride
        val lId           = leftIds(j)
        val lSize         = leftSizes(j)

        // `k = rightSize`: only left remains.
        lastChoices(rowOffset + rightSize) = ChoiceDropLeft

        k = rightSize - 1
        while k >= 0 do
          val idx        = rowOffset + k
          var bestScore  = currPlane(idx + 1)
          var bestChoice = ChoiceDropRight
          var bestFirst  = currFirst(idx + 1) & 0x0c

          val dropLeftScore = currPlane(nextRowOffset + k)
          val dropLeftFirst = currFirst(nextRowOffset + k) & 0x03
          if dropLeftScore > bestScore || (dropLeftScore == bestScore && {
              val cl = (dropLeftFirst >>> 2) & 3
              val cr = dropLeftFirst & 3
              val bl = (bestFirst >>> 2) & 3
              val br = bestFirst & 3
              if j <= k then if cl != bl then cl > bl else cr > br
              else if cr != br then cr > br
              else cl > bl
              end if
            })
          then
            bestScore = dropLeftScore
            bestChoice = ChoiceDropLeft
            bestFirst = dropLeftFirst
          end if

          if lId == rightIds(k) then
            val matchScore =
              currPlane(nextRowOffset + k + 1) + (lSize max rightSizes(
                k
              )).toLong
            val matchFirst = 0x0a
            if matchScore > bestScore || (matchScore == bestScore && {
                val cl = 2
                val cr = 2
                val bl = (bestFirst >>> 2) & 3
                val br = bestFirst & 3
                if j <= k then if cl != bl then cl > bl else cr > br
                else if cr != br then cr > br
                else cl > bl
                end if
              })
            then
              bestScore = matchScore
              bestChoice = ChoiceLeftAndRight
              bestFirst = matchFirst
            end if
          end if

          currPlane(idx) = bestScore
          currFirst(idx) = bestFirst.toByte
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

        val choicesPlane = new Array[Byte](planeSize)
        choices(i) = choicesPlane

        val bId   = baseIds(i)
        val bSize = baseSizes(i)

        // Row `j = leftSize` (left exhausted: 2-way LCS over `base` and
        // `right`).
        currPlane(lastRowOffset + rightSize) = 0L
        currFirst(lastRowOffset + rightSize) = 0
        choicesPlane(lastRowOffset + rightSize) = ChoiceDropBase

        k = rightSize - 1
        while k >= 0 do
          val idx           = lastRowOffset + k
          var bestScore     = currPlane(idx + 1)
          var bestChoice    = ChoiceDropRight
          var bestFirst     = currFirst(idx + 1) & 0x30
          val dropBaseScore = prevPlane(idx)
          val dropBaseFirst = prevFirst(idx) & 0x03
          if dropBaseScore > bestScore || (dropBaseScore == bestScore && {
              val cb = (dropBaseFirst >>> 4) & 3
              val cr = dropBaseFirst & 3
              val bb = (bestFirst >>> 4) & 3
              val br = bestFirst & 3
              if i <= k then if cb != bb then cb > bb else cr > br
              else if cr != br then cr > br
              else cb > bb
              end if
            })
          then
            bestScore = dropBaseScore
            bestChoice = ChoiceDropBase
            bestFirst = dropBaseFirst
          end if
          if bId == rightIds(k) then
            val matchScore =
              prevPlane(idx + 1) + (bSize max rightSizes(k)).toLong
            val matchFirst = 0x11
            if matchScore > bestScore || (matchScore == bestScore && {
                val cb = 1
                val cr = 1
                val bb = (bestFirst >>> 4) & 3
                val br = bestFirst & 3
                if i <= k then if cb != bb then cb > bb else cr > br
                else if cr != br then cr > br
                else cb > bb
                end if
              })
            then
              bestScore = matchScore
              bestChoice = ChoiceBaseAndRight
              bestFirst = matchFirst
            end if
          end if
          currPlane(idx) = bestScore
          currFirst(idx) = bestFirst.toByte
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
          var edgeChoice    = ChoiceDropLeft
          var edgeBestFirst = currFirst(nextRowOffset + rightSize) & 0x30
          val edgeDropBase  = prevPlane(rightEdgeIdx)
          val edgeDropFirst = prevFirst(rightEdgeIdx) & 0x0c
          if edgeDropBase > edgeBestScore || (edgeDropBase == edgeBestScore && {
              val cb = (edgeDropFirst >>> 4) & 3
              val cl = (edgeDropFirst >>> 2) & 3
              val bb = (edgeBestFirst >>> 4) & 3
              val bl = (edgeBestFirst >>> 2) & 3
              if i <= j then if cb != bb then cb > bb else cl > bl
              else if cl != bl then cl > bl
              else cb > bb
              end if
            })
          then
            edgeBestScore = edgeDropBase
            edgeChoice = ChoiceDropBase
            edgeBestFirst = edgeDropFirst
          end if
          if baseEqualsLeft then
            val matchScore =
              prevPlane(nextRowOffset + rightSize) + (bSize max lSize).toLong
            val matchFirst = 0x14
            if matchScore > edgeBestScore || (matchScore == edgeBestScore && {
                val cb = 1
                val cl = 1
                val bb = (edgeBestFirst >>> 4) & 3
                val bl = (edgeBestFirst >>> 2) & 3
                if i <= j then if cb != bb then cb > bb else cl > bl
                else if cl != bl then cl > bl
                else cb > bb
                end if
              })
            then
              edgeBestScore = matchScore
              edgeChoice = ChoiceBaseAndLeft
              edgeBestFirst = matchFirst
            end if
          end if
          currPlane(rightEdgeIdx) = edgeBestScore
          currFirst(rightEdgeIdx) = edgeBestFirst.toByte
          choicesPlane(rightEdgeIdx) = edgeChoice

          // Interior columns `k = rightSize - 1` down to `0`.
          if baseEqualsLeft then
            val baseLeftMaxSize = bSize max lSize
            k = rightSize - 1
            while k >= 0 do
              val idx        = rowOffset + k
              var bestScore  = currPlane(idx + 1)
              var bestChoice = ChoiceDropRight
              var bestFirst  = currFirst(idx + 1) & 0x3c

              val dropLeftScore = currPlane(nextRowOffset + k)
              if dropLeftScore >= bestScore then
                val dropLeftFirst = currFirst(nextRowOffset + k) & 0x33
                if dropLeftScore > bestScore || isBetterFirstScore(
                    dropLeftFirst,
                    bestFirst,
                    i,
                    j,
                    k
                  )
                then
                  bestScore = dropLeftScore
                  bestChoice = ChoiceDropLeft
                  bestFirst = dropLeftFirst
                end if
              end if

              val dropBaseScore = prevPlane(idx)
              if dropBaseScore >= bestScore then
                val dropBaseFirst = prevFirst(idx) & 0x0f
                if dropBaseScore > bestScore || isBetterFirstScore(
                    dropBaseFirst,
                    bestFirst,
                    i,
                    j,
                    k
                  )
                then
                  bestScore = dropBaseScore
                  bestChoice = ChoiceDropBase
                  bestFirst = dropBaseFirst
                end if
              end if

              val blScore =
                prevPlane(nextRowOffset + k) + baseLeftMaxSize.toLong
              if blScore >= bestScore then
                val blFirst = 0x14 | (prevFirst(nextRowOffset + k) & 0x03)
                if blScore > bestScore || isBetterFirstScore(
                    blFirst,
                    bestFirst,
                    i,
                    j,
                    k
                  )
                then
                  bestScore = blScore
                  bestChoice = ChoiceBaseAndLeft
                  bestFirst = blFirst
                end if
              end if

              if rightIds(k) == bId then
                val rSize   = rightSizes(k)
                val brScore =
                  prevPlane(idx + 1) + (bSize max rSize).toLong
                if brScore >= bestScore then
                  val brFirst = 0x11 | (prevFirst(idx + 1) & 0x0c)
                  if brScore > bestScore || isBetterFirstScore(
                      brFirst,
                      bestFirst,
                      i,
                      j,
                      k
                    )
                  then
                    bestScore = brScore
                    bestChoice = ChoiceBaseAndRight
                    bestFirst = brFirst
                  end if
                end if

                val lrScore =
                  currPlane(nextRowOffset + k + 1) + (lSize max rSize).toLong
                if lrScore >= bestScore then
                  val lrFirst =
                    (currFirst(nextRowOffset + k + 1) & 0x30) | 0x0a
                  if lrScore > bestScore || isBetterFirstScore(
                      lrFirst,
                      bestFirst,
                      i,
                      j,
                      k
                    )
                  then
                    bestScore = lrScore
                    bestChoice = ChoiceLeftAndRight
                    bestFirst = lrFirst
                  end if
                end if

                val allScore =
                  prevPlane(
                    nextRowOffset + k + 1
                  ) + ((baseLeftMaxSize max rSize).toLong << 32)
                if allScore >= bestScore then
                  val allFirst = 0x3f
                  if allScore > bestScore || isBetterFirstScore(
                      allFirst,
                      bestFirst,
                      i,
                      j,
                      k
                    )
                  then
                    bestScore = allScore
                    bestChoice = ChoiceAlignAll
                    bestFirst = allFirst
                  end if
                end if
              end if

              currPlane(idx) = bestScore
              currFirst(idx) = bestFirst.toByte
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
              var bestChoice = ChoiceDropRight
              var bestFirst  = currFirst(idx + 1) & 0x3c

              val dropLeftScore = currPlane(nextRowOffset + k)
              if dropLeftScore >= bestScore then
                val dropLeftFirst = currFirst(nextRowOffset + k) & 0x33
                if dropLeftScore > bestScore || isBetterFirstScore(
                    dropLeftFirst,
                    bestFirst,
                    i,
                    j,
                    k
                  )
                then
                  bestScore = dropLeftScore
                  bestChoice = ChoiceDropLeft
                  bestFirst = dropLeftFirst
                end if
              end if

              val dropBaseScore = prevPlane(idx)
              if dropBaseScore >= bestScore then
                val dropBaseFirst = prevFirst(idx) & 0x0f
                if dropBaseScore > bestScore || isBetterFirstScore(
                    dropBaseFirst,
                    bestFirst,
                    i,
                    j,
                    k
                  )
                then
                  bestScore = dropBaseScore
                  bestChoice = ChoiceDropBase
                  bestFirst = dropBaseFirst
                end if
              end if

              val rId = rightIds(k)
              if rId == bId then
                val brScore =
                  prevPlane(idx + 1) + (bSize max rightSizes(k)).toLong
                if brScore >= bestScore then
                  val brFirst = 0x11 | (prevFirst(idx + 1) & 0x0c)
                  if brScore > bestScore || isBetterFirstScore(
                      brFirst,
                      bestFirst,
                      i,
                      j,
                      k
                    )
                  then
                    bestScore = brScore
                    bestChoice = ChoiceBaseAndRight
                    bestFirst = brFirst
                  end if
                end if
              else if rId == lId then
                val lrScore =
                  currPlane(nextRowOffset + k + 1) + (lSize max rightSizes(
                    k
                  )).toLong
                if lrScore >= bestScore then
                  val lrFirst =
                    (currFirst(nextRowOffset + k + 1) & 0x30) | 0x0a
                  if lrScore > bestScore || isBetterFirstScore(
                      lrFirst,
                      bestFirst,
                      i,
                      j,
                      k
                    )
                  then
                    bestScore = lrScore
                    bestChoice = ChoiceLeftAndRight
                    bestFirst = lrFirst
                  end if
                end if
              end if

              currPlane(idx) = bestScore
              currFirst(idx) = bestFirst.toByte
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
      choices(bi)(li * rightStride + ri) match
        case ChoiceAlignAll =>
          baseBuilder += Contribution.Common(base(bi))
          leftBuilder += Contribution.Common(left(li))
          rightBuilder += Contribution.Common(right(ri))
          commonLen += 1
          commonSum += baseSizes(bi) max leftSizes(li) max rightSizes(ri)
          bi += 1
          li += 1
          ri += 1
        case ChoiceBaseAndLeft =>
          baseBuilder += Contribution.CommonToBaseAndLeftOnly(base(bi))
          leftBuilder += Contribution.CommonToBaseAndLeftOnly(left(li))
          blLen += 1
          blSum += baseSizes(bi) max leftSizes(li)
          bi += 1
          li += 1
        case ChoiceBaseAndRight =>
          baseBuilder += Contribution.CommonToBaseAndRightOnly(base(bi))
          rightBuilder += Contribution.CommonToBaseAndRightOnly(right(ri))
          brLen += 1
          brSum += baseSizes(bi) max rightSizes(ri)
          bi += 1
          ri += 1
        case ChoiceLeftAndRight =>
          leftBuilder += Contribution.CommonToLeftAndRightOnly(left(li))
          rightBuilder += Contribution.CommonToLeftAndRightOnly(right(ri))
          lrLen += 1
          lrSum += leftSizes(li) max rightSizes(ri)
          li += 1
          ri += 1
        case ChoiceDropBase =>
          baseBuilder += Contribution.Difference(base(bi))
          bi += 1
        case ChoiceDropLeft =>
          leftBuilder += Contribution.Difference(left(li))
          li += 1
        case ChoiceDropRight =>
          rightBuilder += Contribution.Difference(right(ri))
          ri += 1
        case unexpected =>
          throw new AssertionError(
            s"Unexpected LCS DP choice code $unexpected at ($bi, $li, $ri)"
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
