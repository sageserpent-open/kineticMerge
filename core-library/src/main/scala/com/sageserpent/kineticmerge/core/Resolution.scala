package com.sageserpent.kineticmerge.core

import cats.Eq
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult

/** Resolves [[MultiSided]] sections produced by the merge pipeline into
  * concrete [[Element]] sequences.
  *
  * Implementations control how exact (non-`Eq`) differences between matched
  * sides are reconciled—both across resolved runs and across conflict
  * boundaries—without constraining the core merge pipeline to a specific
  * `Element` type.
  */
trait Resolution[Element]:
  /** Resolves a single [[MultiSided]] section into a concrete sequence of
    * elements.
    */
  def resolveSection(
      multiSided: MultiSided[Section[Element]]
  ): IndexedSeq[Element]

  /** Resolves a full [[MultiSidedMergeResult]] of sections into a
    * [[MergeResult]] of elements.
    */
  def resolve(
      mergeResult: MultiSidedMergeResult[Section[Element]]
  )(using Eq[Element]): MergeResult[Element]
end Resolution

sealed trait LowPriorityResolution:
  protected[core] def defaultResolveSection[Element](
      multiSided: MultiSided[Section[Element]]
  ): IndexedSeq[Element] =
    multiSided match
      case MultiSided.Unique(element)            => element.content
      case MultiSided.Coincident(leftElement, _) =>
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
  end defaultResolveSection

  given defaultResolution[Element]: Resolution[Element] with
    override def resolveSection(
        multiSided: MultiSided[Section[Element]]
    ): IndexedSeq[Element] = defaultResolveSection(multiSided)

    override def resolve(
        mergeResult: MultiSidedMergeResult[Section[Element]]
    )(using Eq[Element]): MergeResult[Element] =
      mergeResult.innerFlatMap(resolveSection)
  end defaultResolution
end LowPriorityResolution

object Resolution extends LowPriorityResolution:
  private[core] def sectionSize[Element](
      multiSided: MultiSided[Section[Element]]
  ): Int =
    multiSided match
      case MultiSided.Unique(unique)        => unique.size
      case MultiSided.Coincident(left, _)   => left.size
      case MultiSided.Preserved(base, _, _) => base.size
  end sectionSize

  private[core] def defaultResolveSlice[Element](
      multiSided: MultiSided[Section[Element]],
      startIndex: Int,
      endIndex: Int
  ): IndexedSeq[Element] =
    if startIndex >= endIndex then IndexedSeq.empty
    else if startIndex == 0 && endIndex == sectionSize(multiSided) then
      defaultResolveSection(multiSided)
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
          val rightSlice = rightElement.content.slice(startIndex, endIndex)
          val lhsIsCompletelyUnchanged = baseSlice == leftSlice
          val rhsIsCompletelyUnchanged = baseSlice == rightSlice

          (lhsIsCompletelyUnchanged, rhsIsCompletelyUnchanged) match
            case (false, true) => leftSlice
            case (true, false) => rightSlice
            case _             => leftSlice
          end match
    end if
  end defaultResolveSlice
end Resolution
