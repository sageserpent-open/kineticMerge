package com.sageserpent.kineticmerge.core

import cats.Eq
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult

/** Resolves [[MultiSided]] elements produced by the merge pipeline into
  * concrete [[Element]] values and [[MergeResult]]s.
  *
  * Implementations control how exact (non-`Eq`) differences between matched
  * sides are reconciled—both across resolved runs and across conflict
  * boundaries—without constraining the core merge pipeline to a specific
  * `Element` type.
  */
trait Resolution[Element]:
  /** Resolves a single [[MultiSided]] element into a concrete element. */
  def resolveElement(multiSided: MultiSided[Element]): Element

  /** Resolves a full [[MultiSidedMergeResult]] of elements into a
    * [[MergeResult]] of elements.
    */
  def resolve(
      mergeResult: MultiSidedMergeResult[Element]
  )(using Eq[Element]): MergeResult[Element]
end Resolution

sealed trait LowPriorityResolution:
  protected[core] def defaultResolveElement[Element](
      multiSided: MultiSided[Element]
  ): Element =
    multiSided match
      case MultiSided.Unique(element)            => element
      case MultiSided.Coincident(leftElement, _) =>
        // Break the symmetry - choose the left.
        leftElement
      case MultiSided.Preserved(
            baseElement,
            leftElement,
            rightElement
          ) =>
        // Look at the element and use *exact* comparison.
        val lhsIsCompletelyUnchanged = baseElement == leftElement
        val rhsIsCompletelyUnchanged = baseElement == rightElement

        (lhsIsCompletelyUnchanged, rhsIsCompletelyUnchanged) match
          case (false, true) => leftElement
          case (true, false) => rightElement
          case _             =>
            // Break the symmetry - choose the left.
            leftElement
        end match
  end defaultResolveElement

  given defaultResolution[Element]: Resolution[Element] with
    override def resolveElement(multiSided: MultiSided[Element]): Element =
      defaultResolveElement(multiSided)

    override def resolve(
        mergeResult: MultiSidedMergeResult[Element]
    )(using Eq[Element]): MergeResult[Element] =
      mergeResult.map(resolveElement)
  end defaultResolution
end LowPriorityResolution

object Resolution extends LowPriorityResolution:
  /** Expands a [[MultiSided]] of [[Section]]s into a flat sequence of
    * element-level [[MultiSided]]s, stripping section boundaries while
    * preserving per-side provenance.
    */
  def expandSection[Element: Eq](
      multiSided: MultiSided[Section[Element]]
  ): IndexedSeq[MultiSided[Element]] =
    multiSided match
      case MultiSided.Unique(section) =>
        section.content.map(MultiSided.Unique.apply)
      case MultiSided.Coincident(leftSection, rightSection) =>
        require(leftSection.size == rightSection.size)
        val leftContent  = leftSection.content
        val rightContent = rightSection.content
        IndexedSeq.tabulate(leftSection.size)(index =>
          MultiSided.Coincident(leftContent(index), rightContent(index))
        )
      case MultiSided.Preserved(baseSection, leftSection, rightSection) =>
        require(
          baseSection.size == leftSection.size &&
            baseSection.size == rightSection.size
        )
        val baseContent  = baseSection.content
        val leftContent  = leftSection.content
        val rightContent = rightSection.content
        IndexedSeq.tabulate(baseSection.size)(index =>
          MultiSided.Preserved(
            baseContent(index),
            leftContent(index),
            rightContent(index)
          )
        )
  end expandSection
end Resolution
