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

trait LowPriorityResolution:
  given defaultResolution[Element]: Resolution[Element] =
    Resolution.fromBoundarySupport(
      new Resolution.BoundarySupport[Element]:
        override def trailingBoundaryFor(
            element: MultiSided[Element]
        ): Option[Resolution.BoundaryTriple[Element]] =
          element match
            case MultiSided.Unique(_)               => None
            case MultiSided.Coincident(left, right) =>
              Option.when(left != right)((Seq(left), Seq(left), Seq(right)))
            case MultiSided.Preserved(base, left, right) =>
              Option.when(base != left || base != right)(
                (Seq(base), Seq(left), Seq(right))
              )

        override def leadingBoundaryFor(
            element: MultiSided[Element]
        ): Option[Resolution.BoundaryTriple[Element]] = None

        override def bothBoundariesFor(
            element: MultiSided[Element]
        ): Resolution.BoundaryTriple[Element] =
          element match
            case MultiSided.Unique(unique) =>
              (Seq(unique), Seq(unique), Seq(unique))
            case MultiSided.Coincident(left, right) =>
              (Seq(left), Seq(left), Seq(right))
            case MultiSided.Preserved(base, left, right) =>
              (Seq(base), Seq(left), Seq(right))
    )
end LowPriorityResolution

object Resolution extends LowPriorityResolution:
  private[core] type BoundaryTriple[Element] =
    (Seq[Element], Seq[Element], Seq[Element])

  private[core] trait BoundarySupport[Element]:
    /** Returns per-side `(base, left, right)` boundary elements if `element`
      * has a trailing (right-facing) discrepancy across its sides that should
      * be absorbed into an immediately following conflict; `None` otherwise.
      */
    def trailingBoundaryFor(
        element: MultiSided[Element]
    ): Option[BoundaryTriple[Element]]

    /** Returns per-side `(base, left, right)` boundary elements if `element`
      * has a leading (left-facing) discrepancy across its sides that should be
      * absorbed into an immediately preceding conflict; `None` otherwise.
      */
    def leadingBoundaryFor(
        element: MultiSided[Element]
    ): Option[BoundaryTriple[Element]]

    /** Returns per-side `(base, left, right)` boundary elements when a single
      * element sits between two conflicts and triggered both leading and
      * trailing boundary absorption.
      */
    def bothBoundariesFor(
        element: MultiSided[Element]
    ): BoundaryTriple[Element]
  end BoundarySupport

  private def sectionSize[Element](
      multiSided: MultiSided[Section[Element]]
  ): Int =
    multiSided match
      case MultiSided.Unique(unique)        => unique.size
      case MultiSided.Coincident(left, _)   => left.size
      case MultiSided.Preserved(base, _, _) => base.size
  end sectionSize

  private def defaultResolveSection[Element](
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

  private def defaultResolveSlice[Element](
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

  private[core] def fromBoundarySupport[Element](
      boundarySupport: BoundarySupport[Element]
  ): Resolution[Element] =
    new Resolution[Element]:
      override def resolveSection(
          multiSided: MultiSided[Section[Element]]
      ): IndexedSeq[Element] = defaultResolveSection(multiSided)

      override def resolve(
          mergeResult: MultiSidedMergeResult[Section[Element]]
      )(using Eq[Element]): MergeResult[Element] =
        case class SplitResolved(
            toPrecedingConflict: Option[BoundaryTriple[Element]],
            middleResolved: IndexedSeq[Element],
            toFollowingConflict: Option[BoundaryTriple[Element]]
        )

        def splitResolvedSegment(
            sections: Seq[MultiSided[Section[Element]]],
            precededByConflict: Boolean,
            followedByConflict: Boolean
        ): SplitResolved =
          val nonEmptySections =
            sections.filter(sectionSize(_) > 0).toIndexedSeq
          if nonEmptySections.isEmpty then
            SplitResolved(None, IndexedSeq.empty, None)
          else
            val isSingleElement =
              nonEmptySections.size == 1 && sectionSize(
                nonEmptySections.head
              ) == 1

            if isSingleElement then
              val singleElement = nonEmptySections.head.map(_.content(0))
              val leadingPush   =
                if precededByConflict then
                  boundarySupport.leadingBoundaryFor(singleElement)
                else None
              val trailingPush =
                if followedByConflict then
                  boundarySupport.trailingBoundaryFor(singleElement)
                else None

              (leadingPush, trailingPush) match
                case (Some(_), Some(_)) =>
                  SplitResolved(
                    toPrecedingConflict =
                      Some(boundarySupport.bothBoundariesFor(singleElement)),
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
                    middleResolved = resolveSection(nonEmptySections.head),
                    toFollowingConflict = None
                  )
              end match
            else
              val leadingPush =
                if precededByConflict then
                  boundarySupport.leadingBoundaryFor(
                    nonEmptySections.head.map(_.content(0))
                  )
                else None
              val trailingPush =
                if followedByConflict then
                  val lastSection = nonEmptySections.last
                  boundarySupport.trailingBoundaryFor(
                    lastSection.map(_.content(sectionSize(lastSection) - 1))
                  )
                else None

              val builder = IndexedSeq.newBuilder[Element]
              val lastIdx = nonEmptySections.size - 1
              var idx     = 0
              while idx <= lastIdx do
                val section = nonEmptySections(idx)
                val size    = sectionSize(section)
                val start   =
                  if idx == 0 && leadingPush.isDefined then 1 else 0
                val end =
                  if idx == lastIdx && trailingPush.isDefined then size - 1
                  else size
                builder ++= defaultResolveSlice(section, start, end)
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
          if !current.isConflicted then current.innerFlatMap(resolveSection)
          else
            val segments = current.segments.toIndexedSeq
            val splitByIndex: IndexedSeq[Either[
              SplitResolved,
              (MergeResult[Element], MergeResult[Element], MergeResult[Element])
            ]] = segments.zipWithIndex.map {
              case (MergeResult.Segment.Resolved(sections), idx) =>
                Left(
                  splitResolvedSegment(
                    sections,
                    // `MergeResult` enforces strict alternation between
                    // `Resolved` and `Conflicted` segments, so any `Resolved`
                    // segment not at the start/end is immediately adjacent to a
                    // `Conflicted` segment on that side.
                    precededByConflict = idx > 0,
                    followedByConflict = idx + 1 < segments.size
                  )
                )
              case (MergeResult.Segment.Conflicted(base, left, right), _) =>
                Right(
                  (
                    resolveMergeResult(base),
                    resolveMergeResult(left),
                    resolveMergeResult(right)
                  )
                )
            }

            splitByIndex.zipWithIndex.foldLeft(MergeResult.empty[Element]) {
              case (acc, (Left(split), _)) =>
                acc.addResolved(split.middleResolved)
              case (
                    acc,
                    (Right((resolvedBase, resolvedLeft, resolvedRight)), idx)
                  ) =>
                val prefixOpt =
                  if idx > 0 then
                    splitByIndex(idx - 1).left.toOption
                      .flatMap(_.toFollowingConflict)
                  else None
                val suffixOpt =
                  if idx + 1 < splitByIndex.size then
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

        resolveMergeResult(mergeResult)
      end resolve
  end fromBoundarySupport
end Resolution
