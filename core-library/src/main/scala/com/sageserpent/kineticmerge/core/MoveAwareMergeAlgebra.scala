package com.sageserpent.kineticmerge.core

import cats.Order
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult

/** This embellishes [[CoreMergeAlgebra]] to account for code motion and
  * whole-file deletions at move origins, suppressing migrated edits on
  * preservations and conflicts and resolving move-induced deletion-versus-edit
  * conflicts.
  *
  * @param migratedEditSuppressions
  *   Conflicts are vetted against these in case they are just the sites of
  *   edits that need to be migrated.
  * @param suppressedDeletionSources
  *   Base elements whose apparent deletion on one side is accounted for by a
  *   move (a one-sided migrated deletion or a two-sided move away from the
  *   origin) or by a whole-file deletion on that side, allowing a
  *   deletion-versus-edit conflict at the origin to resolve to the surviving
  *   side's edit.
  * @tparam Element
  * @return
  */
class MoveAwareMergeAlgebra[Element: Order](
    migratedEditSuppressions: Set[Element],
    suppressedDeletionSources: Set[Element] = Set.empty[Element]
) extends CoreMergeAlgebra[Element]:
  override def preservation(
      result: MultiSidedMergeResult[Element],
      preservedBaseElement: Element,
      preservedElementOnLeft: Element,
      preservedElementOnRight: Element
  ): MultiSidedMergeResult[Element] =
    if migratedEditSuppressions.contains(preservedElementOnLeft) then
      super.leftDeletion(result, preservedBaseElement, preservedElementOnRight)
    else if migratedEditSuppressions.contains(preservedElementOnRight) then
      super.rightDeletion(result, preservedBaseElement, preservedElementOnLeft)
    else
      super.preservation(
        result,
        preservedBaseElement,
        preservedElementOnLeft,
        preservedElementOnRight
      )

  override def conflict(
      result: MultiSidedMergeResult[Element],
      editedElements: IndexedSeq[Element],
      leftEditElements: IndexedSeq[Element],
      rightEditElements: IndexedSeq[Element]
  ): MultiSidedMergeResult[Element] =
    val vettedLeftElements =
      leftEditElements.filterNot(migratedEditSuppressions.contains)
    val vettedRightElements =
      rightEditElements.filterNot(migratedEditSuppressions.contains)

    def resolveToCoincidentDeletionsWithInsertions(
        survivingLeft: IndexedSeq[Element],
        survivingRight: IndexedSeq[Element]
    ): MultiSidedMergeResult[Element] =
      // NOTE: in what follows, we allow coincident deletions to be followed
      // by one-sided insertions; these would not be permitted by the
      // `merge.of`, but are OK as a post-processing step here.
      val withCoincidentDeletions =
        editedElements.foldLeft(result)((partialResult, editedElement) =>
          super.coincidentDeletion(
            partialResult,
            editedElement
          )
        )

      if survivingLeft.nonEmpty then
        survivingLeft.foldLeft(withCoincidentDeletions)(
          (partialResult, editedElement) =>
            super.leftInsertion(
              partialResult,
              editedElement
            )
        )
      else if survivingRight.nonEmpty then
        survivingRight.foldLeft(withCoincidentDeletions)(
          (partialResult, editedElement) =>
            super.rightInsertion(
              partialResult,
              editedElement
            )
        )
      else withCoincidentDeletions
      end if
    end resolveToCoincidentDeletionsWithInsertions

    if leftEditElements.nonEmpty && rightEditElements.nonEmpty then
      // Both sides edited the base section(s) at the origin.
      if vettedLeftElements.isEmpty || vettedRightElements.isEmpty then
        // One-sided move with a migrated edit on the opposite side and a
        // stationary edit on the move side (or both sides' edits migrated
        // away): suppressing the migrated edit(s) resolves the fake conflict,
        // leaving any stationary edit in place.
        resolveToCoincidentDeletionsWithInsertions(
          vettedLeftElements,
          vettedRightElements
        )
      else
        // Genuine edit-versus-edit conflict (including a two-sided move where
        // both sides wrote differing edits at the vacated origin).
        super.conflict(
          result,
          editedElements,
          vettedLeftElements,
          vettedRightElements
        )
      end if
    else
      // One side deleted `editedElements` while the other edited them at the
      // origin.
      if vettedLeftElements.isEmpty && vettedRightElements.isEmpty then
        // One-sided move (or file rename) with a migrated edit on the opposite
        // side and no stationary edit on the move side: suppressing the
        // migrated edit resolves the origin to empty.
        resolveToCoincidentDeletionsWithInsertions(
          IndexedSeq.empty,
          IndexedSeq.empty
        )
      else
        val remainingEditedElements =
          editedElements.filterNot(suppressedDeletionSources.contains)
        if remainingEditedElements.isEmpty then
          // Every deleted base element is accounted for by either:
          // 1. a one-sided move with a migrated deletion on the opposite side
          //    and a stationary edit on the move side,
          // 2. a two-sided move (coincident or divergent) with a stationary
          //    edit on one side at the vacated origin, or
          // 3. a whole-file deletion on one side against edits on the other.
          // Resolve the fake conflict so the stationary edit stays in place.
          resolveToCoincidentDeletionsWithInsertions(
            vettedLeftElements,
            vettedRightElements
          )
        else
          // Genuine deletion-versus-edit conflict (at least for the
          // unaccounted base elements).
          super.conflict(
            result,
            remainingEditedElements,
            vettedLeftElements,
            vettedRightElements
          )
        end if
      end if
    end if

  end conflict
end MoveAwareMergeAlgebra
