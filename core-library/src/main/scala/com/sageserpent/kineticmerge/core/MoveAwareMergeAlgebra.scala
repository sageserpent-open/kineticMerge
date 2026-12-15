package com.sageserpent.kineticmerge.core

import cats.Eq
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult

/** This embellishes [[CoreMergeAlgebra]] to account for code motion and
  * whole-file deletions at move origins, suppressing migrated edits on
  * preservations and conflicts and resolving move-induced deletion-versus-edit
  * conflicts.
  *
  * @param migratedEditSuppressions
  *   Conflicts are vetted against these in case they are just the sites of
  *   edits that need to be migrated.
  * @param suppressedLeftDeletionSources
  *   Base elements whose apparent deletion on the left is accounted for by a
  *   move (either a one-sided right move to which the left deletion migrated,
  *   or a two-sided move away from the origin) or by a whole-file deletion on
  *   the left, allowing a left-deletion-versus-right-edit conflict at the
  *   origin to resolve to the right's edit.
  * @param suppressedRightDeletionSources
  *   Base elements whose apparent deletion on the right is accounted for by a
  *   move (either a one-sided left move to which the right deletion migrated,
  *   or a two-sided move away from the origin) or by a whole-file deletion on
  *   the right, allowing a right-deletion-versus-left-edit conflict at the
  *   origin to resolve to the left's edit.
  * @tparam Element
  * @return
  */
class MoveAwareMergeAlgebra[Element: Eq](
    migratedEditSuppressions: Set[Element],
    suppressedLeftDeletionSources: Set[Element] = Set.empty[Element],
    suppressedRightDeletionSources: Set[Element] = Set.empty[Element]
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
    else if leftEditElements.isEmpty then
      // Left deletion versus right edit at the origin.
      if vettedRightElements.isEmpty then
        // One-sided left move (or left file rename) with a migrated right edit
        // and no stationary edit on the left: suppressing the migrated right
        // edit resolves the origin to empty.
        resolveToCoincidentDeletionsWithInsertions(
          IndexedSeq.empty,
          IndexedSeq.empty
        )
      else
        val remainingEditedElements =
          editedElements.filterNot(suppressedLeftDeletionSources.contains)
        if remainingEditedElements.isEmpty then
          // Every deleted base element on the left is accounted for by either:
          // 1. a one-sided right move with a migrated left deletion and a
          //    stationary right edit,
          // 2. a two-sided move (coincident or divergent) with a stationary
          //    right edit at the vacated origin, or
          // 3. a whole-file deletion on the left against edits on the right.
          // Resolve the fake conflict so the stationary right edit stays.
          resolveToCoincidentDeletionsWithInsertions(
            IndexedSeq.empty,
            vettedRightElements
          )
        else
          // Genuine left-deletion-versus-right-edit conflict (at least for the
          // unaccounted base elements).
          super.conflict(
            result,
            remainingEditedElements,
            IndexedSeq.empty,
            vettedRightElements
          )
        end if
      end if
    else
      // Right deletion versus left edit at the origin (`rightEditElements` is
      // empty; mirror of the `leftEditElements.isEmpty` branch above).
      if vettedLeftElements.isEmpty then
        // One-sided right move (or right file rename) with a migrated left edit
        // and no stationary edit on the right: suppressing the migrated left
        // edit resolves the origin to empty.
        resolveToCoincidentDeletionsWithInsertions(
          IndexedSeq.empty,
          IndexedSeq.empty
        )
      else
        val remainingEditedElements =
          editedElements.filterNot(suppressedRightDeletionSources.contains)
        if remainingEditedElements.isEmpty then
          // Every deleted base element on the right is accounted for by either:
          // 1. a one-sided left move with a migrated right deletion and a
          //    stationary left edit,
          // 2. a two-sided move (coincident or divergent) with a stationary
          //    left edit at the vacated origin, or
          // 3. a whole-file deletion on the right against edits on the left.
          // Resolve the fake conflict so the stationary left edit stays.
          resolveToCoincidentDeletionsWithInsertions(
            vettedLeftElements,
            IndexedSeq.empty
          )
        else
          // Genuine right-deletion-versus-left-edit conflict (at least for the
          // unaccounted base elements).
          super.conflict(
            result,
            remainingEditedElements,
            vettedLeftElements,
            IndexedSeq.empty
          )
        end if
      end if
    end if

  end conflict
end MoveAwareMergeAlgebra
