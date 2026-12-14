package com.sageserpent.kineticmerge.core

import cats.Eq
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult

/** This embellishes [[CoreMergeAlgebra]], resolving conflicts that turn out to
  * be where an edit or deletion migration was picked up.
  *
  * @param migratedEditSuppressions
  *   Conflicts are vetted against these in case they are just the sites of
  *   edits that need to be migrated.
  * @param suppressedLeftDeletionSources
  *   Base elements whose apparent deletion on the left is accounted for by a
  *   move (either a one-sided right move to which the left deletion migrated,
  *   or a two-sided move away from the origin), allowing a
  *   left-deletion-versus-right-edit conflict at the origin to resolve to the
  *   right's edit.
  * @param suppressedRightDeletionSources
  *   Base elements whose apparent deletion on the right is accounted for by a
  *   move (either a one-sided left move to which the right deletion migrated,
  *   or a two-sided move away from the origin), allowing a
  *   right-deletion-versus-left-edit conflict at the origin to resolve to the
  *   left's edit.
  * @tparam Element
  * @return
  */
class ConflictResolvingMergeAlgebra[Element: Eq](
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

  override def leftInsertion(
      result: MultiSidedMergeResult[Element],
      insertedElement: Element
  ): MultiSidedMergeResult[Element] =
    if migratedEditSuppressions.contains(insertedElement) then result
    else super.leftInsertion(result, insertedElement)

  override def rightInsertion(
      result: MultiSidedMergeResult[Element],
      insertedElement: Element
  ): MultiSidedMergeResult[Element] =
    if migratedEditSuppressions.contains(insertedElement) then result
    else super.rightInsertion(result, insertedElement)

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
      if vettedLeftElements.isEmpty || vettedRightElements.isEmpty then
        resolveToCoincidentDeletionsWithInsertions(
          vettedLeftElements,
          vettedRightElements
        )
      else
        super.conflict(
          result,
          editedElements,
          vettedLeftElements,
          vettedRightElements
        )
      end if
    else if leftEditElements.isEmpty then
      if vettedRightElements.isEmpty then
        resolveToCoincidentDeletionsWithInsertions(
          IndexedSeq.empty,
          IndexedSeq.empty
        )
      else
        val remainingEditedElements =
          editedElements.filterNot(suppressedLeftDeletionSources.contains)
        if remainingEditedElements.isEmpty then
          resolveToCoincidentDeletionsWithInsertions(
            IndexedSeq.empty,
            vettedRightElements
          )
        else
          super.conflict(
            result,
            remainingEditedElements,
            IndexedSeq.empty,
            vettedRightElements
          )
        end if
      end if
    else if vettedLeftElements.isEmpty then
      resolveToCoincidentDeletionsWithInsertions(
        IndexedSeq.empty,
        IndexedSeq.empty
      )
    else
      val remainingEditedElements =
        editedElements.filterNot(suppressedRightDeletionSources.contains)
      if remainingEditedElements.isEmpty then
        resolveToCoincidentDeletionsWithInsertions(
          vettedLeftElements,
          IndexedSeq.empty
        )
      else
        super.conflict(
          result,
          remainingEditedElements,
          vettedLeftElements,
          IndexedSeq.empty
        )
      end if
    end if

  end conflict
end ConflictResolvingMergeAlgebra
