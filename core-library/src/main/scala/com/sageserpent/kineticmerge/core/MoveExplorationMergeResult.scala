package com.sageserpent.kineticmerge.core

import com.sageserpent.kineticmerge.core.MoveExplorationMergeResult.Recording
import com.sageserpent.kineticmerge.core.merge.MergeAlgebra
import monocle.syntax.all.*

/** @param recording
  *   The sequence of operations originally applied to the merge algebra from
  *   [[MoveExplorationMergeResult.mergeAlgebra]] used to create the merge
  *   result. Used to play back the same operations in the final merge pass.
  * @param speculativeMigrationsBySource
  *   Migrations keyed by source element - the source element is taken from the
  *   <b>base</b> side.
  * @param speculativeMoveDestinations
  * @param insertions
  *   Insertions that may need to be migrated, these have to be collected
  *   speculatively upfront and then associated with anchors once the global
  *   picture of code motion is available.
  * @param oneSidedDeletionsFromBase
  *   Deleted elements from the base, where the deletion is on just one of the
  *   left or right side.
  * @param oneSidedDeletionsFromOppositeSide
  *   Deleted elements from the side opposite to the deletion.
  * @tparam CoreResult
  * @tparam Element
  * @note
  *   A move source refers to only one migration, although it is quite possible
  *   for a single source to be part of multiple movements on either or both the
  *   left and right side. It is also possible for multiple move sources (and
  *   thus migrations) to converge on the same move destination.
  */
case class MoveExplorationMergeResult[Element](
    recording: Recording[Element],
    speculativeMigrationsBySource: Map[Element, SpeculativeContentMigration[
      Element
    ]],
    speculativeMoveDestinations: Set[SpeculativeMoveDestination[Element]],
    basePreservations: Set[Element],
    leftPreservations: Set[Element],
    rightPreservations: Set[Element]
)

enum MoveDestinationSide:
  case Left
  case Right
end MoveDestinationSide

object MoveExplorationMergeResult:
  opaque type Recording[Element] =
    Vector[[Result[_]] => MergeAlgebra[Result, Element] => Result[
      Element
    ] => Result[Element]]

  def mergeAlgebra[Element](
      fileDeletionContext: FileDeletionContext
  ): MergeAlgebra[MoveExplorationMergeResult, Element] =
    new MergeAlgebra[MoveExplorationMergeResult, Element]:
      override def empty: MoveExplorationMergeResult[Element] =
        MoveExplorationMergeResult(
          recording = Vector.empty,
          speculativeMigrationsBySource = Map.empty,
          speculativeMoveDestinations = Set.empty,
          basePreservations = Set.empty,
          rightPreservations = Set.empty,
          leftPreservations = Set.empty
        )

      override def preservation(
          result: MoveExplorationMergeResult[Element],
          preservedBaseElement: Element,
          preservedElementOnLeft: Element,
          preservedElementOnRight: Element
      ): MoveExplorationMergeResult[Element] = result
        .focus(_.recording)
        .modify(
          _.record([Result[_]] =>
            (mergeAlgebra: MergeAlgebra[Result, Element]) =>
              mergeAlgebra.preservation(
                _,
                preservedBaseElement,
                preservedElementOnLeft,
                preservedElementOnRight
              )
          )
        )
        .focus(_.basePreservations)
        .modify(_ + preservedBaseElement)
        .focus(_.leftPreservations)
        .modify(_ + preservedElementOnLeft)
        .focus(_.rightPreservations)
        .modify(_ + preservedElementOnRight)
      end preservation

      override def leftInsertion(
          result: MoveExplorationMergeResult[Element],
          insertedElement: Element
      ): MoveExplorationMergeResult[Element] =
        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                mergeAlgebra.leftInsertion(
                  _,
                  insertedElement
                )
            )
          )
          .focus(_.speculativeMoveDestinations)
          .modify(_ + SpeculativeMoveDestination.Left(insertedElement))
      end leftInsertion

      override def rightInsertion(
          result: MoveExplorationMergeResult[Element],
          insertedElement: Element
      ): MoveExplorationMergeResult[Element] =
        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                mergeAlgebra.rightInsertion(
                  _,
                  insertedElement
                )
            )
          )
          .focus(_.speculativeMoveDestinations)
          .modify(_ + SpeculativeMoveDestination.Right(insertedElement))
      end rightInsertion

      override def coincidentInsertion(
          result: MoveExplorationMergeResult[Element],
          insertedElementOnLeft: Element,
          insertedElementOnRight: Element
      ): MoveExplorationMergeResult[Element] = result
        .focus(_.recording)
        .modify(
          _.record([Result[_]] =>
            (mergeAlgebra: MergeAlgebra[Result, Element]) =>
              mergeAlgebra.coincidentInsertion(
                _,
                insertedElementOnLeft,
                insertedElementOnRight
              )
          )
        )
        .focus(_.speculativeMoveDestinations)
        .modify(
          _ + SpeculativeMoveDestination.Coincident(
            insertedElementOnLeft -> insertedElementOnRight
          )
        )
      end coincidentInsertion

      override def leftDeletion(
          result: MoveExplorationMergeResult[Element],
          deletedBaseElement: Element,
          deletedRightElement: Element
      ): MoveExplorationMergeResult[Element] =
        val inContextOfFileDeletion =
          fileDeletionContext == FileDeletionContext.Left

        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                if inContextOfFileDeletion then
                  // NOTE: in order to support compatibility with core Git
                  // merge, when a file is deleted on just one side, we
                  // pretend that all of its content is left untouched; this
                  // means that the merge won't treat the deletion of the file
                  // as being deletion of the content. If the content has
                  // moved out to other files though, then the suppression
                  // mechanism in `CodeMotionAnalysis.merge` will remove it
                  // later on from the final merge result.
                  mergeAlgebra.preservation(
                    _,
                    deletedBaseElement,
                    deletedBaseElement,
                    deletedRightElement
                  )
                else
                  mergeAlgebra.leftDeletion(
                    _,
                    deletedBaseElement,
                    deletedRightElement
                  )
            )
          )
          .focus(_.speculativeMigrationsBySource)
          .modify(
            _ + (deletedBaseElement -> SpeculativeContentMigration
              .LeftEditOrDeletion(
                opposingRightElement = deletedRightElement,
                inContextOfFileDeletion
              ))
          )
      end leftDeletion

      override def rightDeletion(
          result: MoveExplorationMergeResult[Element],
          deletedBaseElement: Element,
          deletedLeftElement: Element
      ): MoveExplorationMergeResult[Element] =
        val inContextOfFileDeletion =
          fileDeletionContext == FileDeletionContext.Right

        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                if inContextOfFileDeletion then
                  // NOTE: in order to support compatibility with core Git
                  // merge, when a file is deleted on just one side, we
                  // pretend that all of its content is left untouched; this
                  // means that the merge won't treat the deletion of the file
                  // as being deletion of the content. If the content has
                  // moved out to other files though, then the suppression
                  // mechanism in `CodeMotionAnalysis.merge` will remove it
                  // later on from the final merge result.
                  mergeAlgebra.preservation(
                    _,
                    deletedBaseElement,
                    deletedLeftElement,
                    deletedBaseElement
                  )
                else
                  mergeAlgebra.rightDeletion(
                    _,
                    deletedBaseElement,
                    deletedLeftElement
                  )
            )
          )
          .focus(_.speculativeMigrationsBySource)
          .modify(
            _ + (deletedBaseElement -> SpeculativeContentMigration
              .RightEditOrDeletion(
                opposingLeftElement = deletedLeftElement,
                inContextOfFileDeletion
              ))
          )
      end rightDeletion

      override def coincidentDeletion(
          result: MoveExplorationMergeResult[Element],
          deletedElement: Element
      ): MoveExplorationMergeResult[Element] =
        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                mergeAlgebra.coincidentDeletion(
                  _,
                  deletedElement
                )
            )
          )
          .focus(_.speculativeMigrationsBySource)
          .modify(
            _ + (deletedElement -> SpeculativeContentMigration
              .CoincidentEditOrDeletion(fileDeletionContext))
          )
      end coincidentDeletion

      override def leftEdit(
          result: MoveExplorationMergeResult[Element],
          editedBaseElement: Element,
          editedRightElement: Element,
          editElements: IndexedSeq[Element]
      ): MoveExplorationMergeResult[Element] =
        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                mergeAlgebra.leftEdit(
                  _,
                  editedBaseElement,
                  editedRightElement,
                  editElements
                )
            )
          )
          .focus(_.speculativeMigrationsBySource)
          .modify(
            _ + (editedBaseElement -> SpeculativeContentMigration
              .LeftEditOrDeletion(
                opposingRightElement = editedRightElement,
                inContextOfFileDeletion = false
              ))
          )
          .focus(_.speculativeMoveDestinations)
          .modify(
            editElements.foldLeft(_)(_ + SpeculativeMoveDestination.Left(_))
          )
      end leftEdit

      override def rightEdit(
          result: MoveExplorationMergeResult[Element],
          editedBaseElement: Element,
          editedLeftElement: Element,
          editElements: IndexedSeq[Element]
      ): MoveExplorationMergeResult[Element] =
        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                mergeAlgebra.rightEdit(
                  _,
                  editedBaseElement,
                  editedLeftElement,
                  editElements
                )
            )
          )
          .focus(_.speculativeMigrationsBySource)
          .modify(
            _ + (editedBaseElement -> SpeculativeContentMigration
              .RightEditOrDeletion(
                opposingLeftElement = editedLeftElement,
                inContextOfFileDeletion = false
              ))
          )
          .focus(_.speculativeMoveDestinations)
          .modify(
            editElements.foldLeft(_)(_ + SpeculativeMoveDestination.Right(_))
          )
      end rightEdit

      override def coincidentEdit(
          result: MoveExplorationMergeResult[Element],
          editedElement: Element,
          editElements: IndexedSeq[(Element, Element)]
      ): MoveExplorationMergeResult[Element] =
        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                mergeAlgebra.coincidentEdit(
                  _,
                  editedElement,
                  editElements
                )
            )
          )
          .focus(_.speculativeMigrationsBySource)
          // NOTE: the edit elements are *never* taken as content to be
          // migrated, because they have arrived at the same place on both
          // sides; we don't break up the paired content (and indeed regard it
          // as a potential coincident move destination).
          .modify(
            _ + (editedElement -> SpeculativeContentMigration
              .CoincidentEditOrDeletion(fileDeletionContext))
          )
          .focus(_.speculativeMoveDestinations)
          .modify(
            editElements.foldLeft(_)(
              _ + SpeculativeMoveDestination.Coincident(_)
            )
          )
      end coincidentEdit

      override def conflict(
          result: MoveExplorationMergeResult[Element],
          editedElements: IndexedSeq[Element],
          leftEditElements: IndexedSeq[Element],
          rightEditElements: IndexedSeq[Element]
      ): MoveExplorationMergeResult[Element] =
        result
          .focus(_.recording)
          .modify(
            _.record([Result[_]] =>
              (mergeAlgebra: MergeAlgebra[Result, Element]) =>
                (partialResult: Result[Element]) =>
                  fileDeletionContext match
                    case FileDeletionContext.None =>
                      mergeAlgebra.conflict(
                        partialResult,
                        editedElements,
                        leftEditElements,
                        rightEditElements
                      )
                    case FileDeletionContext.Left =>
                      // NOTE: in order to support compatibility with core Git
                      // merge, when a file is deleted on just one side, we
                      // pretend that all of its content is left untouched;
                      // edits on the surviving side therefore play back
                      // cleanly rather than as intra-file conflicts (while
                      // still being subject to `migratedEditSuppressions` if
                      // the deleted file was actually renamed).
                      val withCoincidentDeletions =
                        editedElements.foldLeft(partialResult)(
                          mergeAlgebra.coincidentDeletion
                        )
                      rightEditElements.foldLeft(withCoincidentDeletions)(
                        mergeAlgebra.rightInsertion
                      )
                    case FileDeletionContext.Right =>
                      val withCoincidentDeletions =
                        editedElements.foldLeft(partialResult)(
                          mergeAlgebra.coincidentDeletion
                        )
                      leftEditElements.foldLeft(withCoincidentDeletions)(
                        mergeAlgebra.leftInsertion
                      )
            )
          )
          .focus(_.speculativeMigrationsBySource)
          .modify(
            editedElements.foldLeft(_)((partialResult, editedElement) =>
              partialResult + (editedElement -> SpeculativeContentMigration
                .Conflict(
                  leftEditElements,
                  rightEditElements,
                  fileDeletionContext
                ))
            )
          )
          .focus(_.speculativeMoveDestinations)
          .modify(
            leftEditElements.foldLeft(_)(
              _ + SpeculativeMoveDestination.Left(_)
            )
          )
          .focus(_.speculativeMoveDestinations)
          .modify(
            rightEditElements.foldLeft(_)(
              _ + SpeculativeMoveDestination.Right(_)
            )
          )
      end conflict
    end new
  end mergeAlgebra

  extension [Element](recording: Recording[Element])
    def record(
        step: [Result[_]] => MergeAlgebra[Result, Element] => Result[
          Element
        ] => Result[Element]
    ): Recording[Element] = recording.appended(step)

    def playback[Result[_]](
        mergeAlgebra: MergeAlgebra[Result, Element]
    ): Result[Element] =
      recording.foldLeft(mergeAlgebra.empty)((partialResult, step) =>
        step(mergeAlgebra)(partialResult)
      )
    end playback
  end extension

  enum FileDeletionContext:
    case None
    case Left
    case Right
  end FileDeletionContext
end MoveExplorationMergeResult
