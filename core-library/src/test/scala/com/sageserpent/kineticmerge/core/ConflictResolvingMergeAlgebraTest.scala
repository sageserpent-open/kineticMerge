package com.sageserpent.kineticmerge.core

import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import org.junit.jupiter.api.Test

class ConflictResolvingMergeAlgebraTest:
  private def unique(value: String): MultiSided[String] =
    MultiSided.Unique(value)

  @Test
  def genuineLeftDeletionVersusRightEditRemainsAConflict(): Unit =
    val algebra = new ConflictResolvingMergeAlgebra[String](
      migratedEditSuppressions = Set.empty
    )

    val result = algebra.conflict(
      result = algebra.empty,
      editedElements = IndexedSeq("baseOnly"),
      leftEditElements = IndexedSeq.empty,
      rightEditElements = IndexedSeq("rightReplacement")
    )

    assert(result.isConflicted)
    assert(
      result == MergeResult.fromConflict(
        base = MergeResult.of(unique("baseOnly")),
        left = MergeResult.empty[MultiSided[String]],
        right = MergeResult.of(unique("rightReplacement"))
      )
    )
  end genuineLeftDeletionVersusRightEditRemainsAConflict

  @Test
  def genuineRightDeletionVersusLeftEditRemainsAConflict(): Unit =
    val algebra = new ConflictResolvingMergeAlgebra[String](
      migratedEditSuppressions = Set.empty
    )

    val result = algebra.conflict(
      result = algebra.empty,
      editedElements = IndexedSeq("baseOnly"),
      leftEditElements = IndexedSeq("leftReplacement"),
      rightEditElements = IndexedSeq.empty
    )

    assert(result.isConflicted)
    assert(
      result == MergeResult.fromConflict(
        base = MergeResult.of(unique("baseOnly")),
        left = MergeResult.of(unique("leftReplacement")),
        right = MergeResult.empty[MultiSided[String]]
      )
    )
  end genuineRightDeletionVersusLeftEditRemainsAConflict

  @Test
  def suppressedLeftDeletionResolvesToRightEdit(): Unit =
    val algebra = new ConflictResolvingMergeAlgebra[String](
      migratedEditSuppressions = Set.empty,
      suppressedLeftDeletionSources = Set("movedBase")
    )

    val result = algebra.conflict(
      result = algebra.empty,
      editedElements = IndexedSeq("movedBase"),
      leftEditElements = IndexedSeq.empty,
      rightEditElements = IndexedSeq("rightReplacement")
    )

    assert(!result.isConflicted)
    assert(result == MergeResult.of(unique("rightReplacement")))
  end suppressedLeftDeletionResolvesToRightEdit

  @Test
  def suppressedRightDeletionResolvesToLeftEdit(): Unit =
    val algebra = new ConflictResolvingMergeAlgebra[String](
      migratedEditSuppressions = Set.empty,
      suppressedRightDeletionSources = Set("movedBase")
    )

    val result = algebra.conflict(
      result = algebra.empty,
      editedElements = IndexedSeq("movedBase"),
      leftEditElements = IndexedSeq("leftReplacement"),
      rightEditElements = IndexedSeq.empty
    )

    assert(!result.isConflicted)
    assert(result == MergeResult.of(unique("leftReplacement")))
  end suppressedRightDeletionResolvesToLeftEdit

  @Test
  def partialDeletionSuppressionPreservesResidualConflict(): Unit =
    val algebra = new ConflictResolvingMergeAlgebra[String](
      migratedEditSuppressions = Set.empty,
      suppressedLeftDeletionSources = Set("movedBase")
    )

    val result = algebra.conflict(
      result = algebra.empty,
      editedElements = IndexedSeq("movedBase", "unmovedBase"),
      leftEditElements = IndexedSeq.empty,
      rightEditElements = IndexedSeq("rightReplacement")
    )

    assert(result.isConflicted)
    assert(
      result == MergeResult.fromConflict(
        base = MergeResult.of(unique("unmovedBase")),
        left = MergeResult.empty[MultiSided[String]],
        right = MergeResult.of(unique("rightReplacement"))
      )
    )
  end partialDeletionSuppressionPreservesResidualConflict

  @Test
  def wrongSideDeletionSuppressionDoesNotResolveConflict(): Unit =
    val algebra = new ConflictResolvingMergeAlgebra[String](
      migratedEditSuppressions = Set.empty,
      suppressedRightDeletionSources = Set("movedBase")
    )

    val result = algebra.conflict(
      result = algebra.empty,
      editedElements = IndexedSeq("movedBase"),
      leftEditElements = IndexedSeq.empty,
      rightEditElements = IndexedSeq("rightReplacement")
    )

    assert(result.isConflicted)
  end wrongSideDeletionSuppressionDoesNotResolveConflict

  @Test
  def migratedEditSuppressionOnSurvivingSideResolvesDeleteVersusEditToEmpty()
      : Unit =
    val algebra = new ConflictResolvingMergeAlgebra[String](
      migratedEditSuppressions = Set("migratedRightEdit")
    )

    val result = algebra.conflict(
      result = algebra.empty,
      editedElements = IndexedSeq("movedBase"),
      leftEditElements = IndexedSeq.empty,
      rightEditElements = IndexedSeq("migratedRightEdit")
    )

    assert(!result.isConflicted)
    assert(result == MergeResult.empty[MultiSided[String]])
  end migratedEditSuppressionOnSurvivingSideResolvesDeleteVersusEditToEmpty

  @Test
  def insertionsRespectMigratedEditSuppressions(): Unit =
    val algebra = new ConflictResolvingMergeAlgebra[String](
      migratedEditSuppressions = Set("suppressedLeft", "suppressedRight")
    )

    val s1 = algebra.leftInsertion(algebra.empty, "suppressedLeft")
    val s2 = algebra.leftInsertion(s1, "keptLeft")
    val s3 = algebra.rightInsertion(s2, "suppressedRight")
    val s4 = algebra.rightInsertion(s3, "keptRight")

    assert(
      s4 == MergeResult.of(
        unique("keptLeft"),
        unique("keptRight")
      )
    )
  end insertionsRespectMigratedEditSuppressions
end ConflictResolvingMergeAlgebraTest
