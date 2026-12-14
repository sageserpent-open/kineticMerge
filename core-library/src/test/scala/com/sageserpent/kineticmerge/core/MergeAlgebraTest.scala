package com.sageserpent.kineticmerge.core

import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.LongestCommonSubsequence.{
  Sized,
  defaultElementSize
}
import com.sageserpent.kineticmerge.core.merge.MergeAlgebra
import com.sageserpent.kineticmerge.core.merge.of as mergeOf
import org.junit.jupiter.api.Test

class MergeAlgebraTest:
  private type LogResult[_] = Vector[String]

  private def loggingAlgebra(tag: String): MergeAlgebra[LogResult, String] =
    new MergeAlgebra[LogResult, String]:
      override def empty: Vector[String] = Vector(s"$tag:empty")

      override def preservation(
          result: Vector[String],
          preservedBaseElement: String,
          preservedElementOnLeft: String,
          preservedElementOnRight: String
      ): Vector[String] =
        result :+ s"$tag:preservation($preservedBaseElement,$preservedElementOnLeft,$preservedElementOnRight)"

      override def leftInsertion(
          result: Vector[String],
          insertedElement: String
      ): Vector[String] =
        result :+ s"$tag:leftInsertion($insertedElement)"

      override def rightInsertion(
          result: Vector[String],
          insertedElement: String
      ): Vector[String] =
        result :+ s"$tag:rightInsertion($insertedElement)"

      override def coincidentInsertion(
          result: Vector[String],
          insertedElementOnLeft: String,
          insertedElementOnRight: String
      ): Vector[String] =
        result :+ s"$tag:coincidentInsertion($insertedElementOnLeft,$insertedElementOnRight)"

      override def leftDeletion(
          result: Vector[String],
          deletedBaseElement: String,
          deletedRightElement: String
      ): Vector[String] =
        result :+ s"$tag:leftDeletion($deletedBaseElement,$deletedRightElement)"

      override def rightDeletion(
          result: Vector[String],
          deletedBaseElement: String,
          deletedLeftElement: String
      ): Vector[String] =
        result :+ s"$tag:rightDeletion($deletedBaseElement,$deletedLeftElement)"

      override def coincidentDeletion(
          result: Vector[String],
          deletedElement: String
      ): Vector[String] =
        result :+ s"$tag:coincidentDeletion($deletedElement)"

      override def leftEdit(
          result: Vector[String],
          editedBaseElement: String,
          editedRightElement: String,
          editElements: IndexedSeq[String]
      ): Vector[String] =
        result :+ s"$tag:leftEdit($editedBaseElement,$editedRightElement,${editElements.mkString("[", ",", "]")})"

      override def rightEdit(
          result: Vector[String],
          editedBaseElement: String,
          editedLeftElement: String,
          editElements: IndexedSeq[String]
      ): Vector[String] =
        result :+ s"$tag:rightEdit($editedBaseElement,$editedLeftElement,${editElements.mkString("[", ",", "]")})"

      override def coincidentEdit(
          result: Vector[String],
          editedElement: String,
          editElements: IndexedSeq[(String, String)]
      ): Vector[String] =
        result :+ s"$tag:coincidentEdit($editedElement,${editElements
            .map((l, r) => s"$l->$r")
            .mkString("[", ",", "]")})"

      override def conflict(
          result: Vector[String],
          editedElements: IndexedSeq[String],
          leftEditElements: IndexedSeq[String],
          rightEditElements: IndexedSeq[String]
      ): Vector[String] =
        result :+ s"$tag:conflict(${editedElements
            .mkString("[", ",", "]")},${leftEditElements
            .mkString("[", ",", "]")},${rightEditElements.mkString("[", ",", "]")})"

  private def driveAllOperations[Result[_]](
      algebra: MergeAlgebra[Result, String]
  ): Result[String] =
    val s0  = algebra.empty
    val s1  = algebra.preservation(s0, "b1", "l1", "r1")
    val s2  = algebra.leftInsertion(s1, "li")
    val s3  = algebra.rightInsertion(s2, "ri")
    val s4  = algebra.coincidentInsertion(s3, "cil", "cir")
    val s5  = algebra.leftDeletion(s4, "ldb", "ldr")
    val s6  = algebra.rightDeletion(s5, "rdb", "rdl")
    val s7  = algebra.coincidentDeletion(s6, "cd")
    val s8  = algebra.leftEdit(s7, "leb", "ler", IndexedSeq("le1", "le2"))
    val s9  = algebra.rightEdit(s8, "reb", "rel", IndexedSeq("re1"))
    val s10 = algebra.coincidentEdit(s9, "ceb", IndexedSeq("cel" -> "cer"))
    algebra.conflict(
      s10,
      IndexedSeq("cb"),
      IndexedSeq("cl"),
      IndexedSeq("cr1", "cr2")
    )
  end driveAllOperations

  @Test
  def noOpLeavesAccumulatorUnchangedAcrossAllOperations(): Unit =
    type CountResult[_] = Int

    val pureNoOp = new MergeAlgebra.NoOp[CountResult, String]:
      override def empty: Int = 42

    assert(driveAllOperations(pureNoOp) == 42)

    val coincidentEditCounter = new MergeAlgebra.NoOp[CountResult, String]:
      override def empty: Int = 0
      override def coincidentEdit(
          result: Int,
          editedElement: String,
          editElements: IndexedSeq[(String, String)]
      ): Int = result + editElements.size

    assert(driveAllOperations(coincidentEditCounter) == 1)
  end noOpLeavesAccumulatorUnchangedAcrossAllOperations

  @Test
  def productForwardsEveryOperationToBothComponentAlgebras(): Unit =
    val lhs      = loggingAlgebra("L")
    val rhs      = loggingAlgebra("R")
    val combined = lhs.product(rhs)

    val (lhsActual, rhsActual) = driveAllOperations(combined)

    assert(lhsActual == driveAllOperations(lhs))
    assert(rhsActual == driveAllOperations(rhs))
  end productForwardsEveryOperationToBothComponentAlgebras

  @Test
  def productComposesCoreMergeAlgebraWithPartialObserverInMergeOf(): Unit =
    given ProgressRecording = SilentProgressRecording
    given Sized[String]     = defaultElementSize

    type CoincidentEditsResult[_] =
      Vector[(String, IndexedSeq[(String, String)])]

    val coincidentEditObserver =
      new MergeAlgebra.NoOp[CoincidentEditsResult, String]:
        override def empty: Vector[(String, IndexedSeq[(String, String)])] =
          Vector.empty

        override def coincidentEdit(
            result: Vector[(String, IndexedSeq[(String, String)])],
            editedElement: String,
            editElements: IndexedSeq[(String, String)]
        ): Vector[(String, IndexedSeq[(String, String)])] =
          result :+ (editedElement -> editElements)

    val coreAlgebra = new CoreMergeAlgebra[String]
    val combined    = coreAlgebra.product(coincidentEditObserver)

    val base  = IndexedSeq("p1", "old", "p2", "c0", "p3")
    val left  = IndexedSeq("p1", "new", "p2", "cl", "p3", "lIns")
    val right = IndexedSeq("p1", "new", "p2", "cr", "p3")

    val (merged, observedCoincidentEdits) =
      mergeOf(combined)(base = base, left = left, right = right)

    val expectedMerged =
      mergeOf(coreAlgebra)(base = base, left = left, right = right)

    assert(merged == expectedMerged)
    assert(
      observedCoincidentEdits == Vector("old" -> IndexedSeq("new" -> "new"))
    )
  end productComposesCoreMergeAlgebraWithPartialObserverInMergeOf
end MergeAlgebraTest
