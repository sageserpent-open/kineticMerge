package com.sageserpent.kineticmerge.core

import cats.collections.{Diet, Range as CatsInclusiveRange}
import com.sageserpent.americium.Trials
import com.sageserpent.americium.junit5.*
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import org.junit.jupiter.api.Assertions.assertThrows
import org.junit.jupiter.api.{Test, TestFactory}

import scala.collection.mutable

class DisjointIntRangesTest:
  private enum Operation:
    case Add(start: Int, endInclusive: Int)
    case Remove(start: Int, endInclusive: Int)
  end Operation

  private val rangeOperations: Trials[Vector[Operation]] =
    Trials.api.integers(1, 120).flatMap { count =>
      val range: Trials[(Int, Int)] = for
        start <- Trials.api.integers(-20, 200)
        size  <- Trials.api.integers(1, 41)
      yield (start, start + size - 1)

      val singleOp: Trials[Operation] = Trials.api.alternate(
        range.map { case (s, e) => Operation.Add(s, e) },
        range.map { case (s, e) => Operation.Remove(s, e) }
      )

      singleOp.lotsOfSize[Vector[Operation]](count)
    }

  private def assertInvariantAndParity(
      actual: DisjointIntRanges,
      expected: Diet[Int]
  ): Unit =
    val expectedRanges =
      expected.toIterator.map(r => (r.start, r.end)).toVector
    val actualRanges = actual.rangesIterator.toVector

    assert(actualRanges == expectedRanges)
    assert(actual.isEmpty == expected.isEmpty)
    assert(actual.nonEmpty == !expected.isEmpty)

    // Verify `foreachRange` yields identical ranges in ascending order.
    val visited = mutable.ArrayBuffer.empty[(Int, Int)]
    actual.foreachRange((s, e) => visited.addOne((s, e)))
    assert(visited.toVector == expectedRanges)

    // Verify strict disjoint, non-abutting invariant.
    actualRanges.foreach { case (s, e) => assert(s <= e) }
    actualRanges.sliding(2).foreach {
      case Vector((_, prevEnd), (nextStart, _)) =>
        assert(prevEnd.toLong + 1L < nextStart.toLong)
      case _ => ()
    }

    // Verify `existsRange` agrees with reference.
    val expectedHasWide = expectedRanges.exists { case (s, e) =>
      e - s + 1 >= 10
    }
    val actualHasWide = actual.existsRange((s, e) => e - s + 1 >= 10)
    assert(actualHasWide == expectedHasWide)
  end assertInvariantAndParity

  @TestFactory
  def fidelityAgainstCatsDiet(): DynamicTests =
    (for
      startPopulated <- Trials.api.booleans
      ops            <- rangeOperations
    yield (startPopulated, ops)).withLimit(500).dynamicTests {
      case (startPopulated, ops) =>
        var actual =
          if startPopulated then DisjointIntRanges.fromRange(0, 180)
          else DisjointIntRanges.empty
        var expected =
          if startPopulated then Diet.fromRange(CatsInclusiveRange(0, 180))
          else Diet.empty[Int]

        assertInvariantAndParity(actual, expected)

        ops.foreach {
          case Operation.Add(s, e) =>
            actual = actual.addRange(s, e)
            expected = expected.addRange(CatsInclusiveRange(s, e))
            assertInvariantAndParity(actual, expected)
          case Operation.Remove(s, e) =>
            actual = actual.removeRange(s, e)
            expected = expected.removeRange(CatsInclusiveRange(s, e))
            assertInvariantAndParity(actual, expected)
        }
    }

  @Test
  def handlesIntMinAndMaxBoundariesWithoutOverflow(): Unit =
    val nearMin =
      DisjointIntRanges
        .fromRange(Int.MinValue, Int.MinValue + 2)
        .addRange(Int.MinValue + 3, Int.MinValue + 5)
    assert(
      nearMin.rangesIterator.toVector == Vector(
        (Int.MinValue, Int.MinValue + 5)
      )
    )

    val splitNearMin = nearMin.removeRange(Int.MinValue + 1, Int.MinValue + 2)
    assert(
      splitNearMin.rangesIterator.toVector == Vector(
        (Int.MinValue, Int.MinValue),
        (Int.MinValue + 3, Int.MinValue + 5)
      )
    )

    val nearMax =
      DisjointIntRanges
        .fromRange(Int.MaxValue - 5, Int.MaxValue - 3)
        .addRange(Int.MaxValue - 2, Int.MaxValue)
    assert(
      nearMax.rangesIterator.toVector == Vector(
        (Int.MaxValue - 5, Int.MaxValue)
      )
    )

    val trimmedNearMax = nearMax.removeRange(Int.MaxValue - 1, Int.MaxValue)
    assert(
      trimmedNearMax.rangesIterator.toVector == Vector(
        (Int.MaxValue - 5, Int.MaxValue - 2)
      )
    )

    assertThrows(
      classOf[IllegalArgumentException],
      () => DisjointIntRanges.fromRange(5, 3)
    )
    assertThrows(
      classOf[IllegalArgumentException],
      () => nearMax.addRange(5, 3)
    )
    assertThrows(
      classOf[IllegalArgumentException],
      () => nearMax.removeRange(5, 3)
    )
  end handlesIntMinAndMaxBoundariesWithoutOverflow

  @Test
  def handlesDeepMonotonicKnockoutsWithoutStackOverflow(): Unit =
    // Regression test for unbalanced BST depth when removing thousands of
    // ranges in strictly increasing order (the pattern from issue #577).
    var ranges = DisjointIntRanges.fromRange(0, 100000)
    var i      = 1
    while i < 100000 do
      ranges = ranges.removeRange(i, i)
      i += 2
    end while

    var count = 0
    ranges.foreachRange { (s, e) =>
      assert(s == e && (s % 2 == 0))
      count += 1
    }
    assert(count == 50001)
  end handlesDeepMonotonicKnockoutsWithoutStackOverflow
end DisjointIntRangesTest
