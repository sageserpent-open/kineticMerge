package com.sageserpent.kineticmerge.core

import com.sageserpent.americium.Trials
import com.sageserpent.americium.Trials.api as trialsApi
import com.sageserpent.americium.junit5.*
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import org.junit.jupiter.api.TestFactory

import scala.collection.immutable.SortedMultiDict

class RollingHashTest:
  @TestFactory
  def multiplyModPrimeMatchesBigIntArithmetic(): DynamicTests =
    val boundaryValues = trialsApi.choose(
      Seq(
        0L,
        1L,
        2L,
        RollingHash.scale,
        RollingHash.MersennePrime - 2L,
        RollingHash.MersennePrime - 1L
      )
    )
    val validResidues = trialsApi.alternate(
      boundaryValues,
      trialsApi.longs(0L, RollingHash.MersennePrime - 1L)
    )

    val testCases = for
      a <- validResidues
      b <- validResidues
    yield (a, b)

    val bigPrime = BigInt(RollingHash.MersennePrime)

    testCases.withLimit(2000).dynamicTests { case (a, b) =>
      val expected = ((BigInt(a) * BigInt(b)) mod bigPrime).toLong
      val actual   = RollingHash.multiplyModPrime(a, b)
      assert(actual == expected)
    }
  end multiplyModPrimeMatchesBigIntArithmetic

  @TestFactory
  def fingerprintCollisionsShouldBeVeryRare(): DynamicTests =
    case class TestCase(
        windowSize: Int,
        distinctSequences: Vector[Vector[Int]]
    )

    val testCases =
      for
        windowSize <- trialsApi.alternate(
          trialsApi.integers(11, 10000),
          trialsApi.integers(1, 10)
        )

        subsequences = trialsApi.integers.lotsOfSize[Vector[Int]](windowSize)

        distinctSequences <- subsequences
          .collections[Vector[Vector[Int]]]
          .filter(_.nonEmpty)
          .map(_.distinct)
      yield TestCase(windowSize, distinctSequences)

    testCases.withLimit(2000).dynamicTests { testCase =>
      import testCase.*

      val factory = RollingHash.Factory(windowSize = windowSize)

      val fingerprintedSequences =
        SortedMultiDict.from(distinctSequences.iterator.map { intSequence =>
          val rollingHash = factory()

          intSequence.foreach(rollingHash.pushInt)

          val streamingFingerprint = rollingHash.fingerprint
          val prefixFingerprint    = RollingHash.PrefixHashes
            .from(intSequence.toArray)
            .fingerprint(startOffset = 0, windowSize = windowSize)

          assert(prefixFingerprint == streamingFingerprint)

          streamingFingerprint -> intSequence
        })

      fingerprintedSequences.keySet.foreach { fingerprint =>
        val expectedSingletonSet = fingerprintedSequences.get(fingerprint)

        assert(
          1 == expectedSingletonSet.size,
          s"Collision detected on fingerprint: $fingerprint, colliding sequences are: $expectedSingletonSet"
        )
      }
    }
  end fingerprintCollisionsShouldBeVeryRare

  @TestFactory
  def subsequencesYieldTheSameFingerprintsRegardlessOfTheirOrderInTheContainingSequence()
      : DynamicTests =
    case class TestCase(
        windowSize: Int,
        concatenatedSubsequences: Vector[Int],
        concatenatedPermutedSubsequences: Vector[Int]
    )

    val testCases = for
      windowSize <- trialsApi.alternate(
        trialsApi.integers(11, 10000),
        trialsApi.integers(1, 10)
      )

      subsequences = trialsApi.integers
        .lotsOfSize[Vector[Int]](windowSize)

      distinctSubsequences <- subsequences
        .collections[Vector[Vector[Int]]]
        .filter(_.nonEmpty)
        .map(_.distinct)
      permutation <- trialsApi
        .indexPermutations(distinctSubsequences.size)
      permutedSubsequences = permutation.map(distinctSubsequences.apply)
    yield TestCase(
      windowSize,
      concatenatedSubsequences = distinctSubsequences.reduce(_ ++ _),
      concatenatedPermutedSubsequences = permutedSubsequences.reduce(_ ++ _)
    )

    testCases.withLimit(200).dynamicTests { testCase =>
      import testCase.*

      val factory = RollingHash.Factory(windowSize = windowSize)

      def fingerprints(bigSequence: Vector[Int]): Vector[Long] =
        val rollingHash  = factory()
        val prefixHashes = RollingHash.PrefixHashes.from(bigSequence.toArray)
        val scalePower   =
          RollingHash.powModPrime(RollingHash.scale, windowSize)

        val (priming, remainder) = bigSequence.splitAt(windowSize - 1)

        priming.foreach { value =>
          rollingHash.pushInt(value)
          assert(!rollingHash.isPrimed)
        }

        remainder.zipWithIndex
          .map { case (value, startOffset) =>
            rollingHash.pushInt(value)
            val streaming = rollingHash.fingerprint
            val prefix    =
              prefixHashes.fingerprint(startOffset, windowSize, scalePower)
            assert(prefix == streaming)
            streaming
          }
          .grouped(windowSize)
          // Each group starts with a fingerprint from one of the subsequences
          // without any intermixing from its neighbouring subsequences.
          .map(_.head)
          .toVector
          .sorted
      end fingerprints

      val firstLotOfFingerprints  = fingerprints(concatenatedSubsequences)
      val secondLotOfFingerprints =
        fingerprints(concatenatedPermutedSubsequences)

      assert(secondLotOfFingerprints == firstLotOfFingerprints)
    }
  end subsequencesYieldTheSameFingerprintsRegardlessOfTheirOrderInTheContainingSequence
end RollingHashTest
