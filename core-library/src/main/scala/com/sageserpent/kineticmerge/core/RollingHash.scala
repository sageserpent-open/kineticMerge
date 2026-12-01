package com.sageserpent.kineticmerge.core

import scala.util.Random

/** Polynomial rolling hash modulo the 61-bit Mersenne prime (`2^61 - 1`),
  * supporting both streaming [[Int]]-element fingerprinting and O(1) window
  * fingerprinting via precomputed [[RollingHash.PrefixHashes]].
  */
trait RollingHash:
  def pushInt(value: Int): Unit

  def isPrimed: Boolean

  def fingerprint: Long
end RollingHash

object RollingHash:
  final val MersennePrime: Long = (1L << 61) - 1L

  private val seed = 8458945L

  // Deterministic odd multiplier strictly larger than 2^32 (the range of
  // biased unsigned 32-bit Int inputs) and well below `MersennePrime`, giving
  // full 61-bit mixing even for small window sizes.
  final val scale: Long =
    new Random(seed).between(1L << 33, MersennePrime - 1L) | 1L

  private inline def biasInt(value: Int): Long =
    (value.toLong & 0xffffffffL) + 1L

  /** Exact `(a * b) mod (2^61 - 1)` for `0 <= a, b < 2^61 - 1` without overflow
    * or division.
    */
  final def multiplyModPrime(a: Long, b: Long): Long =
    val lo   = a * b
    val hi   = java.lang.Math.multiplyHigh(a, b)
    val lo61 = lo & MersennePrime
    val hi61 = (hi << 3) | (lo >>> 61)
    val sum  = hi61 + lo61
    if sum >= MersennePrime then sum - MersennePrime else sum
  end multiplyModPrime

  final def powModPrime(base: Long, exponent: Int): Long =
    require(0 <= exponent)
    var result = 1L
    var b      = base
    var e      = exponent
    while e > 0 do
      if (e & 1) != 0 then result = multiplyModPrime(result, b)
      b = multiplyModPrime(b, b)
      e >>>= 1
    end while
    result
  end powModPrime

  /** Precomputed prefix polynomial hashes over an array of element hashes,
    * allowing any contiguous window `[startOffset, startOffset + windowSize)`
    * to be fingerprinted in O(1) time with zero priming overhead.
    */
  final class PrefixHashes private (private val prefixes: Array[Long]):
    def length: Int = prefixes.length - 1

    def fingerprint(
        startOffset: Int,
        windowSize: Int,
        scaleToWindowSize: Long
    ): Long =
      val diff =
        prefixes(startOffset + windowSize) - multiplyModPrime(
          prefixes(startOffset),
          scaleToWindowSize
        )
      if diff < 0L then diff + MersennePrime else diff
    end fingerprint

    def fingerprint(startOffset: Int, windowSize: Int): Long =
      fingerprint(startOffset, windowSize, powModPrime(scale, windowSize))
  end PrefixHashes

  object PrefixHashes:
    def from(elementHashes: Array[Int]): PrefixHashes =
      val prefixes = new Array[Long](elementHashes.length + 1)
      var acc      = 0L
      var index    = 0
      while index < elementHashes.length do
        val next = multiplyModPrime(acc, scale) + biasInt(elementHashes(index))
        acc = if next >= MersennePrime then next - MersennePrime else next
        prefixes(index + 1) = acc
        index += 1
      end while
      new PrefixHashes(prefixes)
    end from

    def fromReducedLongs(elementHashes: Array[Long]): PrefixHashes =
      val prefixes = new Array[Long](elementHashes.length + 1)
      var acc      = 0L
      var index    = 0
      while index < elementHashes.length do
        val next = multiplyModPrime(acc, scale) + elementHashes(index)
        acc = if next >= MersennePrime then next - MersennePrime else next
        prefixes(index + 1) = acc
        index += 1
      end while
      new PrefixHashes(prefixes)
    end fromReducedLongs
  end PrefixHashes

  trait RollingHashContracts extends RollingHash:
    abstract override def fingerprint: Long =
      require(isPrimed)
      super.fingerprint
    end fingerprint
  end RollingHashContracts

  class Factory(windowSize: Int):
    require(0 < windowSize)

    private val highestScalePower: Long = powModPrime(scale, windowSize - 1)

    def apply(): RollingHash =
      trait RollingHashImplementation extends RollingHash:
        private val intsInRollingWindowAsRingBuffer =
          new Array[Int](windowSize)
        private var polynomialLength: Int           = 0
        private var polynomialValue: Long           = 0L
        private var ringBufferIndexForNextPush: Int = 0

        override def pushInt(value: Int): Unit =
          val prefixPolynomialValue =
            if windowSize == polynomialLength then
              // The ring buffer is full, so the outgoing value lies at the
              // index of the next push.
              val valueLeftBehindByWindow = intsInRollingWindowAsRingBuffer(
                ringBufferIndexForNextPush
              )
              val contributionToHashFromOutgoingValue = multiplyModPrime(
                biasInt(valueLeftBehindByWindow),
                highestScalePower
              )
              val diff = polynomialValue - contributionToHashFromOutgoingValue
              if diff < 0L then diff + MersennePrime else diff
            else
              polynomialLength += 1
              polynomialValue
            end if
          end prefixPolynomialValue

          val next =
            multiplyModPrime(prefixPolynomialValue, scale) + biasInt(value)
          polynomialValue =
            if next >= MersennePrime then next - MersennePrime else next

          intsInRollingWindowAsRingBuffer(ringBufferIndexForNextPush) = value

          val nextIndex = ringBufferIndexForNextPush + 1
          ringBufferIndexForNextPush =
            if nextIndex == windowSize then 0 else nextIndex
        end pushInt

        def isPrimed: Boolean = windowSize == polynomialLength

        override def fingerprint: Long = polynomialValue
      end RollingHashImplementation

      new RollingHashImplementation with RollingHashContracts
    end apply
  end Factory
end RollingHash
