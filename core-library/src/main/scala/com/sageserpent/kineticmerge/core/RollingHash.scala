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

  /** Biases a signed 32-bit `Int` into the strictly positive `Long` range `[1,
    * 2^32]` by interpreting its 32 bits as unsigned (avoiding sign extension).
    */
  inline def biasIntAsPositiveLong(value: Int): Long =
    java.lang.Integer.toUnsignedLong(value) + 1L

  /** Folds a 64-bit unsigned value modulo `MersennePrime` into `[0,
    * MersennePrime)`.
    */
  inline def reduceLongModPrime(raw: Long): Long =
    val folded = (raw & MersennePrime) + (raw >>> 61)
    if folded >= MersennePrime then folded - MersennePrime else folded
  end reduceLongModPrime

  /** Exact `(a * b) mod MersennePrime` for `0 <= a, b < MersennePrime` without
    * overflow or division.
    */
  final def multiplyModPrime(a: Long, b: Long): Long =
    val lo   = a * b
    val hi   = java.lang.Math.multiplyHigh(a, b)
    val lo61 = lo & MersennePrime
    val hi61 = (hi << 3) | (lo >>> 61)
    val sum  = hi61 + lo61
    if sum >= MersennePrime then sum - MersennePrime else sum
  end multiplyModPrime

  /** Computes `base^exponent mod MersennePrime` via binary exponentiation
    * (exponentiation by squaring): expressing `exponent` in binary as `sum(e_i
    * * 2^i)` yields `product(base^(2^i))` over all set bits `i`, squaring `b`
    * once per bit and multiplying it into `result` whenever the current
    * least-significant bit is `1`.
    */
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
    final class Builder(length: Int):
      require(0 <= length)
      private val prefixes = new Array[Long](length + 1)
      private var acc      = 0L
      private var index    = 0

      /** Appends a pre-reduced residue in `[0, MersennePrime)` to the prefix
        * hash table.
        */
      def pushResidue(residue: Long): Unit =
        val next = multiplyModPrime(acc, scale) + residue
        acc = if next >= MersennePrime then next - MersennePrime else next
        index += 1
        prefixes(index) = acc
      end pushResidue

      def pushInt(value: Int): Unit =
        pushResidue(biasIntAsPositiveLong(value))

      def result(): PrefixHashes =
        require(index == length)
        new PrefixHashes(prefixes)
      end result
    end Builder

    def from(elementHashes: Array[Int]): PrefixHashes =
      val builder = new Builder(elementHashes.length)
      var index   = 0
      while index < elementHashes.length do
        builder.pushInt(elementHashes(index))
        index += 1
      end while
      builder.result()
    end from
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
        private val valuesInRollingWindowAsRingBuffer =
          new Array[Int](windowSize)
        private var polynomialLength: Int           = 0
        private var polynomialValue: Long           = 0L
        private var ringBufferIndexForNextPush: Int = 0

        override def pushInt(value: Int): Unit =
          val prefixPolynomialValue =
            if windowSize == polynomialLength then
              // The ring buffer is full, so the outgoing value lies at the
              // index of the next push.
              val valueLeftBehindByWindow = valuesInRollingWindowAsRingBuffer(
                ringBufferIndexForNextPush
              )
              val contributionToHashFromOutgoingValue = multiplyModPrime(
                biasIntAsPositiveLong(valueLeftBehindByWindow),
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
            multiplyModPrime(prefixPolynomialValue, scale) +
              biasIntAsPositiveLong(value)
          polynomialValue =
            if next >= MersennePrime then next - MersennePrime else next

          valuesInRollingWindowAsRingBuffer(ringBufferIndexForNextPush) = value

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
