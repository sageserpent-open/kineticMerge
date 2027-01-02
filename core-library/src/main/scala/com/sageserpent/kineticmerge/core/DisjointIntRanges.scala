package com.sageserpent.kineticmerge.core

import scala.collection.immutable.TreeMap

/** An immutable set of disjoint, non-abutting inclusive integer ranges `[start,
  * endInclusive]` backed by a persistent Red-Black tree (`TreeMap[Int, Int]`).
  *
  * This provides guaranteed `O(log K)` worst-case depth for range insertion,
  * removal, and splitting—avoiding the unbalanced tree degeneration that
  * `cats.collections.Diet` can suffer under monotonically ordered range
  * knockouts.
  */
final class DisjointIntRanges private (
    private val byStart: TreeMap[Int, Int]
):
  def isEmpty: Boolean  = byStart.isEmpty
  def nonEmpty: Boolean = byStart.nonEmpty

  def rangesIterator: Iterator[(Int, Int)] = byStart.iterator

  def foreachRange(f: (Int, Int) => Unit): Unit =
    byStart.foreachEntry((start, endInclusive) => f(start, endInclusive))

  def existsRange(p: (Int, Int) => Boolean): Boolean =
    byStart.exists { case (start, endInclusive) => p(start, endInclusive) }

  def addRange(start: Int, endInclusive: Int): DisjointIntRanges =
    require(
      start <= endInclusive,
      s"Range must be non-empty: start ($start) > endInclusive ($endInclusive)"
    )

    byStart.maxBefore(start) match
      case Some((_, pe)) if pe >= endInclusive => this
      case predecessor                         =>
        var updated     = byStart
        var mergedStart = start
        var mergedEnd   = endInclusive
        var mergedPred  = false

        predecessor match
          case Some((ps, pe)) if pe.toLong >= start.toLong - 1L =>
            mergedStart = ps
            mergedPred = true
            updated = updated.removed(ps)
          case _ => ()
        end match

        val endPlusOne       = endInclusive.toLong + 1L
        val it               = byStart.iteratorFrom(start)
        var continueScanning = true
        var alreadyCovered   = false
        while continueScanning && it.hasNext do
          val (s, e) = it.next()
          if s.toLong > endPlusOne then continueScanning = false
          else if !mergedPred && s == start && e >= endInclusive then
            alreadyCovered = true
            continueScanning = false
          else
            if e > mergedEnd then mergedEnd = e
            updated = updated.removed(s)
          end if
        end while

        if alreadyCovered then this
        else new DisjointIntRanges(updated.updated(mergedStart, mergedEnd))
        end if
    end match
  end addRange

  def removeRange(start: Int, endInclusive: Int): DisjointIntRanges =
    require(
      start <= endInclusive,
      s"Range must be non-empty: start ($start) > endInclusive ($endInclusive)"
    )

    if byStart.isEmpty then this
    else
      byStart.maxBefore(start) match
        case Some((ps, pe)) if pe > endInclusive =>
          // `[start, endInclusive]` strictly splits a single existing range
          // `[ps, pe]` into `[ps, start - 1]` and `[endInclusive + 1, pe]`.
          new DisjointIntRanges(
            byStart.updated(ps, start - 1).updated(endInclusive + 1, pe)
          )
        case predecessor =>
          var updated = predecessor match
            case Some((ps, pe)) if pe >= start =>
              byStart.updated(ps, start - 1)
            case _ =>
              byStart

          val it               = byStart.iteratorFrom(start)
          var continueScanning = true
          while continueScanning && it.hasNext do
            val (s, e) = it.next()
            if s > endInclusive then continueScanning = false
            else
              updated = updated.removed(s)
              if e > endInclusive then
                updated = updated.updated(endInclusive + 1, e)
                continueScanning = false
              end if
            end if
          end while

          if updated eq byStart then this
          else new DisjointIntRanges(updated)
          end if
    end if
  end removeRange

  override def equals(other: Any): Boolean = other match
    case that: DisjointIntRanges => this.byStart == that.byStart
    case _                       => false

  override def hashCode(): Int = byStart.hashCode()

  override def toString: String =
    byStart.iterator
      .map { case (s, e) => s"[$s, $e]" }
      .mkString("DisjointIntRanges(", ", ", ")")
end DisjointIntRanges

object DisjointIntRanges:
  val empty: DisjointIntRanges = new DisjointIntRanges(TreeMap.empty[Int, Int])

  def fromRange(start: Int, endInclusive: Int): DisjointIntRanges =
    require(
      start <= endInclusive,
      s"Range must be non-empty: start ($start) > endInclusive ($endInclusive)"
    )
    new DisjointIntRanges(TreeMap(start -> endInclusive))
  end fromRange
end DisjointIntRanges
