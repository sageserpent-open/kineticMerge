package com.sageserpent.kineticmerge.core

import cats.{Eq, Semigroup, Traverse}
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult
import com.sageserpent.kineticmerge.core.MergeResult.{Segment, fuseItems}
import com.sageserpent.kineticmerge.core.merge.MergeAlgebra

import scala.annotation.tailrec
import scala.math.Ordering.Implicits.seqOrdering

/** The result of a merge; it may be used for merges of an entire file or splice
  * merges. The merged elements are organised into a sequence of [[Segment]]
  * instances: resolved runs of elements, localised three-way conflicts, and
  * localised convergences where multiple distinct moves compete at the same
  * destination.
  *
  * Each arm (`base`, `left`, `right`) of a [[Segment.Conflicted]] and each
  * alternative of a [[Segment.Convergence]] is itself a [[MergeResult]],
  * allowing nested conflicts and convergences to be preserved structurally
  * through the merge pipeline without premature flattening. Conflicts or
  * convergences emerging inside a [[Segment.Resolved]] run are inlined directly
  * at that level.
  *
  * [[Segment.Resolved]] and [[Segment.Conflicted]] segments are always
  * coalesced with adjacent segments of the same kind, whereas
  * [[Segment.Convergence]] segments represent distinct collision points and do
  * not coalesce with one another or with other segment kinds. Whenever an
  * operation causes two arms of a conflict to become equal, or causes all
  * alternatives of a convergence to become equal, that segment resolves
  * automatically to the surviving result (promoting any nested segments up one
  * level) and coalesces with adjacent segments as appropriate.
  *
  * @param segments
  * @tparam Element
  */
case class MergeResult[Element: Eq] private (segments: Seq[Segment[Element]]):
  // Adjacent Resolved segments and adjacent Conflicted segments should be
  // coalesced; Convergence segments do not coalesce with adjacent segments.
  require(segments.isEmpty || segments.zip(segments.tail).forall {
    case (Segment.Resolved(_), Segment.Resolved(_))                 => false
    case (Segment.Conflicted(_, _, _), Segment.Conflicted(_, _, _)) => false
    case _                                                          => true
  })

  export segments.{isEmpty, nonEmpty, headOption, lastOption}

  def isConflicted: Boolean = segments.exists {
    case Segment.Conflicted(_, _, _) => true
    case Segment.Convergence(alts)   => alts.exists(_.isConflicted)
    case Segment.Resolved(_)         => false
  }

  def hasConvergences: Boolean = segments.exists {
    case Segment.Convergence(_)      => true
    case Segment.Conflicted(b, l, r) =>
      b.hasConvergences || l.hasConvergences || r.hasConvergences
    case Segment.Resolved(_) => false
  }

  def isFullyMerged: Boolean = !isConflicted && !hasConvergences

  def nestingDepth: Int = segments.foldLeft(0) {
    case (maxDepth, Segment.Resolved(_))                   => maxDepth
    case (maxDepth, Segment.Conflicted(base, left, right)) =>
      maxDepth max (1 + (base.nestingDepth max left.nestingDepth max right.nestingDepth))
    case (maxDepth, Segment.Convergence(alternatives)) =>
      maxDepth max (1 + alternatives.iterator.map(_.nestingDepth).max)
  }

  def ++(other: MergeResult[Element]): MergeResult[Element] =
    if this.isEmpty then other
    else if other.isEmpty then this
    else
      (this.segments.last, other.segments.head) match
        case (Segment.Resolved(lhs), Segment.Resolved(rhs)) =>
          MergeResult(
            (this.segments.init :+ Segment.Resolved(
              lhs ++ rhs
            )) ++ other.segments.tail
          )
        case (
              Segment.Conflicted(b1, l1, r1),
              Segment.Conflicted(b2, l2, r2)
            ) =>
          val coalescedMiddle =
            MergeResult.fromConflict(b1 ++ b2, l1 ++ l2, r1 ++ r2)
          MergeResult(this.segments.init) ++ coalescedMiddle ++ MergeResult(
            other.segments.tail
          )
        case _ =>
          MergeResult(this.segments ++ other.segments)

  def fuseWith(another: MergeResult[Element])(
      elementFusion: (Element, Element) => Option[Element]
  ): Option[MergeResult[Element]] =
    fuseItems(segments, another.segments)(_.fuseWith(_)(elementFusion))
      .map(_.foldLeft(MergeResult.empty[Element])(_ ++ _))

  def addResolved(element: Element): MergeResult[Element] = segments.lastOption
    .fold(ifEmpty = MergeResult(Vector(Segment.Resolved(Vector(element))))) {
      case Segment.Resolved(segmentElements) =>
        MergeResult(
          segments.init :+ Segment.Resolved(segmentElements :+ element)
        )
      case Segment.Conflicted(_, _, _) | Segment.Convergence(_) =>
        MergeResult(segments :+ Segment.Resolved(Vector(element)))
    }

  def addResolved(elements: Seq[Element]): MergeResult[Element] =
    if elements.isEmpty then this
    else
      segments.lastOption
        .fold(ifEmpty = MergeResult(Vector(Segment.Resolved(elements)))) {
          case Segment.Resolved(segmentElements) =>
            MergeResult(
              segments.init :+ Segment.Resolved(segmentElements ++ elements)
            )
          case Segment.Conflicted(_, _, _) | Segment.Convergence(_) =>
            MergeResult(segments :+ Segment.Resolved(elements))
        }

  def addConflicted(
      baseElements: Seq[Element],
      leftElements: Seq[Element],
      rightElements: Seq[Element]
  ): MergeResult[Element] =
    addConflicted(
      MergeResult.fromSeq(baseElements),
      MergeResult.fromSeq(leftElements),
      MergeResult.fromSeq(rightElements)
    )

  def addConflicted(
      base: MergeResult[Element],
      left: MergeResult[Element],
      right: MergeResult[Element]
  ): MergeResult[Element] =
    this ++ MergeResult.fromConflict(base, left, right)

  def addConvergence(
      alternatives: Seq[MergeResult[Element]]
  ): MergeResult[Element] =
    this ++ MergeResult.fromConvergence(alternatives)

  def map[Transformed: Eq](
      transform: Element => Transformed
  ): MergeResult[Transformed] =
    segments.foldLeft(MergeResult.empty[Transformed]) {
      case (partialResult, Segment.Resolved(elements)) =>
        partialResult.addResolved(elements.map(transform))
      case (partialResult, Segment.Conflicted(base, left, right)) =>
        partialResult.addConflicted(
          base.map(transform),
          left.map(transform),
          right.map(transform)
        )
      case (partialResult, Segment.Convergence(alternatives)) =>
        partialResult.addConvergence(alternatives.map(_.map(transform)))
    }

  def innerFlatMap[Transformed: Eq](
      transform: Element => Seq[Transformed]
  ): MergeResult[Transformed] =
    segments.foldLeft(MergeResult.empty[Transformed]) {
      case (partialResult, Segment.Resolved(elements)) =>
        partialResult.addResolved(elements.flatMap(transform))
      case (partialResult, Segment.Conflicted(base, left, right)) =>
        partialResult.addConflicted(
          base.innerFlatMap(transform),
          left.innerFlatMap(transform),
          right.innerFlatMap(transform)
        )
      case (partialResult, Segment.Convergence(alternatives)) =>
        partialResult.addConvergence(
          alternatives.map(_.innerFlatMap(transform))
        )
    }

  def flatMap[Transformed: Eq](
      transform: Element => MergeResult[Transformed]
  ): MergeResult[Transformed] =
    segments.foldLeft(MergeResult.empty[Transformed]) {
      case (partialResult, Segment.Resolved(elements)) =>
        elements.foldLeft(partialResult)((acc, element) =>
          acc ++ transform(element)
        )
      case (partialResult, Segment.Conflicted(base, left, right)) =>
        partialResult.addConflicted(
          base.flatMap(transform),
          left.flatMap(transform),
          right.flatMap(transform)
        )
      case (partialResult, Segment.Convergence(alternatives)) =>
        partialResult.addConvergence(alternatives.map(_.flatMap(transform)))
    }

  def filterNot(predicate: Element => Boolean): MergeResult[Element] = filter(
    predicate.andThen(!_)
  )

  def filter(predicate: Element => Boolean): MergeResult[Element] =
    segments.foldLeft(MergeResult.empty[Element]) {
      case (partialResult, Segment.Resolved(elements)) =>
        partialResult.addResolved(elements.filter(predicate))
      case (partialResult, Segment.Conflicted(base, left, right)) =>
        partialResult.addConflicted(
          base.filter(predicate),
          left.filter(predicate),
          right.filter(predicate)
        )
      case (partialResult, Segment.Convergence(alternatives)) =>
        partialResult.addConvergence(alternatives.map(_.filter(predicate)))
    }

  /** Structurally traverses the merge result, threading `State` linearly
    * through [[Segment.Resolved]] runs, forking the incoming state across the
    * arms of each [[Segment.Conflicted]] or the alternatives of each
    * [[Segment.Convergence]], and combining the outgoing states via
    * `Semigroup[State]`.
    */
  def flatMapAccumulate[State: Semigroup, Transformed: Eq](
      initialState: State
  )(
      step: (State, Element) => (State, MergeResult[Transformed])
  ): (State, MergeResult[Transformed]) =
    segments.foldLeft(initialState -> MergeResult.empty[Transformed]) {
      case ((state, partialResult), Segment.Resolved(elements)) =>
        elements.foldLeft(state -> partialResult) {
          case ((currentState, acc), element) =>
            val (nextState, transformed) = step(currentState, element)
            nextState -> (acc ++ transformed)
        }

      case ((state, partialResult), Segment.Conflicted(base, left, right)) =>
        val (baseState, transformedBase) =
          base.flatMapAccumulate(state)(step)
        val (leftState, transformedLeft) =
          left.flatMapAccumulate(state)(step)
        val (rightState, transformedRight) =
          right.flatMapAccumulate(state)(step)

        val combinedState = Semigroup[State].combine(
          Semigroup[State].combine(baseState, leftState),
          rightState
        )

        combinedState -> partialResult.addConflicted(
          transformedBase,
          transformedLeft,
          transformedRight
        )

      case ((state, partialResult), Segment.Convergence(alternatives)) =>
        val (states, transformedAlternatives) =
          alternatives.map(_.flatMapAccumulate(state)(step)).unzip
        val combinedState = states.reduce(Semigroup[State].combine)

        combinedState -> partialResult.addConvergence(transformedAlternatives)
    }

  /** Optimised variant of [[flatMapAccumulate]] when each element expands to a
    * flat sequence rather than a nested [[MergeResult]].
    */
  def innerFlatMapAccumulate[State: Semigroup, Transformed: Eq](
      initialState: State
  )(
      step: (State, Element) => (State, Seq[Transformed])
  ): (State, MergeResult[Transformed]) =
    segments.foldLeft(initialState -> MergeResult.empty[Transformed]) {
      case ((state, partialResult), Segment.Resolved(elements)) =>
        val builder    = Vector.newBuilder[Transformed]
        val finalState =
          elements.foldLeft(state) { (currentState, element) =>
            val (nextState, transformed) = step(currentState, element)
            builder ++= transformed
            nextState
          }
        finalState -> partialResult.addResolved(builder.result())

      case ((state, partialResult), Segment.Conflicted(base, left, right)) =>
        val (baseState, transformedBase) =
          base.innerFlatMapAccumulate(state)(step)
        val (leftState, transformedLeft) =
          left.innerFlatMapAccumulate(state)(step)
        val (rightState, transformedRight) =
          right.innerFlatMapAccumulate(state)(step)

        val combinedState = Semigroup[State].combine(
          Semigroup[State].combine(baseState, leftState),
          rightState
        )

        combinedState -> partialResult.addConflicted(
          transformedBase,
          transformedLeft,
          transformedRight
        )

      case ((state, partialResult), Segment.Convergence(alternatives)) =>
        val (states, transformedAlternatives) =
          alternatives.map(_.innerFlatMapAccumulate(state)(step)).unzip
        val combinedState = states.reduce(Semigroup[State].combine)

        combinedState -> partialResult.addConvergence(transformedAlternatives)
    }

  /** Rewrites adjacent pairs of elements matching `combine` throughout the
    * merge result, including across `Resolved`/`Conflicted` boundaries (and
    * through empty conflict arms) by pushing only the participating boundary
    * element into the adjacent conflict when a match exists on at least one
    * path.
    */
  def reconcileAdjacent(
      combine: PartialFunction[(Element, Element), Seq[Element]]
  ): MergeResult[Element] =
    val combineOption = combine.lift

    def reconcileSeq(elements: Seq[Element]): Vector[Element] =
      @tailrec
      def loop(
          reversedAcc: List[Element],
          remaining: List[Element]
      ): Vector[Element] =
        remaining match
          case Nil          => reversedAcc.reverseIterator.toVector
          case head :: tail =>
            reversedAcc match
              case prev :: rest =>
                combineOption((prev, head)) match
                  case Some(replacement) =>
                    loop(replacement.reverseIterator.toList ::: rest, tail)
                  case None =>
                    loop(head :: reversedAcc, tail)
              case Nil =>
                loop(head :: reversedAcc, tail)

      loop(Nil, elements.toList)
    end reconcileSeq

    def leadingElementsAndNullable(
        mr: MergeResult[Element]
    ): (Set[Element], Boolean) =
      mr.segments.foldLeft((Set.empty[Element], true)) {
        case ((found, false), _) =>
          (found, false)
        case ((found, true), Segment.Resolved(elements)) =>
          (found + elements.head, false)
        case ((found, true), Segment.Conflicted(base, left, right)) =>
          val (bElems, bEmpty) = leadingElementsAndNullable(base)
          val (lElems, lEmpty) = leadingElementsAndNullable(left)
          val (rElems, rEmpty) = leadingElementsAndNullable(right)
          (found ++ bElems ++ lElems ++ rElems, bEmpty || lEmpty || rEmpty)
        case ((found, true), Segment.Convergence(alternatives)) =>
          val pairs = alternatives.map(leadingElementsAndNullable)
          (found ++ pairs.flatMap(_._1), pairs.exists(_._2))
      }

    def trailingElementsAndNullable(
        mr: MergeResult[Element]
    ): (Set[Element], Boolean) =
      mr.segments.foldRight((Set.empty[Element], true)) {
        case (_, (found, false)) =>
          (found, false)
        case (Segment.Resolved(elements), (found, true)) =>
          (found + elements.last, false)
        case (Segment.Conflicted(base, left, right), (found, true)) =>
          val (bElems, bEmpty) = trailingElementsAndNullable(base)
          val (lElems, lEmpty) = trailingElementsAndNullable(left)
          val (rElems, rEmpty) = trailingElementsAndNullable(right)
          (found ++ bElems ++ lElems ++ rElems, bEmpty || lEmpty || rEmpty)
        case (Segment.Convergence(alternatives), (found, true)) =>
          val pairs = alternatives.map(trailingElementsAndNullable)
          (found ++ pairs.flatMap(_._1), pairs.exists(_._2))
      }

    def reconcileSegments(
        initialSegments: List[Segment[Element]]
    ): MergeResult[Element] =
      @tailrec
      def loop(
          acc: MergeResult[Element],
          remaining: List[Segment[Element]]
      ): MergeResult[Element] =
        remaining match
          case Nil => acc

          case Segment.Resolved(elements) :: Nil =>
            acc.addResolved(reconcileSeq(elements))

          case Segment.Resolved(elements) :: Segment.Conflicted(
                base,
                left,
                right
              ) :: tail =>
            val reconciled = reconcileSeq(elements)
            if reconciled.isEmpty then
              // Removing an empty resolved segment may allow `acc` to coalesce
              // with the following conflict; stitch and continue.
              val stitched = acc ++ MergeResult(
                Segment.Conflicted(base, left, right) :: tail
              )
              loop(MergeResult.empty, stitched.segments.toList)
            else
              val conflictMR =
                MergeResult(Vector(Segment.Conflicted(base, left, right)))
              val (leadOfConflict, conflictNullable) =
                leadingElementsAndNullable(conflictMR)
              val candidateNext =
                if conflictNullable then
                  leadOfConflict ++ leadingElementsAndNullable(
                    MergeResult(tail)
                  )._1
                else leadOfConflict

              val lastElement = reconciled.last
              if candidateNext.exists(next =>
                  combine.isDefinedAt((lastElement, next))
                )
              then
                val pushed          = MergeResult.of(lastElement)
                val updatedConflict = MergeResult.fromConflict(
                  (pushed ++ base).reconcileAdjacent(combine),
                  (pushed ++ left).reconcileAdjacent(combine),
                  (pushed ++ right).reconcileAdjacent(combine)
                )
                val remainingPrefix =
                  MergeResult.fromSeq(reconciled.init)
                val nextWork =
                  remainingPrefix ++ updatedConflict ++ MergeResult(tail)
                // Re-process from the start of the modified region so chained
                // pushes or newly resolved segments are handled cleanly.
                val stitched = acc ++ nextWork
                loop(MergeResult.empty, stitched.segments.toList)
              else
                loop(
                  acc.addResolved(reconciled),
                  Segment.Conflicted(base, left, right) :: tail
                )
              end if
            end if

          case Segment.Conflicted(base, left, right) :: Segment.Resolved(
                elements
              ) :: tail =>
            val reconciled = reconcileSeq(elements)
            if reconciled.isEmpty then
              val stitched = acc ++ MergeResult(
                Segment.Conflicted(base, left, right) :: tail
              )
              loop(MergeResult.empty, stitched.segments.toList)
            else
              val conflictMR =
                MergeResult(Vector(Segment.Conflicted(base, left, right)))
              val (trailOfConflict, _) =
                trailingElementsAndNullable(conflictMR)
              val firstElement = reconciled.head

              if trailOfConflict.exists(prev =>
                  combine.isDefinedAt((prev, firstElement))
                )
              then
                val pushed          = MergeResult.of(firstElement)
                val updatedConflict = MergeResult.fromConflict(
                  (base ++ pushed).reconcileAdjacent(combine),
                  (left ++ pushed).reconcileAdjacent(combine),
                  (right ++ pushed).reconcileAdjacent(combine)
                )
                val remainingSuffix =
                  MergeResult.fromSeq(reconciled.tail)
                val stitched =
                  acc ++ updatedConflict ++ remainingSuffix ++ MergeResult(tail)
                loop(MergeResult.empty, stitched.segments.toList)
              else
                loop(
                  acc.addConflicted(base, left, right),
                  Segment.Resolved(reconciled) :: tail
                )
              end if
            end if

          case Segment.Resolved(elements) :: Segment.Convergence(
                alternatives
              ) :: tail =>
            val reconciled = reconcileSeq(elements)
            if reconciled.isEmpty then
              val stitched = acc ++ MergeResult(
                Segment.Convergence(alternatives) :: tail
              )
              loop(MergeResult.empty, stitched.segments.toList)
            else
              val convergenceMR =
                MergeResult(Vector(Segment.Convergence(alternatives)))
              val (leadOfConvergence, convergenceNullable) =
                leadingElementsAndNullable(convergenceMR)
              val candidateNext =
                if convergenceNullable then
                  leadOfConvergence ++ leadingElementsAndNullable(
                    MergeResult(tail)
                  )._1
                else leadOfConvergence

              val lastElement = reconciled.last
              if candidateNext.exists(next =>
                  combine.isDefinedAt((lastElement, next))
                )
              then
                val pushed             = MergeResult.of(lastElement)
                val updatedConvergence = MergeResult.fromConvergence(
                  alternatives.map(alt =>
                    (pushed ++ alt).reconcileAdjacent(combine)
                  )
                )
                val remainingPrefix =
                  MergeResult.fromSeq(reconciled.init)
                val nextWork =
                  remainingPrefix ++ updatedConvergence ++ MergeResult(tail)
                val stitched = acc ++ nextWork
                loop(MergeResult.empty, stitched.segments.toList)
              else
                loop(
                  acc.addResolved(reconciled),
                  Segment.Convergence(alternatives) :: tail
                )
              end if
            end if

          case Segment.Convergence(alternatives) :: Segment.Resolved(
                elements
              ) :: tail =>
            val reconciled = reconcileSeq(elements)
            if reconciled.isEmpty then
              val stitched = acc ++ MergeResult(
                Segment.Convergence(alternatives) :: tail
              )
              loop(MergeResult.empty, stitched.segments.toList)
            else
              val convergenceMR =
                MergeResult(Vector(Segment.Convergence(alternatives)))
              val (trailOfConvergence, _) =
                trailingElementsAndNullable(convergenceMR)
              val firstElement = reconciled.head

              if trailOfConvergence.exists(prev =>
                  combine.isDefinedAt((prev, firstElement))
                )
              then
                val pushed             = MergeResult.of(firstElement)
                val updatedConvergence = MergeResult.fromConvergence(
                  alternatives.map(alt =>
                    (alt ++ pushed).reconcileAdjacent(combine)
                  )
                )
                val remainingSuffix =
                  MergeResult.fromSeq(reconciled.tail)
                val stitched =
                  acc ++ updatedConvergence ++ remainingSuffix ++ MergeResult(
                    tail
                  )
                loop(MergeResult.empty, stitched.segments.toList)
              else
                loop(
                  acc.addConvergence(alternatives),
                  Segment.Resolved(reconciled) :: tail
                )
              end if
            end if

          case Segment.Conflicted(base, left, right) :: tail =>
            loop(acc.addConflicted(base, left, right), tail)

          case Segment.Convergence(alternatives) :: tail =>
            loop(acc.addConvergence(alternatives), tail)

          case Segment.Resolved(elements) :: tail =>
            loop(acc.addResolved(reconcileSeq(elements)), tail)
      end loop

      loop(MergeResult.empty, initialSegments)
    end reconcileSegments

    segments match
      case Seq()                           => this
      case Seq(Segment.Resolved(elements)) =>
        MergeResult.fromSeq(reconcileSeq(elements))
      case _ =>
        // First reconcile recursively inside every existing conflict arm and
        // convergence alternative (bottom-up), then reconcile within top-level
        // resolved runs and across segment boundaries.
        val withReconciledChildren =
          segments.foldLeft(MergeResult.empty[Element]) {
            case (acc, Segment.Resolved(elements)) =>
              acc.addResolved(reconcileSeq(elements))
            case (acc, Segment.Conflicted(base, left, right)) =>
              acc.addConflicted(
                base.reconcileAdjacent(combine),
                left.reconcileAdjacent(combine),
                right.reconcileAdjacent(combine)
              )
            case (acc, Segment.Convergence(alternatives)) =>
              acc.addConvergence(
                alternatives.map(_.reconcileAdjacent(combine))
              )
          }
        reconcileSegments(withReconciledChildren.segments.toList)
    end match
  end reconcileAdjacent

  inline def tail: MergeResult[Element] = MergeResult(segments.tail)

  inline def init: MergeResult[Element] = MergeResult(segments.init)

  inline def :+(segment: Segment[Element]): MergeResult[Element] =
    this ++ MergeResult(Vector(segment))

  inline def +:(segment: Segment[Element]): MergeResult[Element] =
    MergeResult(Vector(segment)) ++ this
end MergeResult

object MergeResult:
  private def fuseItems[Item, Result](first: Seq[Item], second: Seq[Item])(
      itemFusion: (Item, Item) => Option[Result]
  ): Option[Seq[Result]] =
    if first.size == second.size then
      Traverse[Seq]
        .traverse(first.zip(second))(itemFusion(_, _))
    else None

  given mergeResultOrdering[Element: Ordering]: Ordering[MergeResult[Element]] =
    (x, y) =>
      Ordering[Seq[Segment[Element]]](using
        seqOrdering(using segmentOrdering[Element])
      ).compare(x.segments, y.segments)

  given mergeResultEquality[Element: Eq]: Eq[MergeResult[Element]] =
    (x, y) => x.segments.corresponds(y.segments)(segmentEquality[Element].eqv)

  def empty[Element: Eq]: MergeResult[Element] = MergeResult(
    Vector.empty
  )

  def fromSeq[Element: Eq](elements: Seq[Element]): MergeResult[Element] =
    if elements.isEmpty then empty
    else MergeResult(Vector(Segment.Resolved(elements)))

  def of[Element: Eq](elements: Element*): MergeResult[Element] =
    fromSeq(elements)

  def fromConflict[Element: Eq](
      base: MergeResult[Element],
      left: MergeResult[Element],
      right: MergeResult[Element]
  ): MergeResult[Element] =
    // NOTE: bear in mind that these successive checks rely on the overall order
    // to draw their conclusions...
    if Eq[MergeResult[Element]].eqv(base, left) then
      // This turned out to be either a right-edit or a preservation.
      right
    else if Eq[MergeResult[Element]].eqv(base, right) then
      // This turned out to be a left-edit.
      left
    else if Eq[MergeResult[Element]].eqv(left, right) then
      // This turned out to be either a coincident edit or a coincident
      // insertion.
      left
    else MergeResult(Vector(Segment.Conflicted(base, left, right)))

  def fromConvergence[Element: Eq](
      alternatives: Seq[MergeResult[Element]]
  ): MergeResult[Element] =
    val eq                 = Eq[MergeResult[Element]]
    val uniqueAlternatives =
      alternatives.foldLeft(Vector.empty[MergeResult[Element]]) {
        (acc, candidate) =>
          if acc.exists(eq.eqv(_, candidate)) then acc
          else acc :+ candidate
      }

    uniqueAlternatives match
      case Seq()       => empty
      case Seq(single) => single
      case multiple    => MergeResult(Vector(Segment.Convergence(multiple)))
    end match
  end fromConvergence

  def flatten[Element: Eq](
      nestedMergeResults: MergeResult[MergeResult[Element]]
  ): MergeResult[Element] =
    nestedMergeResults.flatMap(identity)

  enum Segment[Element: Eq]:
    this match
      case Resolved(elements)            => require(elements.nonEmpty)
      case Conflicted(base, left, right) =>
        // NOTE: this also ensures that at most one arm can be empty.
        require(
          !Eq[MergeResult[Element]].eqv(base, left) &&
            !Eq[MergeResult[Element]].eqv(base, right) &&
            !Eq[MergeResult[Element]].eqv(left, right)
        )
      case Convergence(alternatives) =>
        // At least two pairwise-distinct alternatives; at most one alternative
        // may be empty (representing a migrated deletion).
        require(alternatives.size >= 2)
        val eq = Eq[MergeResult[Element]]
        require(
          alternatives.indices.forall(i =>
            (i + 1 until alternatives.size).forall(j =>
              !eq.eqv(alternatives(i), alternatives(j))
            )
          )
        )
    end match

    def fuseWith(another: Segment[Element])(
        elementFusion: (Element, Element) => Option[Element]
    ): Option[MergeResult[Element]] = (this, another) match
      case (Resolved(elementsOfThis), Resolved(elementsOfAnother)) =>
        for fusedElements <- fuseItems(elementsOfThis, elementsOfAnother)(
            elementFusion
          )
        yield MergeResult.fromSeq(fusedElements)

      case (
            Conflicted(baseThis, leftThis, rightThis),
            Conflicted(baseAnother, leftAnother, rightAnother)
          ) =>
        for
          baseFusion  <- baseThis.fuseWith(baseAnother)(elementFusion)
          leftFusion  <- leftThis.fuseWith(leftAnother)(elementFusion)
          rightFusion <- rightThis.fuseWith(rightAnother)(elementFusion)
        yield MergeResult.fromConflict(baseFusion, leftFusion, rightFusion)

      case (Convergence(altsThis), Convergence(altsAnother))
          if altsThis.size == altsAnother.size =>
        fuseItems(altsThis, altsAnother)(_.fuseWith(_)(elementFusion))
          .orElse {
            def matchRemaining(
                remainingThis: List[MergeResult[Element]],
                availableAnother: Vector[MergeResult[Element]]
            ): Option[List[MergeResult[Element]]] =
              remainingThis match
                case Nil          => Some(Nil)
                case head :: tail =>
                  availableAnother.indices.iterator
                    .flatMap { idx =>
                      head
                        .fuseWith(availableAnother(idx))(elementFusion)
                        .flatMap { fusedHead =>
                          val restAnother =
                            availableAnother.patch(idx, Nil, 1)
                          matchRemaining(tail, restAnother).map(fusedHead :: _)
                        }
                    }
                    .nextOption()
            end matchRemaining

            matchRemaining(altsThis.toList, altsAnother.toVector)
          }
          .map(MergeResult.fromConvergence)

      case _ => None

    case Resolved(elements: Seq[Element])(using eq: Eq[Element])
    // Don't bother representing different flavours of conflicts, namely left
    // edit / right edit, left deletion / right edit, left edit / right deletion
    // or left insertion / right insertion. These aren't modelled separately in
    // `MergeAlgebra`, and that is fine as it is for now.
    case Conflicted(
        // If this is empty, it represents a left insertion versus right
        // insertion conflict.
        base: MergeResult[Element],
        // If this is empty, it represents a left deletion versus right edit
        // conflict.
        left: MergeResult[Element],
        // If this is empty, it represents a left edit versus right deletion
        // conflict.
        right: MergeResult[Element]
        // Otherwise, if all sides are populated, it represents a left edit
        // versus right edit conflict.
    )(using eq: Eq[Element])
    // Competing candidate substitutions or splices arriving from multiple
    // distinct moves converging on the same destination. An alternative may be
    // empty (e.g. a migrated deletion).
    case Convergence(
        alternatives: Seq[MergeResult[Element]]
    )(using eq: Eq[Element])
  end Segment

  given segmentOrdering[Element](using
      elementOrdering: Ordering[Element]
  ): Ordering[Segment[Element]] with
    override def compare(x: Segment[Element], y: Segment[Element]): Int =
      (x, y) match
        case (
              Segment.Resolved(elementsFromX),
              Segment.Resolved(elementsFromY)
            ) =>
          Ordering[Seq[Element]].compare(elementsFromX, elementsFromY)
        case (
              Segment.Conflicted(baseX, leftX, rightX),
              Segment.Conflicted(baseY, leftY, rightY)
            ) =>
          val mrOrd   = mergeResultOrdering[Element]
          val baseCmp = mrOrd.compare(baseX, baseY)
          if baseCmp != 0 then baseCmp
          else
            val leftCmp = mrOrd.compare(leftX, leftY)
            if leftCmp != 0 then leftCmp
            else mrOrd.compare(rightX, rightY)
            end if
          end if
        case (
              Segment.Convergence(altsX),
              Segment.Convergence(altsY)
            ) =>
          val mrOrd = mergeResultOrdering[Element]
          Ordering[Seq[MergeResult[Element]]](using seqOrdering(using mrOrd))
            .compare(altsX.sorted(using mrOrd), altsY.sorted(using mrOrd))
        case (Segment.Resolved(_), _)                              => -1
        case (_, Segment.Resolved(_))                              => 1
        case (Segment.Conflicted(_, _, _), Segment.Convergence(_)) => -1
        case (Segment.Convergence(_), Segment.Conflicted(_, _, _)) => 1
  end segmentOrdering

  given segmentEquality[Element](using
      elementEquality: Eq[Element]
  ): Eq[Segment[Element]] with
    override def eqv(x: Segment[Element], y: Segment[Element]): Boolean =
      (x, y) match
        case (
              Segment.Resolved(elementsFromX),
              Segment.Resolved(elementsFromY)
            ) =>
          elementsFromX.corresponds(elementsFromY)(elementEquality.eqv)
        case (
              Segment.Conflicted(baseX, leftX, rightX),
              Segment.Conflicted(baseY, leftY, rightY)
            ) =>
          val mrEq = mergeResultEquality[Element]
          mrEq.eqv(baseX, baseY) &&
          mrEq.eqv(leftX, leftY) &&
          mrEq.eqv(rightX, rightY)
        case (
              Segment.Convergence(altsX),
              Segment.Convergence(altsY)
            ) =>
          val mrEq = mergeResultEquality[Element]
          // Each Convergence holds pairwise-distinct alternatives under `mrEq`,
          // so order-independent set equality holds iff sizes match and every
          // alternative in `altsX` matches one in `altsY`.
          altsX.size == altsY.size &&
          altsX.forall(altX => altsY.exists(mrEq.eqv(altX, _)))
        case _ => false
  end segmentEquality
end MergeResult

/** Renders a [[MergeResult.Segment.Convergence]] into a flat sequence of
  * [[Element]]s using provisional markers orthogonal to diff3 conflict markers
  * (so convergence blocks can stand alone or nest cleanly inside/around diff3
  * conflict arms).
  */
trait ConvergenceFormat[Element]:
  /** Formats a sequence of rendered convergence alternatives. Each entry pairs
    * the projected elements of an alternative with `isEmptyAlternative` (true
    * iff the alternative [[MergeResult]] itself was empty, e.g. a migrated
    * deletion). `precedingElements` provides context for ensuring markers start
    * on a fresh line where applicable.
    */
  def formatConvergence(
      alternatives: Seq[(Seq[Element], Boolean)],
      precedingElements: Seq[Element]
  ): Seq[Element]
end ConvergenceFormat

extension [Element: Eq](nestedMergeResults: MergeResult[MergeResult[Element]])
  /** Structurally joins a nested `MergeResult[MergeResult[Element]]` into a
    * `MergeResult[Element]`, preserving any nested conflicts and convergences
    * inside enclosing conflict arms or convergence alternatives and inlining
    * those that emerge within resolved runs.
    *
    * @see
    *   https://github.com/sageserpent-open/kineticMerge/issues/512
    */
  def flatten: MergeResult[Element] = MergeResult.flatten(nestedMergeResults)
end extension

object FullyMerged:
  def unapply[Element](
      result: MergeResult[Element]
  ): Option[Seq[Element]] =
    Option.when(result.isFullyMerged)(
      result.segments match
        case Seq()                                       => Seq.empty
        case Seq(MergeResult.Segment.Resolved(elements)) => elements
        case _                                           =>
          throw AssertionError(
            "Unreachable: a fully merged result must have at most one Resolved segment."
          )
    )
end FullyMerged

object MergedWithConflicts:
  private[core] def projectBase[Element](
      result: MergeResult[Element]
  ): Seq[Element] =
    result.segments.flatMap {
      case MergeResult.Segment.Resolved(elements)     => elements
      case MergeResult.Segment.Conflicted(base, _, _) => projectBase(base)
      case MergeResult.Segment.Convergence(_)         =>
        throw AssertionError(
          "Unexpected Convergence segment in conflict-only unpicking."
        )
    }

  private[core] def flattenNestedConflictSide[Element](
      result: MergeResult[Element]
  ): Seq[Element] =
    result.segments.flatMap {
      case MergeResult.Segment.Resolved(elements)         => elements
      case MergeResult.Segment.Conflicted(_, left, right) =>
        flattenNestedConflictSide(left) ++ flattenNestedConflictSide(right)
      case MergeResult.Segment.Convergence(_) =>
        throw AssertionError(
          "Unexpected Convergence segment in conflict-only unpicking."
        )
    }

  /** Unpicks a conflicted [[MergeResult]] (without convergences) into flat
    * `(base, left, right)` sequences for three-way tools such as Git.
    *
    * Any nested conflicts inside a top-level conflict arm are flattened here at
    * the final boundary: `base` recursively projects the base arm, while `left`
    * and `right` concatenate their nested `left` and `right` arms so neither
    * side's content is silently dropped.
    */
  def unapply[Element](
      result: MergeResult[Element]
  ): Option[(Seq[Element], Seq[Element], Seq[Element])] =
    Option.when(result.isConflicted && !result.hasConvergences)(
      (
        result.segments.flatMap {
          case MergeResult.Segment.Resolved(elements)     => elements
          case MergeResult.Segment.Conflicted(base, _, _) => projectBase(base)
          case MergeResult.Segment.Convergence(_)         =>
            throw AssertionError(
              "Unexpected Convergence segment in conflict-only unpicking."
            )
        },
        result.segments.flatMap {
          case MergeResult.Segment.Resolved(elements)     => elements
          case MergeResult.Segment.Conflicted(_, left, _) =>
            flattenNestedConflictSide(left)
          case MergeResult.Segment.Convergence(_) =>
            throw AssertionError(
              "Unexpected Convergence segment in conflict-only unpicking."
            )
        },
        result.segments.flatMap {
          case MergeResult.Segment.Resolved(elements)      => elements
          case MergeResult.Segment.Conflicted(_, _, right) =>
            flattenNestedConflictSide(right)
          case MergeResult.Segment.Convergence(_) =>
            throw AssertionError(
              "Unexpected Convergence segment in conflict-only unpicking."
            )
        }
      )
    )
  end unapply
end MergedWithConflicts

object MergedWithConvergences:
  private def renderUnconflicted[Element](
      result: MergeResult[Element],
      preceding: Seq[Element]
  )(using format: ConvergenceFormat[Element]): Vector[Element] =
    result.segments.foldLeft(Vector.empty[Element]) {
      case (acc, MergeResult.Segment.Resolved(elements)) =>
        acc ++ elements
      case (acc, MergeResult.Segment.Convergence(alternatives)) =>
        val renderedAlternatives = alternatives.map { alt =>
          renderUnconflicted(alt, Seq.empty) -> alt.isEmpty
        }
        val context = if acc.nonEmpty then acc else preceding
        acc ++ format.formatConvergence(renderedAlternatives, context)
      case (_, MergeResult.Segment.Conflicted(_, _, _)) =>
        throw AssertionError(
          "Unexpected Conflicted segment in convergence-only unpicking."
        )
    }

  /** Unpicks an unconflicted [[MergeResult]] containing one or more
    * [[MergeResult.Segment.Convergence]] segments into a flat sequence with
    * provisional convergence markers.
    */
  def unapply[Element](result: MergeResult[Element])(using
      format: ConvergenceFormat[Element]
  ): Option[Seq[Element]] =
    Option.when(!result.isConflicted && result.hasConvergences)(
      renderUnconflicted(result, Seq.empty)
    )
end MergedWithConvergences

object MergedWithConflictsAndConvergences:
  private def projectBase[Element](
      result: MergeResult[Element],
      preceding: Seq[Element]
  )(using format: ConvergenceFormat[Element]): Vector[Element] =
    result.segments.foldLeft(Vector.empty[Element]) {
      case (acc, MergeResult.Segment.Resolved(elements)) =>
        acc ++ elements
      case (acc, MergeResult.Segment.Conflicted(base, _, _)) =>
        val context = if acc.nonEmpty then acc else preceding
        acc ++ projectBase(base, context)
      case (acc, MergeResult.Segment.Convergence(alternatives)) =>
        val renderedAlternatives = alternatives.map { alt =>
          projectBase(alt, Seq.empty) -> alt.isEmpty
        }
        val context = if acc.nonEmpty then acc else preceding
        acc ++ format.formatConvergence(renderedAlternatives, context)
    }

  private def flattenNestedConflictSide[Element](
      result: MergeResult[Element],
      preceding: Seq[Element]
  )(using format: ConvergenceFormat[Element]): Vector[Element] =
    result.segments.foldLeft(Vector.empty[Element]) {
      case (acc, MergeResult.Segment.Resolved(elements)) =>
        acc ++ elements
      case (acc, MergeResult.Segment.Conflicted(_, left, right)) =>
        val leftContext  = if acc.nonEmpty then acc else preceding
        val renderedLeft = flattenNestedConflictSide(left, leftContext)
        val rightContext =
          if renderedLeft.nonEmpty then renderedLeft else leftContext
        acc ++ renderedLeft ++ flattenNestedConflictSide(right, rightContext)
      case (acc, MergeResult.Segment.Convergence(alternatives)) =>
        val renderedAlternatives = alternatives.map { alt =>
          flattenNestedConflictSide(alt, Seq.empty) -> alt.isEmpty
        }
        val context = if acc.nonEmpty then acc else preceding
        acc ++ format.formatConvergence(renderedAlternatives, context)
    }

  private def projectTopLevelSide[Element](
      result: MergeResult[Element],
      preceding: Seq[Element],
      selectLeft: Boolean
  )(using format: ConvergenceFormat[Element]): Vector[Element] =
    result.segments.foldLeft(Vector.empty[Element]) {
      case (acc, MergeResult.Segment.Resolved(elements)) =>
        acc ++ elements
      case (acc, MergeResult.Segment.Conflicted(_, left, right)) =>
        val context = if acc.nonEmpty then acc else preceding
        val chosen  = if selectLeft then left else right
        acc ++ flattenNestedConflictSide(chosen, context)
      case (acc, MergeResult.Segment.Convergence(alternatives)) =>
        // At top level (outside any enclosing Conflicted arm), preserve each
        // alternative's left/right distinction so conflicts nested inside a
        // Convergence render cleanly inside their candidate block under diff3.
        val renderedAlternatives = alternatives.map { alt =>
          projectTopLevelSide(alt, Seq.empty, selectLeft) -> alt.isEmpty
        }
        val context = if acc.nonEmpty then acc else preceding
        acc ++ format.formatConvergence(renderedAlternatives, context)
    }

  /** Unpicks a [[MergeResult]] containing both conflicts and convergences into
    * flat `(base, left, right)` sequences for three-way tools such as Git,
    * rendering convergence blocks using provisional markers orthogonal to diff3
    * conflict markers so they nest cleanly inside or around conflict arms.
    */
  def unapply[Element](result: MergeResult[Element])(using
      format: ConvergenceFormat[Element]
  ): Option[(Seq[Element], Seq[Element], Seq[Element])] =
    Option.when(result.isConflicted && result.hasConvergences)(
      (
        projectBase(result, Seq.empty),
        projectTopLevelSide(result, Seq.empty, selectLeft = true),
        projectTopLevelSide(result, Seq.empty, selectLeft = false)
      )
    )
end MergedWithConflictsAndConvergences

object CoreMergeAlgebra:
  type MultiSidedMergeResult[Element] = MergeResult[MultiSided[Element]]
end CoreMergeAlgebra

class CoreMergeAlgebra[Element: Eq]
    extends MergeAlgebra[MultiSidedMergeResult, Element]:
  override def empty: MultiSidedMergeResult[Element] = MergeResult.empty

  override def preservation(
      result: MultiSidedMergeResult[Element],
      preservedBaseElement: Element,
      preservedElementOnLeft: Element,
      preservedElementOnRight: Element
  ): MultiSidedMergeResult[Element] =
    val preserved = MultiSided.Preserved(
      preservedBaseElement,
      preservedElementOnLeft,
      preservedElementOnRight
    )

    result.addResolved(preserved)
  end preservation

  override def leftInsertion(
      result: MultiSidedMergeResult[Element],
      insertedElement: Element
  ): MultiSidedMergeResult[Element] =
    val multiSided = MultiSided.Unique(insertedElement)

    result.addResolved(multiSided)
  end leftInsertion

  override def rightInsertion(
      result: MultiSidedMergeResult[Element],
      insertedElement: Element
  ): MultiSidedMergeResult[Element] =
    val multiSided = MultiSided.Unique(insertedElement)

    result.addResolved(multiSided)
  end rightInsertion

  override def coincidentInsertion(
      result: MultiSidedMergeResult[Element],
      insertedElementOnLeft: Element,
      insertedElementOnRight: Element
  ): MultiSidedMergeResult[Element] =
    val coincident =
      MultiSided.Coincident(insertedElementOnLeft, insertedElementOnRight)

    result.addResolved(coincident)
  end coincidentInsertion

  override def leftDeletion(
      result: MultiSidedMergeResult[Element],
      deletedBaseElement: Element,
      deletedRightElement: Element
  ): MultiSidedMergeResult[Element] = result

  override def rightDeletion(
      result: MultiSidedMergeResult[Element],
      deletedBaseElement: Element,
      deletedLeftElement: Element
  ): MultiSidedMergeResult[Element] = result

  override def coincidentDeletion(
      result: MultiSidedMergeResult[Element],
      deletedElement: Element
  ): MultiSidedMergeResult[Element] = result

  override def leftEdit(
      result: MultiSidedMergeResult[Element],
      editedBaseElement: Element,
      editedRightElement: Element,
      editElements: IndexedSeq[Element]
  ): MultiSidedMergeResult[Element] =
    val multiSided = editElements map MultiSided.Unique.apply

    result.addResolved(multiSided)
  end leftEdit

  override def rightEdit(
      result: MultiSidedMergeResult[Element],
      editedBaseElement: Element,
      editedLeftElement: Element,
      editElements: IndexedSeq[Element]
  ): MultiSidedMergeResult[Element] =
    val multiSided = editElements map MultiSided.Unique.apply

    result.addResolved(multiSided)
  end rightEdit

  override def coincidentEdit(
      result: MultiSidedMergeResult[Element],
      editedElement: Element,
      editElements: IndexedSeq[(Element, Element)]
  ): MultiSidedMergeResult[Element] =
    val coincident = editElements.map {
      case (leftEditElement, rightEditElement) =>
        MultiSided.Coincident(leftEditElement, rightEditElement)
    }

    result.addResolved(coincident)
  end coincidentEdit

  override def conflict(
      result: MultiSidedMergeResult[Element],
      editedElements: IndexedSeq[Element],
      leftEditElements: IndexedSeq[Element],
      rightEditElements: IndexedSeq[Element]
  ): MultiSidedMergeResult[Element] =
    val editedResolved = editedElements map MultiSided.Unique.apply
    val leftResolved   = leftEditElements map MultiSided.Unique.apply
    val rightResolved  = rightEditElements map MultiSided.Unique.apply

    result.addConflicted(editedResolved, leftResolved, rightResolved)
  end conflict
end CoreMergeAlgebra
