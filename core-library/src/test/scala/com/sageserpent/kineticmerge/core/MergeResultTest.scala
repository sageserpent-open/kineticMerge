package com.sageserpent.kineticmerge.core

import cats.Traverse
import com.sageserpent.americium.Trials
import com.sageserpent.americium.Trials.api as trialsApi
import com.sageserpent.americium.junit5.{DynamicTests, given}
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.MergeResultTest.{
  nestedMergeResultTrials,
  nonEmptyClumps
}
import org.junit.jupiter.api.{Test, TestFactory}

class MergeResultTest:
  // Whatever is done to a side via mapping, filtering or flat-mapping should be
  // equivalent to the same operation applied to a merge result.

  @TestFactory
  def addingOnlyResolvedElementsYieldsThemViaTheFullyMergedPattern()
      : DynamicTests =
    (for
      elements <- trialsApi.integers(0, 20).lists
      clumps   <- elements.nonEmptyClumps
    yield (elements, clumps))
      .withLimit(1000)
      .dynamicTests { (elements, clumps) =>
        assert(clumps.forall(_.nonEmpty))

        val mergeResult = clumps.foldLeft(MergeResult.empty[Int]) {
          case (partialResult, List(singleton)) =>
            partialResult.addResolved(singleton)
          case (partialResult, multiple) => partialResult.addResolved(multiple)
        }

        val FullyMerged(recoveredElements) = mergeResult: @unchecked

        assert(recoveredElements == elements)
      }
  end addingOnlyResolvedElementsYieldsThemViaTheFullyMergedPattern

  @TestFactory
  def addingTheLeftElementsOfAConflictedMergeYieldsThemViaTheMergedWithConflictsPattern()
      : DynamicTests =
    (for
      elements                       <- trialsApi.integers(0, 20).lists
      clumps                         <- elements.nonEmptyClumps
      potentiallyConflictingElements <- trialsApi
        .alternate(
          trialsApi.only(None),
          (trialsApi
            .integers(0, 20)
            .lists and trialsApi.integers(0, 20).lists).trials.map(Some.apply)
        )
        .listsOfSize(clumps.size)
        .filter(_.exists(_.nonEmpty))
    yield (elements, clumps.zip(potentiallyConflictingElements)))
      .withLimit(1000)
      .dynamicTests { (elements, clumpsWithPotentialConflicts) =>
        clumpsWithPotentialConflicts.foreach {
          case (left, Some((base, right)))
              if base == left || base == right || left == right =>
            // When building up a `MergeResult`, it is a precondition that any
            // conflicts should be genuine.
            Trials.reject()
          case _ =>
        }

        val mergeResult =
          clumpsWithPotentialConflicts.foldLeft(MergeResult.empty[Int]) {
            case (partialResult, (List(singleton), None)) =>
              partialResult.addResolved(singleton)
            case (partialResult, (multiple, None)) =>
              partialResult.addResolved(multiple)
            case (partialResult, (left, Some((base, right)))) =>
              partialResult.addConflicted(base, left, right)
          }

        val MergedWithConflicts(_, recoveredLeftElements, _) =
          mergeResult: @unchecked

        assert(recoveredLeftElements == elements)
      }

  @TestFactory
  def addingTheRightElementsOfAConflictedMergeYieldsThemViaTheMergedWithConflictsPattern()
      : DynamicTests =
    (for
      elements                       <- trialsApi.integers(0, 20).lists
      clumps                         <- elements.nonEmptyClumps
      potentiallyConflictingElements <- trialsApi
        .alternate(
          trialsApi.only(None),
          (trialsApi
            .integers(0, 20)
            .lists and trialsApi.integers(0, 20).lists).trials.map(Some.apply)
        )
        .listsOfSize(clumps.size)
        .filter(_.exists(_.nonEmpty))
    yield (elements, potentiallyConflictingElements.zip(clumps)))
      .withLimit(1000)
      .dynamicTests { (elements, clumpsWithPotentialConflicts) =>
        clumpsWithPotentialConflicts.foreach {
          case (Some((base, left)), right)
              if base == left || base == right || left == right =>
            // When building up a `MergeResult`, it is a precondition that any
            // conflicts should be genuine.
            Trials.reject()
          case _ =>
        }

        val mergeResult =
          clumpsWithPotentialConflicts.foldLeft(MergeResult.empty[Int]) {
            case (partialResult, (None, List(singleton))) =>
              partialResult.addResolved(singleton)
            case (partialResult, (None, multiple)) =>
              partialResult.addResolved(multiple)
            case (partialResult, (Some((base, left)), right)) =>
              partialResult.addConflicted(base, left, right)
          }

        val MergedWithConflicts(_, _, recoveredRightElements) =
          mergeResult: @unchecked

        assert(recoveredRightElements == elements)
      }

  @TestFactory
  def addingTheBaseElementsOfAConflictedMergeYieldsThemViaTheMergedWithConflictsPattern()
      : DynamicTests =
    (for
      elements                       <- trialsApi.integers(0, 20).lists
      clumps                         <- elements.nonEmptyClumps
      potentiallyConflictingElements <- trialsApi
        .alternate(
          trialsApi.only(None),
          (trialsApi
            .integers(0, 20)
            .lists and trialsApi.integers(0, 20).lists).trials.map(Some.apply)
        )
        .listsOfSize(clumps.size)
        .filter(_.exists(_.nonEmpty))
    yield (elements, clumps.zip(potentiallyConflictingElements)))
      .withLimit(1000)
      .dynamicTests { (elements, clumpsWithPotentialConflicts) =>
        clumpsWithPotentialConflicts.foreach {
          case (base, Some((left, right)))
              if base == left || base == right || left == right =>
            // When building up a `MergeResult`, it is a precondition that any
            // conflicts should be genuine.
            Trials.reject()
          case _ =>
        }

        val mergeResult =
          clumpsWithPotentialConflicts.foldLeft(MergeResult.empty[Int]) {
            case (partialResult, (List(singleton), None)) =>
              partialResult.addResolved(singleton)
            case (partialResult, (multiple, None)) =>
              partialResult.addResolved(multiple)
            case (partialResult, (base, Some((left, right)))) =>
              partialResult.addConflicted(base, left, right)
          }

        val MergedWithConflicts(recoveredBaseElements, _, _) =
          mergeResult: @unchecked

        assert(recoveredBaseElements == elements)
      }

  @TestFactory
  def localisationOfConflicts(): DynamicTests =
    (for sequencesOfResolvedRunsAlternatingWithConflictsInPairs <- trialsApi
        .integers(0, 20)
        .lists
        .flatMap(_.nonEmptyClumps)
        .flatMap(resolvedRuns =>
          (trialsApi.integers(0, 20).lists and trialsApi
            .integers(0, 20)
            .lists and trialsApi.integers(0, 20).lists).trials
            .filter { case (base, left, right) =>
              base != left && base != right && left != right
            }
            .listsOfSize(resolvedRuns.size)
            .map(resolvedRuns zip _)
        )
    yield sequencesOfResolvedRunsAlternatingWithConflictsInPairs)
      .withLimit(1000)
      .dynamicTests { resolvedRunsAlternatingWithConflictsInPairs =>
        val mergeResult = resolvedRunsAlternatingWithConflictsInPairs.foldLeft(
          MergeResult.empty[Int]
        ) { case (partialResult, (resolvedRun, (base, left, right))) =>
          partialResult
            .addResolved(resolvedRun)
            .addConflicted(base, left, right)
        }

        // As the resolved runs and conflicts alternate, there is no possibility
        // of coalescence of either. So each pair should contribute a resolved
        // and a conflicted segment...

        assert(
          resolvedRunsAlternatingWithConflictsInPairs.size == mergeResult.segments
            .count {
              case MergeResult.Segment.Resolved(_)         => true
              case MergeResult.Segment.Conflicted(_, _, _) => false
            }
        )

        assert(
          resolvedRunsAlternatingWithConflictsInPairs.size == mergeResult.segments
            .count {
              case MergeResult.Segment.Resolved(_)         => false
              case MergeResult.Segment.Conflicted(_, _, _) => true
            }
        )
      }

  @TestFactory
  def preservationOfLocalisedConflicts(): DynamicTests =
    (for sequencesOfResolvedRunsAlternatingWithConflictsInPairs <- trialsApi
        .integers(0, 20)
        .lists
        .flatMap(_.nonEmptyClumps)
        .flatMap(resolvedRuns =>
          (trialsApi.integers(0, 20).lists and trialsApi
            .integers(0, 20)
            .lists and trialsApi.integers(0, 20).lists).trials
            .filter { case (base, left, right) =>
              base != left && base != right && left != right
            }
            .listsOfSize(resolvedRuns.size)
            .map(resolvedRuns zip _)
        )
    yield sequencesOfResolvedRunsAlternatingWithConflictsInPairs)
      .withLimit(1000)
      .dynamicTests { resolvedRunsAlternatingWithConflictsInPairs =>
        val mergeResult = resolvedRunsAlternatingWithConflictsInPairs.foldLeft(
          MergeResult.empty[Int]
        ) { case (partialResult, (resolvedRun, (base, left, right))) =>
          partialResult
            .addResolved(resolvedRun)
            .addConflicted(base, left, right)
        }

        // As the resolved runs and conflicts alternate, there is no possibility
        // of coalescence of either in the initial merge result. Each pair
        // should contribute a resolved and a conflicted segment. This pairing
        // of segments should be preserved when transforming via a lossless
        // round trip.

        {
          // Use the direct API to round-trip...

          val mergeResultSharingSameConflictLocalisation =
            mergeResult
              .innerFlatMap(element => Seq(2 * element, 1 + 2 * element))

          val roundTrippedMergeResultSharingSameConflictLocalisation =
            mergeResultSharingSameConflictLocalisation
              .filter(1 == _ % 2)
              .map(_ / 2)

          assert(
            mergeResult.segments == roundTrippedMergeResultSharingSameConflictLocalisation.segments
          )
        }

        {
          // Use the accumulating API to round-trip...

          val (_, mergeResultSharingSameConflictLocalisation) =
            mergeResult.innerFlatMapAccumulate(())((state, element) =>
              state -> Seq(2 * element, 1 + 2 * element)
            )

          val (_, roundTrippedMergeResultSharingSameConflictLocalisation) =
            mergeResultSharingSameConflictLocalisation.innerFlatMapAccumulate(
              ()
            )((state, element) =>
              state -> Seq(element).filter(1 == _ % 2).map(_ / 2)
            )

          assert(
            mergeResult.segments == roundTrippedMergeResultSharingSameConflictLocalisation.segments
          )
        }
      }

  @Test
  def emptyMergeResultIsNotConflictedAndMatchesFullyMerged(): Unit =
    val empty = MergeResult.empty[Int]

    assert(!empty.isConflicted)
    assert(empty.nestingDepth == 0)
    assert(FullyMerged.unapply(empty).contains(Seq.empty))
    assert(MergedWithConflicts.unapply(empty).isEmpty)
  end emptyMergeResultIsNotConflictedAndMatchesFullyMerged

  @Test
  def structuralNestingPreservesInnerConflictsAndDefersFlatteningToUnapply()
      : Unit =
    val innerBaseConflict =
      MergeResult.empty[Int].addConflicted(Seq(1), Seq(2), Seq(3))
    val innerLeftConflict =
      MergeResult
        .of(10)
        .addConflicted(Seq(11), Seq(12), Seq(13))
        .addResolved(14)
    val innerRightConflict =
      MergeResult.empty[Int].addConflicted(Seq(20), Seq(21), Seq(22))

    val nested =
      MergeResult
        .of(0)
        .addConflicted(
          base = innerBaseConflict,
          left = innerLeftConflict,
          right = innerRightConflict
        )
        .addResolved(99)

    assert(nested.isConflicted)
    assert(nested.nestingDepth == 2)
    assert(FullyMerged.unapply(nested).isEmpty)

    // Unpicking at the boundary projects `base` recursively via its base arm,
    // while concatenating `left` and `right` of inner conflicts on the outer
    // `left` and `right` arms so no side's content is dropped.
    val MergedWithConflicts(base, left, right) = nested: @unchecked
    assert(base == Seq(0, 1, 99))
    assert(left == Seq(0, 10, 12, 13, 14, 99))
    assert(right == Seq(0, 21, 22, 99))
  end structuralNestingPreservesInnerConflictsAndDefersFlatteningToUnapply

  @Test
  def flatMapInlinesConflictsInResolvedSegmentsAndNestsConflictsInConflictedArms()
      : Unit =
    val spliceConflict =
      MergeResult.empty[Int].addConflicted(Seq(100), Seq(200), Seq(300))

    val resolvedWithSplice =
      MergeResult.of(1, 2, 3).flatMap {
        case 2     => spliceConflict
        case other => MergeResult.of(other)
      }

    // Conflict emerging inside a Resolved segment inlines at depth 1.
    assert(resolvedWithSplice.nestingDepth == 1)
    assert(
      resolvedWithSplice.segments == Vector(
        MergeResult.Segment.Resolved(Vector(1)),
        MergeResult.Segment.Conflicted(
          MergeResult.of(100),
          MergeResult.of(200),
          MergeResult.of(300)
        ),
        MergeResult.Segment.Resolved(Vector(3))
      )
    )

    val outerConflict =
      MergeResult.empty[Int].addConflicted(Seq(1), Seq(2), Seq(3))

    val nestedWithSplice = outerConflict.flatMap {
      case 2     => spliceConflict
      case other => MergeResult.of(other)
    }

    // Conflict emerging inside a Conflicted arm remains structurally nested.
    assert(nestedWithSplice.nestingDepth == 2)
    assert(
      nestedWithSplice.segments == Vector(
        MergeResult.Segment.Conflicted(
          base = MergeResult.of(1),
          left = spliceConflict,
          right = MergeResult.of(3)
        )
      )
    )
  end flatMapInlinesConflictsInResolvedSegmentsAndNestsConflictsInConflictedArms

  @Test
  def resolvingAnOuterConflictPromotesNestedConflictsUpOneLevel(): Unit =
    val innerConflict =
      MergeResult
        .of(10)
        .addConflicted(Seq(11), Seq(12), Seq(13))
        .addResolved(14)

    val nested = MergeResult
      .of(1)
      .addConflicted(
        base = MergeResult.of(2),
        left = innerConflict,
        right = MergeResult.of(2, 99)
      )
      .addResolved(3)

    assert(nested.nestingDepth == 2)

    // Filtering out 99 makes base == right == Seq(2), so the outer conflict
    // resolves to `left` (innerConflict), promoting its segments up to depth 1
    // and coalescing the leading/trailing resolved runs with 1 and 3.
    val promoted = nested.filter(_ != 99)

    assert(promoted.nestingDepth == 1)
    assert(
      promoted.segments == Vector(
        MergeResult.Segment.Resolved(Vector(1, 10)),
        MergeResult.Segment.Conflicted(
          MergeResult.of(11),
          MergeResult.of(12),
          MergeResult.of(13)
        ),
        MergeResult.Segment.Resolved(Vector(14, 3))
      )
    )
  end resolvingAnOuterConflictPromotesNestedConflictsUpOneLevel

  @TestFactory
  def monadLawsAndExtractorComplementarityForNestedMergeResults()
      : DynamicTests =
    (for
      nested <- nestedMergeResultTrials(maxDepth = 2)
      seed   <- trialsApi.integers(0, 10)
    yield (nested, seed))
      .withLimit(500)
      .dynamicTests { (nested, seed) =>
        val f: Int => MergeResult[Int] = x =>
          if x % 4 == 0 then
            MergeResult.empty[Int].addConflicted(Seq(x), Seq(x + 1), Seq(x + 2))
          else if x % 4 == 1 then MergeResult.empty[Int]
          else if x % 4 == 2 then
            MergeResult.fromConvergence(
              Seq(MergeResult.of(x), MergeResult.of(x + 20))
            )
          else MergeResult.of(x, x + 10)

        val g: Int => MergeResult[Int] = x =>
          if x % 3 == 0 then MergeResult.of(x * 2)
          else if x % 3 == 1 then
            MergeResult
              .empty[Int]
              .addConflicted(Seq.empty, Seq(x), Seq(x + 100))
          else
            MergeResult.fromConvergence(
              Seq(MergeResult.empty[Int], MergeResult.of(x + 50))
            )

        given ConvergenceFormat[Int] with
          override def lineBreakIfNeededAfter(precedingElement: Int): Seq[Int] =
            Seq.empty
          override def candidateHeader(
              candidateNumber: Int,
              totalCandidates: Int,
              isEmptyAlternative: Boolean
          ): Seq[Int] =
            Seq(if candidateNumber == 1 then -1000 else -1001)
          override def convergenceFooter: Seq[Int] = Seq(-1002)
        end given

        // Left identity
        assert(MergeResult.of(seed).flatMap(f) == f(seed))
        // Right identity
        assert(nested.flatMap(MergeResult.of(_)) == nested)
        // Associativity
        assert(
          nested.flatMap(f).flatMap(g) == nested.flatMap(x => f(x).flatMap(g))
        )
        // Lossless flatten agrees with flatMap(identity)
        assert(nested.map(f).flatten == nested.flatMap(f))
        // Raw extractors refuse to match results containing convergences;
        // `inlineConvergences` removes all convergences so `FullyMerged` and
        // `MergedWithConflicts` strictly partition the result.
        assert(FullyMerged.unapply(nested).isDefined == nested.isFullyMerged)
        assert(
          MergedWithConflicts.unapply(nested).isDefined ==
            (nested.isConflicted && !nested.hasConvergences)
        )
        val inlined = nested.inlineConvergences
        assert(!inlined.hasConvergences)
        assert(inlined.isConflicted == nested.isConflicted)
        val inlinedFullyMerged = FullyMerged.unapply(inlined).isDefined
        val inlinedConflicted  = MergedWithConflicts.unapply(inlined).isDefined
        assert(inlinedFullyMerged ^ inlinedConflicted)
        assert(inlinedConflicted == nested.isConflicted)
      }
  end monadLawsAndExtractorComplementarityForNestedMergeResults

  @TestFactory
  def flatMapAccumulatePreservesNestedStructureAndCombinesSemigroupState()
      : DynamicTests =
    nestedMergeResultTrials(maxDepth = 2)
      .withLimit(500)
      .dynamicTests { nested =>
        val (seenElements, doubled) =
          nested.flatMapAccumulate(Set.empty[Int]) { (seen, element) =>
            (seen + element) -> MergeResult.of(2 * element, 1 + 2 * element)
          }

        val (_, roundTripped) =
          doubled.innerFlatMapAccumulate(Set.empty[Int]) { (seen, element) =>
            (seen + element) -> Seq(element).filter(1 == _ % 2).map(_ / 2)
          }

        assert(nested.segments == roundTripped.segments)

        // Every element appearing anywhere in `nested` must have been collected
        // into `seenElements` via Semigroup set union across all nested arms.
        def allElements(mr: MergeResult[Int]): Set[Int] =
          mr.segments.foldLeft(Set.empty[Int]) {
            case (acc, MergeResult.Segment.Resolved(els))       => acc ++ els
            case (acc, MergeResult.Segment.Conflicted(b, l, r)) =>
              acc ++ allElements(b) ++ allElements(l) ++ allElements(r)
            case (acc, MergeResult.Segment.Convergence(alts)) =>
              alts.foldLeft(acc)((a, alt) => a ++ allElements(alt))
          }

        assert(seenElements == allElements(nested))
      }
  end flatMapAccumulatePreservesNestedStructureAndCombinesSemigroupState

  @Test
  def reconcileAdjacentHandlesIntraSegmentAndCrossBoundaryPairs(): Unit =
    // Pair (10, 20) combines to 30; (30, 40) chains to 70.
    val combine: PartialFunction[(Int, Int), Seq[Int]] = {
      case (10, 20) => Seq(30)
      case (30, 40) => Seq(70)
    }

    // 1. Intra-segment combining & chaining.
    assert(
      MergeResult.of(1, 10, 20, 40, 2).reconcileAdjacent(combine) ==
        MergeResult.of(1, 70, 2)
    )

    // 2. Forward boundary: Resolved([1, 10]) ++ Conflicted([5], [20, 6], [7])
    // Only 10 is pushed into the conflict; 1 remains in Resolved.
    val forward = MergeResult
      .of(1, 10)
      .addConflicted(Seq(5), Seq(20, 6), Seq(7))
    assert(
      forward.reconcileAdjacent(combine) ==
        MergeResult
          .of(1)
          .addConflicted(Seq(10, 5), Seq(30, 6), Seq(10, 7))
    )

    // 3. Forward boundary with no matching pair: nothing is pushed into
    // conflict.
    val forwardNoMatch = MergeResult
      .of(1, 10)
      .addConflicted(Seq(5), Seq(6), Seq(7))
    assert(forwardNoMatch.reconcileAdjacent(combine) == forwardNoMatch)

    // 4. Backward boundary: Conflicted([5], [6, 10], [7]) ++ Resolved([20, 2])
    // Only 20 is pushed into the conflict; 2 remains in Resolved.
    val backward = MergeResult
      .empty[Int]
      .addConflicted(Seq(5), Seq(6, 10), Seq(7))
      .addResolved(Seq(20, 2))
    assert(
      backward.reconcileAdjacent(combine) ==
        MergeResult
          .empty[Int]
          .addConflicted(Seq(5, 20), Seq(6, 30), Seq(7, 20))
          .addResolved(2)
    )

    // 5. Empty-arm pass-through: Resolved([1, 10]) ++ Conflicted([], [8], [9])
    // ++ Resolved([20, 2])
    // On the empty base arm, 10 and 20 meet and combine to 30; 1 and 2 stay
    // outside!
    val emptyArm = MergeResult
      .of(1, 10)
      .addConflicted(Seq.empty, Seq(8), Seq(9))
      .addResolved(Seq(20, 2))
    assert(
      emptyArm.reconcileAdjacent(combine) ==
        MergeResult
          .of(1)
          .addConflicted(Seq(30), Seq(10, 8, 20), Seq(10, 9, 20))
          .addResolved(2)
    )

    // 6. Nested conflict boundary: inner conflict inside left arm reconciles
    // too.
    val nestedBoundary = MergeResult
      .of(1, 10)
      .addConflicted(
        base = MergeResult.of(5),
        left = MergeResult.empty[Int].addConflicted(Seq(20), Seq(6), Seq(7)),
        right = MergeResult.of(8)
      )
    val reconciledNested = nestedBoundary.reconcileAdjacent(combine)
    assert(reconciledNested.nestingDepth == 2)
    assert(
      reconciledNested == MergeResult
        .of(1)
        .addConflicted(
          base = MergeResult.of(10, 5),
          left = MergeResult
            .empty[Int]
            .addConflicted(Seq(30), Seq(10, 6), Seq(10, 7)),
          right = MergeResult.of(10, 8)
        )
    )

    // 7. Forward/backward and empty-alternative pass-through across
    // Convergence.
    val convForward = MergeResult
      .of(1, 10)
      .addConvergence(Seq(MergeResult.of(20, 6), MergeResult.of(7)))
    assert(
      convForward.reconcileAdjacent(combine) ==
        MergeResult
          .of(1)
          .addConvergence(Seq(MergeResult.of(30, 6), MergeResult.of(10, 7)))
    )

    val convEmptyAlt = MergeResult
      .of(1, 10)
      .addConvergence(Seq(MergeResult.empty[Int], MergeResult.of(8)))
      .addResolved(Seq(20, 2))
    assert(
      convEmptyAlt.reconcileAdjacent(combine) ==
        MergeResult
          .of(1)
          .addConvergence(Seq(MergeResult.of(30), MergeResult.of(10, 8, 20)))
          .addResolved(2)
    )
  end reconcileAdjacentHandlesIntraSegmentAndCrossBoundaryPairs

  @Test
  def convergenceSegmentsDoNotCoalesceAndAutoResolveWhenAlternativesCollapse()
      : Unit =
    val conv1 = MergeResult.fromConvergence(
      Seq(MergeResult.of(1), MergeResult.empty[Int])
    )
    val conv2 = MergeResult.fromConvergence(
      Seq(MergeResult.of(2), MergeResult.of(3))
    )
    val conflict = MergeResult.fromConflict(
      MergeResult.of(10),
      MergeResult.of(20),
      MergeResult.of(30)
    )

    // Adjacent Convergence segments stay distinct and do not coalesce.
    val paired = conv1 ++ conv2
    assert(paired.segments.size == 2)
    assert(!paired.isConflicted)
    assert(paired.hasConvergences)
    assert(!paired.isFullyMerged)

    // Convergence can sit directly next to Conflicted on either side.
    val mixed = conv1 ++ conflict ++ conv2
    assert(mixed.segments.size == 3)
    assert(mixed.isConflicted)
    assert(mixed.hasConvergences)

    // Filtering out the distinguishing elements collapses the Convergence
    // cleanly.
    val collapsed = conv1.filter(_ != 1)
    assert(collapsed.isEmpty)
    assert(collapsed.isFullyMerged)

    // Order-independent Eq and consistent Ordering on Convergence.
    val reordered = MergeResult.fromConvergence(
      Seq(MergeResult.of(3), MergeResult.of(2))
    )
    assert(cats.Eq[MergeResult[Int]].eqv(conv2, reordered))
    assert(Ordering[MergeResult[Int]].compare(conv2, reordered) == 0)

    // fuseWith matches reordered alternatives via canonical SortedSet order.
    val fused = conv2.fuseWith(reordered)((a, b) => Option.when(a == b)(a))
    assert(fused.isDefined)
    assert(cats.Eq[MergeResult[Int]].eqv(fused.get, conv2))

    // Content-first MultiSided ordering ensures cross-constructor fusion aligns
    // alternatives in lockstep even when constructor tags are flipped between
    // the two convergences.
    val msConv1 = MergeResult.fromConvergence(
      Seq(
        MergeResult.of[MultiSided[String]](MultiSided.Unique("beta")),
        MergeResult.of[MultiSided[String]](
          MultiSided.Preserved("alpha", "alpha", "alpha")
        )
      )
    )
    val msConv2 = MergeResult.fromConvergence(
      Seq(
        MergeResult.of[MultiSided[String]](MultiSided.Unique("alpha")),
        MergeResult.of[MultiSided[String]](
          MultiSided.Preserved("beta", "beta", "beta")
        )
      )
    )
    val fusedMultiSided = msConv1.fuseWith(msConv2) { (first, second) =>
      def rep(ms: MultiSided[String]): String = ms match
        case MultiSided.Unique(s)          => s
        case MultiSided.Coincident(l, _)   => l
        case MultiSided.Preserved(b, _, _) => b
      Option.when(rep(first) == rep(second)) {
        (first, second) match
          case (p: MultiSided.Preserved[String], _) => p
          case (_, p: MultiSided.Preserved[String]) => p
          case _                                    => first
      }
    }
    assert(fusedMultiSided.isDefined)
    val expectedFusedMultiSided = MergeResult.fromConvergence(
      Seq(
        MergeResult.of[MultiSided[String]](
          MultiSided.Preserved("alpha", "alpha", "alpha")
        ),
        MergeResult.of[MultiSided[String]](
          MultiSided.Preserved("beta", "beta", "beta")
        )
      )
    )
    assert(
      cats
        .Eq[MergeResult[MultiSided[String]]]
        .eqv(fusedMultiSided.get, expectedFusedMultiSided)
    )
  end convergenceSegmentsDoNotCoalesceAndAutoResolveWhenAlternativesCollapse

  @Test
  def multiSidedOrderDistinguishesDifferentConstructorsWithEqualContent()
      : Unit =
    val unique: MultiSided[String]     = MultiSided.Unique("same")
    val coincident: MultiSided[String] = MultiSided.Coincident("same", "same")
    val preserved: MultiSided[String]  =
      MultiSided.Preserved("same", "same", "same")

    val order = cats.Order[MultiSided[String]]

    assert(order.compare(unique, coincident) < 0)
    assert(order.compare(coincident, preserved) < 0)
    assert(order.compare(unique, preserved) < 0)

    assert(order.compare(coincident, unique) > 0)
    assert(order.compare(preserved, coincident) > 0)
    assert(order.compare(preserved, unique) > 0)

    assert(order.compare(unique, unique) == 0)
    assert(order.compare(coincident, coincident) == 0)
    assert(order.compare(preserved, preserved) == 0)

    val convergence = MergeResult.fromConvergence(
      Seq(
        MergeResult.of(preserved),
        MergeResult.of(unique),
        MergeResult.of(coincident)
      )
    )
    assert(convergence.hasConvergences)
    val Seq(MergeResult.Segment.Convergence(alternatives)) =
      convergence.segments: @unchecked
    assert(alternatives.size == 3)
  end multiSidedOrderDistinguishesDifferentConstructorsWithEqualContent

  @Test
  def reconcileAdjacentRespectsNonNullableConvergenceAndEmptyCollapsedNeighbors()
      : Unit =
    val combine: PartialFunction[(Int, Int), Seq[Int]] = { case (10, 20) =>
      Seq(30)
    }

    // A non-nullable Convergence must block lookahead reconciliation from the
    // preceding Resolved segment into the trailing Resolved segment.
    val nonNullable = MergeResult
      .of(1, 10)
      .addConvergence(Seq(MergeResult.of(7), MergeResult.of(8)))
      .addResolved(Seq(20, 2))
    assert(nonNullable.reconcileAdjacent(combine) == nonNullable)

    val cancel: PartialFunction[(Int, Int), Seq[Int]] = {
      case (a, b) if a + b == 0 => Seq.empty
    }
    val conv1 =
      MergeResult.fromConvergence(Seq(MergeResult.of(1), MergeResult.of(2)))
    val conv2 =
      MergeResult.fromConvergence(Seq(MergeResult.of(3), MergeResult.of(4)))

    // Resolved segment collapsing to empty immediately before a Convergence.
    assert((MergeResult.of(5, -5) ++ conv1).reconcileAdjacent(cancel) == conv1)
    assert(
      (conv2 ++ MergeResult.of(5, -5) ++ conv1)
        .reconcileAdjacent(cancel) == (conv2 ++ conv1)
    )

    // Resolved segment collapsing to empty immediately after a Convergence.
    assert((conv1 ++ MergeResult.of(5, -5)).reconcileAdjacent(cancel) == conv1)
    assert(
      (conv1 ++ MergeResult.of(5, -5) ++ MergeResult.of(9))
        .reconcileAdjacent(cancel) == (conv1 ++ MergeResult.of(9))
    )
  end reconcileAdjacentRespectsNonNullableConvergenceAndEmptyCollapsedNeighbors

  @Test
  def fromConvergenceEmptyAndNestingDepthOnAsymmetricAlternatives(): Unit =
    assert(
      MergeResult.fromConvergence(Seq.empty[MergeResult[Int]]) ==
        MergeResult.empty[Int]
    )

    val flatConv =
      MergeResult.fromConvergence(Seq(MergeResult.of(1), MergeResult.of(2)))
    assert(flatConv.nestingDepth == 1)

    val asymmetricConv = MergeResult.fromConvergence(
      Seq(
        MergeResult.of(1),
        MergeResult.fromConflict(
          MergeResult.of(2),
          MergeResult.of(3),
          MergeResult.of(4)
        )
      )
    )
    assert(asymmetricConv.nestingDepth == 2)

    val deeperConv =
      MergeResult.fromConvergence(Seq(MergeResult.of(0), asymmetricConv))
    assert(deeperConv.nestingDepth == 3)
  end fromConvergenceEmptyAndNestingDepthOnAsymmetricAlternatives

  @Test
  def tokenConvergenceFormatRendersStandaloneAndNestedProvisionalMarkers()
      : Unit =
    given cats.Order[Token]            = Token.comparison
    def tk(s: String): Vector[Token]   = Token.tokens(s).get
    def textOf(ts: Seq[Token]): String = ts.map(_.text).mkString

    // 1. Standalone convergence with a migrated deletion alternative (empty
    // sorts first under canonical SortedSet ordering so deletions stand out).
    val standalone = MergeResult
      .fromSeq(tk("Jam\n"))
      .addConvergence(
        Seq(MergeResult.fromSeq(tk("Ancre\n")), MergeResult.empty)
      )
      .addResolved(tk("Marmalade\n"))

    assert(!standalone.isConflicted)
    assert(standalone.hasConvergences)
    val FullyMerged(renderedStandalone) =
      standalone.inlineConvergences: @unchecked
    assert(
      textOf(renderedStandalone) ==
        """Jam
          |{{{{{{{ convergence (candidate 1 of 2) (deletion)
          |~~~~~~~ candidate 2 of 2
          |Ancre
          |}}}}}}} convergence
          |Marmalade
          |""".stripMargin
    )

    // 2. Mid-line convergence inserts newlines so marker lines start at col 0.
    val midLine = MergeResult
      .fromSeq(tk("foo "))
      .addConvergence(
        Seq(MergeResult.fromSeq(tk("bar ")), MergeResult.fromSeq(tk("baz ")))
      )
      .addResolved(tk("qux\n"))

    val FullyMerged(renderedMidLine) = midLine.inlineConvergences: @unchecked
    assert(
      textOf(renderedMidLine) ==
        """foo 
          |{{{{{{{ convergence (candidate 1 of 2)
          |bar 
          |~~~~~~~ candidate 2 of 2
          |baz 
          |}}}}}}} convergence
          |qux
          |""".stripMargin
    )

    // 3. Conflicted nested inside a top-level Convergence keeps identical
    // marker headers across base/left/right and preserves left vs right arms.
    val conflictInConvergence = MergeResult.fromConvergence(
      Seq(
        MergeResult.fromSeq(tk("Bleh\n")),
        MergeResult.fromConflict(
          MergeResult.empty,
          MergeResult.fromSeq(tk("Bleh\n")),
          MergeResult.fromSeq(tk("The\n"))
        )
      )
    )
    assert(conflictInConvergence.isConflicted)
    assert(conflictInConvergence.hasConvergences)
    val MergedWithConflicts(cicBase, cicLeft, cicRight) =
      conflictInConvergence.inlineConvergences: @unchecked
    assert(
      textOf(cicBase) ==
        """{{{{{{{ convergence (candidate 1 of 2)
          |Bleh
          |~~~~~~~ candidate 2 of 2
          |}}}}}}} convergence
          |""".stripMargin
    )
    assert(
      textOf(cicLeft) ==
        """{{{{{{{ convergence (candidate 1 of 2)
          |Bleh
          |~~~~~~~ candidate 2 of 2
          |Bleh
          |}}}}}}} convergence
          |""".stripMargin
    )
    assert(
      textOf(cicRight) ==
        """{{{{{{{ convergence (candidate 1 of 2)
          |Bleh
          |~~~~~~~ candidate 2 of 2
          |The
          |}}}}}}} convergence
          |""".stripMargin
    )

    // 4. Convergence nested inside a Conflicted arm stays orthogonal to diff3.
    val convergenceInConflict = MergeResult.fromConflict(
      base = MergeResult.fromSeq(tk("X\n")),
      left = MergeResult.fromConvergence(
        Seq(MergeResult.fromSeq(tk("L1\n")), MergeResult.fromSeq(tk("L2\n")))
      ),
      right = MergeResult.fromSeq(tk("R\n"))
    )
    assert(convergenceInConflict.isConflicted)
    assert(convergenceInConflict.hasConvergences)
    val MergedWithConflicts(incBase, incLeft, incRight) =
      convergenceInConflict.inlineConvergences: @unchecked
    assert(textOf(incBase) == "X\n")
    assert(
      textOf(incLeft) ==
        """{{{{{{{ convergence (candidate 1 of 2)
          |L1
          |~~~~~~~ candidate 2 of 2
          |L2
          |}}}}}}} convergence
          |""".stripMargin
    )
    assert(textOf(incRight) == "R\n")
  end tokenConvergenceFormatRendersStandaloneAndNestedProvisionalMarkers

  @Test
  def inlineConvergencesStartsMarkersAtColumnZeroAcrossMidLineConflictBoundaries()
      : Unit =
    given cats.Order[Token]            = Token.comparison
    def tk(s: String): Vector[Token]   = Token.tokens(s).get
    def textOf(ts: Seq[Token]): String = ts.map(_.text).mkString

    // 1. Mid-line Resolved immediately before a Conflicted whose arm starts
    // with a Convergence inserts a leading newline only in the converged arm.
    val midLineConflictArm = MergeResult
      .fromSeq(tk("prefix "))
      .addConflicted(
        base = MergeResult.fromSeq(tk("X\n")),
        left = MergeResult.fromConvergence(
          Seq(MergeResult.fromSeq(tk("L1\n")), MergeResult.fromSeq(tk("L2\n")))
        ),
        right = MergeResult.fromSeq(tk("R\n"))
      )
    val MergedWithConflicts(mlBase, mlLeft, mlRight) =
      midLineConflictArm.inlineConvergences: @unchecked
    assert(textOf(mlBase) == "prefix X\n")
    assert(
      textOf(mlLeft) ==
        """prefix 
          |{{{{{{{ convergence (candidate 1 of 2)
          |L1
          |~~~~~~~ candidate 2 of 2
          |L2
          |}}}}}}} convergence
          |""".stripMargin
    )
    assert(textOf(mlRight) == "prefix R\n")

    // 2. Doubly nested Conflicted after a mid-line Resolved propagates the
    // non-linebreak prefix down to the inner converged arm.
    val doublyNested = MergeResult
      .fromSeq(tk("prefix "))
      .addConflicted(
        base = MergeResult.fromSeq(tk("X\n")),
        left = MergeResult.fromConflict(
          base = MergeResult.fromSeq(tk("IB\n")),
          left = MergeResult.fromConvergence(
            Seq(
              MergeResult.fromSeq(tk("L1\n")),
              MergeResult.fromSeq(tk("L2\n"))
            )
          ),
          right = MergeResult.fromSeq(tk("IR\n"))
        ),
        right = MergeResult.fromSeq(tk("R\n"))
      )
    val MergedWithConflicts(dnBase, dnLeft, dnRight) =
      doublyNested.inlineConvergences: @unchecked
    assert(textOf(dnBase) == "prefix X\n")
    assert(
      textOf(dnLeft) ==
        """prefix 
          |{{{{{{{ convergence (candidate 1 of 2)
          |L1
          |~~~~~~~ candidate 2 of 2
          |L2
          |}}}}}}} convergence
          |IR
          |""".stripMargin
    )
    assert(textOf(dnRight) == "prefix R\n")

    // 3. Mid-line Resolved before a Conflicted with an empty arm immediately
    // preceding a Convergence breaks the line on both the empty and mid-line
    // arms without adding a redundant newline on the already-terminated arm.
    val emptyArmBeforeConvergence = MergeResult
      .fromSeq(tk("prefix "))
      .addConflicted(
        base = MergeResult.empty,
        left = MergeResult.fromSeq(tk("L ")),
        right = MergeResult.fromSeq(tk("R\n"))
      )
      .addConvergence(
        Seq(MergeResult.fromSeq(tk("C1\n")), MergeResult.fromSeq(tk("C2\n")))
      )
    val MergedWithConflicts(eaBase, eaLeft, eaRight) =
      emptyArmBeforeConvergence.inlineConvergences: @unchecked
    assert(
      textOf(eaBase) ==
        """prefix 
          |{{{{{{{ convergence (candidate 1 of 2)
          |C1
          |~~~~~~~ candidate 2 of 2
          |C2
          |}}}}}}} convergence
          |""".stripMargin
    )
    assert(
      textOf(eaLeft) ==
        """prefix L 
          |{{{{{{{ convergence (candidate 1 of 2)
          |C1
          |~~~~~~~ candidate 2 of 2
          |C2
          |}}}}}}} convergence
          |""".stripMargin
    )
    assert(
      textOf(eaRight) ==
        """prefix R
          |{{{{{{{ convergence (candidate 1 of 2)
          |C1
          |~~~~~~~ candidate 2 of 2
          |C2
          |}}}}}}} convergence
          |""".stripMargin
    )

    // 4. Line-aligned Resolved before a Conflicted whose arm starts with a
    // Convergence inserts no extra blank line.
    val lineAligned = MergeResult
      .fromSeq(tk("prefix\n"))
      .addConflicted(
        base = MergeResult.fromSeq(tk("X\n")),
        left = MergeResult.fromConvergence(
          Seq(MergeResult.fromSeq(tk("L1\n")), MergeResult.fromSeq(tk("L2\n")))
        ),
        right = MergeResult.fromSeq(tk("R\n"))
      )
    val MergedWithConflicts(laBase, laLeft, laRight) =
      lineAligned.inlineConvergences: @unchecked
    assert(textOf(laBase) == "prefix\nX\n")
    assert(
      textOf(laLeft) ==
        """prefix
          |{{{{{{{ convergence (candidate 1 of 2)
          |L1
          |~~~~~~~ candidate 2 of 2
          |L2
          |}}}}}}} convergence
          |""".stripMargin
    )
    assert(textOf(laRight) == "prefix\nR\n")
  end inlineConvergencesStartsMarkersAtColumnZeroAcrossMidLineConflictBoundaries
end MergeResultTest

object MergeResultTest:
  def nestedMergeResultTrials(maxDepth: Int): Trials[MergeResult[Int]] =
    if maxDepth <= 0 then
      trialsApi.integers(0, 8).lists.map(MergeResult.fromSeq)
    else
      val armTrial = nestedMergeResultTrials(maxDepth - 1)
      val segmentTrial: Trials[MergeResult[Int]] =
        trialsApi.alternate(
          trialsApi.integers(0, 8).lists.map(MergeResult.fromSeq),
          (armTrial and armTrial and armTrial).trials.map {
            case (base, left, right) =>
              MergeResult.fromConflict(base, left, right)
          },
          (armTrial and armTrial).trials.map { case (alt1, alt2) =>
            MergeResult.fromConvergence(Seq(alt1, alt2))
          }
        )
      segmentTrial.lists.map(_.foldLeft(MergeResult.empty[Int])(_ ++ _))
  end nestedMergeResultTrials

  extension [Element](elements: List[Element])
    def nonEmptyClumps: Trials[Vector[List[Element]]] =
      if elements.nonEmpty then
        for
          numberOfClumps  <- trialsApi.integers(1, elements.size)
          clumpEndIndices <- trialsApi.indexCombinations(
            elements.size - 1,
            numberOfClumps - 1
          )
          cumulativeSizes = clumpEndIndices.map(1 + _)
        yield
          val ((_, leftovers), clumps) =
            Traverse[Vector].mapAccumulate(0 -> elements, cumulativeSizes) {
              case ((predecessorSize, remainingElements), size) =>
                val clumpSize          = size - predecessorSize
                val (clump, leftovers) =
                  remainingElements.splitAt(clumpSize)
                (size, leftovers) -> clump
            }

          clumps :+ leftovers
      else trialsApi.only(Vector.empty)
  end extension
end MergeResultTest
