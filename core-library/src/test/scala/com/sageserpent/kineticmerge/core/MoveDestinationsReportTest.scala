package com.sageserpent.kineticmerge.core

import cats.Eq
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.MoveDestinationsReport.*
import org.junit.jupiter.api.Test
import pprint.Tree

class MoveDestinationsReportTest:
  case class FakeSection[Element](
      override val startOffset: Int,
      override val size: Int,
      override val content: IndexedSeq[Element]
  ) extends Section[Element]:
    override def render: Tree =
      pprint.Tree.Literal(s"FakeSection($startOffset, $size)")
  end FakeSection

  given [Element]: Eq[Section[Element]] = Eq.instance(_.content == _.content)

  @Test
  def evaluation(): Unit =
    val baseSection1 = FakeSection(0, 10, Vector("m1"))
    val leftSection1 = FakeSection(0, 10, Vector("m1"))

    val baseSection2 = FakeSection(10, 10, Vector("m2"))
    val leftSection2 = FakeSection(10, 10, Vector("m2"))

    val baseSection3 = FakeSection(20, 10, Vector("m3"))
    val leftSection3 = FakeSection(20, 10, Vector("m3"))

    val match1: Match[Section[String]] =
      Match.BaseAndLeft(baseSection1, leftSection1)
    val match2: Match[Section[String]] =
      Match.BaseAndLeft(baseSection2, leftSection2)
    val match3: Match[Section[String]] =
      Match.BaseAndLeft(baseSection3, leftSection3)

    val matchesBySection: Map[Section[String], Set[Match[Section[String]]]] =
      Map(
        baseSection1 -> Set(match1),
        baseSection2 -> Set(match2),
        baseSection3 -> Set(match3)
      )

    val speculativeMigrationsBySource
        : Map[Section[String], SpeculativeContentMigration[
          Section[String]
        ]] = Map(
      baseSection1 -> SpeculativeContentMigration
        .LeftEditOrDeletion(leftSection1, false),
      baseSection2 -> SpeculativeContentMigration
        .LeftEditOrDeletion(leftSection2, false),
      baseSection3 -> SpeculativeContentMigration
        .LeftEditOrDeletion(leftSection3, false)
    )

    val speculativeMoveDestinations
        : Set[SpeculativeMoveDestination[Section[String]]] = Set(
      SpeculativeMoveDestination.Left(leftSection1),
      SpeculativeMoveDestination.Left(leftSection2),
      SpeculativeMoveDestination.Left(leftSection3)
    )

    // Only match1 and match3 are vetted (first and last in parallel matches
    // group)
    val firstOrLastMatches: Set[Match[Section[String]]] = Set(match1, match3)

    val evaluation =
      MoveDestinationsReport
        .evaluateSpeculativeSourcesAndDestinations[Section[String]](
          speculativeMigrationsBySource,
          speculativeMoveDestinations
        )(section => matchesBySection.getOrElse(section, Set.empty))

    assert(
      evaluation.moveDestinationsReport.sources == Set(
        baseSection1,
        baseSection2,
        baseSection3
      )
    )
    assert(
      evaluation.moveDestinationsReport.all == Set(
        leftSection1,
        leftSection2,
        leftSection3
      )
    )
  end evaluation

  @Test
  def sideSpecificMoveEligibilityGatesAllSidesDestinations(): Unit =
    val baseSection  = FakeSection(0, 3, Vector("small"))
    val leftSection  = FakeSection(10, 3, Vector("small"))
    val rightSection = FakeSection(20, 3, Vector("small"))

    val allSidesMatch: Match[Section[String]] =
      Match.AllSides(baseSection, leftSection, rightSection)

    val matchesFor: Section[String] => Set[Match[Section[String]]] =
      section =>
        if section == baseSection then Set(allSidesMatch) else Set.empty

    val leftMigration
        : Map[Section[String], SpeculativeContentMigration[Section[String]]] =
      Map(
        baseSection -> SpeculativeContentMigration.LeftEditOrDeletion(
          rightSection,
          inContextOfFileDeletion = false
        )
      )

    val rightMigration
        : Map[Section[String], SpeculativeContentMigration[Section[String]]] =
      Map(
        baseSection -> SpeculativeContentMigration.RightEditOrDeletion(
          leftSection,
          inContextOfFileDeletion = false
        )
      )

    val coincidentMigration
        : Map[Section[String], SpeculativeContentMigration[Section[String]]] =
      Map(
        baseSection -> SpeculativeContentMigration.CoincidentEditOrDeletion(
          MoveExplorationMergeResult.FileDeletionContext.None
        )
      )

    val leftOnlyCandidate =
      Set[SpeculativeMoveDestination[Section[String]]](
        SpeculativeMoveDestination.Left(leftSection)
      )
    val rightOnlyCandidate =
      Set[SpeculativeMoveDestination[Section[String]]](
        SpeculativeMoveDestination.Right(rightSection)
      )
    val coincidentOnlyCandidate =
      Set[SpeculativeMoveDestination[Section[String]]](
        SpeculativeMoveDestination.Coincident(leftSection -> rightSection)
      )

    // Eligible only on the right: a left relocation is rejected, a right
    // relocation is accepted, and a coincident relocation is still rejected.
    val rightEligibleOnlyRejectsLeft = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        leftMigration,
        leftOnlyCandidate
      )(
        matchesFor,
        isMoveEligible = (_, side) => side == MoveDestinationSide.Right
      )
    assert(rightEligibleOnlyRejectsLeft.moveDestinationsReport.sources.isEmpty)

    val rightAcceptedNotCoincident = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        rightMigration,
        rightOnlyCandidate union coincidentOnlyCandidate
      )(
        matchesFor,
        isMoveEligible = (_, side) => side == MoveDestinationSide.Right
      )
    assert(
      rightAcceptedNotCoincident.moveDestinationsReport.all == Set(rightSection)
    )
    assert(
      rightAcceptedNotCoincident.moveDestinationsReport
        .moveDestinationsBySources(baseSection)
        .coincident
        .isEmpty
    )

    // Mirror: eligible only on the left: a right relocation is rejected, a left
    // relocation is accepted, and a coincident relocation is still rejected.
    val leftEligibleOnlyRejectsRight = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        rightMigration,
        rightOnlyCandidate
      )(
        matchesFor,
        isMoveEligible = (_, side) => side == MoveDestinationSide.Left
      )
    assert(leftEligibleOnlyRejectsRight.moveDestinationsReport.sources.isEmpty)

    val leftAcceptedNotCoincident = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        leftMigration,
        leftOnlyCandidate union coincidentOnlyCandidate
      )(
        matchesFor,
        isMoveEligible = (_, side) => side == MoveDestinationSide.Left
      )
    assert(
      leftAcceptedNotCoincident.moveDestinationsReport.all == Set(leftSection)
    )
    assert(
      leftAcceptedNotCoincident.moveDestinationsReport
        .moveDestinationsBySources(baseSection)
        .coincident
        .isEmpty
    )

    // Eligible on both sides: a coincident relocation IS accepted.
    val bothEligibleAcceptsCoincident = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        coincidentMigration,
        coincidentOnlyCandidate
      )(
        matchesFor,
        isMoveEligible = (_, _) => true
      )
    assert(
      bothEligibleAcceptsCoincident.moveDestinationsReport
        .moveDestinationsBySources(baseSection)
        .coincident == Set(leftSection -> rightSection)
    )
    assert(
      bothEligibleAcceptsCoincident.moveDestinationsReport.all == Set(
        leftSection,
        rightSection
      )
    )

    // Eligible on neither side: all candidate destinations are rejected.
    val neitherEligibleRejectsAll = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        coincidentMigration,
        leftOnlyCandidate union rightOnlyCandidate union coincidentOnlyCandidate
      )(
        matchesFor,
        isMoveEligible = (_, _) => false
      )
    assert(neitherEligibleRejectsAll.moveDestinationsReport.sources.isEmpty)
  end sideSpecificMoveEligibilityGatesAllSidesDestinations
end MoveDestinationsReportTest
