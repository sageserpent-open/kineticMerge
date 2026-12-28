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

  @Test
  def collidingOneSidedMovesAtCoincidentDestinationAreReclassified(): Unit =
    val base1: Section[String] = FakeSection(0, 4, Vector("shared"))
    val base2: Section[String] = FakeSection(10, 4, Vector("shared"))
    val base3: Section[String] = FakeSection(20, 4, Vector("shared"))

    val leftDest: Section[String]  = FakeSection(100, 4, Vector("shared"))
    val rightDest: Section[String] = FakeSection(200, 4, Vector("shared"))

    val rightOrig1: Section[String] = FakeSection(30, 4, Vector("shared"))
    val leftOrig2: Section[String]  = FakeSection(40, 4, Vector("shared"))
    val rightEdit1: Section[String] = FakeSection(50, 4, Vector("rightEdit"))
    val leftEdit2: Section[String]  = FakeSection(60, 4, Vector("leftEdit"))

    val match1: Match[Section[String]] =
      Match.AllSides(base1, leftDest, rightDest)
    val match2: Match[Section[String]] =
      Match.AllSides(base2, leftDest, rightDest)
    val match3: Match[Section[String]] =
      Match.AllSides(base3, leftDest, rightDest)

    val matchesBySection: Map[Section[String], Set[Match[Section[String]]]] =
      Map(
        base1 -> Set(match1),
        base2 -> Set(match2),
        base3 -> Set(match3)
      )

    val coincidentDest =
      Set[SpeculativeMoveDestination[Section[String]]](
        SpeculativeMoveDestination.Coincident(leftDest -> rightDest)
      )

    // 1. Two unedited one-sided moves (`LeftEditOrDeletion` and
    // `RightEditOrDeletion`) colliding at `Coincident(leftDest, rightDest)` are
    // reclassified to `Left(leftDest)` and `Right(rightDest)`.
    val uneditedCollision = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        speculativeMigrationsBySource =
          Map(
            base1 -> SpeculativeContentMigration.LeftEditOrDeletion(
              opposingRightElement = rightOrig1,
              inContextOfFileDeletion = false
            ),
            base2 -> SpeculativeContentMigration.RightEditOrDeletion(
              opposingLeftElement = leftOrig2,
              inContextOfFileDeletion = false
            )
          ),
        speculativeMoveDestinations = coincidentDest
      )(matchesBySection.getOrElse(_, Set.empty))

    assert(
      uneditedCollision.moveDestinationsReport
        .moveDestinationsBySources(base1) == MoveDestinations(
        left = Set(leftDest),
        right = Set.empty,
        coincident = Set.empty
      )
    )
    assert(
      uneditedCollision.moveDestinationsReport
        .moveDestinationsBySources(base2) == MoveDestinations(
        left = Set.empty,
        right = Set(rightDest),
        coincident = Set.empty
      )
    )
    assert(
      uneditedCollision.anchoredMoves == Set(
        AnchoredMove(
          moveDestinationSide = MoveDestinationSide.Left,
          moveDestinationAnchor = leftDest,
          oppositeSideAnchor = OppositeSideAnchor.Plain(rightOrig1),
          sourceAnchor = base1
        ),
        AnchoredMove(
          moveDestinationSide = MoveDestinationSide.Right,
          moveDestinationAnchor = rightDest,
          oppositeSideAnchor = OppositeSideAnchor.Plain(leftOrig2),
          sourceAnchor = base2
        )
      )
    )

    // 2. Two opposing conflict sources colliding at `Coincident(leftDest,
    // rightDest)` are reclassified to `Left(leftDest)` and `Right(rightDest)`,
    // suppressing both migrated edits at their origins and keying substitutions
    // on `Unique(leftDest)` and `Unique(rightDest)`.
    val editedCollision = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        speculativeMigrationsBySource = Map(
          base1 -> SpeculativeContentMigration.Conflict(
            leftContent = IndexedSeq.empty,
            rightContent = IndexedSeq(rightEdit1),
            fileDeletionContext =
              MoveExplorationMergeResult.FileDeletionContext.None
          ),
          base2 -> SpeculativeContentMigration.Conflict(
            leftContent = IndexedSeq(leftEdit2),
            rightContent = IndexedSeq.empty,
            fileDeletionContext =
              MoveExplorationMergeResult.FileDeletionContext.None
          )
        ),
        speculativeMoveDestinations = coincidentDest
      )(matchesBySection.getOrElse(_, Set.empty))

    assert(
      editedCollision.moveDestinationsReport
        .moveDestinationsBySources(base1) == MoveDestinations(
        left = Set(leftDest),
        right = Set.empty,
        coincident = Set.empty
      )
    )
    assert(
      editedCollision.moveDestinationsReport
        .moveDestinationsBySources(base2) == MoveDestinations(
        left = Set.empty,
        right = Set(rightDest),
        coincident = Set.empty
      )
    )
    assert(
      editedCollision.migratedEditSuppressions == Set(rightEdit1, leftEdit2)
    )
    assert(
      editedCollision.substitutionsByDestination
        .get(MultiSided.Unique(leftDest)) == Set(
        IndexedSeq(MultiSided.Unique(rightEdit1))
      )
    )
    assert(
      editedCollision.substitutionsByDestination
        .get(MultiSided.Unique(rightDest)) == Set(
        IndexedSeq(MultiSided.Unique(leftEdit2))
      )
    )

    // 3. Eager reclassification: a genuine coincident move (`base3`) colliding
    // with an edited one-sided move (`base1`) keeps `base3` as `Coincident`
    // while reclassifying `base1` to `Left(leftDest)`.
    val coincidentPlusEdited = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        speculativeMigrationsBySource = Map(
          base1 -> SpeculativeContentMigration.Conflict(
            leftContent = IndexedSeq.empty,
            rightContent = IndexedSeq(rightEdit1),
            fileDeletionContext =
              MoveExplorationMergeResult.FileDeletionContext.None
          ),
          base3 -> SpeculativeContentMigration.CoincidentEditOrDeletion(
            MoveExplorationMergeResult.FileDeletionContext.None
          )
        ),
        speculativeMoveDestinations = coincidentDest
      )(matchesBySection.getOrElse(_, Set.empty))

    assert(
      coincidentPlusEdited.moveDestinationsReport
        .moveDestinationsBySources(base3) == MoveDestinations(
        left = Set.empty,
        right = Set.empty,
        coincident = Set(leftDest -> rightDest)
      )
    )
    assert(
      coincidentPlusEdited.moveDestinationsReport
        .moveDestinationsBySources(base1) == MoveDestinations(
        left = Set(leftDest),
        right = Set.empty,
        coincident = Set.empty
      )
    )
    assert(coincidentPlusEdited.migratedEditSuppressions == Set(rightEdit1))
    assert(
      coincidentPlusEdited.substitutionsByDestination
        .get(MultiSided.Coincident(leftDest, rightDest)) == Set(
        IndexedSeq(MultiSided.Preserved(base3, leftDest, rightDest))
      )
    )
    assert(
      coincidentPlusEdited.substitutionsByDestination
        .get(MultiSided.Unique(leftDest)) == Set(
        IndexedSeq(MultiSided.Unique(rightEdit1))
      )
    )

    // 4. Single-source coincident move with an origin-side edit is NOT
    // reclassified, preserving "coincident move with origin edit" semantics.
    val singleSourceCoincidentWithOriginEdit = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        speculativeMigrationsBySource = Map(
          base1 -> SpeculativeContentMigration.Conflict(
            leftContent = IndexedSeq.empty,
            rightContent = IndexedSeq(rightEdit1),
            fileDeletionContext =
              MoveExplorationMergeResult.FileDeletionContext.None
          )
        ),
        speculativeMoveDestinations = coincidentDest
      )(matchesBySection.getOrElse(_, Set.empty))

    assert(
      singleSourceCoincidentWithOriginEdit.moveDestinationsReport
        .moveDestinationsBySources(base1) == MoveDestinations(
        left = Set.empty,
        right = Set.empty,
        coincident = Set(leftDest -> rightDest)
      )
    )
    assert(
      singleSourceCoincidentWithOriginEdit.migratedEditSuppressions.isEmpty
    )
    assert(singleSourceCoincidentWithOriginEdit.anchoredMoves.isEmpty)

    // 5. Genuine coincident move (`base3`) colliding with edited moves on BOTH
    // sides (`base1` edited on right, `base2` edited on left) keeps `base3` as
    // `Coincident` while reclassifying `base1` -> `Left(leftDest)` and `base2`
    // -> `Right(rightDest)`.
    val coincidentPlusBothSidesEdited = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        speculativeMigrationsBySource = Map(
          base1 -> SpeculativeContentMigration.Conflict(
            leftContent = IndexedSeq.empty,
            rightContent = IndexedSeq(rightEdit1),
            fileDeletionContext =
              MoveExplorationMergeResult.FileDeletionContext.None
          ),
          base2 -> SpeculativeContentMigration.Conflict(
            leftContent = IndexedSeq(leftEdit2),
            rightContent = IndexedSeq.empty,
            fileDeletionContext =
              MoveExplorationMergeResult.FileDeletionContext.None
          ),
          base3 -> SpeculativeContentMigration.CoincidentEditOrDeletion(
            MoveExplorationMergeResult.FileDeletionContext.None
          )
        ),
        speculativeMoveDestinations = coincidentDest
      )(matchesBySection.getOrElse(_, Set.empty))

    assert(
      coincidentPlusBothSidesEdited.moveDestinationsReport
        .moveDestinationsBySources(base3) == MoveDestinations(
        left = Set.empty,
        right = Set.empty,
        coincident = Set(leftDest -> rightDest)
      )
    )
    assert(
      coincidentPlusBothSidesEdited.moveDestinationsReport
        .moveDestinationsBySources(base1) == MoveDestinations(
        left = Set(leftDest),
        right = Set.empty,
        coincident = Set.empty
      )
    )
    assert(
      coincidentPlusBothSidesEdited.moveDestinationsReport
        .moveDestinationsBySources(base2) == MoveDestinations(
        left = Set.empty,
        right = Set(rightDest),
        coincident = Set.empty
      )
    )
    assert(
      coincidentPlusBothSidesEdited.migratedEditSuppressions == Set(
        rightEdit1,
        leftEdit2
      )
    )
    assert(
      coincidentPlusBothSidesEdited.substitutionsByDestination
        .get(MultiSided.Coincident(leftDest, rightDest)) == Set(
        IndexedSeq(MultiSided.Preserved(base3, leftDest, rightDest))
      )
    )
    assert(
      coincidentPlusBothSidesEdited.substitutionsByDestination
        .get(MultiSided.Unique(leftDest)) == Set(
        IndexedSeq(MultiSided.Unique(rightEdit1))
      )
    )
    assert(
      coincidentPlusBothSidesEdited.substitutionsByDestination
        .get(MultiSided.Unique(rightDest)) == Set(
        IndexedSeq(MultiSided.Unique(leftEdit2))
      )
    )
  end collidingOneSidedMovesAtCoincidentDestinationAreReclassified

  @Test
  def sameSideCollidingMovesMixPlainEditAndDeletionCandidates(): Unit =
    val base1: Section[String] = FakeSection(0, 4, Vector("shared"))
    val base2: Section[String] = FakeSection(10, 4, Vector("shared"))
    val base3: Section[String] = FakeSection(20, 4, Vector("shared"))

    val leftDest: Section[String]   = FakeSection(100, 4, Vector("shared"))
    val rightOrig1: Section[String] = FakeSection(30, 4, Vector("shared"))
    val rightEdit2: Section[String] = FakeSection(50, 4, Vector("rightEdit"))

    val matchesBySection: Map[Section[String], Set[Match[Section[String]]]] =
      Map(
        base1 -> Set(Match.BaseAndLeft(base1, leftDest)),
        base2 -> Set(Match.BaseAndLeft(base2, leftDest)),
        base3 -> Set(Match.BaseAndLeft(base3, leftDest))
      )

    val evaluation = MoveDestinationsReport
      .evaluateSpeculativeSourcesAndDestinations[Section[String]](
        speculativeMigrationsBySource = Map(
          // Plain move: untouched on the right.
          base1 -> SpeculativeContentMigration.LeftEditOrDeletion(
            opposingRightElement = rightOrig1,
            inContextOfFileDeletion = false
          ),
          // Migrated edit on the right.
          base2 -> SpeculativeContentMigration.Conflict(
            leftContent = IndexedSeq.empty,
            rightContent = IndexedSeq(rightEdit2),
            fileDeletionContext =
              MoveExplorationMergeResult.FileDeletionContext.None
          ),
          // Migrated deletion on the right.
          base3 -> SpeculativeContentMigration.CoincidentEditOrDeletion(
            MoveExplorationMergeResult.FileDeletionContext.None
          )
        ),
        speculativeMoveDestinations = Set(
          SpeculativeMoveDestination.Left(leftDest)
        )
      )(matchesBySection.getOrElse(_, Set.empty))

    assert(
      evaluation.moveDestinationsReport.sources == Set(base1, base2, base3)
    )
    assert(evaluation.migratedEditSuppressions == Set(rightEdit2))
    assert(
      evaluation.substitutionsByDestination
        .get(MultiSided.Unique(leftDest)) == Set(
        IndexedSeq(MultiSided.Preserved(base1, leftDest, rightOrig1)),
        IndexedSeq(MultiSided.Unique(rightEdit2)),
        IndexedSeq.empty
      )
    )
    assert(
      evaluation.anchoredMoves == Set(
        AnchoredMove(
          moveDestinationSide = MoveDestinationSide.Left,
          moveDestinationAnchor = leftDest,
          oppositeSideAnchor = OppositeSideAnchor.Plain(rightOrig1),
          sourceAnchor = base1
        ),
        AnchoredMove(
          moveDestinationSide = MoveDestinationSide.Left,
          moveDestinationAnchor = leftDest,
          oppositeSideAnchor =
            OppositeSideAnchor.OnlyOneInMigratedEdit(rightEdit2),
          sourceAnchor = base2
        )
      )
    )
  end sameSideCollidingMovesMixPlainEditAndDeletionCandidates
end MoveDestinationsReportTest
