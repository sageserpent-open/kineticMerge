package com.sageserpent.kineticmerge.core

import cats.{Eq, Order}
import com.google.common.hash.{Funnel, HashFunction, Hashing}
import com.sageserpent.americium.Trials
import com.sageserpent.americium.junit5.*
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.MatchAnalysis.Configuration
import com.sageserpent.kineticmerge.core.SectionedCodeExtension.*
import com.sageserpent.kineticmerge.core.SectionedCodeExtensionTest.{
  FakePath,
  reconstituteTextFrom,
  given
}
import com.sageserpent.kineticmerge.core.Token.tokens
import com.typesafe.scalalogging.StrictLogging
import org.junit.jupiter.api.Assertions.{assertDoesNotThrow, fail}
import org.junit.jupiter.api.{Test, TestFactory}

import scala.util.Right

object SectionedCodeExtensionTest:
  type FakePath = String

  def reconstituteTextFrom(tokens: Seq[Token]): String =
    tokens.map(_.text).mkString

  given Eq[Token]         = Token.equality(_, _)
  given Order[Token]      = Token.comparison(_, _)
  given Funnel[Token]     = Token.funnel(_, _)
  given HashFunction      = Hashing.murmur3_32_fixed()
  given ProgressRecording = NoProgressRecording
end SectionedCodeExtensionTest

class SectionedCodeExtensionTest extends ProseExamples, StrictLogging:
  @TestFactory
  def migrationScenariosFromExcalidrawDocuments(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api
      .choose(
        (
          "ATheStripedMoverBC",
          "ABCTheStripedMover",
          "ABCTheStripedMover",
          "ABCTheStripedMover",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/coincidentMove.excalidraw.svg"
        ),
        (
          "ATheStripedMoverBC",
          "ABCTheStripedMover",
          "TheStripedMoverABC",
          "TheStripedMoverABCTheStripedMover",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/divergentMoves.excalidraw.svg"
        ),
        (
          "ATheStripedMoverBC",
          "ABCTheStripedMover",
          "ABC",
          "ABC",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/migratingADeletion.excalidraw.svg"
        ),
        (
          "ATheStripedMoverBC",
          "ATheCoincidentStripedEditBCTheStripedMover",
          "ATheCoincidentStripedEditBC",
          "ATheCoincidentStripedEditBC",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/migratingADeletionWithACoincidentEdit.excalidraw.svg"
        ),
        (
          "ATheStripedMoverBC",
          "APBCTheStripedMover",
          "ABC",
          "APBC",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/migratingADeletionWithAnEditOnTheMoveSide.excalidraw.svg"
        ),
        (
          "ATheStripedMoverBC",
          "ABCTheStripedMover",
          "APBC",
          "ABCP",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/migratingAnEdit.excalidraw.svg"
        ),
        (
          "ATheStripedMoverBC",
          "APBCTheStripedMover",
          "AQBC",
          "APBCQ",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/migratingAnEditWithAnEditOnTheMoveSide.excalidraw.svg"
        ),
        (
          "ATheStripedMoverBC",
          "ABCTheStripedMover",
          "ATheStripedMoverBC",
          "ABCTheStripedMover",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/simpleMoveWithADeletionOnTheMoveSide.excalidraw.svg"
        ),
        (
          "ATheStripedMoverBC",
          "APBCTheStripedMover",
          "ATheStripedMoverBC",
          "APBCTheStripedMover",
          "https://github.com/sageserpent-open/kineticMerge/blob/main/documents/designNotes/simpleMoveWithAnEditOnTheMoveSide.excalidraw.svg"
        )
      )
      .and(Trials.api.booleans)
      .withLimit(20)
      .dynamicTests {
        case (
              (baseText, leftText, rightText, expectedMergeText, link),
              mirrorImage
            ) =>
          logger.info(s"See: $link")

          val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

          val tokenRegex =
            raw"TheStripedMover|TheCoincidentStripedEdit|.".r.anchored

          def stuntDoubleTokens(content: String): Vector[Token] = tokenRegex
            .findAllMatchIn(content)
            .map(_.group(0).nn)
            .map(Token.Significant.apply)
            .toVector

          val baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              placeholderPath -> stuntDoubleTokens(baseText)
            ),
            label = "base"
          )

          val leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              placeholderPath -> stuntDoubleTokens(
                if mirrorImage then rightText else leftText
              )
            ),
            label = "left"
          )

          val rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              placeholderPath -> stuntDoubleTokens(
                if mirrorImage then leftText else rightText
              )
            ),
            label = "right"
          )

          val Right(sectionedCode) = SectionedCode.of(
            baseSources = baseSources,
            leftSources = leftSources,
            rightSources = rightSources
          )(configuration): @unchecked

          val (mergeResultsByPath, moveDestinationsReport) =
            sectionedCode.merge

          logger.info(
            s"""
               |${fansi.Color.Yellow(s"Final move destinations report...")}
               |
               |${fansi.Color
                .Green(moveDestinationsReport.summarizeInText.mkString("\n"))}
               |""".stripMargin
          )

          verifyContent(placeholderPath, mergeResultsByPath)(
            stuntDoubleTokens(expectedMergeText)
          )
      }
  end migrationScenariosFromExcalidrawDocuments

  @Test
  def issue23BugReproduction(): Unit =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0.1,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    val tokenRegex = raw"(SAFE|INTRUDER|FIZZY|BANG|.)+?".r.anchored

    def stuntDoubleTokens(content: String): Vector[Token] = tokenRegex
      .findAllMatchIn(content)
      .map(_.group(1).nn)
      .map(Token.Significant.apply)
      .toVector

    val baseSources = MappedContentSourcesOfTokens(
      contentsByPath =
        Map(placeholderPath -> stuntDoubleTokens(issue23BugReproductionBase)),
      label = "base"
    )
    val leftSources = MappedContentSourcesOfTokens(
      contentsByPath =
        Map(placeholderPath -> stuntDoubleTokens(issue23BugReproductionLeft)),
      label = "left"
    )
    val rightSources = MappedContentSourcesOfTokens(
      contentsByPath =
        Map(placeholderPath -> stuntDoubleTokens(issue23BugReproductionRight)),
      label = "right"
    )

    val Right(sectionedCode) = SectionedCode.of(
      baseSources = baseSources,
      leftSources = leftSources,
      rightSources = rightSources
    )(configuration): @unchecked

    val (mergeResultsByPath, _) =
      sectionedCode.merge

    verifyContent(placeholderPath, mergeResultsByPath)(
      stuntDoubleTokens(issue23BugReproductionExpectedMerge)
    )
  end issue23BugReproduction

  @TestFactory
  def codeMotionWithPropagatedInsertion(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    val tokenRegex =
      raw"(Fish|Chips|MushyPeas|Ketchup|Muesli|Toast|Tea|Coffee|Kippers|Noodles|Sandwich|Cake|Pudding|Figs|.)+?".r.anchored

    def stuntDoubleTokens(content: FakePath): Vector[Token] = tokenRegex
      .findAllMatchIn(content)
      .map(_.group(1).nn)
      .map(Token.Significant.apply)
      .toVector

    Trials.api
      .choose(
        (
          migratedSurroundedInsertionExampleBase,
          migratedSurroundedInsertionExampleLeft,
          migratedSurroundedInsertionExampleRight,
          migratedSurroundedInsertionExampleExpectedMerge
        ),
        (
          migratedLeadingInsertionExampleBase,
          migratedLeadingInsertionExampleLeft,
          migratedLeadingInsertionExampleRight,
          migratedLeadingInsertionExampleExpectedMerge
        ),
        (
          migratedTrailingInsertionExampleBase,
          migratedTrailingInsertionExampleLeft,
          migratedTrailingInsertionExampleRight,
          migratedTrailingInsertionExampleExpectedMerge
        )
      )
      .withLimit(10)
      .dynamicTests {
        (
            baseText: String,
            leftText: String,
            rightText: String,
            expectedText: String
        ) =>
          val baseSources = MappedContentSourcesOfTokens(
            contentsByPath =
              Map(placeholderPath -> stuntDoubleTokens(baseText)),
            label = "base"
          )
          val leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              placeholderPath -> stuntDoubleTokens(
                leftText
              )
            ),
            label = "left"
          )
          val rightSources = MappedContentSourcesOfTokens(
            contentsByPath =
              Map(placeholderPath -> stuntDoubleTokens(rightText)),
            label = "right"
          )

          val Right(sectionedCode) = SectionedCode.of(
            baseSources = baseSources,
            leftSources = leftSources,
            rightSources = rightSources
          )(configuration): @unchecked

          val (mergeResultsByPath, _) =
            sectionedCode.merge

          verifyContent(placeholderPath, mergeResultsByPath)(
            stuntDoubleTokens(expectedText)
          )
      }

  end codeMotionWithPropagatedInsertion

  @TestFactory
  def issue42BugReproduction(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    val tokenRegex =
      raw"([}]|Fish|Chips|MushyPeas|Ketchup|Muesli|Toast|Tea|Coffee|Kippers|Noodles|Sandwich|Cake|Pudding|Porridge|Figs|BlackPudding|Bangers|.)+?".r.anchored

    def stuntDoubleTokens(content: FakePath): Vector[Token] = tokenRegex
      .findAllMatchIn(content)
      .map(_.group(1).nn)
      .map(Token.Significant.apply)
      .toVector

    Trials.api
      .choose(
        (
          issue42BugReproductionTrailingTokenBase,
          issue42BugReproductionTrailingTokenLeft,
          issue42BugReproductionTrailingTokenRight,
          issue42BugReproductionTrailingTokenMerge
        ),
        (
          issue42BugReproductionTrailingTokenAndThenRightEditBase,
          issue42BugReproductionTrailingTokenAndThenRightEditLeft,
          issue42BugReproductionTrailingTokenAndThenRightEditRight,
          issue42BugReproductionTrailingTokenAndThenRightEditMerge
        ),
        (
          issue42BugReproductionLeadingTokenBase,
          issue42BugReproductionLeadingTokenLeft,
          issue42BugReproductionLeadingTokenRight,
          issue42BugReproductionLeadingTokenMerge
        ),
        (
          issue42BugReproductionRightEditAndThenLeadingTokenBase,
          issue42BugReproductionRightEditAndThenLeadingTokenLeft,
          issue42BugReproductionRightEditAndThenLeadingTokenRight,
          issue42BugReproductionRightEditAndThenLeadingTokenMerge
        )
      )
      .and(Trials.api.booleans)
      .withLimit(10)
      .dynamicTests {
        case (
              (
                baseText: String,
                leftText: String,
                rightText: String,
                expectedText: String
              ),
              mirrorImage: Boolean
            ) =>
          val baseSources = MappedContentSourcesOfTokens(
            contentsByPath =
              Map(placeholderPath -> stuntDoubleTokens(baseText)),
            label = "base"
          )
          val leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              placeholderPath -> stuntDoubleTokens(
                if mirrorImage then rightText else leftText
              )
            ),
            label = "left"
          )
          val rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              placeholderPath -> stuntDoubleTokens(
                if mirrorImage then leftText else rightText
              )
            ),
            label = "right"
          )

          val Right(sectionedCode) = SectionedCode.of(
            baseSources = baseSources,
            leftSources = leftSources,
            rightSources = rightSources
          )(configuration): @unchecked

          val (mergeResultsByPath, _) =
            sectionedCode.merge

          verifyContent(placeholderPath, mergeResultsByPath)(
            stuntDoubleTokens(expectedText)
          )
      }

  end issue42BugReproduction

  @Test
  def codeMotion(): Unit =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    val baseSources = MappedContentSourcesOfTokens(
      contentsByPath =
        Map(placeholderPath -> tokens(codeMotionExampleBase).get),
      label = "base"
    )
    val leftSources = MappedContentSourcesOfTokens(
      contentsByPath =
        Map(placeholderPath -> tokens(codeMotionExampleLeft).get),
      label = "left"
    )
    val rightSources = MappedContentSourcesOfTokens(
      contentsByPath =
        Map(placeholderPath -> tokens(codeMotionExampleRight).get),
      label = "right"
    )

    val Right(sectionedCode) = SectionedCode.of(
      baseSources = baseSources,
      leftSources = leftSources,
      rightSources = rightSources
    )(configuration): @unchecked

    val (mergeResultsByPath, _) =
      sectionedCode.merge

    verifyContent(placeholderPath, mergeResultsByPath)(
      tokens(codeMotionExampleExpectedMerge).get
    )
  end codeMotion

  @TestFactory
  def codeMotionWithSplit(): DynamicTests =
    Trials.api
      .integers(lowerBound = 1, upperBound = 10)
      .withLimit(10)
      .dynamicTests { minimumMatchSize =>
        val configuration = Configuration(
          minimumMatchSize = minimumMatchSize,
          thresholdSizeFractionForMatching = 0,
          minimumAmbiguousMatchSize = minimumMatchSize,
          ambiguousMatchesThreshold = 10
        )

        val originalPath: FakePath = "*** ORIGINAL ***"
        val hivedOffPath: FakePath = "*** HIVED OFF ***"

        val baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            originalPath -> tokens(codeMotionExampleWithSplitOriginalBase).get
          ),
          label = "base"
        )
        val leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            originalPath -> tokens(codeMotionExampleWithSplitOriginalLeft).get
          ),
          label = "left"
        )
        val rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            originalPath -> tokens(codeMotionExampleWithSplitOriginalRight).get,
            hivedOffPath -> tokens(codeMotionExampleWithSplitHivedOffRight).get
          ),
          label = "right"
        )

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = baseSources,
          leftSources = leftSources,
          rightSources = rightSources
        )(configuration): @unchecked

        val (mergeResultsByPath, _) =
          sectionedCode.merge

        verifyContent(originalPath, mergeResultsByPath)(
          tokens(codeMotionExampleWithSplitOriginalExpectedMerge).get
        )

        verifyContent(hivedOffPath, mergeResultsByPath)(
          tokens(codeMotionExampleWithSplitHivedOffExpectedMerge).get
        )
      }
  end codeMotionWithSplit

  @TestFactory
  def merging(): DynamicTests =
    val minimumMatchSizes = Trials.api.integers(2, 10)

    minimumMatchSizes.withLimit(30).dynamicTests { minimumMatchSize =>
      val configuration = Configuration(
        minimumMatchSize = minimumMatchSize,
        thresholdSizeFractionForMatching = 0,
        minimumAmbiguousMatchSize = 4,
        ambiguousMatchesThreshold = 10
      )

      val prosePath: FakePath    = "prose"
      val sbtBuildPath: FakePath = "sbtBuild"

      val baseSources =
        MappedContentSourcesOfTokens(
          contentsByPath = Map(
            prosePath    -> tokens(wordsworth).get,
            sbtBuildPath -> tokens(baseSbtBuild).get
          ),
          label = "base"
        )
      val leftSources =
        MappedContentSourcesOfTokens(
          contentsByPath = Map(
            prosePath    -> tokens(jobsworth).get,
            sbtBuildPath -> tokens(leftSbtBuild).get
          ),
          label = "left"
        )
      val rightSources =
        MappedContentSourcesOfTokens(
          contentsByPath = Map(
            prosePath    -> tokens(emsworth).get,
            sbtBuildPath -> tokens(rightSbtBuild).get
          ),
          label = "right"
        )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      def merge(path: FakePath): Unit =
        val prelude =
          s"""
             |${fansi.Color.Yellow(s"Results for $path...")}
             |
             |""".stripMargin

        (mergeResultsByPath(path): @unchecked) match
          case FullyMerged(result) =>
            logger.info(
              prelude ++ s"""${fansi.Color.Yellow("Fully merged result:")}
                 |${fansi.Color.Green(reconstituteTextFrom(result))}
                 |""".stripMargin
            )
          case MergedWithConflicts(baseResult, leftResult, rightResult) =>
            logger.info(prelude ++ s"""${fansi.Color.Red(s"Base result:")}
                 |${fansi.Color.Green(reconstituteTextFrom(baseResult))}
                 |${fansi.Color.Red(s"Left result:")}
                 |${fansi.Color.Green(reconstituteTextFrom(leftResult))}
                 |${fansi.Color.Red(s"Right result:")}
                 |${fansi.Color.Green(reconstituteTextFrom(rightResult))}
                 |""".stripMargin)
        end match
      end merge

      merge(prosePath)
      merge(sbtBuildPath)
    }
  end merging

  @TestFactory
  def whitespaceOnlyEditing(): DynamicTests =
    (Trials.api.booleans and Trials.api.booleans).withLimit(4).dynamicTests {
      (leftEdited, rightEdited) =>
        val configuration = Configuration(
          minimumMatchSize = 4,
          thresholdSizeFractionForMatching = 0.1,
          minimumAmbiguousMatchSize = 0,
          ambiguousMatchesThreshold = 10
        )

        val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

        val baseSources = MappedContentSourcesOfTokens(
          contentsByPath =
            Map(placeholderPath -> tokens(whitespaceOnlyChangeExampleBase).get),
          label = "base"
        )
        val leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            placeholderPath -> tokens(
              if leftEdited then whitespaceOnlyChangeExampleLeftEdited
              else whitespaceOnlyChangeExampleBase
            ).get
          ),
          label = "left"
        )
        val rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            placeholderPath -> tokens(
              if rightEdited then whitespaceOnlyChangeExampleRightEdited
              else whitespaceOnlyChangeExampleBase
            ).get
          ),
          label = "right"
        )

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = baseSources,
          leftSources = leftSources,
          rightSources = rightSources
        )(configuration): @unchecked

        val expected = tokens(
          if leftEdited && rightEdited then
            // Disjoint token-level whitespace edits from both sides are merged,
            // while overlapping whitespace edits on the same token tie-break to
            // the left.
            whitespaceOnlyChangeExampleBothEdited
          else if leftEdited then whitespaceOnlyChangeExampleLeftEdited
          else if rightEdited then
            // NOTE: this one is in contrast to what Git does.
            whitespaceOnlyChangeExampleRightEdited
          else whitespaceOnlyChangeExampleBase
        ).get

        val (mergeResultsByPath, _) =
          sectionedCode.merge

        verifyContent(placeholderPath, mergeResultsByPath)(
          expected,
          _ == _ // This makes verification whitespace-sensitive.
        )
    }
  end whitespaceOnlyEditing

  @TestFactory
  def whitespaceOnlyEditingWithCodeMotion(): DynamicTests =
    enum RenamingSide:
      case Left
      case Right
      case Both
    end RenamingSide

    (Trials.api.booleans and Trials.api.booleans and Trials.api.choose(
      RenamingSide.values
    ))
      .withLimit(12)
      .dynamicTests { (leftEdited, rightEdited, renamingSide) =>
        val configuration = Configuration(
          minimumMatchSize = 4,
          thresholdSizeFractionForMatching = 0.1,
          minimumAmbiguousMatchSize = 0,
          ambiguousMatchesThreshold = 10
        )

        val originalPath: FakePath             = "*** ORIGINAL ***"
        val renamedForCodeMotionPath: FakePath = "*** RENAMED ***"

        val baseSources = MappedContentSourcesOfTokens(
          contentsByPath =
            Map(originalPath -> tokens(whitespaceOnlyChangeExampleBase).get),
          label = "base"
        )

        val (leftPath, rightPath) =
          renamingSide match
            case RenamingSide.Left => renamedForCodeMotionPath -> originalPath
            case RenamingSide.Right => originalPath -> renamedForCodeMotionPath
            case RenamingSide.Both  =>
              renamedForCodeMotionPath -> renamedForCodeMotionPath

        val leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            leftPath -> tokens(
              if leftEdited then whitespaceOnlyChangeExampleLeftEdited
              else whitespaceOnlyChangeExampleBase
            ).get
          ),
          label = "left"
        )
        val rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            rightPath -> tokens(
              if rightEdited then whitespaceOnlyChangeExampleRightEdited
              else whitespaceOnlyChangeExampleBase
            ).get
          ),
          label = "right"
        )

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = baseSources,
          leftSources = leftSources,
          rightSources = rightSources
        )(configuration): @unchecked

        val expected = tokens(
          if leftEdited && rightEdited then
            // Disjoint token-level whitespace edits from both sides are merged,
            // while overlapping whitespace edits on the same token tie-break to
            // the left.
            whitespaceOnlyChangeExampleBothEdited
          else if leftEdited then whitespaceOnlyChangeExampleLeftEdited
          else if rightEdited then
            // NOTE: this one is in contrast to what Git does.
            whitespaceOnlyChangeExampleRightEdited
          else whitespaceOnlyChangeExampleBase
        ).get

        val (mergeResultsByPath, _) =
          sectionedCode.merge

        renamingSide match
          case RenamingSide.Both =>
            assert(!mergeResultsByPath.contains(originalPath))
          case _ => verifyAbsenceOfContent(originalPath, mergeResultsByPath)
        end match

        verifyContent(renamedForCodeMotionPath, mergeResultsByPath)(
          expected,
          _ == _ // This makes verification whitespace-sensitive.
        )
      }
  end whitespaceOnlyEditingWithCodeMotion

  @TestFactory
  def codeMotionAcrossAFileRename(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val originalPath: FakePath = "*** ORIGINAL ***"
    val renamedPath: FakePath  = "*** RENAMED ***"

    Trials.api
      .choose(
        (
          "Inserted context migrated across the file rename.",
          heyDiddleDiddleInModernForm,
          heyDiddleDiddleInArchaicForm,
          heyDiddleDiddleWithInsertions,
          heyDiddleDiddleWithInsertionsExpectedMerge
        ),
        (
          "Intra-file code motion migrated across the file rename.",
          heyDiddleDiddleInModernForm,
          heyDiddleDiddleInArchaicForm,
          heyDiddleDiddleWithIntraFileMove,
          heyDiddleDiddleWithIntraFileMoveExpectedMerge
        ),
        (
          "Intra-file code motion with surrounding inserted context migrated across the file rename.",
          heyDiddleDiddleInModernForm,
          heyDiddleDiddleInArchaicForm,
          heyDiddleDiddleWithIntraFileMoveAndSurroundingInsertions,
          heyDiddleDiddleWithIntraFileMoveAndSurroundingInsertionsExpectedMerge
        ),
        (
          "Intra-file code motion migrated across the file rename - variation.",
          heyDiddleDiddleInModernForm,
          heyDiddleDiddleInPsychoticForm,
          heyDiddleDiddleWithIntraFileMove,
          heyDiddleDiddleInPsychoticFormExpectedMerge
        ),
        (
          "Inserted context migrated across the file rename with a deletion at the destination.",
          heyDiddleDiddleInModernForm,
          heyDiddleDiddleWithDeletionAtDestination,
          heyDiddleDiddleWithInsertions,
          heyDiddleDiddleWithInsertionsAndADeletionAtDestinationExpectedMerge
        )
      )
      .and(Trials.api.booleans)
      .withLimit(10)
      .dynamicTests {
        case (
              (
                label,
                baseContent,
                leftContent,
                rightContent,
                expectedMergeContent
              ),
              // NOTE: when the test case is mirrored, the migrations becomes
              // captures instead.
              mirrorImage
            ) =>
          logger.info(s"${fansi.Color.Yellow(s"*** $label ***")}")

          val baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              originalPath -> tokens(baseContent).get
            ),
            label = "base"
          )

          val leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              renamedPath -> tokens(
                if mirrorImage then rightContent else leftContent
              ).get
            ),
            label = "left"
          )

          val rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              originalPath -> tokens(
                if mirrorImage then leftContent else rightContent
              ).get
            ),
            label = "right"
          )

          val Right(sectionedCode) = SectionedCode.of(
            baseSources = baseSources,
            leftSources = leftSources,
            rightSources = rightSources
          )(configuration): @unchecked

          val (mergeResultsByPath, moveDestinationsReport) =
            sectionedCode.merge

          logger.info(
            s"""
               |${fansi.Color.Yellow(s"Final move destinations report...")}
               |
               |${fansi.Color
                .Green(moveDestinationsReport.summarizeInText.mkString("\n"))}
               |""".stripMargin
          )

          verifyContent(renamedPath, mergeResultsByPath)(
            tokens(expectedMergeContent).get
          )

          verifyAbsenceOfContent(originalPath, mergeResultsByPath)
      }
  end codeMotionAcrossAFileRename

  @TestFactory
  def codeMotionAcrossTwoFilesWhoseContentIsCombinedTogetherToMakeANewReplacementFile()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val proverbsPath: FakePath    = "*** PROVERBS ***"
    val palindromesPath: FakePath = "*** PALINDROMES ***"
    val combinedPath: FakePath    = "*** COMBINED ***"

    Trials.api
      .choose(
        (
          "Concatenation.",
          (proverbs, palindromes),
          (proverbsMeetAgileConsultant, palindromesMeetAgileConsultant),
          concatenatedWordPlay,
          concatenatedWordPlayExpectedMerge
        ),
        (
          "Jumbling.",
          (proverbs, palindromes),
          (proverbsMeetAgileConsultant, palindromesMeetAgileConsultant),
          jumbledWordPlay,
          jumbledWordPlayExpectedMerge
        ),
        (
          "One line moves out of the first half past the end of the second half.",
          (proverbs, palindromes),
          (proverbsMeetAgileConsultant, palindromesMeetAgileConsultant),
          moveToTheEndWordPlay,
          moveToTheEndWordPlayExpectedMerge
        ),
        (
          "Leading lines from both halves are made adjacent.",
          (proverbs, palindromes),
          (proverbsMeetAgileConsultant, palindromesMeetAgileConsultant),
          makeLeadingLinesFromBothHalvesAdjacentWordPlay,
          makeLeadingLinesFromBothHalvesAdjacentWordPlayExpectedMerge
        ),
        (
          "Leading lines from both halves are made adjacent with some leading deletion.",
          (proverbs, palindromes),
          (proverbsMeetAgileConsultant, palindromesMeetAgileConsultant),
          makeLeadingLinesFromBothHalvesAdjacentWithSomeLeadingDeletionWordPlay,
          makeLeadingLinesFromBothHalvesAdjacentWithSomeLeadingDeletionWordPlayExpectedMerge
        )
      )
      .and(Trials.api.booleans)
      .withLimit(10)
      .dynamicTests {
        case (
              (
                label,
                (proverbsBaseContent, palindromesBaseContent),
                (proverbsLeftContent, palindromesLeftContent),
                combinedRightContent,
                expectedMergeContent
              ),
              mirrorImage
            ) =>
          logger.info(s"${fansi.Color.Yellow(s"*** $label ***")}")

          val baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              proverbsPath    -> tokens(proverbsBaseContent).get,
              palindromesPath -> tokens(palindromesBaseContent).get
            ),
            label = "base"
          )

          val leftSources =
            if mirrorImage then
              MappedContentSourcesOfTokens(
                contentsByPath = Map(
                  combinedPath -> tokens(
                    combinedRightContent
                  ).get
                ),
                label = "right"
              )
            else
              MappedContentSourcesOfTokens(
                contentsByPath = Map(
                  proverbsPath    -> tokens(proverbsLeftContent).get,
                  palindromesPath -> tokens(palindromesLeftContent).get
                ),
                label = "left"
              )

          val rightSources =
            if mirrorImage then
              MappedContentSourcesOfTokens(
                contentsByPath = Map(
                  proverbsPath    -> tokens(proverbsLeftContent).get,
                  palindromesPath -> tokens(palindromesLeftContent).get
                ),
                label = "left"
              )
            else
              MappedContentSourcesOfTokens(
                contentsByPath = Map(
                  combinedPath -> tokens(
                    combinedRightContent
                  ).get
                ),
                label = "right"
              )

          val Right(sectionedCode) = SectionedCode.of(
            baseSources = baseSources,
            leftSources = leftSources,
            rightSources = rightSources
          )(configuration): @unchecked

          val (mergeResultsByPath, moveDestinationsReport) =
            sectionedCode.merge

          logger.info(
            s"""
               |${fansi.Color.Yellow(s"Final move destinations report...")}
               |
               |${fansi.Color
                .Green(moveDestinationsReport.summarizeInText.mkString("\n"))}
               |""".stripMargin
          )

          verifyContent(combinedPath, mergeResultsByPath)(
            tokens(expectedMergeContent).get
          )

          verifyAbsenceOfContent(proverbsPath, mergeResultsByPath)

          verifyAbsenceOfContent(palindromesPath, mergeResultsByPath)
      }
  end codeMotionAcrossTwoFilesWhoseContentIsCombinedTogetherToMakeANewReplacementFile

  @Test
  def furtherMigrationOfAMigratedEditAsAnInsertion(): Unit =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val proverbsPath: FakePath        = "*** PROVERBS ***"
    val excisedProverbsPath: FakePath = "*** EXCISED PROVERBS ***"

    val baseSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(
        proverbsPath -> tokens(proverbs).get
      ),
      label = "base"
    )

    val leftSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(
        proverbsPath -> tokens(proverbsWithIntraFileMove).get
      ),
      label = "left"
    )

    val rightSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(
        proverbsPath        -> tokens(leftoverProverbsWithEdit).get,
        excisedProverbsPath -> tokens(excisedProverbs).get
      ),
      label = "right"
    )

    val Right(sectionedCode) = SectionedCode.of(
      baseSources = baseSources,
      leftSources = leftSources,
      rightSources = rightSources
    )(configuration): @unchecked

    val (mergeResultsByPath, moveDestinationsReport) =
      sectionedCode.merge

    logger.info(
      s"""
         |${fansi.Color.Yellow(s"Final move destinations report...")}
         |
         |${fansi.Color
          .Green(moveDestinationsReport.summarizeInText.mkString("\n"))}
         |""".stripMargin
    )

    verifyContent(excisedProverbsPath, mergeResultsByPath)(
      tokens(excisedProverbsExpectedMerge).get
    )

    verifyContent(proverbsPath, mergeResultsByPath)(
      tokens(leftOverProverbsExpectedMerge).get
    )

  end furtherMigrationOfAMigratedEditAsAnInsertion

  @Test
  def codeMotionAmbiguousWithAPreservation(): Unit =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      // Need a large value for this, as the single-character tokenization
      // yields runs of repeated tokens, thus causing lots of ambiguous
      // overlaps.
      ambiguousMatchesThreshold = 200
    )

    val ehs  = "A".repeat(10)
    val ease = "e".repeat(11)
    val ayes = "I".repeat(12)
    val owes = "o".repeat(13)
    val ewes = "U".repeat(14)
    val wise = "y".repeat(5)

    val bees   = "b".repeat(20)
    val seize  = "c".repeat(21)
    val peas   = "p".repeat(7)
    val queues = "q".repeat(22)

    // On the left, the initial `ease` and the `ayes` go to the end, swapping
    // around. There is however another fixed `ease`, isolated by `peas` being
    // inserted on the left and `queues` being inserted on the right. The moving
    // `ease` is edited into `bees`, and the `ayes` anchors the `seize`.

    val baseText = ehs ++ ease ++ ayes ++ owes ++ ewes ++ ease ++ wise

    val leftText = ehs ++ owes ++ ewes ++ peas ++ ease ++ wise ++ ayes ++ ease

    val rightText =
      ehs ++ bees ++ ayes ++ seize ++ owes ++ ewes ++ ease ++ queues ++ wise

    val expectedMergeText =
      ehs ++ owes ++ ewes ++ peas ++ ease ++ queues ++ wise ++ ayes ++ seize ++ bees

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    val tokenRegex = raw".".r.anchored

    def stuntDoubleTokens(content: String): Vector[Token] = tokenRegex
      .findAllMatchIn(content)
      .map(_.group(0).nn)
      .map(Token.Significant.apply)
      .toVector

    val baseSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(
        placeholderPath -> stuntDoubleTokens(baseText)
      ),
      label = "base"
    )

    val leftSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(
        placeholderPath -> stuntDoubleTokens(leftText)
      ),
      label = "left"
    )

    val rightSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(
        placeholderPath -> stuntDoubleTokens(rightText)
      ),
      label = "right"
    )

    val Right(sectionedCode) = SectionedCode.of(
      baseSources = baseSources,
      leftSources = leftSources,
      rightSources = rightSources
    )(configuration): @unchecked

    val (mergeResultsByPath, moveDestinationsReport) =
      sectionedCode.merge

    logger.info(
      s"""
         |${fansi.Color.Yellow(s"Final move destinations report...")}
         |
         |${fansi.Color.Green(
          moveDestinationsReport.summarizeInText.mkString("\n")
        )}
         |""".stripMargin
    )

    verifyContent(placeholderPath, mergeResultsByPath)(
      stuntDoubleTokens(expectedMergeText)
    )
  end codeMotionAmbiguousWithAPreservation

  @Test
  def coincidences(): Unit =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    val baseSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(placeholderPath -> tokens(coincidencesBase).get),
      label = "base"
    )
    val leftSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(placeholderPath -> tokens(coincidencesLeft).get),
      label = "left"
    )
    val rightSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(placeholderPath -> tokens(coincidencesRight).get),
      label = "right"
    )

    val Right(sectionedCode) = SectionedCode.of(
      baseSources = baseSources,
      leftSources = leftSources,
      rightSources = rightSources
    )(configuration): @unchecked

    val (mergeResultsByPath, _) =
      sectionedCode.merge

    verifyContent(placeholderPath, mergeResultsByPath)(
      tokens(coincidencesExpectedMerge).get
    )
  end coincidences

  @TestFactory
  def simpleCodeMotionAcrossAFileRenameExamples(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val originalPath: FakePath = "*** ORIGINAL ***"
    val renamedPath: FakePath  = "*** RENAMED ***"

    Trials.api
      .choose(
        (
          "Pure move.",
          "Anchor",
          "Anchor",
          "Anchor",
          "Anchor"
        ),
        (
          "Edit migration.",
          "Edited",
          "Edited",
          "MigratedEdit",
          "MigratedEdit"
        ),
        (
          "Edit migration preceded by a pure move.",
          "PrecedingAnchor Edited",
          "PrecedingAnchor Edited",
          "PrecedingAnchor MigratedEdit",
          "PrecedingAnchor MigratedEdit"
        ),
        (
          "Edit migration succeeded by a pure move.",
          "Edited SucceedingAnchor",
          "Edited SucceedingAnchor",
          "MigratedEdit SucceedingAnchor",
          "MigratedEdit SucceedingAnchor"
        ),
        (
          "Edit migration surrounded by pure moves.",
          "PrecedingAnchor Edited SucceedingAnchor",
          "PrecedingAnchor Edited SucceedingAnchor",
          "PrecedingAnchor MigratedEdit SucceedingAnchor",
          "PrecedingAnchor MigratedEdit SucceedingAnchor"
        ),
        // This has been commented out, because nothing actually moves; in fact
        // the original path is just deleted.
//        (
//          "Edit capture.",
//          "Edited",
//          "CapturedEdit",
//          "Edited",
//          "CapturedEdit"
//        ),
        (
          "Edit capture preceded by a pure move.",
          "PrecedingAnchor Edited",
          "PrecedingAnchor CapturedEdit",
          "PrecedingAnchor Edited",
          "PrecedingAnchor CapturedEdit"
        ),
        (
          "Edit capture succeeded by a pure move.",
          "Edited SucceedingAnchor",
          "CapturedEdit SucceedingAnchor",
          "Edited SucceedingAnchor",
          "CapturedEdit SucceedingAnchor"
        ),
        (
          "Edit capture surrounded by pure moves.",
          "PrecedingAnchor Edited SucceedingAnchor",
          "PrecedingAnchor CapturedEdit SucceedingAnchor",
          "PrecedingAnchor Edited SucceedingAnchor",
          "PrecedingAnchor CapturedEdit SucceedingAnchor"
        ),
        (
          "Deletion migration.",
          "Deleted",
          "Deleted",
          "",
          ""
        ),
        (
          "Deletion migration preceded by a pure move.",
          "PrecedingAnchor Deleted",
          "PrecedingAnchor Deleted",
          "PrecedingAnchor",
          "PrecedingAnchor"
        ),
        (
          "Deletion migration succeeded by a pure move.",
          "Deleted SucceedingAnchor",
          "Deleted SucceedingAnchor",
          "MigratedEdit",
          "MigratedEdit"
        ),
        (
          "Deletion migration surrounded by pure moves.",
          "PrecedingAnchor Deleted SucceedingAnchor",
          "PrecedingAnchor Deleted SucceedingAnchor",
          "PrecedingAnchor SucceedingAnchor",
          "PrecedingAnchor SucceedingAnchor"
        ),
        // This has been commented out, because nothing actually moves; in fact
        // the original path is just deleted.
//        (
//          "Deletion capture.",
//          "Deleted",
//          "",
//          "Deleted",
//          ""
//        ),
        (
          "Deletion capture preceded by a pure move.",
          "PrecedingAnchor Deleted",
          "PrecedingAnchor",
          "PrecedingAnchor Deleted",
          "PrecedingAnchor"
        ),
        (
          "Deletion capture succeeded by a pure move.",
          "Deleted SucceedingAnchor",
          "SucceedingAnchor",
          "Deleted SucceedingAnchor",
          "SucceedingAnchor"
        ),
        (
          "Deletion capture surrounded by pure moves.",
          "PrecedingAnchor Deleted SucceedingAnchor",
          "PrecedingAnchor SucceedingAnchor",
          "PrecedingAnchor Deleted SucceedingAnchor",
          "PrecedingAnchor SucceedingAnchor"
        ),
        (
          "Insertion migration preceded by a pure move.",
          "PrecedingAnchor",
          "PrecedingAnchor",
          "PrecedingAnchor MigratedInsertion",
          "PrecedingAnchor MigratedInsertion"
        ),
        (
          "Insertion migration succeeded by a pure move.",
          "SucceedingAnchor",
          "SucceedingAnchor",
          "MigratedInsertion SucceedingAnchor",
          "MigratedInsertion SucceedingAnchor"
        ),
        (
          "Insertion migration surrounded by pure moves.",
          "PrecedingAnchor SucceedingAnchor",
          "PrecedingAnchor SucceedingAnchor",
          "PrecedingAnchor MigratedInsertion SucceedingAnchor",
          "PrecedingAnchor MigratedInsertion SucceedingAnchor"
        ),
        (
          "Insertion capture preceded by a pure move.",
          "PrecedingAnchor",
          "PrecedingAnchor CapturedInsertion",
          "PrecedingAnchor",
          "PrecedingAnchor CapturedInsertion"
        ),
        (
          "Insertion capture succeeded by a pure move.",
          "SucceedingAnchor",
          "CapturedInsertion SucceedingAnchor",
          "SucceedingAnchor",
          "CapturedInsertion SucceedingAnchor"
        ),
        (
          "Insertion capture surrounded by pure moves.",
          "PrecedingAnchor SucceedingAnchor",
          "PrecedingAnchor CapturedInsertion SucceedingAnchor",
          "PrecedingAnchor SucceedingAnchor",
          "PrecedingAnchor CapturedInsertion SucceedingAnchor"
        )
      )
      .and(Trials.api.booleans)
      .withLimit(100)
      .dynamicTests {
        case (
              (
                label,
                baseOriginalContent,
                leftRenamedContent,
                rightOriginalContent,
                expectedRenamedMergeContent
              ),
              mirrorImage
            ) =>
          logger.info(s"${fansi.Color.Yellow(s"*** $label ***")}")

          val baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              originalPath -> tokens(baseOriginalContent).get
            ),
            label = "base"
          )

          val (leftSources, rightSources) =
            if mirrorImage then
              (
                MappedContentSourcesOfTokens(
                  contentsByPath = Map(
                    originalPath -> tokens(rightOriginalContent).get
                  ),
                  label = "left"
                ),
                MappedContentSourcesOfTokens(
                  contentsByPath = Map(
                    renamedPath -> tokens(leftRenamedContent).get
                  ),
                  label = "right"
                )
              )
            else
              (
                MappedContentSourcesOfTokens(
                  contentsByPath = Map(
                    renamedPath -> tokens(leftRenamedContent).get
                  ),
                  label = "left"
                ),
                MappedContentSourcesOfTokens(
                  contentsByPath = Map(
                    originalPath -> tokens(rightOriginalContent).get
                  ),
                  label = "right"
                )
              )

          val Right(sectionedCode) = SectionedCode.of(
            baseSources = baseSources,
            leftSources = leftSources,
            rightSources = rightSources
          )(configuration): @unchecked

          val (mergeResultsByPath, moveDestinationsReport) =
            sectionedCode.merge

          logger.info(
            s"""
               |${fansi.Color.Yellow(s"Final move destinations report...")}
               |
               |${fansi.Color
                .Green(moveDestinationsReport.summarizeInText.mkString("\n"))}
               |""".stripMargin
          )

          verifyContent(renamedPath, mergeResultsByPath)(
            tokens(expectedRenamedMergeContent).get
          )

          verifyAbsenceOfContent(originalPath, mergeResultsByPath)
      }
  end simpleCodeMotionAcrossAFileRenameExamples

  private def verifyContent(
      path: FakePath,
      mergeResultsByPath: Map[FakePath, MergeResult[Token]]
  )(
      expectedTokens: IndexedSeq[Token],
      equality: (Token, Token) => Boolean = Token.equality
  ): Unit =
    val prelude =
      s"""
         |${fansi.Color.Yellow(s"Checking $path...")}
         |
         |${fansi.Color.Yellow("Expected:")}
         |${fansi.Color.Green(reconstituteTextFrom(expectedTokens))}
         |""".stripMargin

    (mergeResultsByPath(path): @unchecked) match
      case FullyMerged(result) =>
        logger.info(prelude ++ s"""
             |${fansi.Color.Yellow("Fully merged result:")}
             |${fansi.Color.Green(reconstituteTextFrom(result))}
             |""".stripMargin)

        assert(result.corresponds(expectedTokens)(equality))
      case MergedWithConflicts(baseResult, leftResult, rightResult) =>
        logger.info(prelude ++ s"""
             |${fansi.Color.Red(s"Base result:")}
             |${fansi.Color.Green(reconstituteTextFrom(baseResult))}
             |${fansi.Color.Red(s"Left result:")}
             |${fansi.Color.Green(reconstituteTextFrom(leftResult))}
             |${fansi.Color.Red(s"Right result:")}
             |${fansi.Color.Green(reconstituteTextFrom(rightResult))}
             |""".stripMargin)

        fail("Should have seen a clean merge.")
    end match
  end verifyContent

  private def verifyAbsenceOfContent(
      path: FakePath,
      mergeResultsByPath: Map[FakePath, MergeResult[Token]]
  ): Unit =
    (mergeResultsByPath(path): @unchecked) match
      case FullyMerged(result) =>
        assert(
          result.isEmpty,
          fansi.Color
            .Yellow(
              s"\nShould not have this content at $path...\n"
            )
            .render + fansi.Color
            .Green(
              reconstituteTextFrom(result)
            )
            .render
        )
      case MergedWithConflicts(baseResult, leftResult, rightResult) =>
        fail(
          fansi.Color
            .Yellow(
              s"\nShould not have this content at $path...\n"
            )
            .render
            + fansi.Color.Red(s"\nBase result...\n")
            + fansi.Color.Green(reconstituteTextFrom(baseResult)).render
            + fansi.Color.Red(s"\nLeft result...\n")
            + fansi.Color.Green(reconstituteTextFrom(leftResult)).render
            + fansi.Color.Red(s"\nRight result...\n").render
            + fansi.Color.Green(reconstituteTextFrom(rightResult)).render
        )
    end match
  end verifyAbsenceOfContent

  @TestFactory
  def forwardingThroughCodeMotionAcrossAFileRenameExamples(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val originalPath: FakePath  = "*** ORIGINAL ***"
    val renamedPath: FakePath   = "*** RENAMED ***"
    val forwardedPath: FakePath = "*** FORWARDED ***"

    Trials.api
      .choose(
        (
          "Forwarded pure move preceded by a pure move.",
          ("PrecedingAnchor", "Forwarded"),
          ("PrecedingAnchor", "Forwarded"),
          "PrecedingAnchor Forwarded",
          "PrecedingAnchor Forwarded"
        ),
        (
          "Forwarded pure move succeeded by a pure move.",
          ("SucceedingAnchor", "Forwarded"),
          ("SucceedingAnchor", "Forwarded"),
          "Forwarded SucceedingAnchor",
          "Forwarded SucceedingAnchor"
        ),
        (
          "Forwarded pure move surrounded by pure moves.",
          ("PrecedingAnchor SucceedingAnchor", "Forwarded"),
          ("PrecedingAnchor SucceedingAnchor", "Forwarded"),
          "PrecedingAnchor Forwarded SucceedingAnchor",
          "PrecedingAnchor Forwarded SucceedingAnchor"
        ),
        (
          "Forwarded edit preceded by a pure move.",
          ("PrecedingAnchor", "ForwardedEdited"),
          ("PrecedingAnchor", "ForwardedEdit"),
          "PrecedingAnchor ForwardedEdited",
          "PrecedingAnchor ForwardedEdit"
        ),
        (
          "Forwarded edit succeeded by a pure move.",
          ("SucceedingAnchor", "ForwardedEdited"),
          ("SucceedingAnchor", "ForwardedEdit"),
          "ForwardedEdited SucceedingAnchor",
          "ForwardedEdit SucceedingAnchor"
        ),
        (
          "Forwarded edit surrounded by pure moves.",
          ("PrecedingAnchor SucceedingAnchor", "ForwardedEdited"),
          ("PrecedingAnchor SucceedingAnchor", "ForwardedEdit"),
          "PrecedingAnchor ForwardedEdited SucceedingAnchor",
          "PrecedingAnchor ForwardedEdit SucceedingAnchor"
        ),
        (
          "Forwarded deletion preceded by a pure move.",
          ("PrecedingAnchor", "ForwardedDeleted"),
          ("PrecedingAnchor", ""),
          "PrecedingAnchor ForwardedDeleted",
          "PrecedingAnchor"
        ),
        (
          "Forwarded deletion succeeded by a pure move.",
          ("SucceedingAnchor", "ForwardedDeleted"),
          ("SucceedingAnchor", ""),
          "ForwardedDeleted SucceedingAnchor",
          "SucceedingAnchor"
        ),
        (
          "Forwarded deletion surrounded by pure moves.",
          ("PrecedingAnchor SucceedingAnchor", "ForwardedDeleted"),
          ("PrecedingAnchor SucceedingAnchor", ""),
          "PrecedingAnchor ForwardedDeleted SucceedingAnchor",
          "PrecedingAnchor SucceedingAnchor"
        ),
        (
          "Combined forwarded edit and deletion preceded by a pure move.",
          ("PrecedingAnchor", "ForwardedEdited ForwardedDeleted"),
          ("PrecedingAnchor", "ForwardedEdit"),
          "PrecedingAnchor ForwardedDeleted ForwardedEdited",
          "PrecedingAnchor ForwardedEdit"
        ),
        (
          "Combined forwarded edit and deletion succeeded by a pure move.",
          ("SucceedingAnchor", "ForwardedEdited ForwardedDeleted"),
          ("SucceedingAnchor", "ForwardedEdit"),
          "ForwardedDeleted ForwardedEdited SucceedingAnchor",
          "ForwardedEdit SucceedingAnchor"
        ),
        (
          "Combined forwarded edit and deletion surrounded by pure moves.",
          (
            "PrecedingAnchor SucceedingAnchor",
            "ForwardedEdited ForwardedDeleted"
          ),
          ("PrecedingAnchor SucceedingAnchor", "ForwardedEdit"),
          "PrecedingAnchor ForwardedDeleted ForwardedEdited SucceedingAnchor",
          "PrecedingAnchor ForwardedEdit SucceedingAnchor"
        ),
        (
          "Crazy mixed bag with multiplexed forwarded edit preceded by a pure move.",
          (
            "PrecedingAnchor Deleted EditedOne EditedTwo",
            "ForwardedEditedOne ForwardedEditedTwo"
          ),
          (
            "PrecedingAnchor EditedOne CapturedEdit",
            "ForwardedMultiplexedEdit"
          ),
          "PrecedingAnchor Inserted Deleted ForwardedEditedTwo Edit ForwardedEditedOne EditedTwo",
          "PrecedingAnchor Inserted ForwardedMultiplexedEdit Edit ForwardedMultiplexedEdit CapturedEdit"
        ),
        (
          "Crazy mixed bag with multiplexed forwarded edit succeeded by a pure move.",
          (
            "Deleted EditedOne EditedTwo SucceedingAnchor",
            "ForwardedEditedOne ForwardedEditedTwo"
          ),
          (
            "EditedOne CapturedEdit SucceedingAnchor",
            "ForwardedMultiplexedEdit"
          ),
          "Inserted Deleted ForwardedEditedTwo Edit ForwardedEditedOne EditedTwo SucceedingAnchor",
          "Inserted ForwardedMultiplexedEdit Edit ForwardedMultiplexedEdit CapturedEdit SucceedingAnchor"
        ),
        (
          "Crazy mixed bag with multiplexed forwarded edit surrounded by pure moves.",
          (
            "PrecedingAnchor Deleted EditedOne EditedTwo SucceedingAnchor",
            "ForwardedEditedOne ForwardedEditedTwo"
          ),
          (
            "PrecedingAnchor EditedOne CapturedEdit SucceedingAnchor",
            "ForwardedMultiplexedEdit"
          ),
          "PrecedingAnchor Inserted Deleted ForwardedEditedTwo Edit ForwardedEditedOne EditedTwo SucceedingAnchor",
          "PrecedingAnchor Inserted ForwardedMultiplexedEdit Edit ForwardedMultiplexedEdit CapturedEdit SucceedingAnchor"
        ),
        (
          "Multiple forwarded pure moves landing in migrated edit.",
          ("Edited", "ForwardedMoveOne ForwardedMoveTwo ForwardedMoveThree"),
          ("Edited", "ForwardedMoveOne ForwardedMoveTwo ForwardedMoveThree"),
          "ForwardedMoveThree ForwardedMoveTwo ForwardedMoveOne",
          "ForwardedMoveThree ForwardedMoveTwo ForwardedMoveOne"
        ),
        (
          "Combined forwarded edit landing in migrated edit.",
          (
            "Edited",
            "ForwardedEditedOne ForwardedEditedTwo ForwardedEditedThree"
          ),
          ("Edited", "CombinedForwardedEdit"),
          "ForwardedEditedThree ForwardedEditedTwo ForwardedEditedOne",
          "CombinedForwardedEdit"
        ),
        (
          "Combined forwarded deletions landing in migrated edit.",
          (
            "Edited",
            "ForwardedDeletedOne ForwardedDeletedTwo ForwardedDeletedThree"
          ),
          ("Edited", ""),
          "ForwardedDeletedThree ForwardedDeletedTwo ForwardedDeletedOne",
          ""
        ),
        (
          "Multiple double-forwarded edits landing in migrated edit.",
          (
            "Edited ForwardedEditOne ForwardedEditTwo ForwardedEditThree",
            "ForwardedEditedOne DeletedOne ForwardedEditedTwo DeletedTwo ForwardedEditedThree"
          ),
          (
            "Edited",
            "ForwardedEditOne DeletedOne ForwardedEditTwo DeletedTwo ForwardedEditThree"
          ),
          "ForwardedEditedThree ForwardedEditedTwo ForwardedEditedOne",
          "ForwardedEditThree ForwardedEditTwo ForwardedEditOne"
        )
      )
      .and(Trials.api.booleans)
      .withLimit(100)
      .dynamicTests {
        case (
              (
                label,
                (baseOriginalContent, baseForwardedContent),
                (leftRenamedContent, leftForwardedContent),
                rightOriginalContent,
                expectedRenamedMergeContent
              ),
              mirrorImage
            ) =>
          logger.info(s"${fansi.Color.Yellow(s"*** $label ***")}")

          val baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(
              originalPath  -> tokens(baseOriginalContent).get,
              forwardedPath -> tokens(baseForwardedContent).get
            ),
            label = "base"
          )

          val (leftSources, rightSources) =
            if mirrorImage then
              (
                MappedContentSourcesOfTokens(
                  contentsByPath = Map(
                    originalPath -> tokens(
                      rightOriginalContent
                    ).get
                  ),
                  label = "left"
                ),
                MappedContentSourcesOfTokens(
                  contentsByPath = Map(
                    renamedPath   -> tokens(leftRenamedContent).get,
                    forwardedPath -> tokens(leftForwardedContent).get
                  ),
                  label = "right"
                )
              )
            else
              (
                MappedContentSourcesOfTokens(
                  contentsByPath = Map(
                    renamedPath   -> tokens(leftRenamedContent).get,
                    forwardedPath -> tokens(leftForwardedContent).get
                  ),
                  label = "left"
                ),
                MappedContentSourcesOfTokens(
                  contentsByPath = Map(
                    originalPath -> tokens(
                      rightOriginalContent
                    ).get
                  ),
                  label = "right"
                )
              )

          val Right(sectionedCode) = SectionedCode.of(
            baseSources = baseSources,
            leftSources = leftSources,
            rightSources = rightSources
          )(configuration): @unchecked

          val (mergeResultsByPath, moveDestinationsReport) =
            sectionedCode.merge

          logger.info(
            s"""
               |${fansi.Color.Yellow(s"Final move destinations report...")}
               |
               |${fansi.Color
                .Green(moveDestinationsReport.summarizeInText.mkString("\n"))}
               |""".stripMargin
          )

          verifyContent(renamedPath, mergeResultsByPath)(
            tokens(expectedRenamedMergeContent).get
          )

          verifyAbsenceOfContent(originalPath, mergeResultsByPath)

          verifyAbsenceOfContent(forwardedPath, mergeResultsByPath)
      }
  end forwardingThroughCodeMotionAcrossAFileRenameExamples

  @Test
  def multipleEditForwarding(): Unit =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 100
    )

    val finalEditDestinationPath = "*** DELTA ***"

    val hoppingPaths = Seq("*** ALPHA ***", "*** BETA ***", "*** GAMMA ***")

    val paths: Seq[FakePath] = hoppingPaths :+ finalEditDestinationPath

    val leftMoveContents = (1 to 3).map(2 * _)

    val rightMoveContents = leftMoveContents.map(_ - 1)

    val forwardedEdit = -457643

    val filler = (1 to 10).map(100 * _).mkString(" ")

    // For each base path, the first half of the content moves intra-file on the
    // right and inter-file on the left.
    val basePathContents = (rightMoveContents zip leftMoveContents).map {
      case (rightMoveSource, leftMoveSource) =>
        s"$rightMoveSource $filler $leftMoveSource"
    } :+ filler

    // We start with the edit to be forwarded, which bounces the move
    // destinations up by one.
    val leftPathContents =
      (forwardedEdit +: leftMoveContents).map(leading => s"$leading $filler")

    val rightPathContents =
      rightMoveContents.map(trailing => s"$filler $trailing") :+ filler

    val expectedContentForFinalEditDestinationPath = s"$forwardedEdit $filler"

    val baseSources = MappedContentSourcesOfTokens(
      contentsByPath = (paths zip basePathContents.map(tokens(_).get)).toMap,
      label = "base"
    )

    val leftSources = MappedContentSourcesOfTokens(
      contentsByPath = (paths zip leftPathContents.map(tokens(_).get)).toMap,
      label = "left"
    )

    val rightSources = MappedContentSourcesOfTokens(
      contentsByPath = (paths zip rightPathContents.map(tokens(_).get)).toMap,
      label = "right"
    )

    val Right(sectionedCode) = SectionedCode.of(
      baseSources = baseSources,
      leftSources = leftSources,
      rightSources = rightSources
    )(configuration): @unchecked

    val (mergeResultsByPath, moveDestinationsReport) =
      sectionedCode.merge

    logger.info(
      s"""
         |${fansi.Color.Yellow(s"Final move destinations report...")}
         |
         |${fansi.Color
          .Green(moveDestinationsReport.summarizeInText.mkString("\n"))}
         |""".stripMargin
    )

    hoppingPaths.foreach(hoppingPath =>
      verifyContent(hoppingPath, mergeResultsByPath)(
        tokens(filler).get
      )
    )

    verifyContent(finalEditDestinationPath, mergeResultsByPath)(
      tokens(expectedContentForFinalEditDestinationPath).get
    )
  end multipleEditForwarding

  @TestFactory
  def issue126BugReproduction(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val baseText = "AmbiguousABCAmbiguousDE"

      val leftText = "AmbiguousABCDEAmbiguous"

      val rightText = "EditABCAmbiguousDE"

      val expectedMergeText = "EditABCDEAmbiguous"

      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      val tokenRegex = raw"Ambiguous|Edit|A|B|C|D|E".r.anchored

      def stuntDoubleTokens(content: String): Vector[Token] = tokenRegex
        .findAllMatchIn(content)
        .map(_.group(0).nn)
        .map(Token.Significant.apply)
        .toVector

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> stuntDoubleTokens(baseText)),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> stuntDoubleTokens(
            if mirrorImage then rightText else leftText
          )
        ),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> stuntDoubleTokens(
            if mirrorImage then leftText else rightText
          )
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyContent(placeholderPath, mergeResultsByPath)(
        stuntDoubleTokens(expectedMergeText)
      )
    }
  end issue126BugReproduction

  @TestFactory
  def contentIsEmptiedOnOneSide(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val emptyText = ""

      val baseText = "Um, ah, mumble, mumble, erm..."

      val leftText = "Um,\tah, mumble,\nmumble, erm..."

      val rightText = emptyText

      // NOTE: this is similar to the situation in
      // `SectionedCodeExtensionTest.fileIsAbsentOnOneSide`. Here, the
      // emptying of the content on one side is merged in.
      val expectedMergeText = emptyText

      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> tokens(baseText).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> tokens(
            if mirrorImage then rightText else leftText
          ).get
        ),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> tokens(
            if mirrorImage then leftText else rightText
          ).get
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyContent(placeholderPath, mergeResultsByPath)(
        tokens(expectedMergeText).get
      )
    }
  end contentIsEmptiedOnOneSide

  @TestFactory
  def fileIsAbsentOnOneSide(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val baseText = "Um, ah, mumble, mumble, erm..."

      val leftText = "Um,\tah, mumble,\nmumble, erm..."

      // NOTE: this is similar to the situation in
      // `SectionedCodeExtensionTest.contentIsEmptiedOnOneSide`. In general,
      // we want to emulate Git's treatment of file
      // deletion-versus-modification conflicts, where we want the modified
      // file to stay as is in its entirety. What we see here is a degenerate
      // case of this, where there is no modification at all on the side
      // opposing the file deletion; in this specific situation we do want the
      // content to disappear.
      val emptyText = ""

      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> tokens(baseText).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then Map.empty
          else Map(placeholderPath -> tokens(leftText).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then Map(placeholderPath -> tokens(leftText).get)
          else Map.empty,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyContent(placeholderPath, mergeResultsByPath)(
        tokens(emptyText).get
      )
    }
  end fileIsAbsentOnOneSide

  @TestFactory
  def issue144BugReproduction(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val storyPath: FakePath       = "Story"
      val filmScriptPath: FakePath  = "Film Script"
      val filmTrailerPath: FakePath = "Film Trailer"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(storyPath -> tokens(baselineStory).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(filmTrailer).get
            )
          else Map(storyPath -> tokens(storyWithSpellingChanged).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(storyPath -> tokens(storyWithSpellingChanged).get)
          else
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(filmTrailer).get
            )
        ,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyAbsenceOfContent(storyPath, mergeResultsByPath)

      verifyContent(filmScriptPath, mergeResultsByPath)(
        tokens(expectedFilmScript).get
      )
      verifyContent(filmTrailerPath, mergeResultsByPath)(
        tokens(expectedFilmTrailer).get
      )
    }
  end issue144BugReproduction

  @TestFactory
  def issue561EditedPartialCopyWithMidSectionEditAndFraming(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val editedFilmTrailer =
      "TRAILER:\n" +
        storyPrologue.replace("happy", "cheerful") +
        "\nComing soon!\n"

    val expectedEditedFilmTrailer =
      "TRAILER:\n" +
        storyPrologueWithSpellingChanged.replace("happy", "cheerful") +
        "\nComing soon!\n"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val storyPath: FakePath       = "Story"
      val filmScriptPath: FakePath  = "Film Script"
      val filmTrailerPath: FakePath = "Film Trailer"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(storyPath -> tokens(baselineStory).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(editedFilmTrailer).get
            )
          else Map(storyPath -> tokens(storyWithSpellingChanged).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(storyPath -> tokens(storyWithSpellingChanged).get)
          else
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(editedFilmTrailer).get
            )
        ,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyAbsenceOfContent(storyPath, mergeResultsByPath)

      verifyContent(filmScriptPath, mergeResultsByPath)(
        tokens(expectedFilmScript).get
      )
      verifyContent(filmTrailerPath, mergeResultsByPath)(
        tokens(expectedEditedFilmTrailer).get
      )
    }
  end issue561EditedPartialCopyWithMidSectionEditAndFraming

  @TestFactory
  def issue561EditedPartialCopyWithLeadingAndMidSectionEdits(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val editedFilmTrailer =
      storyPrologue
        .replace("This is", "Here is")
        .replace("mood", "tone")

    val expectedEditedFilmTrailer =
      storyPrologueWithSpellingChanged
        .replace("This is", "Here is")
        .replace("mood", "tone")

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val storyPath: FakePath       = "Story"
      val filmScriptPath: FakePath  = "Film Script"
      val filmTrailerPath: FakePath = "Film Trailer"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(storyPath -> tokens(baselineStory).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(editedFilmTrailer).get
            )
          else Map(storyPath -> tokens(storyWithSpellingChanged).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(storyPath -> tokens(storyWithSpellingChanged).get)
          else
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(editedFilmTrailer).get
            )
        ,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyAbsenceOfContent(storyPath, mergeResultsByPath)

      verifyContent(filmScriptPath, mergeResultsByPath)(
        tokens(expectedFilmScript).get
      )
      verifyContent(filmTrailerPath, mergeResultsByPath)(
        tokens(expectedEditedFilmTrailer).get
      )
    }
  end issue561EditedPartialCopyWithLeadingAndMidSectionEdits

  @TestFactory
  def issue561EditedPartialCopyUnderDefaultCliAmbiguitySettings()
      : DynamicTests =
    // Uses production CLI ambiguity defaults (`minimumAmbiguousMatchSize = 10`,
    // `ambiguousMatchesThreshold = 20`) where the trailer ends with a short
    // shared tail (between `minimumMatchSize` and `minimumAmbiguousMatchSize`)
    // swallowed by the longer script's trailing `AllSides` section.
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val shortTailBase =
      storyPrologue.replace(
        "’ - on more than one level!\n",
        "’ - ok!\n"
      )
    val shortTailEdited =
      storyPrologueWithSpellingChanged.replace(
        "’ - on more than one level!\n",
        "’ - ok!\n"
      )

    val baseDoc          = shortTailBase + "\n\n" + storyPlot
    val spellingDoc      = shortTailEdited + "\n\n" + storyPlot
    val editedTrailerDoc = shortTailBase.replace("happy", "cheerful")
    val expectedTrailer  = shortTailEdited.replace("happy", "cheerful")

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val storyPath: FakePath       = "Story"
      val filmScriptPath: FakePath  = "Film Script"
      val filmTrailerPath: FakePath = "Film Trailer"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(storyPath -> tokens(baseDoc).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(
              filmScriptPath  -> tokens(baseDoc).get,
              filmTrailerPath -> tokens(editedTrailerDoc).get
            )
          else Map(storyPath -> tokens(spellingDoc).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then Map(storyPath -> tokens(spellingDoc).get)
          else
            Map(
              filmScriptPath  -> tokens(baseDoc).get,
              filmTrailerPath -> tokens(editedTrailerDoc).get
            )
        ,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyAbsenceOfContent(storyPath, mergeResultsByPath)

      verifyContent(filmScriptPath, mergeResultsByPath)(
        tokens(spellingDoc).get
      )
      verifyContent(filmTrailerPath, mergeResultsByPath)(
        tokens(expectedTrailer).get
      )
    }
  end issue561EditedPartialCopyUnderDefaultCliAmbiguitySettings

  @TestFactory
  def issue561PartiallyOverlappingCopiesWithConcurrentEdits(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val part1Base =
      "Alpha chapter opens quietly under silver lanterns beside the harbour wall.\n"
    val part1Edited =
      "Alpha chapter opens calmly under silver lanterns beside the harbour wall.\n"

    val part2Base =
      "Bravo chapter describes old compasses, brass astrolabes and faded nautical charts.\n"
    val part2Edited =
      "Bravo chapter describes ancient compasses, brass astrolabes and faded nautical charts.\n"

    val part3Base =
      "Charlie chapter follows two cartographers across frozen valleys towards the northern ridge.\n"
    val part3Edited =
      "Charlie chapter follows three cartographers across frozen valleys towards the northern ridge.\n"

    val part4Base =
      "Delta chapter closes with warm bonfires glowing beneath an endless winter sky.\n"
    val part4Edited =
      "Delta chapter closes with bright bonfires glowing beneath an endless winter sky.\n"

    val baseDoc    = part1Base + part2Base + part3Base + part4Base
    val editedDoc  = part1Edited + part2Edited + part3Edited + part4Edited
    val firstCopy  = part1Base + part2Base + part3Base
    val secondCopy =
      part2Base + part3Base + part4Base.replace("winter", "arctic")
    val expectedFirstCopy =
      part1Edited + part2Edited + part3Edited
    val expectedSecondCopy =
      part2Edited + part3Edited + part4Edited.replace("winter", "arctic")

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val originPath: FakePath     = "Origin"
      val firstCopyPath: FakePath  = "First Copy"
      val secondCopyPath: FakePath = "Second Copy"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(originPath -> tokens(baseDoc).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(
              firstCopyPath  -> tokens(firstCopy).get,
              secondCopyPath -> tokens(secondCopy).get
            )
          else Map(originPath -> tokens(editedDoc).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then Map(originPath -> tokens(editedDoc).get)
          else
            Map(
              firstCopyPath  -> tokens(firstCopy).get,
              secondCopyPath -> tokens(secondCopy).get
            )
        ,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyAbsenceOfContent(originPath, mergeResultsByPath)

      verifyContent(firstCopyPath, mergeResultsByPath)(
        tokens(expectedFirstCopy).get
      )
      verifyContent(secondCopyPath, mergeResultsByPath)(
        tokens(expectedSecondCopy).get
      )
    }
  end issue561PartiallyOverlappingCopiesWithConcurrentEdits

  @TestFactory
  def issue561ThreeWayPartialCopiesWithIndependentEdits(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val editedFilmTrailer = storyPrologue.replace("happy", "cheerful")
    val editedFilmTeaser  = storyPrologue.replace("adversity", "hardship")

    val expectedEditedFilmTrailer =
      storyPrologueWithSpellingChanged.replace("happy", "cheerful")
    val expectedEditedFilmTeaser =
      storyPrologueWithSpellingChanged.replace("adversity", "hardship")

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val storyPath: FakePath       = "Story"
      val filmScriptPath: FakePath  = "Film Script"
      val filmTrailerPath: FakePath = "Film Trailer"
      val filmTeaserPath: FakePath  = "Film Teaser"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(storyPath -> tokens(baselineStory).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(editedFilmTrailer).get,
              filmTeaserPath  -> tokens(editedFilmTeaser).get
            )
          else Map(storyPath -> tokens(storyWithSpellingChanged).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(storyPath -> tokens(storyWithSpellingChanged).get)
          else
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(editedFilmTrailer).get,
              filmTeaserPath  -> tokens(editedFilmTeaser).get
            )
        ,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyAbsenceOfContent(storyPath, mergeResultsByPath)

      verifyContent(filmScriptPath, mergeResultsByPath)(
        tokens(expectedFilmScript).get
      )
      verifyContent(filmTrailerPath, mergeResultsByPath)(
        tokens(expectedEditedFilmTrailer).get
      )
      verifyContent(filmTeaserPath, mergeResultsByPath)(
        tokens(expectedEditedFilmTeaser).get
      )
    }
  end issue561ThreeWayPartialCopiesWithIndependentEdits

  @TestFactory
  def issue561EditedPartialCopyWithMidAndTrailingEdits(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val editedFilmTrailer =
      storyPrologue
        .replace("adversity", "hardship")
        .replace("more than one", "every")

    val expectedEditedFilmTrailer =
      storyPrologueWithSpellingChanged
        .replace("adversity", "hardship")
        .replace("more than one", "every")

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val storyPath: FakePath       = "Story"
      val filmScriptPath: FakePath  = "Film Script"
      val filmTrailerPath: FakePath = "Film Trailer"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(storyPath -> tokens(baselineStory).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(editedFilmTrailer).get
            )
          else Map(storyPath -> tokens(storyWithSpellingChanged).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(storyPath -> tokens(storyWithSpellingChanged).get)
          else
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(editedFilmTrailer).get
            )
        ,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyAbsenceOfContent(storyPath, mergeResultsByPath)

      verifyContent(filmScriptPath, mergeResultsByPath)(
        tokens(expectedFilmScript).get
      )
      verifyContent(filmTrailerPath, mergeResultsByPath)(
        tokens(expectedEditedFilmTrailer).get
      )
    }
  end issue561EditedPartialCopyWithMidAndTrailingEdits

  @TestFactory
  def duplicateCopyMigratesEditsUnderDefaultMinimumAmbiguousMatchSize()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val trailerFraming =
      "A quick montage of dramatic scenes from the forthcoming episodes, then...\n\n"

    val framedFilmTrailer = trailerFraming + storyPrologue

    val expectedFramedFilmTrailer =
      trailerFraming + storyPrologueWithSpellingChanged

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val storyPath: FakePath       = "Story"
      val filmScriptPath: FakePath  = "Film Script"
      val filmTrailerPath: FakePath = "Film Trailer"

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(storyPath -> tokens(baselineStory).get),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(framedFilmTrailer).get
            )
          else Map(storyPath -> tokens(storyWithSpellingChanged).get),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath =
          if mirrorImage then
            Map(storyPath -> tokens(storyWithSpellingChanged).get)
          else
            Map(
              filmScriptPath  -> tokens(filmScript).get,
              filmTrailerPath -> tokens(framedFilmTrailer).get
            )
        ,
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      verifyAbsenceOfContent(storyPath, mergeResultsByPath)

      verifyContent(filmScriptPath, mergeResultsByPath)(
        tokens(expectedFilmScript).get
      )
      verifyContent(filmTrailerPath, mergeResultsByPath)(
        tokens(expectedFramedFilmTrailer).get
      )
    }
  end duplicateCopyMigratesEditsUnderDefaultMinimumAmbiguousMatchSize

  @Test
  def leftAndRightSubsumedDuplicateAllSidesRecoveredUnderDefaultMinimumAmbiguousMatchSize()
      : Unit =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val trailerFraming =
      "A quick montage of dramatic scenes from the forthcoming episodes, then...\n\n"

    val draftAPath: FakePath = "Draft A"
    val draftBPath: FakePath = "Draft B"

    val baseSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(
        draftAPath -> tokens(filmScript).get,
        draftBPath -> tokens(trailerFraming + storyPrologue).get
      ),
      label = "base"
    )
    // Both left and right make the same US-spelling edits in Draft A (creating
    // a large `LeftAndRight` match that subsumes the short `< 10` token
    // unchanged spans between edits) and coincidentally delete Draft B.
    val leftSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(draftAPath -> tokens(expectedFilmScript).get),
      label = "left"
    )
    val rightSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(draftAPath -> tokens(expectedFilmScript).get),
      label = "right"
    )

    val Right(sectionedCode) = SectionedCode.of(
      baseSources = baseSources,
      leftSources = leftSources,
      rightSources = rightSources
    )(configuration): @unchecked

    val allSidesTokenTextsOnDraftA =
      sectionedCode
        .base(draftAPath)
        .sections
        .filter(section =>
          sectionedCode.matchesFor(section).exists(_.isAnAllSidesMatch)
        )
        .flatMap(_.content.map(_.text.trim))
        .toSet

    assert(allSidesTokenTextsOnDraftA.contains("see"))
    assert(allSidesTokenTextsOnDraftA.contains("level"))

    val (mergeResultsByPath, _) = sectionedCode.merge

    assert(!mergeResultsByPath.contains(draftBPath))
    verifyContent(draftAPath, mergeResultsByPath)(
      tokens(expectedFilmScript).get
    )
  end leftAndRightSubsumedDuplicateAllSidesRecoveredUnderDefaultMinimumAmbiguousMatchSize

  @Test
  def issue236BugReproduction(): Unit =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    val baseSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(placeholderPath -> tokens("""
          |                  // This causes trouble .empty[MultiSided[Section[Element]]]
          |                  // etc...
          |                  // etc...
          |                  // and so on...
          |                  // NOTE: avoid use of lenses in the cases below when we
          |                  // already have to pattern match deeply anyway...
          |                  case (
          |                        None,
          |                        None
          |                      ) =>
          |                    // `candidateAnchorDestination` is not an anchor after all,
          |                    // so we can splice in the deferred migration from the
          |                    // previous preceding anchor.
          |                    (
          |                      partialResult
          |                        .appendMigratedSplices(
          |                          deferredSplice
          |                        ) :+ section,
          |                      IndexedSeq.empty,
          |                      false
          |                    )
          |
          |                  case (
          |                        Some(precedingMigrationSplice),
          |                        _
          |                      ) =>
          |                    // We have encountered a succeeding anchor...
          |""".stripMargin).get),
      label = "base"
    )
    val leftSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(placeholderPath -> tokens("""
          |                // etc...
          |                // etc...
          |                // and so forth...
          |                // NOTE: avoid use of lenses in the cases below when we
          |                // already have to pattern match deeply anyway...
          |                case (
          |                      None,
          |                      None
          |                    ) =>
          |                  // `candidateAnchorDestination` is not an anchor after all,
          |                  // so we can splice in the deferred migration from the
          |                  // previous preceding anchor.
          |                  (
          |                    Some(section),
          |                    MergeResult.empty[MultiSided[Section[Element]]],
          |                    false
          |                  ) -> Seq(
          |                    precedingSectionForLoggingContext.notingMigratedSplice(
          |                      deferredSplice
          |                    ),
          |                    MergeResult.of[MultiSided[Section[Element]]](section)
          |                  )
          |
          |                case (
          |                      Some(precedingMigrationSplice),
          |                      _
          |                    ) =>
          |                  // We have encountered a succeeding anchor...
          |                // That constitutes strife .empty[MultiSided[Section[Element]]]
          |""".stripMargin).get),
      label = "left"
    )
    val rightSources = MappedContentSourcesOfTokens(
      contentsByPath = Map(placeholderPath -> tokens("""
          |                  // This causes trouble .empty[MultiSided[Section[Element]]]
          |                  // etc...
          |                  // etc...
          |                  // and so forth...
          |                  // NOTE: avoid use of lenses in the cases below when we
          |                  // already have to pattern match deeply anyway...
          |                  case (
          |                        None,
          |                        None
          |                      ) =>
          |                    // `candidateAnchorDestination` is not an anchor after all,
          |                    // so we can splice in the deferred migration from the
          |                    // previous preceding anchor.
          |                    (
          |                      partialResult
          |                        .appendMigratedSplices(
          |                          deferredSplice
          |                        ) :+ section,
          |                      IndexedSeq.empty,
          |                      false
          |                    )
          |
          |                  case (
          |                        Some(precedingMigrationSplice),
          |                        _
          |                      ) =>
          |                    // We have encountered a succeeding anchor...
          |""".stripMargin).get),
      label = "right"
    )

    val Right(sectionedCode) = SectionedCode.of(
      baseSources = baseSources,
      leftSources = leftSources,
      rightSources = rightSources
    )(configuration): @unchecked

    val (mergeResultsByPath, _) =
      sectionedCode.merge

    val expectedContent =
      """
         |                // etc...
         |                // etc...
         |                // and so forth...
         |                // NOTE: avoid use of lenses in the cases below when we
         |                // already have to pattern match deeply anyway...
         |                case (
         |                      None,
         |                      None
         |                    ) =>
         |                  // `candidateAnchorDestination` is not an anchor after all,
         |                  // so we can splice in the deferred migration from the
         |                  // previous preceding anchor.
         |                  (
         |                    Some(section),
         |                    MergeResult.empty[MultiSided[Section[Element]]],
         |                    false
         |                  ) -> Seq(
         |                    precedingSectionForLoggingContext.notingMigratedSplice(
         |                      deferredSplice
         |                    ),
         |                    MergeResult.of[MultiSided[Section[Element]]](section)
         |                  )
         |
         |                case (
         |                      Some(precedingMigrationSplice),
         |                      _
         |                    ) =>
         |                  // We have encountered a succeeding anchor...
         |                // That constitutes strife .empty[MultiSided[Section[Element]]]
         |""".stripMargin

    verifyContent(placeholderPath, mergeResultsByPath)(
      tokens(expectedContent).get
    )
  end issue236BugReproduction

  @TestFactory
  def lastMinuteConflictResolution(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      val baseTokens = tokens("""
          |Fable, able
          |Cradle, babble
          |Grumble, crumble
          |Coddle, doddle
          |Amble, dandle
          |Double, trouble
          |""".stripMargin).get

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> baseTokens),
        label = "base"
      )
      val sideWithMoveDestinations = tokens("""
          |Fable, able
          |doddle
          |Amble, dandle
          |Grumble, crumble
          |Coddle, doddle
          |Cradle, babble
          |Grumble
          |Double, trouble
          |""".stripMargin).get

      val sideOppositeToMoveDestinations = tokens("""
          |Fable, able
          |Cradle, babble, addle
          |Grumble, crumble
          |Coddle, doddle
          |mumble
          |Amble, dandle
          |Double, trouble
          |""".stripMargin).get

      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideOppositeToMoveDestinations
                              else sideWithMoveDestinations)
        ),
        label = "left"
      )

      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideWithMoveDestinations
                              else sideOppositeToMoveDestinations)
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      val expectedTokens = tokens("""
          |Fable, able
          |doddle
          |mumble
          |Amble, dandle
          |Grumble, crumble
          |Coddle, doddle
          |Cradle, babble, addle
          |Grumble
          |Double, trouble
          |""".stripMargin).get

      verifyContent(placeholderPath, mergeResultsByPath)(expectedTokens)
    }
  end lastMinuteConflictResolution

  @TestFactory
  def lastMinuteConflictResolutionWithMultiSegmentSplice(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      // Same setup as `lastMinuteConflictResolution`, except both sides also
      // insert a shared phrase adjacent to each moved anchor so each boundary
      // splice has two segments: a resolved coincident-insertion segment
      // nearest the anchor and a conflicted segment at the far end away from
      // the anchor.
      val baseTokens = tokens("""
          |Fable, able
          |Cradle, babble
          |Grumble, crumble
          |Noodle, poodle, doodle
          |Coddle, doddle
          |Amble, dandle
          |Double, trouble
          |""".stripMargin).get

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> baseTokens),
        label = "base"
      )
      val sideWithMoveDestinations = tokens("""
          |Fable, able
          |doddle
          |shared, before, amble
          |Amble, dandle
          |Grumble, crumble
          |Noodle, poodle, doodle
          |Coddle, doddle
          |Cradle, babble
          |shared, after, cradle
          |Grumble
          |Double, trouble
          |""".stripMargin).get

      val sideOppositeToMoveDestinations = tokens("""
          |Fable, able
          |Cradle, babble
          |shared, after, cradle
          |, addle
          |Grumble, crumble
          |Noodle, poodle, doodle
          |Coddle, doddle
          |mumble
          |shared, before, amble
          |Amble, dandle
          |Double, trouble
          |""".stripMargin).get

      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideOppositeToMoveDestinations
                              else sideWithMoveDestinations)
        ),
        label = "left"
      )

      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideWithMoveDestinations
                              else sideOppositeToMoveDestinations)
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      val expectedTokens = tokens("""
          |Fable, able
          |doddle
          |mumble
          |shared, before, amble
          |Amble, dandle
          |Grumble, crumble
          |Noodle, poodle, doodle
          |Coddle, doddle
          |Cradle, babble
          |shared, after, cradle
          |, addle
          |Grumble
          |Double, trouble
          |""".stripMargin).get

      verifyContent(placeholderPath, mergeResultsByPath)(expectedTokens)
    }
  end lastMinuteConflictResolutionWithMultiSegmentSplice

  @TestFactory
  def nestedSpliceConflictIsPreservedStructurallyUntilUnpicked(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      // Move `Anchor, moved, block` into the middle of an outer conflict
      // (`Alpha beta gamma` vs `Eta theta iota`), with conflicting adjacent
      // content (`Delta epsilon zeta` vs `Kappa lambda mu`) so the splice merge
      // itself is conflicted and lands inside one arm of the outer conflict.
      val baseTokens = tokens("""
          |Header, line, one
          |Alpha beta gamma
          |Middle, stationary, one
          |Middle, stationary, two
          |Anchor, moved, block
          |Footer, line, one
          |""".stripMargin).get

      val sideWithMoveDestinations = tokens("""
          |Header, line, one
          |Delta epsilon zeta
          |Anchor, moved, block
          |Middle, stationary, one
          |Middle, stationary, two
          |Footer, line, one
          |""".stripMargin).get

      val sideOppositeToMoveDestinations = tokens("""
          |Header, line, one
          |Eta theta iota
          |Middle, stationary, one
          |Middle, stationary, two
          |Kappa lambda mu
          |Anchor, moved, block
          |Footer, line, one
          |""".stripMargin).get

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> baseTokens),
        label = "base"
      )

      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideOppositeToMoveDestinations
                              else sideWithMoveDestinations)
        ),
        label = "left"
      )

      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideWithMoveDestinations
                              else sideOppositeToMoveDestinations)
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge
      val mergeResult             = mergeResultsByPath(placeholderPath)

      assert(mergeResult.isConflicted)
      assert(mergeResult.nestingDepth == 2)

      val MergedWithConflicts(baseOut, leftOut, rightOut) =
        mergeResult: @unchecked

      val expectedBase = tokens("""
          |Header, line, one
          |Alpha beta gamma
          |Middle, stationary, one
          |Middle, stationary, two
          |Footer, line, one
          |""".stripMargin).get

      val expectedOpposite = tokens("""
          |Header, line, one
          |Eta theta iota
          |Middle, stationary, one
          |Middle, stationary, two
          |Footer, line, one
          |""".stripMargin).get

      // When flattened by `MergedWithConflicts`, the anchor's arm preserves
      // both sides of the nested splice conflict (left-first then right).
      val expectedMoveSide =
        if !mirrorImage then tokens("""
              |Header, line, one
              |Delta epsilon zeta
              |Kappa lambda mu
              |Anchor, moved, block
              |Middle, stationary, one
              |Middle, stationary, two
              |Footer, line, one
              |""".stripMargin).get
        else tokens("""
              |Header, line, one
              |Kappa lambda mu
              |Delta epsilon zeta
              |Anchor, moved, block
              |Middle, stationary, one
              |Middle, stationary, two
              |Footer, line, one
              |""".stripMargin).get

      assert(baseOut.corresponds(expectedBase)(Token.equality))
      if !mirrorImage then
        assert(leftOut.corresponds(expectedMoveSide)(Token.equality))
        assert(rightOut.corresponds(expectedOpposite)(Token.equality))
      else
        assert(leftOut.corresponds(expectedOpposite)(Token.equality))
        assert(rightOut.corresponds(expectedMoveSide)(Token.equality))
      end if
    }
  end nestedSpliceConflictIsPreservedStructurallyUntilUnpicked

  @TestFactory
  def trailingSucceedingSpliceInsideConflictStaysInsideItsConflictArm()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      // `Anchor, moved, block` lands at the end of one arm of an outer
      // conflict, immediately before stationary `Middle, stationary, one`, and
      // carries a succeeding splice (`Kappa lambda mu`). That splice must stay
      // inside the anchor's conflict arm rather than leaking out into the
      // following resolved segment.
      val baseTokens = tokens("""
          |Header, line, one
          |Alpha beta gamma
          |Middle, stationary, one
          |Middle, stationary, two
          |Anchor, moved, block
          |Footer, line, one
          |""".stripMargin).get

      val sideWithMoveDestinations = tokens("""
          |Header, line, one
          |Anchor, moved, block
          |Middle, stationary, one
          |Middle, stationary, two
          |Footer, line, one
          |""".stripMargin).get

      val sideOppositeToMoveDestinations = tokens("""
          |Header, line, one
          |Eta theta iota
          |Middle, stationary, one
          |Middle, stationary, two
          |Anchor, moved, block
          |Kappa lambda mu
          |Footer, line, one
          |""".stripMargin).get

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> baseTokens),
        label = "base"
      )

      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideOppositeToMoveDestinations
                              else sideWithMoveDestinations)
        ),
        label = "left"
      )

      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideWithMoveDestinations
                              else sideOppositeToMoveDestinations)
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge
      val mergeResult             = mergeResultsByPath(placeholderPath)

      assert(mergeResult.isConflicted)

      val MergedWithConflicts(baseOut, leftOut, rightOut) =
        mergeResult: @unchecked

      val expectedBase = tokens("""
          |Header, line, one
          |Alpha beta gamma
          |Middle, stationary, one
          |Middle, stationary, two
          |Footer, line, one
          |""".stripMargin).get

      val expectedOpposite = tokens("""
          |Header, line, one
          |Eta theta iota
          |Middle, stationary, one
          |Middle, stationary, two
          |Footer, line, one
          |""".stripMargin).get

      val expectedMoveSide = tokens("""
          |Header, line, one
          |Anchor, moved, block
          |Kappa lambda mu
          |Middle, stationary, one
          |Middle, stationary, two
          |Footer, line, one
          |""".stripMargin).get

      // Crucially, `Kappa lambda mu` must NOT leak into `baseOut` or
      // `expectedOpposite` (which previously happened under `onEachSide`).
      assert(baseOut.corresponds(expectedBase)(Token.equality))
      if !mirrorImage then
        assert(leftOut.corresponds(expectedMoveSide)(Token.equality))
        assert(rightOut.corresponds(expectedOpposite)(Token.equality))
      else
        assert(leftOut.corresponds(expectedOpposite)(Token.equality))
        assert(rightOut.corresponds(expectedMoveSide)(Token.equality))
      end if
    }
  end trailingSucceedingSpliceInsideConflictStaysInsideItsConflictArm

  @TestFactory
  def issue269BugReproduction(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 2
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      // PLAN: set up an edited anchor where the opposite side edit consists of
      // more than one section, namely ("Interloper", "Ancre"). This migrates a
      // preceding splice made from ("Base Input", "Deleted"), ("Opposite side
      // submission", "Deleted") and ("Destination contribution").
      // This is a smoke test; as long as no exception is thrown, we're
      // satisfied.

      val baseTokens = tokens("""
          |First line
          |Second line
          |Third line
          |Fourth line
          |Base input
          |Deleted
          |Anchor
          |Trailing line one
          |Trailing line two
          |Trailing line three
          |Interloper
          |""".stripMargin).get

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> baseTokens),
        label = "base"
      )
      val sideWithMoveDestinations = tokens("""
          |Destination contribution
          |Anchor
          |First line
          |Second line
          |Third line
          |Fourth line
          |Trailing line one
          |Trailing line two
          |Trailing line three
          |Trailing line four
          |Interloper
          |""".stripMargin).get

      val sideOppositeToMoveDestinations = tokens("""
          |First line
          |Second line
          |Third line
          |Fourth line
          |Opposite side submission
          |Deleted
          |Interloper
          |Ancre
          |Trailing line one
          |Trailing line two
          |Trailing line three
          |Interloper
          |""".stripMargin).get

      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideOppositeToMoveDestinations
                              else sideWithMoveDestinations)
        ),
        label = "left"
      )

      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideWithMoveDestinations
                              else sideOppositeToMoveDestinations)
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      assertDoesNotThrow(() => sectionedCode.merge)
    }
  end issue269BugReproduction

  @TestFactory
  def issue272BugReproduction(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 4
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      // PLAN: set up two anchored moves that converge on the same destination;
      // these have differing preceding and succeeding splices associated with
      // them. Verify that both converging splice points are preserved as
      // `Segment.Convergence` rather than silently dropped.

      val baseTokens = tokens("""
          |Jam
          |Anchor
          |Stuff
          |Marmalade
          |Anchor
          |Lemon Curd
          |""".stripMargin).get

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> baseTokens),
        label = "base"
      )
      val sideWithMoveDestinations = tokens("""
          |Blah
          |Jam
          |Marmalade
          |Lemon Curd
          |Bleh
          |Anchor
          |""".stripMargin).get

      val sideOppositeToMoveDestinations = tokens("""
          |Jam
          |Anchor
          |Stuffed
          |Marmalade
          |The Anchor
          |Nonsensical
          |Lemon Curd
          |""".stripMargin).get

      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideOppositeToMoveDestinations
                              else sideWithMoveDestinations)
        ),
        label = "left"
      )

      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideWithMoveDestinations
                              else sideOppositeToMoveDestinations)
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge
      val mergeResult             = mergeResultsByPath(placeholderPath)

      assert(mergeResult.hasConvergences)
      assert(mergeResult.isConflicted)
      assert(!mergeResult.isFullyMerged)

      val Seq(
        MergeResult.Segment.Resolved(prefixTokens),
        MergeResult.Segment.Convergence(precedingAlternatives),
        MergeResult.Segment.Resolved(anchorTokens),
        MergeResult.Segment.Convergence(succeedingAlternatives)
      ) = mergeResult.segments: @unchecked

      val expectedPrefix = tokens("""
          |Blah
          |Jam
          |Marmalade
          |Lemon Curd
          |""".stripMargin).get
      assert(prefixTokens.corresponds(expectedPrefix)(Token.equality))
      assert(anchorTokens.corresponds(tokens("Anchor\n").get)(Token.equality))

      // Preceding splices: copy 1 carries only the destination's `Bleh`, while
      // copy 2 conflicts between `Bleh` and `The`.
      assert(precedingAlternatives.size == 2)
      assert(precedingAlternatives.exists {
        case FullyMerged(alts) =>
          alts.corresponds(tokens("Bleh\n").get)(Token.equality)
        case _ => false
      })
      assert(precedingAlternatives.exists {
        case MergedWithConflicts(baseAlt, leftAlt, rightAlt) =>
          val blehTokens = tokens("Bleh\n").get
          val theTokens  = tokens("The ").get
          baseAlt.isEmpty &&
          (if mirrorImage then
             leftAlt.corresponds(theTokens)(Token.equality) &&
             rightAlt.corresponds(blehTokens)(Token.equality)
           else
             leftAlt.corresponds(blehTokens)(Token.equality) &&
             rightAlt.corresponds(theTokens)(Token.equality))
        case _ => false
      })

      // Succeeding splices: copy 1 conflicts between deleting `Stuff` (on the
      // move side) and editing it to `Stuffed` (on the opposite side), while
      // copy 2 cleanly inserts `Nonsensical`.
      assert(succeedingAlternatives.size == 2)
      assert(succeedingAlternatives.exists {
        case FullyMerged(altTokens) =>
          altTokens.corresponds(tokens("Nonsensical\n").get)(Token.equality)
        case _ => false
      })
      assert(succeedingAlternatives.exists {
        case MergedWithConflicts(baseAlt, leftAlt, rightAlt) =>
          val stuffTokens   = tokens("Stuff\n").get
          val stuffedTokens = tokens("Stuffed\n").get
          baseAlt.corresponds(stuffTokens)(Token.equality) &&
          (if mirrorImage then
             leftAlt.corresponds(stuffedTokens)(Token.equality) &&
             rightAlt.isEmpty
           else
             leftAlt.isEmpty &&
             rightAlt.corresponds(stuffedTokens)(Token.equality))
        case _ => false
      })

      // `inlineConvergences` renders orthogonal convergence markers around both
      // splice convergences while preserving the nested conflict arms across
      // `base`, `left`, and `right`.
      val MergedWithConflicts(baseOut, leftOut, rightOut) =
        mergeResult.inlineConvergences: @unchecked
      val baseText  = reconstituteTextFrom(baseOut)
      val leftText  = reconstituteTextFrom(leftOut)
      val rightText = reconstituteTextFrom(rightOut)
      assert(baseText.contains("{{{{{{{ convergence"))
      assert(baseText.contains("Stuff"))
      assert(baseText.contains("Nonsensical"))
      assert(
        (if mirrorImage then leftText else rightText).contains("Stuffed")
      )
      assert(leftText != rightText)
    }
  end issue272BugReproduction

  @TestFactory
  def issue274BugReproduction(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 1,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 4
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      // PLAN: set up two moves that converge on the same destination; one
      // migrates an edit (`Ancre`) and the other migrates a deletion. Verify
      // both competing changes are preserved in a `Segment.Convergence`.

      val baseTokens = tokens("""
          |Jam
          |Anchor
          |Marmalade
          |Anchor
          |Lemon Curd
          |""".stripMargin).get

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> baseTokens),
        label = "base"
      )
      val sideWithMoveDestinations = tokens("""
          |Blah
          |Jam
          |Marmalade
          |Lemon Curd
          |Bleh
          |Anchor
          |""".stripMargin).get

      val sideOppositeToMoveDestinations = tokens("""
          |Jam
          |Ancre
          |Marmalade
          |Lemon Curd
          |""".stripMargin).get

      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideOppositeToMoveDestinations
                              else sideWithMoveDestinations)
        ),
        label = "left"
      )

      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(
          placeholderPath -> (if mirrorImage then sideWithMoveDestinations
                              else sideOppositeToMoveDestinations)
        ),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge
      val mergeResult             = mergeResultsByPath(placeholderPath)

      assert(mergeResult.hasConvergences)
      assert(!mergeResult.isConflicted)
      assert(!mergeResult.isFullyMerged)

      val Seq(
        MergeResult.Segment.Resolved(prefixTokens),
        MergeResult.Segment.Convergence(alternatives)
      ) = mergeResult.segments: @unchecked

      val expectedPrefix = tokens("""
          |Blah
          |Jam
          |Marmalade
          |Lemon Curd
          |Bleh
          |""".stripMargin).get
      assert(prefixTokens.corresponds(expectedPrefix)(Token.equality))

      val candidateTexts = alternatives.collect { case FullyMerged(altTokens) =>
        reconstituteTextFrom(altTokens).trim
      }.toSet
      assert(candidateTexts == Set("Ancre", ""))

      val FullyMerged(renderedTokens) =
        mergeResult.inlineConvergences: @unchecked
      val renderedText = reconstituteTextFrom(renderedTokens)
      assert(
        renderedText.contains(
          "{{{{{{{ convergence (candidate 1 of 2) (deletion)"
        )
      )
      assert(renderedText.contains("~~~~~~~ candidate 2 of 2"))
      assert(renderedText.contains("Ancre"))
      assert(renderedText.contains("}}}}}}} convergence"))
    }
  end issue274BugReproduction

  @TestFactory
  def issue247BugReproduction(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      val baseTokens = tokens("""
          |Merge a heavily refactored codebase and stay sane.
          |""".stripMargin).get
      val commaSideTokens = tokens("""
          |Merge a heavily refactored codebase and stay in, lame.
          |""".stripMargin).get
      val spaceSideTokens = tokens("""
          |Merge a heavily refactored codebase and stay in lane.
          |""".stripMargin).get

      val leftTokens =
        if mirrorImage then spaceSideTokens else commaSideTokens
      val rightTokens =
        if mirrorImage then commaSideTokens else spaceSideTokens

      val baseSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> baseTokens),
        label = "base"
      )
      val leftSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> leftTokens),
        label = "left"
      )
      val rightSources = MappedContentSourcesOfTokens(
        contentsByPath = Map(placeholderPath -> rightTokens),
        label = "right"
      )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = baseSources,
        leftSources = leftSources,
        rightSources = rightSources
      )(configuration): @unchecked

      val (mergeResultsByPath, _) =
        sectionedCode.merge

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(placeholderPath): @unchecked

      // NOTE: these assertions use `==`, rather than `Token.equality`: this
      // makes them whitespace-sensitive.
      assert(tokens("""
                      |Merge a heavily refactored codebase and stay in.
                      |""".stripMargin).get == baseContent)
      assert(leftTokens == leftContent)
      assert(rightTokens == rightContent)
    }
  end issue247BugReproduction

  @TestFactory
  def conflictBoundaryTrailingWhitespaceIsPreserved(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    enum Scenario:
      case PreservedDropsSpace
      case PreservedAddsSpace
      case CoincidentNewlineVsSpace
    end Scenario

    (Trials.api.choose(Scenario.values) and Trials.api.booleans)
      .withLimit(6)
      .dynamicTests { (scenario, mirrorImage) =>
        val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

        val (baseText, sideAText, sideBText, expectedBaseText) = scenario match
          case Scenario.PreservedDropsSpace =>
            (
              """
                |Merge a heavily refactored codebase and stay in old.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay in, lame.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay in lane.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay in old.
                |""".stripMargin
            )
          case Scenario.PreservedAddsSpace =>
            (
              """
                |Merge a heavily refactored codebase and stay.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay, lame.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay lane.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay.
                |""".stripMargin
            )
          case Scenario.CoincidentNewlineVsSpace =>
            (
              """
                |Merge a heavily refactored codebase and stay sane.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay in
                |, lame.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay in lane.
                |""".stripMargin,
              """
                |Merge a heavily refactored codebase and stay in.
                |""".stripMargin
            )

        val baseTokens         = tokens(baseText).get
        val sideATokens        = tokens(sideAText).get
        val sideBTokens        = tokens(sideBText).get
        val expectedBaseTokens = tokens(expectedBaseText).get

        val leftTokens  = if mirrorImage then sideBTokens else sideATokens
        val rightTokens = if mirrorImage then sideATokens else sideBTokens

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(placeholderPath -> baseTokens),
            label = "base"
          ),
          leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(placeholderPath -> leftTokens),
            label = "left"
          ),
          rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(placeholderPath -> rightTokens),
            label = "right"
          )
        )(configuration): @unchecked

        val (mergeResultsByPath, _) = sectionedCode.merge

        val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
          mergeResultsByPath.get(placeholderPath): @unchecked

        assert(expectedBaseTokens == baseContent)
        assert(leftTokens == leftContent)
        assert(rightTokens == rightContent)
      }
  end conflictBoundaryTrailingWhitespaceIsPreserved

  @TestFactory
  def conflictBoundaryLeadingIndentationIsPreserved(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      val baseTokens = tokens("""
          |def foo():
          |  oldStatement
          |  bar()
          |""".stripMargin).get
      val indentedSideTokens = tokens("""
          |def foo():
          |  if cond:
          |    bar()
          |""".stripMargin).get
      val unindentedSideTokens = tokens("""
          |def foo():
          |  otherStatement
          |  bar()
          |""".stripMargin).get

      val leftTokens =
        if mirrorImage then unindentedSideTokens else indentedSideTokens
      val rightTokens =
        if mirrorImage then indentedSideTokens else unindentedSideTokens

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> baseTokens),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> leftTokens),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> rightTokens),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(placeholderPath): @unchecked

      assert(baseTokens == baseContent)
      assert(leftTokens == leftContent)
      assert(rightTokens == rightContent)
    }
  end conflictBoundaryLeadingIndentationIsPreserved

  @TestFactory
  def nonBoundaryTrailingWhitespaceAfterConflictResolvesNormally()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      val baseTokens = tokens("""
          |def foo():
          |  old bar baz
          |""".stripMargin).get
      val commaSideTokens = tokens("""
          |def foo():
          |  alpha bar, baz
          |""".stripMargin).get
      val plainSideTokens = tokens("""
          |def foo():
          |  beta bar baz
          |""".stripMargin).get

      val leftTokens =
        if mirrorImage then plainSideTokens else commaSideTokens
      val rightTokens =
        if mirrorImage then commaSideTokens else plainSideTokens

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> baseTokens),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> leftTokens),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> rightTokens),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(placeholderPath): @unchecked

      val expectedBase = tokens("""
          |def foo():
          |  old bar, baz
          |""".stripMargin).get
      val expectedCommaSide = tokens("""
          |def foo():
          |  alpha bar, baz
          |""".stripMargin).get
      val expectedPlainSide = tokens("""
          |def foo():
          |  beta bar, baz
          |""".stripMargin).get

      assert(expectedBase == baseContent)
      assert(
        (if mirrorImage then expectedPlainSide
         else expectedCommaSide) == leftContent
      )
      assert(
        (if mirrorImage then expectedCommaSide
         else expectedPlainSide) == rightContent
      )
    }
  end nonBoundaryTrailingWhitespaceAfterConflictResolvesNormally

  @TestFactory
  def singleTokenBetweenTwoConflictsPreservesBothBoundaries(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

      val baseTokens = tokens("""
          |def foo():
          |  oldFirst
          |  mid oldSecond
          |""".stripMargin).get
      val indentedCommaSideTokens = tokens("""
          |def foo():
          |  if cond:
          |    mid, lame
          |""".stripMargin).get
      val unindentedSpaceSideTokens = tokens("""
          |def foo():
          |  otherFirst
          |  mid lane
          |""".stripMargin).get

      val leftTokens =
        if mirrorImage then unindentedSpaceSideTokens
        else indentedCommaSideTokens
      val rightTokens =
        if mirrorImage then indentedCommaSideTokens
        else unindentedSpaceSideTokens

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> baseTokens),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> leftTokens),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> rightTokens),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(placeholderPath): @unchecked

      assert(baseTokens == baseContent)
      assert(leftTokens == leftContent)
      assert(rightTokens == rightContent)
    }
  end singleTokenBetweenTwoConflictsPreservesBothBoundaries

  @TestFactory
  def coincidentEditBoundaryHarvestsBaseTrailingWhitespace(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"
      val helperPath: FakePath      = "*** HELPER ***"

      // Placing `oldTarget1 oldTarget2 oldTarget3` in a separate unchanged
      // helper file creates a section boundary in `base` between `oldWord `
      // and `oldTarget...` without moving `oldTarget...` out of `anchor`.
      val helperTokens =
        tokens("oldTarget1 oldTarget2 oldTarget3").get

      val baseTokens = tokens("""
          |def anchor():
          |  stay oldWord oldTarget1 oldTarget2 oldTarget3 endOne endTwo endThree
          |""".stripMargin).get
      val commaSideTokens = tokens("""
          |def anchor():
          |  stay newWord, leftTarget endOne endTwo endThree
          |""".stripMargin).get
      val spaceSideTokens = tokens("""
          |def anchor():
          |  stay newWord rightTarget endOne endTwo endThree
          |""".stripMargin).get

      val leftTokens  = if mirrorImage then spaceSideTokens else commaSideTokens
      val rightTokens = if mirrorImage then commaSideTokens else spaceSideTokens

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath =
            Map(placeholderPath -> baseTokens, helperPath -> helperTokens),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath =
            Map(placeholderPath -> leftTokens, helperPath -> helperTokens),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath =
            Map(placeholderPath -> rightTokens, helperPath -> helperTokens),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(placeholderPath): @unchecked

      val expectedBaseTokens = tokens("""
          |def anchor():
          |  stay newWord oldTarget1 oldTarget2 oldTarget3 endOne endTwo endThree
          |""".stripMargin).get

      assert(expectedBaseTokens == baseContent)
      assert(leftTokens == leftContent)
      assert(rightTokens == rightContent)
    }
  end coincidentEditBoundaryHarvestsBaseTrailingWhitespace

  @TestFactory
  def coincidentEditBoundaryHarvestsBaseLeadingIndentation(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 3,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 0,
      ambiguousMatchesThreshold = 10
    )

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val placeholderPath: FakePath = "*** STUNT DOUBLE ***"
      val helperPath: FakePath      = "*** HELPER ***"

      // Placing `oldTarget1 oldTarget2 oldTarget3` in a separate unchanged
      // helper file splits `oldTarget...` into its own `base` section before
      // `oldAfter`, so the conflict consumes only `oldTarget...` and `oldAfter`
      // pairs with `newAfter` as a coincident edit whose leading indentation
      // is harvested for `base`.
      val helperTokens =
        tokens("oldTarget1 oldTarget2 oldTarget3").get

      val baseTokens = tokens("""
          |def anchor():
          |  oldTarget1 oldTarget2 oldTarget3
          |  oldAfter
          |  keepTailOne keepTailTwo keepTailThree
          |""".stripMargin).get
      val fourSpaceSideTokens = tokens("""
          |def anchor():
          |  leftTarget
          |    newAfter
          |  keepTailOne keepTailTwo keepTailThree
          |""".stripMargin).get
      val sixSpaceSideTokens = tokens("""
          |def anchor():
          |  rightTarget
          |      newAfter
          |  keepTailOne keepTailTwo keepTailThree
          |""".stripMargin).get

      val leftTokens =
        if mirrorImage then sixSpaceSideTokens else fourSpaceSideTokens
      val rightTokens =
        if mirrorImage then fourSpaceSideTokens else sixSpaceSideTokens

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath =
            Map(placeholderPath -> baseTokens, helperPath -> helperTokens),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath =
            Map(placeholderPath -> leftTokens, helperPath -> helperTokens),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath =
            Map(placeholderPath -> rightTokens, helperPath -> helperTokens),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(placeholderPath): @unchecked

      val expectedBaseTokens = tokens("""
          |def anchor():
          |  oldTarget1 oldTarget2 oldTarget3
          |  newAfter
          |  keepTailOne keepTailTwo keepTailThree
          |""".stripMargin).get

      assert(expectedBaseTokens == baseContent)
      assert(leftTokens == leftContent)
      assert(rightTokens == rightContent)
    }
  end coincidentEditBoundaryHarvestsBaseLeadingIndentation

  @TestFactory
  def deletionVersusEditIsAConflictWithoutCodeMotion(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val baseTokens = tokens("""
          |alpha beta gamma delta
          |middleOne middleTwo middleThree
          |omega psi chi phi
          |""".stripMargin).get

      val deletingSideTokens = tokens("""
          |alpha beta gamma delta
          |omega psi chi phi
          |""".stripMargin).get

      val editingSideTokens = tokens("""
          |alpha beta gamma delta
          |replacementOne replacementTwo replacementThree
          |omega psi chi phi
          |""".stripMargin).get

      val leftTokens =
        if mirrorImage then editingSideTokens else deletingSideTokens
      val rightTokens =
        if mirrorImage then deletingSideTokens else editingSideTokens

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> baseTokens),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> leftTokens),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> rightTokens),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(placeholderPath): @unchecked

      assert(baseTokens == baseContent)
      assert(leftTokens == leftContent)
      assert(rightTokens == rightContent)
    }
  end deletionVersusEditIsAConflictWithoutCodeMotion

  @TestFactory
  def singletonCrossFileTinyMatchDoesNotParticipateInMoves(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val propsPath: FakePath = "*** PROPS ***"
    val docsPath: FakePath  = "*** DOCS ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val propsBaseTokens =
        tokens("propKey propEq oldMajor oldMinor loneToken\n").get
      val propsEditingTokens =
        tokens("propKey propEq newMajor newMinor newPatch\n").get
      val propsOtherTokens =
        tokens("propKey propEq oldMajor oldMinor otherPatch\n").get

      val docsBaseTokens =
        tokens("docOne docTwo docThree docFour docFive\n").get
      val docsModifiedTokens =
        tokens(
          "docOne docTwo docThree docFour docFive addedBefore loneToken addedAfter\n"
        ).get

      val (leftByPath, rightByPath) =
        if mirrorImage then
          Map(
            propsPath -> propsOtherTokens,
            docsPath  -> docsModifiedTokens
          ) -> Map(
            propsPath -> propsEditingTokens,
            docsPath  -> docsBaseTokens
          )
        else
          Map(
            propsPath -> propsEditingTokens,
            docsPath  -> docsBaseTokens
          ) -> Map(
            propsPath -> propsOtherTokens,
            docsPath  -> docsModifiedTokens
          )

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            propsPath -> propsBaseTokens,
            docsPath  -> docsBaseTokens
          ),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = leftByPath,
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = rightByPath,
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, moveDestinationsReport) = sectionedCode.merge

      assert(moveDestinationsReport.sources.isEmpty)
      verifyContent(docsPath, mergeResultsByPath)(docsModifiedTokens)

      val Some(MergedWithConflicts(_, _, _)) =
        mergeResultsByPath.get(propsPath): @unchecked
    }
  end singletonCrossFileTinyMatchDoesNotParticipateInMoves

  @TestFactory
  def singletonIntraFileTinyMatchDoesNotParticipateInMoves(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val placeholderPath: FakePath = "*** STUNT DOUBLE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val baseTokens =
        tokens("headA headB headC loneToken tailA tailB tailC\n").get
      val deletingSideTokens =
        tokens("headA headB headC tailA tailB tailC\n").get
      val editingAndAppendingSideTokens =
        tokens(
          "headA headB headC sideEdit tailA tailB tailC addedBefore loneToken addedAfter\n"
        ).get

      val leftTokens =
        if mirrorImage then editingAndAppendingSideTokens
        else deletingSideTokens
      val rightTokens =
        if mirrorImage then deletingSideTokens
        else editingAndAppendingSideTokens

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> baseTokens),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> leftTokens),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(placeholderPath -> rightTokens),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, moveDestinationsReport) = sectionedCode.merge

      assert(moveDestinationsReport.sources.isEmpty)

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(placeholderPath): @unchecked

      val appendedTail = tokens("addedBefore loneToken addedAfter\n").get
      assert(baseContent.endsWith(appendedTail))
      assert(leftContent.endsWith(appendedTail))
      assert(rightContent.endsWith(appendedTail))
    }
  end singletonIntraFileTinyMatchDoesNotParticipateInMoves

  @TestFactory
  def tinyMatchInLargerParallelMatchesGroupStillParticipatesInMoves()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val originalPath: FakePath = "*** ORIGINAL ***"
    val movedPath: FakePath    = "*** MOVED ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val baseTokens =
        tokens(
          "blockA1 blockA2 blockA3 tinyToken blockB1 blockB2 blockB3\n"
        ).get
      val editedTokens =
        tokens(
          "blockA1 blockA2 blockA3 editedTiny blockB1 blockB2 blockB3\n"
        ).get
      val movedTokens =
        tokens(
          "blockA1 blockA2 blockA3 moveGap1 tinyToken moveGap2 blockB1 blockB2 blockB3\n"
        ).get
      val expectedMergedMovedTokens =
        tokens(
          "blockA1 blockA2 blockA3 moveGap1 editedTiny moveGap2 blockB1 blockB2 blockB3\n"
        ).get

      val (leftByPath, rightByPath) =
        if mirrorImage then
          Map(movedPath -> movedTokens) -> Map(originalPath -> editedTokens)
        else Map(originalPath -> editedTokens) -> Map(movedPath -> movedTokens)

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(originalPath -> baseTokens),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = leftByPath,
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = rightByPath,
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, moveDestinationsReport) = sectionedCode.merge

      assert(
        moveDestinationsReport.sources.exists(section =>
          section.size == 1 && section.content == tokens("tinyToken ").get
        )
      )
      verifyContent(originalPath, mergeResultsByPath)(Vector.empty)
      verifyContent(movedPath, mergeResultsByPath)(expectedMergedMovedTokens)
    }
  end tinyMatchInLargerParallelMatchesGroupStillParticipatesInMoves

  @TestFactory
  def issue548DivergentVersionBumpsConflictCleanlyWithoutCorruptingUnrelatedDocs()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val buildPropertiesPath: FakePath = "project/build.properties"
    val docsPath: FakePath = "documents/designNotes/jobDescription.md"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val baseProps   = tokens("sbt.version=1.13.0\n").get
      val oursProps   = tokens("sbt.version=2.1.1\n").get
      val theirsProps = tokens("sbt.version=1.13.1\n").get

      val baseDocs   = tokens("matching option summary.\n").get
      val theirsDocs =
        tokens("matching option summary.\nmatching (default: `0.0`).\n").get

      val (leftProps, rightProps, leftDocs, rightDocs) =
        if mirrorImage then (theirsProps, oursProps, theirsDocs, baseDocs)
        else (oursProps, theirsProps, baseDocs, theirsDocs)

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            buildPropertiesPath -> baseProps,
            docsPath            -> baseDocs
          ),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            buildPropertiesPath -> leftProps,
            docsPath            -> leftDocs
          ),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(
            buildPropertiesPath -> rightProps,
            docsPath            -> rightDocs
          ),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, moveDestinationsReport) = sectionedCode.merge

      assert(moveDestinationsReport.sources.isEmpty)
      verifyContent(docsPath, mergeResultsByPath)(theirsDocs)

      val Some(MergedWithConflicts(baseContent, leftContent, rightContent)) =
        mergeResultsByPath.get(buildPropertiesPath): @unchecked

      assert(baseProps == baseContent)
      assert(leftProps == leftContent)
      assert(rightProps == rightContent)
    }
  end issue548DivergentVersionBumpsConflictCleanlyWithoutCorruptingUnrelatedDocs

  @TestFactory
  def forwardedMoveAnchorRetainsItsOwnMigratedSplice(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val originalPath: FakePath = "*** ORIGINAL ***"
    val renamedPath: FakePath  = "*** RENAMED ***"
    val helperPath: FakePath   = "*** HELPER ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val anchorA = "anchorA1 anchorA2 anchorA3 anchorA4\n"
      val anchorB = "anchorB1 anchorB2 anchorB3 anchorB4\n"
      val moved   = "moved1 moved2 moved3 moved4\n"
      val spliced = "insertedForMoved1 insertedForMoved2\n"

      val baseByPath = Map(
        originalPath -> tokens(anchorA + anchorB).get,
        helperPath   -> tokens(moved).get
      )
      // Side A renames `originalPath -> renamedPath` and inserts `spliced`
      // immediately before `moved` in `helperPath`.
      val sideAByPath = Map(
        renamedPath -> tokens(anchorA + anchorB).get,
        helperPath  -> tokens(spliced + moved).get
      )
      // Side B moves `moved` from `helperPath` into `originalPath` between
      // `anchorA` and `anchorB`.
      val sideBByPath = Map(
        originalPath -> tokens(anchorA + moved + anchorB).get
      )

      val (leftByPath, rightByPath) =
        if mirrorImage then sideBByPath -> sideAByPath
        else sideAByPath                -> sideBByPath

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = baseByPath,
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = leftByPath,
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = rightByPath,
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      // `moved` is forwarded into `renamedPath` inside the intermediate splice
      // between `anchorA` and `anchorB`, and its own preceding splice
      // (`spliced`) must ALSO be expanded rather than silently dropped.
      verifyContent(renamedPath, mergeResultsByPath)(
        tokens(anchorA + spliced + moved + anchorB).get
      )
      verifyAbsenceOfContent(originalPath, mergeResultsByPath)
      verifyAbsenceOfContent(helperPath, mergeResultsByPath)
    }
  end forwardedMoveAnchorRetainsItsOwnMigratedSplice

  @TestFactory
  def anchoredMoveBoundaryScanStopsAtMigratedDeletionDestination()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val header =
        "hdr1 hdr2 hdr3 hdr4 hdr5 hdr6 hdr7 hdr8\n"
      val mid =
        "mid1 mid2 mid3 mid4 mid5 mid6 mid7 mid8\n"
      val tail =
        "tail1 tail2 tail3 tail4 tail5 tail6 tail7 tail8\n"
      val anchorMoved  = "am1 am2 am3 am4\n"
      val deletedMoved = "dm1 dm2 dm3 dm4\n"

      val baseContent =
        tokens(
          header + anchorMoved + deletedMoved + "baseAfter1 baseAfter2\n" + mid + tail
        ).get
      val movingSideContent =
        tokens(
          header + mid + anchorMoved + deletedMoved + "destAfter1 destAfter2\n" + tail
        ).get
      val deletingSideContent =
        tokens(
          header + anchorMoved + "oppAfter1 oppAfter2\n" + mid + tail
        ).get

      val (leftContent, rightContent) =
        if mirrorImage then deletingSideContent -> movingSideContent
        else movingSideContent                  -> deletingSideContent

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      // `deletedMoved` is deleted on the opposing side (migrated deletion), so
      // it must be removed at its destination, while `destAfter1 destAfter2`
      // (which sits beyond `deletedMoved` in the destination file) must NOT be
      // swallowed into `anchorMoved`'s splice and lost.
      val destAfterTokens    = tokens("destAfter1 destAfter2\n").get
      val deletedMovedTokens = tokens(deletedMoved).get

      mergeResultsByPath(path) match
        case FullyMerged(merged) =>
          assert(-1 == merged.indexOfSlice(deletedMovedTokens))
          assert(0 <= merged.indexOfSlice(destAfterTokens))
        case MergedWithConflicts(_, leftMerged, rightMerged) =>
          assert(-1 == leftMerged.indexOfSlice(deletedMovedTokens))
          assert(-1 == rightMerged.indexOfSlice(deletedMovedTokens))
          assert(0 <= leftMerged.indexOfSlice(destAfterTokens))
          assert(0 <= rightMerged.indexOfSlice(destAfterTokens))
      end match
    }
  end anchoredMoveBoundaryScanStopsAtMigratedDeletionDestination

  @TestFactory
  def mutuallyAdjacentOpposingMovesDoNotSilentlyAnnihilateEachOther()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val header =
        "hdr1 hdr2 hdr3 hdr4 hdr5 hdr6 hdr7 hdr8\n"
      val mid =
        "mid1 mid2 mid3 mid4 mid5 mid6 mid7 mid8\n"
      val tail =
        "tail1 tail2 tail3 tail4 tail5 tail6 tail7 tail8\n"
      val moveA = "moveA1 moveA2 moveA3 moveA4\n"
      val moveB = "moveB1 moveB2 moveB3 moveB4\n"
      val insA  = "insA1 insA2\n"
      val insB  = "insB1 insB2\n"

      val baseContent =
        tokens(
          header + moveA + mid + moveB + tail
        ).get
      // Side A moves `moveA` right after `moveB` (adjacent to `moveB`'s
      // opposite-side anchor) and inserts `insA` at `moveA`'s old site.
      val sideAContent =
        tokens(
          header + insA + mid + moveB + moveA + tail
        ).get
      // Side B moves `moveB` right after `moveA` (adjacent to `moveA`'s
      // opposite-side anchor) and inserts `insB` right after `moveB`.
      val sideBContent =
        tokens(
          header + moveA + moveB + insB + mid + tail
        ).get

      val (leftContent, rightContent) =
        if mirrorImage then sideBContent -> sideAContent
        else sideAContent                -> sideBContent

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      val moveATokens = tokens(moveA).get
      val moveBTokens = tokens(moveB).get
      val insATokens  = tokens(insA).get
      val insBTokens  = tokens(insB).get

      // Neither `moveA` nor `moveB` (nor `insA` / `insB`) may be silently
      // annihilated or duplicated when their opposite-side boundary scans
      // mutually enclose each other's move destination anchors.
      def assertAppearsOnce(merged: Seq[Token], slice: Seq[Token]): Unit =
        val firstIndex = merged.indexOfSlice(slice)
        assert(0 <= firstIndex)
        assert(-1 == merged.indexOfSlice(slice, firstIndex + 1))
      end assertAppearsOnce

      def checkPreservedOnce(merged: Seq[Token]): Unit =
        assertAppearsOnce(merged, moveATokens)
        assertAppearsOnce(merged, moveBTokens)
        assertAppearsOnce(merged, insATokens)
        assertAppearsOnce(merged, insBTokens)
      end checkPreservedOnce

      mergeResultsByPath(path) match
        case FullyMerged(merged) =>
          checkPreservedOnce(merged)
        case MergedWithConflicts(_, leftMerged, rightMerged) =>
          checkPreservedOnce(leftMerged)
          checkPreservedOnce(rightMerged)
      end match
    }
  end mutuallyAdjacentOpposingMovesDoNotSilentlyAnnihilateEachOther

  @TestFactory
  def intraFileMoveBoundaryScanDoesNotSwallowOpposingIntraFileMove()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val hdr1  = "hdrA1 hdrA2 hdrA3 hdrA4 hdrA5 hdrA6 hdrA7 hdrA8\n"
      val mid1  = "midA1 midA2 midA3 midA4 midA5 midA6 midA7 midA8\n"
      val mid2  = "midB1 midB2 midB3 midB4 midB5 midB6 midB7 midB8\n"
      val tail  = "tail1 tail2 tail3 tail4 tail5 tail6 tail7 tail8\n"
      val moveA = "moveA1 moveA2 moveA3 moveA4\n"
      val moveB = "moveB1 moveB2 moveB3 moveB4\n"

      val baseContent =
        tokens(hdr1 + moveA + mid1 + moveB + mid2 + tail).get
      // Side A moves `moveA` down between `mid2` and `tail` (intra-file),
      // leaving `moveB` stationary after `mid1`.
      val sideAContent =
        tokens(hdr1 + mid1 + moveB + mid2 + moveA + tail).get
      // Side B moves `moveB` up immediately after `moveA` (intra-file), right
      // beside `moveA`'s opposite-side anchor — non-cyclic because `moveA` is
      // NOT adjacent to `moveB`'s opposite-side anchor on Side A.
      val sideBContent =
        tokens(hdr1 + moveA + moveB + mid1 + mid2 + tail).get

      val (leftContent, rightContent) =
        if mirrorImage then sideBContent -> sideAContent
        else sideAContent                -> sideBContent

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      // `moveB` must stay at its own destination (between `hdr1` and `mid1`)
      // rather than being swallowed by `moveA`'s intra-file opposite-side
      // boundary scan and teleported between `mid2` and `tail`.
      verifyContent(path, mergeResultsByPath)(
        tokens(hdr1 + moveB + mid1 + mid2 + moveA + tail).get
      )
    }
  end intraFileMoveBoundaryScanDoesNotSwallowOpposingIntraFileMove

  @TestFactory
  def mutuallyAdjacentInterFileOpposingMovesDoNotSilentlyAnnihilateEachOther()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val fileA: FakePath = "*** FILE A ***"
    val fileB: FakePath = "*** FILE B ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val hdrA  = "hdrA1 hdrA2 hdrA3 hdrA4 hdrA5 hdrA6 hdrA7 hdrA8\n"
      val tailA = "tailA1 tailA2 tailA3 tailA4 tailA5 tailA6 tailA7 tailA8\n"
      val hdrB  = "hdrB1 hdrB2 hdrB3 hdrB4 hdrB5 hdrB6 hdrB7 hdrB8\n"
      val tailB = "tailB1 tailB2 tailB3 tailB4 tailB5 tailB6 tailB7 tailB8\n"
      val moveA = "moveA1 moveA2 moveA3 moveA4\n"
      val moveB = "moveB1 moveB2 moveB3 moveB4\n"
      val insB  = "insB1 insB2\n"

      val baseByPath = Map(
        fileA -> tokens(hdrA + moveA + tailA).get,
        fileB -> tokens(hdrB + moveB + tailB).get
      )
      // Side A moves `moveA` from `fileA` into `fileB` right after `moveB`.
      val sideAByPath = Map(
        fileA -> tokens(hdrA + tailA).get,
        fileB -> tokens(hdrB + moveB + moveA + tailB).get
      )
      // Side B moves `moveB` from `fileB` into `fileA` right after `moveA`
      // along with `insB` after `moveB`.
      val sideBByPath = Map(
        fileA -> tokens(hdrA + moveA + moveB + insB + tailA).get,
        fileB -> tokens(hdrB + tailB).get
      )

      val (leftByPath, rightByPath) =
        if mirrorImage then sideBByPath -> sideAByPath
        else sideAByPath                -> sideBByPath

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = baseByPath,
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = leftByPath,
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = rightByPath,
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      // Both inter-file moves land in their respective destination files
      // without mutually annihilating or duplicating each other or `insB`.
      verifyContent(fileA, mergeResultsByPath)(
        tokens(hdrA + moveB + insB + tailA).get
      )
      verifyContent(fileB, mergeResultsByPath)(
        tokens(hdrB + moveA + tailB).get
      )
    }
  end mutuallyAdjacentInterFileOpposingMovesDoNotSilentlyAnnihilateEachOther

  @TestFactory
  def insertedSiblingSharingBoilerplateSuffixDoesNotCorruptEditedTest()
      : DynamicTests =
    // Mirrors the MainTest.scala failure mode from issue #552 (RC-3):
    // Side B inserts a new test immediately before an existing test, sharing a
    // long boilerplate suffix (`(): DynamicTests = ... noCommit`) with the base
    // version of the existing test, while Side A edits the existing test to
    // drop the trailing parameter. The unique prefix of the existing test
    // (`existingTest(): DynamicTests = (optSubdir and booleans`) partially
    // overlaps the ambiguous pairwise boilerplate match and must still be
    // discovered as an `AllSides` match so the merge succeeds cleanly.
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** TEST SUITE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val preamble =
        """class ExampleSuite:
          |  def unrelatedHelper(): Unit =
          |    val alpha = 1
          |    val beta = 2
          |    println(alpha + beta)
          |  end unrelatedHelper
          |
          |""".stripMargin

      val insertedTest =
        """  @TestFactory
          |  def insertedTest(): DynamicTests =
          |    (optSubdir and booleans and booleans)
          |      .withLimit(10)
          |      .dynamicTests { case (sub, flip, noCommit) =>
          |        runInsertedScenario(sub, flip, noCommit)
          |      }
          |  end insertedTest
          |
          |""".stripMargin

      val existingBase =
        """  @TestFactory
          |  def existingTest(): DynamicTests =
          |    (optSubdir and booleans and booleans)
          |      .withLimit(10)
          |      .dynamicTests { case (sub, flip, noCommit) =>
          |        runExistingScenario(sub, flip)
          |      }
          |  end existingTest
          |""".stripMargin

      val existingEdited =
        """  @TestFactory
          |  def existingTest(): DynamicTests =
          |    (optSubdir and booleans)
          |      .withLimit(10)
          |      .dynamicTests { case (sub, flip) =>
          |        runExistingScenario(sub, flip)
          |      }
          |  end existingTest
          |""".stripMargin

      val tail =
        """end ExampleSuite
          |""".stripMargin

      val baseContent  = tokens(preamble + existingBase + tail).get
      val sideAContent = tokens(preamble + existingEdited + tail).get
      val sideBContent =
        tokens(preamble + insertedTest + existingBase + tail).get

      val (leftContent, rightContent) =
        if mirrorImage then sideBContent -> sideAContent
        else sideAContent                -> sideBContent

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      verifyContent(path, mergeResultsByPath)(
        tokens(preamble + insertedTest + existingEdited + tail).get
      )
    }
  end insertedSiblingSharingBoilerplateSuffixDoesNotCorruptEditedTest

  @TestFactory
  def tinyMatchesRequireNonTinyCompanionInParallelGroupForMoveEligibility()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 5,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val hdr  = "hdr1 hdr2 hdr3 hdr4 hdr5 hdr6 hdr7 hdr8\n"
      val mid  = "mid1 mid2 mid3 mid4 mid5 mid6 mid7 mid8\n"
      val tail = "tail1 tail2 tail3 tail4 tail5 tail6 tail7 tail8\n"

      // Case 1: Two tiny matches (`tinyA` and `tinyB`, each 2 tokens < 5)
      // separated by an edited token form a 2-match parallel group with NO
      // non-tiny match. Even though `group.size == 2`, they must NOT be
      // treated as a move.
      val tinyA = "tinyA1 tinyA2\n"
      val tinyB = "tinyB1 tinyB2\n"

      val baseOnlyTiny =
        tokens(hdr + tinyA + "gapBase\n" + tinyB + mid + tail).get
      val movedOnlyTiny =
        tokens(hdr + mid + tinyA + "gapMoved\n" + tinyB + tail).get
      val editedOnlyTiny =
        tokens(hdr + tinyA + "gapEdited\n" + tinyB + mid + tail).get

      val (leftOnlyTiny, rightOnlyTiny) =
        if mirrorImage then editedOnlyTiny -> movedOnlyTiny
        else movedOnlyTiny                 -> editedOnlyTiny

      val Right(sectionedOnlyTiny) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseOnlyTiny),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftOnlyTiny),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightOnlyTiny),
          label = "right"
        )
      )(configuration): @unchecked

      val (_, onlyTinyMoveReport) = sectionedOnlyTiny.merge
      assert(onlyTinyMoveReport.all.isEmpty)

      // Case 2: A tiny match (`tinyA`, 2 tokens < 5) accompanied by a non-tiny
      // match (`bigAnchor`, 6 tokens >= 5) in the same parallel matches group
      // remains move-eligible and carries its intermediate splice cleanly.
      val bigAnchor = "big1 big2 big3 big4 big5 big6\n"

      val baseWithCompanion =
        tokens(hdr + tinyA + "gapBase\n" + bigAnchor + mid + tail).get
      val movedWithCompanion =
        tokens(hdr + mid + tinyA + "gapBase\n" + bigAnchor + tail).get
      val editedWithCompanion =
        tokens(hdr + tinyA + "gapEdited\n" + bigAnchor + mid + tail).get

      val (leftWithCompanion, rightWithCompanion) =
        if mirrorImage then editedWithCompanion -> movedWithCompanion
        else movedWithCompanion                 -> editedWithCompanion

      val Right(sectionedWithCompanion) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseWithCompanion),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftWithCompanion),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightWithCompanion),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergedWithCompanion, companionMoveReport) =
        sectionedWithCompanion.merge
      assert(companionMoveReport.all.nonEmpty)
      verifyContent(path, mergedWithCompanion)(
        tokens(hdr + mid + tinyA + "gapEdited\n" + bigAnchor + tail).get
      )
    }
  end tinyMatchesRequireNonTinyCompanionInParallelGroupForMoveEligibility

  @TestFactory
  def minimumMoveSizeExcludesSmallStandaloneMovesWhileAllowingLargerOrAccompaniedMoves()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val hdr  = "hdr1 hdr2 hdr3 hdr4 hdr5 hdr6 hdr7 hdr8 hdr9 hdr10\n"
      val mid  = "mid1 mid2 mid3 mid4 mid5 mid6 mid7 mid8 mid9 mid10\n"
      val tail =
        "tail1 tail2 tail3 tail4 tail5 tail6 tail7 tail8 tail9 tail10\n"

      // Case 1: A 4-token standalone section (`smallMoved`) matches at
      // `minimumMatchSize = 2`, so it qualifies as a move with default
      // `minimumMoveSize = 2`, but NOT when `minimumMoveSize = 7`.
      val smallMoved = "sm1 sm2 sm3 sm4\n"
      val baseSmall  =
        tokens(hdr + smallMoved + mid + tail).get
      val movedSmall =
        tokens(hdr + mid + smallMoved + tail).get
      val unchangedSmall =
        tokens(hdr + smallMoved + mid + tail).get

      val (leftSmall, rightSmall) =
        if mirrorImage then unchangedSmall -> movedSmall
        else movedSmall                    -> unchangedSmall

      val Right(sectionedSmall) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseSmall),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftSmall),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightSmall),
          label = "right"
        )
      )(configuration): @unchecked

      val (_, defaultMoveReport) = sectionedSmall.merge
      assert(defaultMoveReport.all.nonEmpty)

      val (_, gatedMoveReport) = sectionedSmall.merge(minimumMoveSize = 7)
      assert(gatedMoveReport.all.isEmpty)

      // Case 2: The same 4-token section accompanied by a 7-token section in
      // the same parallel-matches group remains move-eligible at
      // `minimumMoveSize = 7` and migrates the intermediate edit cleanly.
      val largeAnchor     = "lg1 lg2 lg3 lg4 lg5 lg6 lg7\n"
      val baseAccompanied =
        tokens(hdr + smallMoved + "gapBase\n" + largeAnchor + mid + tail).get
      val movedAccompanied =
        tokens(hdr + mid + smallMoved + "gapBase\n" + largeAnchor + tail).get
      val editedAccompanied =
        tokens(hdr + smallMoved + "gapEdited\n" + largeAnchor + mid + tail).get

      val (leftAccompanied, rightAccompanied) =
        if mirrorImage then editedAccompanied -> movedAccompanied
        else movedAccompanied                 -> editedAccompanied

      val Right(sectionedAccompanied) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseAccompanied),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftAccompanied),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightAccompanied),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergedAccompanied, accompaniedMoveReport) =
        sectionedAccompanied.merge(minimumMoveSize = 7)
      assert(accompaniedMoveReport.all.nonEmpty)
      verifyContent(path, mergedAccompanied)(
        tokens(hdr + mid + smallMoved + "gapEdited\n" + largeAnchor + tail).get
      )
    }
  end minimumMoveSizeExcludesSmallStandaloneMovesWhileAllowingLargerOrAccompaniedMoves

  @TestFactory
  def rewrappedLineCommentMergesCleanlyWithoutCrossMatchingNeighbouringComment()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val baseText =
        """object Example:
          |  def first(): Unit =
          |    // If our content was modified to being empty, this is
          |    // taken to mean that all of our original content has been
          |    // migrated to one or more other files.
          |    runFirst()
          |
          |  def second(): Unit =
          |    // If their content is modified to being empty, this is taken
          |    // to mean that all of our original content has been migrated
          |    // to one or more other files.
          |    runSecond()
          |end Example
          |""".stripMargin

      // Side A re-indents / rewraps the first comment at a different word
      // boundary (`taken to` moves up to line 1).
      val sideAText =
        """object Example:
          |  def first(): Unit =
          |  // If our content was modified to being empty, this is taken to
          |  // mean that all of our original content has been migrated to
          |  // one or more other files.
          |    runFirst()
          |
          |  def second(): Unit =
          |    // If their content is modified to being empty, this is taken
          |    // to mean that all of our original content has been migrated
          |    // to one or more other files.
          |    runSecond()
          |end Example
          |""".stripMargin

      // Side B edits a word inside the first comment (`other` -> `separate`)
      // and adds a helper call in `second()`.
      val sideBText =
        """object Example:
          |  def first(): Unit =
          |    // If our content was modified to being empty, this is
          |    // taken to mean that all of our original content has been
          |    // migrated to one or more separate files.
          |    runFirst()
          |
          |  def second(): Unit =
          |    // If their content is modified to being empty, this is taken
          |    // to mean that all of our original content has been migrated
          |    // to one or more other files.
          |    runSecond()
          |    runExtra()
          |end Example
          |""".stripMargin

      val expectedText =
        """object Example:
          |  def first(): Unit =
          |  // If our content was modified to being empty, this is taken to
          |  // mean that all of our original content has been migrated to
          |  // one or more separate files.
          |    runFirst()
          |
          |  def second(): Unit =
          |    // If their content is modified to being empty, this is taken
          |    // to mean that all of our original content has been migrated
          |    // to one or more other files.
          |    runSecond()
          |    runExtra()
          |end Example
          |""".stripMargin

      val (leftText, rightText) =
        if mirrorImage then sideBText -> sideAText
        else sideAText                -> sideBText

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> tokens(baseText).get),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> tokens(leftText).get),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> tokens(rightText).get),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, moveReport) = sectionedCode.merge
      assert(moveReport.all.isEmpty)
      verifyContent(path, mergeResultsByPath)(tokens(expectedText).get)
    }
  end rewrappedLineCommentMergesCleanlyWithoutCrossMatchingNeighbouringComment

  @TestFactory
  def smallMatchCannotBorrowMoveEligibilityFromOppositeSideOnlyCompanion()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val hdr = "hdr1 hdr2 hdr3 hdr4 hdr5 hdr6 hdr7 hdr8 hdr9 hdr10\n"
      // Strictly larger than `smallHeader` (4) + `largePairwiseBody` (10) so
      // the LCS keeps `mid` stationary rather than treating `mid` as moved.
      val mid =
        "mid1 mid2 mid3 mid4 mid5 mid6 mid7 mid8 mid9 mid10 mid11 mid12 mid13 mid14 mid15 mid16\n"

      // A 4-token `AllSides` match (`smallHeader`, below `minimumMoveSize = 7`)
      // sits directly before a 10-token pairwise-only match
      // (`largePairwiseBody`) at the end of `base` and the stationary side
      // (forming an isolated sink bridge so they share a
      // `ParallelMatchesGroup`), while `largePairwiseBody` does NOT exist on
      // the side where `smallHeader` appears relocated. The opposite-side-only
      // pairwise match must not bootstrap `smallHeader` into a move on the
      // relocating side.
      val smallHeader       = "sm1 sm2 sm3 sm4\n"
      val largePairwiseBody =
        "pb1 pb2 pb3 pb4 pb5 pb6 pb7 pb8 pb9 pb10\n"
      val rewrittenBody = "rw1 rw2 rw3 rw4 rw5\n"

      val baseContent =
        tokens(hdr + mid + smallHeader + largePairwiseBody).get
      val relocatingSideContent =
        tokens(hdr + smallHeader + mid + rewrittenBody).get
      val stationarySideContent =
        tokens(hdr + mid + smallHeader + largePairwiseBody).get

      val (leftContent, rightContent) =
        if mirrorImage then stationarySideContent -> relocatingSideContent
        else relocatingSideContent                -> stationarySideContent

      val Right(sectioned) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val minimumMoveSize = 7

      val allMatches        = sectioned.parallelMatchesGroupIdsByMatch.keySet
      val smallHeaderTokens = tokens(smallHeader).get
      val largePairwiseBodyTokens = tokens(largePairwiseBody).get

      val smallHeaderMatch = allMatches.collectFirst {
        case aMatch @ Match.AllSides(baseSection, _, _)
            if baseSection.content == smallHeaderTokens =>
          aMatch
      }
      val largePairwiseBodyMatch = allMatches.collectFirst {
        case aMatch @ Match.BaseAndLeft(baseSection, _)
            if mirrorImage && baseSection.content == largePairwiseBodyTokens =>
          aMatch
        case aMatch @ Match.BaseAndRight(baseSection, _)
            if !mirrorImage && baseSection.content == largePairwiseBodyTokens =>
          aMatch
      }

      assume(
        smallHeaderMatch.exists(_.size < minimumMoveSize),
        "Precondition: `smallHeader` must form a sub-threshold AllSides match."
      )
      assume(
        largePairwiseBodyMatch.exists(_.size >= minimumMoveSize),
        "Precondition: `largePairwiseBody` must form a qualifying pairwise-only match on the stationary side."
      )
      assume(
        sectioned.parallelMatchesGroupIdsByMatch(smallHeaderMatch.get) ==
          sectioned.parallelMatchesGroupIdsByMatch(largePairwiseBodyMatch.get),
        "Precondition: `smallHeader` and `largePairwiseBody` must share a ParallelMatchesGroup."
      )

      val (_, moveReport) = sectioned.merge(minimumMoveSize = minimumMoveSize)
      assert(moveReport.all.isEmpty)
    }
  end smallMatchCannotBorrowMoveEligibilityFromOppositeSideOnlyCompanion

  @TestFactory
  def moveDestinationBoundaryScanDoesNotResurrectStationaryOpposingEdit()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val hdr  = "hdr1 hdr2 hdr3 hdr4 hdr5 hdr6 hdr7 hdr8 hdr9 hdr10\n"
      val mid  = "mid1 mid2 mid3 mid4 mid5 mid6 mid7 mid8 mid9 mid10\n"
      val tail =
        "tail1 tail2 tail3 tail4 tail5 tail6 tail7 tail8 tail9 tail10\n"

      // One side moves `movedBlock` so it lands immediately before
      // `stationaryBlock`, while the opposite side edits `stationaryBlock` in
      // place into `editedBlock`. The move-destination boundary scan must stop
      // at `stationaryBlock` rather than sweeping the pre-edit text into the
      // splice and resurrecting it alongside `editedBlock`.
      val movedBlock      = "mv1 mv2 mv3 mv4 mv5 mv6 mv7 mv8\n"
      val stationaryBlock = "st1 st2 st3 st4 st5 st6 st7 st8\n"
      val editedBlock     = "ed1 ed2 ed3\n"

      val baseContent =
        tokens(hdr + movedBlock + mid + stationaryBlock + tail).get
      val editingSideContent =
        tokens(hdr + movedBlock + mid + editedBlock + tail).get
      val movingSideContent =
        tokens(hdr + mid + movedBlock + stationaryBlock + tail).get

      val (leftContent, rightContent) =
        if mirrorImage then movingSideContent -> editingSideContent
        else editingSideContent               -> movingSideContent

      val Right(sectioned) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val minimumMoveSize  = 7
      val allMatches       = sectioned.parallelMatchesGroupIdsByMatch.keySet
      val movedBlockTokens = tokens(movedBlock).get
      val stationaryBlockTokens = tokens(stationaryBlock).get

      assume(
        allMatches.exists {
          case aMatch @ Match.AllSides(baseSection, _, _) =>
            baseSection.content == movedBlockTokens &&
            aMatch.size >= minimumMoveSize
          case _ => false
        },
        "Precondition: `movedBlock` must form a qualifying AllSides match."
      )
      assume(
        allMatches.exists {
          case Match.BaseAndLeft(baseSection, _) =>
            mirrorImage && baseSection.content == stationaryBlockTokens
          case Match.BaseAndRight(baseSection, _) =>
            !mirrorImage && baseSection.content == stationaryBlockTokens
          case _ => false
        },
        "Precondition: `stationaryBlock` must form a pairwise match on the moving side."
      )

      val (merged, moveReport) =
        sectioned.merge(minimumMoveSize = minimumMoveSize)
      assert(moveReport.all.nonEmpty)
      verifyContent(path, merged)(
        tokens(hdr + mid + movedBlock + editedBlock + tail).get
      )
    }
  end moveDestinationBoundaryScanDoesNotResurrectStationaryOpposingEdit

  @TestFactory
  def moveOriginBoundaryScanStopsAtStationaryOpposingEdit(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val hdr  = "hdr1 hdr2 hdr3 hdr4 hdr5 hdr6 hdr7 hdr8 hdr9 hdr10\n"
      val mid  = "mid1 mid2 mid3 mid4 mid5 mid6 mid7 mid8 mid9 mid10\n"
      val tail =
        "tail1 tail2 tail3 tail4 tail5 tail6 tail7 tail8 tail9 tail10\n"

      // One side moves `movedBlock` away past `mid` while leaving
      // `stationaryBlock` in place; the opposite side edits
      // `stationaryBlock` -> `editedBlock` in place. The origin-side boundary
      // scans on `base` and the opposite side must stop at the stationary
      // opposing edit rather than sweeping `stationaryBlock` / `editedBlock`
      // into the move's splice and causing a spurious conflict at the
      // destination.
      val movedBlock      = "mv1 mv2 mv3 mv4 mv5 mv6 mv7 mv8\n"
      val stationaryBlock = "st1 st2 st3 st4 st5 st6 st7 st8\n"
      val editedBlock     = "ed1 ed2 ed3\n"

      val baseContent =
        tokens(hdr + movedBlock + stationaryBlock + mid + tail).get
      val movingSideContent =
        tokens(hdr + stationaryBlock + mid + movedBlock + tail).get
      val editingSideContent =
        tokens(hdr + movedBlock + editedBlock + mid + tail).get

      val (leftContent, rightContent) =
        if mirrorImage then editingSideContent -> movingSideContent
        else movingSideContent                 -> editingSideContent

      val Right(sectioned) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val minimumMoveSize  = 7
      val allMatches       = sectioned.parallelMatchesGroupIdsByMatch.keySet
      val movedBlockTokens = tokens(movedBlock).get
      val stationaryBlockTokens = tokens(stationaryBlock).get

      assume(
        allMatches.exists {
          case aMatch @ Match.AllSides(baseSection, _, _) =>
            baseSection.content == movedBlockTokens &&
            aMatch.size >= minimumMoveSize
          case _ => false
        },
        "Precondition: `movedBlock` must form a qualifying AllSides match."
      )
      assume(
        allMatches.exists {
          case Match.BaseAndLeft(baseSection, _) =>
            !mirrorImage && baseSection.content == stationaryBlockTokens
          case Match.BaseAndRight(baseSection, _) =>
            mirrorImage && baseSection.content == stationaryBlockTokens
          case _ => false
        },
        "Precondition: `stationaryBlock` must form a pairwise match on the moving side."
      )

      val (merged, moveReport) =
        sectioned.merge(minimumMoveSize = minimumMoveSize)
      assert(moveReport.all.nonEmpty)
      verifyContent(path, merged)(
        tokens(hdr + editedBlock + mid + movedBlock + tail).get
      )
    }
  end moveOriginBoundaryScanStopsAtStationaryOpposingEdit

  @TestFactory
  def moveOriginBoundaryScanStopsAtStationaryOpposingDeletion(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val hdr  = "hdr1 hdr2 hdr3 hdr4 hdr5 hdr6 hdr7 hdr8 hdr9 hdr10\n"
      val mid  = "mid1 mid2 mid3 mid4 mid5 mid6 mid7 mid8 mid9 mid10\n"
      val tail =
        "tail1 tail2 tail3 tail4 tail5 tail6 tail7 tail8 tail9 tail10\n"

      // One side moves `movedBlock` away past `mid` and inserts `destInserted`
      // after it at the destination while leaving `stationaryBlock` in place at
      // the origin; the opposite side deletes `stationaryBlock` in place. The
      // origin-side `base` scan must stop at `stationaryBlock` so it does not
      // collide with `destInserted` in the destination splice.
      val movedBlock      = "mv1 mv2 mv3 mv4 mv5 mv6 mv7 mv8\n"
      val stationaryBlock = "st1 st2 st3 st4 st5 st6 st7 st8\n"
      val destInserted    = "ins1 ins2 ins3\n"

      val baseContent =
        tokens(hdr + movedBlock + stationaryBlock + mid + tail).get
      val movingSideContent =
        tokens(
          hdr + stationaryBlock + mid + movedBlock + destInserted + tail
        ).get
      val deletingSideContent =
        tokens(hdr + movedBlock + mid + tail).get

      val (leftContent, rightContent) =
        if mirrorImage then deletingSideContent -> movingSideContent
        else movingSideContent                  -> deletingSideContent

      val Right(sectioned) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val minimumMoveSize  = 7
      val allMatches       = sectioned.parallelMatchesGroupIdsByMatch.keySet
      val movedBlockTokens = tokens(movedBlock).get
      val stationaryBlockTokens = tokens(stationaryBlock).get

      assume(
        allMatches.exists {
          case aMatch @ Match.AllSides(baseSection, _, _) =>
            baseSection.content == movedBlockTokens &&
            aMatch.size >= minimumMoveSize
          case _ => false
        },
        "Precondition: `movedBlock` must form a qualifying AllSides match."
      )
      assume(
        allMatches.exists {
          case Match.BaseAndLeft(baseSection, _) =>
            !mirrorImage && baseSection.content == stationaryBlockTokens
          case Match.BaseAndRight(baseSection, _) =>
            mirrorImage && baseSection.content == stationaryBlockTokens
          case _ => false
        },
        "Precondition: `stationaryBlock` must form a pairwise match on the moving side."
      )

      val (merged, moveReport) =
        sectioned.merge(minimumMoveSize = minimumMoveSize)
      assert(moveReport.all.nonEmpty)
      verifyContent(path, merged)(
        tokens(hdr + mid + movedBlock + destInserted + tail).get
      )
    }
  end moveOriginBoundaryScanStopsAtStationaryOpposingDeletion

  @TestFactory
  def orphanedAmbiguousAllSidesSectionDoesNotGarbleSubsequentLineMerge()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )

    val path: FakePath = "*** FILE ***"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      // Reproduces the `Main.scala` tuple-accumulator pattern from issue #557:
      // three identical `Map.empty[Path, IndexedSeq[Token]],` entries followed
      // by `Set.empty[Path]` where one side renames `Path` -> `RelPath` and the
      // other changes `Set.empty[Path]` -> `Map.empty[Path, Boolean]`.
      //
      // The 11-token `", IndexedSeq[Token]],\n Map.empty["` span appears twice
      // on `base` and the `RelPath` side, but three times on the `Map` side.
      // When `parallelMatchesOnly` prunes the third occurrence's spurious
      // cross-matches, recovering the orphaned span must rediscover
      // `AllSides(".empty[")` so `Set` -> `Map` resolves cleanly without
      // garbling `BooleanRelPath` / `BooleanPath`.
      val prefix =
        """      val (
          |        baseContentsByPath,
          |        leftContentsByPath,
          |        rightContentsByPath,
          |        newPathsOnLeftOrRight
          |      ) =
          |        mergeInputs.foldLeft(
          |          (
          |""".stripMargin

      val suffix =
        """          )
          |        ) {
          |          case (
          |                baseContentsByPath,
          |                leftContentsByPath,
          |                rightContentsByPath
          |              ) =>
          |            ()
          |        }
          |""".stripMargin

      val baseContent = tokens(
        prefix +
          """            Map.empty[Path, IndexedSeq[Token]],
            |            Map.empty[Path, IndexedSeq[Token]],
            |            Map.empty[Path, IndexedSeq[Token]],
            |            Set.empty[Path]
            |""".stripMargin + suffix
      ).get

      val relPathSideContent = tokens(
        prefix +
          """            Map.empty[RelPath, IndexedSeq[Token]],
            |            Map.empty[RelPath, IndexedSeq[Token]],
            |            Map.empty[RelPath, IndexedSeq[Token]],
            |            Set.empty[RelPath]
            |""".stripMargin + suffix
      ).get

      val mapBooleanSideContent = tokens(
        prefix +
          """            Map.empty[Path, IndexedSeq[Token]],
            |            Map.empty[Path, IndexedSeq[Token]],
            |            Map.empty[Path, IndexedSeq[Token]],
            |            Map.empty[Path, Boolean]
            |""".stripMargin + suffix
      ).get

      val (leftContent, rightContent) =
        if mirrorImage then mapBooleanSideContent -> relPathSideContent
        else relPathSideContent                   -> mapBooleanSideContent

      val Right(sectioned) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> baseContent),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> leftContent),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> rightContent),
          label = "right"
        )
      )(configuration): @unchecked

      val (merged, _) = sectioned.merge(minimumMoveSize = 7)
      merged(path) match
        case FullyMerged(mergedTokens) =>
          val rendered = reconstituteTextFrom(mergedTokens)
          assert(rendered.contains("Map.empty[RelPath, Boolean]"))
          assert(!rendered.contains("BooleanRelPath"))
          assert(!rendered.contains("BooleanPath"))
        case MergedWithConflicts(baseMerged, leftMerged, rightMerged) =>
          val baseText  = reconstituteTextFrom(baseMerged)
          val leftText  = reconstituteTextFrom(leftMerged)
          val rightText = reconstituteTextFrom(rightMerged)
          assert(!baseText.contains("BooleanPath"))
          assert(!leftText.contains("BooleanRelPath"))
          assert(!rightText.contains("BooleanRelPath"))
          assert(baseText.contains("Map.empty[Path]"))
          if mirrorImage then
            assert(leftText.contains("Map.empty[Path, Boolean]"))
            assert(rightText.contains("Map.empty[RelPath]"))
          else
            assert(leftText.contains("Map.empty[RelPath]"))
            assert(rightText.contains("Map.empty[Path, Boolean]"))
          end if
      end match
    }
  end orphanedAmbiguousAllSidesSectionDoesNotGarbleSubsequentLineMerge

  @TestFactory
  def collidingOppositeSideMovesAtCoincidentDestinationMigrateEdits()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"
    val editB = "changed sapphire emerald ruby\n"

    enum Scenario:
      case OneSideEdited
      case BothSidesEditedDifferently
      case BothSidesEditedIdentically
    end Scenario

    (Trials.api.choose(Scenario.values) and Trials.api.booleans)
      .withLimit(6)
      .dynamicTests { (scenario, mirrorImage) =>
        val path: FakePath = "collidingEdits.txt"

        val baseText = s1 + moved + s2 + moved + s3 + s4

        val (sideAText, sideBText) = scenario match
          case Scenario.OneSideEdited =>
            // Side A moves the first copy to between s3 and s4 and leaves the
            // second copy unchanged; Side B moves the second copy to between s3
            // and s4 and edits the first copy to `editA`.
            (
              s1 + s2 + moved + s3 + moved + s4,
              s1 + editA + s2 + s3 + moved + s4
            )
          case Scenario.BothSidesEditedDifferently =>
            // Side A moves the first copy and edits the second to `editA`;
            // Side B moves the second copy and edits the first to `editB`.
            (
              s1 + s2 + editA + s3 + moved + s4,
              s1 + editB + s2 + s3 + moved + s4
            )
          case Scenario.BothSidesEditedIdentically =>
            (
              s1 + s2 + editA + s3 + moved + s4,
              s1 + editA + s2 + s3 + moved + s4
            )

        val (leftText, rightText) =
          if mirrorImage then sideBText -> sideAText
          else sideAText                -> sideBText

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(baseText).get),
            label = "base"
          ),
          leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(leftText).get),
            label = "left"
          ),
          rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(rightText).get),
            label = "right"
          )
        )(configuration): @unchecked

        val (mergeResultsByPath, _) = sectionedCode.merge

        scenario match
          case Scenario.OneSideEdited | Scenario.BothSidesEditedIdentically =>
            val Some(FullyMerged(mergedTokens)) =
              mergeResultsByPath.get(path): @unchecked
            val expectedTokens = tokens(s1 + s2 + s3 + editA + s4).get
            assert(mergedTokens.corresponds(expectedTokens)(Token.equality))
          case Scenario.BothSidesEditedDifferently =>
            val Some(MergedWithConflicts(baseMerged, leftMerged, rightMerged)) =
              mergeResultsByPath.get(path): @unchecked
            val expectedBase = tokens(s1 + s2 + s3 + moved + s4).get
            val expectedLeft =
              tokens(
                s1 + s2 + s3 + (if mirrorImage then editB else editA) + s4
              ).get
            val expectedRight =
              tokens(
                s1 + s2 + s3 + (if mirrorImage then editA else editB) + s4
              ).get
            assert(baseMerged.corresponds(expectedBase)(Token.equality))
            assert(leftMerged.corresponds(expectedLeft)(Token.equality))
            assert(rightMerged.corresponds(expectedRight)(Token.equality))
        end match
      }
  end collidingOppositeSideMovesAtCoincidentDestinationMigrateEdits

  @TestFactory
  def collidingOppositeSideMovesAtCoincidentDestinationMigrateSplices()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val moved = "shared widget gadget sprocket\n"
    val noteA = "comment quartz topaz onyx\n"
    val noteB = "remark sapphire emerald ruby\n"

    enum Scenario:
      case OneSideSplice
      case BothSidesConflictingSplices
      case BothSidesAgreeingSplices
      case DestinationContextPreservesSideOrientation
    end Scenario

    (Trials.api.choose(Scenario.values) and Trials.api.booleans)
      .withLimit(8)
      .dynamicTests { (scenario, mirrorImage) =>
        val path: FakePath = "collidingSplices.txt"

        val baseText = s1 + moved + s2 + moved + s3 + s4

        val (sideAText, sideBText) = scenario match
          case Scenario.OneSideSplice =>
            // Side A moves the first copy; Side B moves the second copy and
            // inserts `noteB` after the first copy.
            (
              s1 + s2 + moved + s3 + moved + s4,
              s1 + moved + noteB + s2 + s3 + moved + s4
            )
          case Scenario.BothSidesConflictingSplices =>
            // Side A moves the first copy and inserts `noteA` after the second;
            // Side B moves the second copy and inserts `noteB` after the first.
            (
              s1 + s2 + moved + noteA + s3 + moved + s4,
              s1 + moved + noteB + s2 + s3 + moved + s4
            )
          case Scenario.BothSidesAgreeingSplices =>
            (
              s1 + s2 + moved + noteA + s3 + moved + s4,
              s1 + moved + noteA + s2 + s3 + moved + s4
            )
          case Scenario.DestinationContextPreservesSideOrientation =>
            // Neither side inserts next to the origins, but Side A inserts
            // `noteA` before the destination and Side B inserts `noteB` before
            // the destination.
            (
              s1 + s2 + moved + s3 + noteA + moved + s4,
              s1 + moved + s2 + s3 + noteB + moved + s4
            )

        val (leftText, rightText) =
          if mirrorImage then sideBText -> sideAText
          else sideAText                -> sideBText

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(baseText).get),
            label = "base"
          ),
          leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(leftText).get),
            label = "left"
          ),
          rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(rightText).get),
            label = "right"
          )
        )(configuration): @unchecked

        val (mergeResultsByPath, _) = sectionedCode.merge

        scenario match
          case Scenario.OneSideSplice =>
            val Some(FullyMerged(mergedTokens)) =
              mergeResultsByPath.get(path): @unchecked
            val expectedTokens = tokens(s1 + s2 + s3 + moved + noteB + s4).get
            assert(mergedTokens.corresponds(expectedTokens)(Token.equality))
          case Scenario.BothSidesAgreeingSplices =>
            val Some(FullyMerged(mergedTokens)) =
              mergeResultsByPath.get(path): @unchecked
            val expectedTokens = tokens(s1 + s2 + s3 + moved + noteA + s4).get
            assert(mergedTokens.corresponds(expectedTokens)(Token.equality))
          case Scenario.BothSidesConflictingSplices =>
            val Some(MergedWithConflicts(baseMerged, leftMerged, rightMerged)) =
              mergeResultsByPath.get(path): @unchecked
            val expectedBase = tokens(s1 + s2 + s3 + moved + s4).get
            val expectedLeft =
              tokens(
                s1 + s2 + s3 + moved + (if mirrorImage then noteB
                                        else noteA) + s4
              ).get
            val expectedRight =
              tokens(
                s1 + s2 + s3 + moved + (if mirrorImage then noteA
                                        else noteB) + s4
              ).get
            assert(baseMerged.corresponds(expectedBase)(Token.equality))
            assert(leftMerged.corresponds(expectedLeft)(Token.equality))
            assert(rightMerged.corresponds(expectedRight)(Token.equality))
          case Scenario.DestinationContextPreservesSideOrientation =>
            val Some(MergedWithConflicts(baseMerged, leftMerged, rightMerged)) =
              mergeResultsByPath.get(path): @unchecked
            val expectedBase = tokens(s1 + s2 + s3 + moved + s4).get
            val expectedLeft =
              tokens(
                s1 + s2 + s3 + (if mirrorImage then noteB
                                else noteA) + moved + s4
              ).get
            val expectedRight =
              tokens(
                s1 + s2 + s3 + (if mirrorImage then noteA
                                else noteB) + moved + s4
              ).get
            assert(baseMerged.corresponds(expectedBase)(Token.equality))
            assert(leftMerged.corresponds(expectedLeft)(Token.equality))
            assert(rightMerged.corresponds(expectedRight)(Token.equality))
        end match
      }
  end collidingOppositeSideMovesAtCoincidentDestinationMigrateSplices

  @TestFactory
  def coincidentMoveCollidingWithUneditedOneSidedMoveMigratesSplice()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val moved = "shared widget gadget sprocket\n"
    val note  = "remark sapphire emerald ruby\n"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val path: FakePath = "coincidentPlusSplice.txt"

      val baseText = s1 + moved + s2 + moved + s3 + s4
      // Side A consolidates both copies to between s3 and s4; Side B moves the
      // second copy to between s3 and s4 (genuine coincident move) while
      // leaving the first copy untouched and inserting `note` after it.
      val sideAText = s1 + s2 + s3 + moved + s4
      val sideBText = s1 + moved + note + s2 + s3 + moved + s4

      val (leftText, rightText) =
        if mirrorImage then sideBText -> sideAText
        else sideAText                -> sideBText

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> tokens(baseText).get),
          label = "base"
        ),
        leftSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> tokens(leftText).get),
          label = "left"
        ),
        rightSources = MappedContentSourcesOfTokens(
          contentsByPath = Map(path -> tokens(rightText).get),
          label = "right"
        )
      )(configuration): @unchecked

      val (mergeResultsByPath, _)         = sectionedCode.merge
      val Some(FullyMerged(mergedTokens)) =
        mergeResultsByPath.get(path): @unchecked
      val expectedTokens = tokens(s1 + s2 + s3 + moved + note + s4).get
      assert(mergedTokens.corresponds(expectedTokens)(Token.equality))
    }
  end coincidentMoveCollidingWithUneditedOneSidedMoveMigratesSplice

  @TestFactory
  def collidingInterFileOppositeSideMovesAtCoincidentDestination()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val s5    = "stationary five yankee zulu hotel india juliet kilo\n"
    val s6    = "stationary six lima mike november oscar papa quebec\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"
    val editB = "changed sapphire emerald ruby\n"

    Trials.api.booleans.withLimit(2).dynamicTests { mirrorImage =>
      val originA: FakePath = "originA.txt"
      val originB: FakePath = "originB.txt"
      val dest: FakePath    = "dest.txt"

      val baseMap = Map(
        originA -> tokens(s1 + moved + s2).get,
        originB -> tokens(s3 + moved + s4).get,
        dest    -> tokens(s5 + s6).get
      )
      val sideAMap = Map(
        originA -> tokens(s1 + s2).get,
        originB -> tokens(s3 + editA + s4).get,
        dest    -> tokens(s5 + moved + s6).get
      )
      val sideBMap = Map(
        originA -> tokens(s1 + editB + s2).get,
        originB -> tokens(s3 + s4).get,
        dest    -> tokens(s5 + moved + s6).get
      )

      val (leftMap, rightMap) =
        if mirrorImage then sideBMap -> sideAMap
        else sideAMap                -> sideBMap

      val Right(sectionedCode) = SectionedCode.of(
        baseSources = MappedContentSourcesOfTokens(baseMap, label = "base"),
        leftSources = MappedContentSourcesOfTokens(leftMap, label = "left"),
        rightSources = MappedContentSourcesOfTokens(rightMap, label = "right")
      )(configuration): @unchecked

      val (mergeResultsByPath, _) = sectionedCode.merge

      val Some(FullyMerged(originATokens)) =
        mergeResultsByPath.get(originA): @unchecked
      val Some(FullyMerged(originBTokens)) =
        mergeResultsByPath.get(originB): @unchecked
      val Some(MergedWithConflicts(destBase, destLeft, destRight)) =
        mergeResultsByPath.get(dest): @unchecked

      assert(
        originATokens.corresponds(tokens(s1 + s2).get)(Token.equality)
      )
      assert(
        originBTokens.corresponds(tokens(s3 + s4).get)(Token.equality)
      )
      assert(
        destBase.corresponds(tokens(s5 + moved + s6).get)(Token.equality)
      )
      assert(
        destLeft.corresponds(
          tokens(s5 + (if mirrorImage then editB else editA) + s6).get
        )(Token.equality)
      )
      assert(
        destRight.corresponds(
          tokens(s5 + (if mirrorImage then editA else editB) + s6).get
        )(Token.equality)
      )
    }
  end collidingInterFileOppositeSideMovesAtCoincidentDestination

  @TestFactory
  def sameSideCollidingMovesWithPlainEditAndDeletionMix(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val s5    = "stationary five yankee zulu amber beryl coral diamond\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"

    enum Scenario:
      case AgreeingMigratedDeletions
      case MigratedEditVsMigratedDeletion
      case PlainMoveVsMigratedDeletion
      case PlainMoveVsMigratedEdit
      case PlainMoveEditAndDeletionThreeWayMix
    end Scenario

    (Trials.api.choose(Scenario.values) and Trials.api.booleans)
      .withLimit(10)
      .dynamicTests { (scenario, mirrorImage) =>
        val path: FakePath = "sameSideCollidingMix.txt"

        val (
          baseText,
          moveSideText,
          oppositeSideText,
          prefixText,
          suffixText,
          expectedConvergenceCandidates
        ) =
          scenario match
            case Scenario.AgreeingMigratedDeletions =>
              (
                s1 + moved + s2 + moved + s3 + s4,
                s1 + s2 + s3 + moved + s4,
                s1 + s2 + s3 + s4,
                s1 + s2 + s3,
                s4,
                None
              )
            case Scenario.MigratedEditVsMigratedDeletion =>
              // Competing migrated edit and migrated deletion are both
              // preserved in a `Segment.Convergence` (with an empty alternative
              // representing the deletion).
              (
                s1 + moved + s2 + moved + s3 + s4,
                s1 + s2 + s3 + moved + s4,
                s1 + editA + s2 + s3 + s4,
                s1 + s2 + s3,
                s4,
                Some(Set(editA, ""))
              )
            case Scenario.PlainMoveVsMigratedDeletion =>
              // The plain move contributes a `MultiSided.Preserved` candidate
              // that competes against the migrated deletion in a convergence.
              (
                s1 + moved + s2 + moved + s3 + s4,
                s1 + s2 + s3 + moved + s4,
                s1 + moved + s2 + s3 + s4,
                s1 + s2 + s3,
                s4,
                Some(Set(moved, ""))
              )
            case Scenario.PlainMoveVsMigratedEdit =>
              // The plain move's `MultiSided.Preserved` candidate competes
              // against the migrated edit in a convergence.
              (
                s1 + moved + s2 + moved + s3 + s4,
                s1 + s2 + s3 + moved + s4,
                s1 + moved + s2 + editA + s3 + s4,
                s1 + s2 + s3,
                s4,
                Some(Set(moved, editA))
              )
            case Scenario.PlainMoveEditAndDeletionThreeWayMix =>
              // Three base copies consolidate on the move side; the opposite
              // side leaves copy 1 untouched (plain move), edits copy 2, and
              // deletes copy 3 -> 3-way convergence.
              (
                s1 + moved + s2 + moved + s3 + moved + s4 + s5,
                s1 + s2 + s3 + s4 + moved + s5,
                s1 + moved + s2 + editA + s3 + s4 + s5,
                s1 + s2 + s3 + s4,
                s5,
                Some(Set(moved, editA, ""))
              )

        val (leftText, rightText) =
          if mirrorImage then oppositeSideText -> moveSideText
          else moveSideText                    -> oppositeSideText

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(baseText).get),
            label = "base"
          ),
          leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(leftText).get),
            label = "left"
          ),
          rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(rightText).get),
            label = "right"
          )
        )(configuration): @unchecked

        val (mergeResultsByPath, _) = sectionedCode.merge
        val mergeResult             = mergeResultsByPath(path)

        expectedConvergenceCandidates match
          case None =>
            val FullyMerged(mergedTokens) = mergeResult: @unchecked
            val expectedTokens            = tokens(prefixText + suffixText).get
            assert(mergedTokens.corresponds(expectedTokens)(Token.equality))
          case Some(expectedCandidates) =>
            assert(mergeResult.hasConvergences)
            assert(!mergeResult.isConflicted)
            val Seq(
              MergeResult.Segment.Resolved(prefixTokens),
              MergeResult.Segment.Convergence(alternatives),
              MergeResult.Segment.Resolved(suffixTokens)
            ) = mergeResult.segments: @unchecked

            assert(
              prefixTokens.corresponds(tokens(prefixText).get)(Token.equality)
            )
            assert(
              suffixTokens.corresponds(tokens(suffixText).get)(Token.equality)
            )

            val actualCandidates = alternatives.collect {
              case FullyMerged(altTokens) => reconstituteTextFrom(altTokens)
            }.toSet
            assert(actualCandidates == expectedCandidates)

            val FullyMerged(renderedTokens) =
              mergeResult.inlineConvergences: @unchecked
            val renderedText = reconstituteTextFrom(renderedTokens)
            assert(renderedText.contains("{{{{{{{ convergence"))
            assert(renderedText.contains("}}}}}}} convergence"))
            if expectedCandidates.contains("") then
              assert(renderedText.contains("(deletion)"))
            end if
        end match
      }
  end sameSideCollidingMovesWithPlainEditAndDeletionMix

  @TestFactory
  def coincidentMoveCollidingWithEditedOneSidedMoves(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val s5    = "stationary five yankee zulu amber beryl coral diamond\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"
    val editB = "changed sapphire emerald ruby\n"

    enum Scenario:
      case CoincidentPlusOneSidedEditedMove
      case CoincidentPlusEditedMovesOnBothSides
    end Scenario

    (Trials.api.choose(Scenario.values) and Trials.api.booleans)
      .withLimit(4)
      .dynamicTests { (scenario, mirrorImage) =>
        val path: FakePath = "coincidentPlusEdited.txt"

        val (baseText, sideAText, sideBText) = scenario match
          case Scenario.CoincidentPlusOneSidedEditedMove =>
            // Copy 2 makes a genuine coincident move to between s3 and s4;
            // Side A also moves copy 1 there while Side B edits copy 1 to
            // `editB`. Eager reclassification suppresses `editB` at copy 1's
            // origin and pits `editB` against the coincident `Preserved` on
            // Side B's pool, producing a pure `Segment.Convergence`.
            (
              s1 + moved + s2 + moved + s3 + s4,
              s1 + s2 + s3 + moved + s4,
              s1 + editB + s2 + s3 + moved + s4
            )
          case Scenario.CoincidentPlusEditedMovesOnBothSides =>
            // Copy 3 makes a genuine coincident move to between s4 and s5;
            // Side A also moves copy 1 and edits copy 2 to `editA`; Side B
            // also moves copy 2 and edits copy 1 to `editB`. Each side's pool
            // emits a convergence against the coincident `Preserved`, nesting
            // those convergences inside the two arms of a `Segment.Conflicted`.
            (
              s1 + moved + s2 + moved + s3 + moved + s4 + s5,
              s1 + s2 + editA + s3 + s4 + moved + s5,
              s1 + editB + s2 + s3 + s4 + moved + s5
            )

        val (leftText, rightText) =
          if mirrorImage then sideBText -> sideAText
          else sideAText                -> sideBText

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(baseText).get),
            label = "base"
          ),
          leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(leftText).get),
            label = "left"
          ),
          rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(rightText).get),
            label = "right"
          )
        )(configuration): @unchecked

        val (mergeResultsByPath, _) = sectionedCode.merge
        val mergeResult             = mergeResultsByPath(path)

        scenario match
          case Scenario.CoincidentPlusOneSidedEditedMove =>
            assert(mergeResult.hasConvergences)
            assert(!mergeResult.isConflicted)
            val Seq(
              MergeResult.Segment.Resolved(prefixTokens),
              MergeResult.Segment.Convergence(alternatives),
              MergeResult.Segment.Resolved(suffixTokens)
            ) = mergeResult.segments: @unchecked

            assert(
              prefixTokens.corresponds(tokens(s1 + s2 + s3).get)(Token.equality)
            )
            assert(suffixTokens.corresponds(tokens(s4).get)(Token.equality))
            val actualCandidates = alternatives.collect {
              case FullyMerged(altTokens) => reconstituteTextFrom(altTokens)
            }.toSet
            assert(actualCandidates == Set(moved, editB))

          case Scenario.CoincidentPlusEditedMovesOnBothSides =>
            assert(mergeResult.hasConvergences)
            assert(mergeResult.isConflicted)
            val Seq(
              MergeResult.Segment.Resolved(prefixTokens),
              MergeResult.Segment.Conflicted(
                FullyMerged(baseArmTokens),
                leftArm,
                rightArm
              ),
              MergeResult.Segment.Resolved(suffixTokens)
            ) = mergeResult.segments: @unchecked

            assert(
              prefixTokens.corresponds(tokens(s1 + s2 + s3 + s4).get)(
                Token.equality
              )
            )
            assert(suffixTokens.corresponds(tokens(s5).get)(Token.equality))
            assert(baseArmTokens.corresponds(tokens(moved).get)(Token.equality))

            val Seq(MergeResult.Segment.Convergence(leftAlternatives)) =
              leftArm.segments: @unchecked
            val Seq(MergeResult.Segment.Convergence(rightAlternatives)) =
              rightArm.segments: @unchecked

            val leftCandidates = leftAlternatives.collect {
              case FullyMerged(altTokens) => reconstituteTextFrom(altTokens)
            }.toSet
            val rightCandidates = rightAlternatives.collect {
              case FullyMerged(altTokens) => reconstituteTextFrom(altTokens)
            }.toSet

            if mirrorImage then
              assert(leftCandidates == Set(moved, editB))
              assert(rightCandidates == Set(moved, editA))
            else
              assert(leftCandidates == Set(moved, editA))
              assert(rightCandidates == Set(moved, editB))
            end if

            val MergedWithConflicts(baseOut, leftOut, rightOut) =
              mergeResult.inlineConvergences: @unchecked
            assert(
              baseOut.corresponds(tokens(s1 + s2 + s3 + s4 + moved + s5).get)(
                Token.equality
              )
            )
            val leftRendered  = reconstituteTextFrom(leftOut)
            val rightRendered = reconstituteTextFrom(rightOut)
            assert(leftRendered.contains("{{{{{{{ convergence"))
            assert(rightRendered.contains("{{{{{{{ convergence"))
            assert(leftRendered != rightRendered)
        end match
      }
  end coincidentMoveCollidingWithEditedOneSidedMoves

  @TestFactory
  def agreeingConvergingSubstitutionsResolveCleanly(): DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"

    enum Scenario:
      case BothCopiesUnedited
      case BothCopiesEditedIdentically
    end Scenario

    (Trials.api.choose(Scenario.values) and Trials.api.booleans)
      .withLimit(4)
      .dynamicTests { (scenario, mirrorImage) =>
        val path: FakePath = "agreeingConvergingSubstitutions.txt"

        val (baseText, moveSideText, oppositeSideText, expectedText) =
          scenario match
            case Scenario.BothCopiesUnedited =>
              (
                s1 + moved + s2 + moved + s3 + s4,
                s1 + s2 + s3 + moved + s4,
                s1 + moved + s2 + moved + s3 + s4,
                s1 + s2 + s3 + moved + s4
              )
            case Scenario.BothCopiesEditedIdentically =>
              (
                s1 + moved + s2 + moved + s3 + s4,
                s1 + s2 + s3 + moved + s4,
                s1 + editA + s2 + editA + s3 + s4,
                s1 + s2 + s3 + editA + s4
              )

        val (leftText, rightText) =
          if mirrorImage then oppositeSideText -> moveSideText
          else moveSideText                    -> oppositeSideText

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(baseText).get),
            label = "base"
          ),
          leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(leftText).get),
            label = "left"
          ),
          rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(rightText).get),
            label = "right"
          )
        )(configuration): @unchecked

        val (mergeResultsByPath, _) = sectionedCode.merge
        val mergeResult             = mergeResultsByPath(path)

        assert(mergeResult.isFullyMerged)
        assert(!mergeResult.hasConvergences)
        assert(!mergeResult.isConflicted)

        val FullyMerged(mergedTokens) = mergeResult: @unchecked
        assert(
          mergedTokens.corresponds(tokens(expectedText).get)(Token.equality)
        )
      }
  end agreeingConvergingSubstitutionsResolveCleanly

  @TestFactory
  def convergingSplicesEmitConvergenceWhenDisagreeingAndCollapseWhenAgreeing()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1      = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2      = "stationary two golf hotel india juliet kilo lima\n"
    val s3      = "stationary three mike november oscar papa quebec romeo\n"
    val s4      = "stationary four sierra tango uniform victor whiskey xray\n"
    val anchor  = "shared anchor widget gadget\n"
    val insertA = "inserted quartz topaz onyx\n"
    val insertB = "inserted sapphire emerald ruby\n"

    enum Scenario:
      case DisagreeingSucceedingSplices
      case DisagreeingPrecedingSplices
      case AgreeingSucceedingSplices
      case AgreeingPrecedingSplices
    end Scenario

    (Trials.api.choose(Scenario.values) and Trials.api.booleans)
      .withLimit(8)
      .dynamicTests { (scenario, mirrorImage) =>
        val path: FakePath = "convergingSplices.txt"

        val baseText     = s1 + anchor + s2 + anchor + s3 + s4
        val moveSideText = s1 + s2 + s3 + anchor + s4

        val oppositeSideText = scenario match
          case Scenario.DisagreeingSucceedingSplices =>
            s1 + anchor + insertA + s2 + anchor + insertB + s3 + s4
          case Scenario.DisagreeingPrecedingSplices =>
            s1 + insertA + anchor + s2 + insertB + anchor + s3 + s4
          case Scenario.AgreeingSucceedingSplices =>
            s1 + anchor + insertA + s2 + anchor + insertA + s3 + s4
          case Scenario.AgreeingPrecedingSplices =>
            s1 + insertA + anchor + s2 + insertA + anchor + s3 + s4

        val (leftText, rightText) =
          if mirrorImage then oppositeSideText -> moveSideText
          else moveSideText                    -> oppositeSideText

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(baseText).get),
            label = "base"
          ),
          leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(leftText).get),
            label = "left"
          ),
          rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(rightText).get),
            label = "right"
          )
        )(configuration): @unchecked

        val (mergeResultsByPath, _) = sectionedCode.merge
        val mergeResult             = mergeResultsByPath(path)

        scenario match
          case Scenario.AgreeingSucceedingSplices =>
            val FullyMerged(mergedTokens) = mergeResult: @unchecked
            val expected = tokens(s1 + s2 + s3 + anchor + insertA + s4).get
            assert(mergedTokens.corresponds(expected)(Token.equality))

          case Scenario.AgreeingPrecedingSplices =>
            val FullyMerged(mergedTokens) = mergeResult: @unchecked
            val expected = tokens(s1 + s2 + s3 + insertA + anchor + s4).get
            assert(mergedTokens.corresponds(expected)(Token.equality))

          case Scenario.DisagreeingSucceedingSplices =>
            assert(mergeResult.hasConvergences)
            assert(!mergeResult.isConflicted)
            val Seq(
              MergeResult.Segment.Resolved(prefixTokens),
              MergeResult.Segment.Convergence(alternatives),
              MergeResult.Segment.Resolved(suffixTokens)
            ) = mergeResult.segments: @unchecked

            assert(
              prefixTokens.corresponds(tokens(s1 + s2 + s3 + anchor).get)(
                Token.equality
              )
            )
            assert(suffixTokens.corresponds(tokens(s4).get)(Token.equality))
            val actualCandidates = alternatives.collect {
              case FullyMerged(altTokens) => reconstituteTextFrom(altTokens)
            }.toSet
            assert(actualCandidates == Set(insertA, insertB))

          case Scenario.DisagreeingPrecedingSplices =>
            assert(mergeResult.hasConvergences)
            assert(!mergeResult.isConflicted)
            val Seq(
              MergeResult.Segment.Resolved(prefixTokens),
              MergeResult.Segment.Convergence(alternatives),
              MergeResult.Segment.Resolved(suffixTokens)
            ) = mergeResult.segments: @unchecked

            assert(
              prefixTokens.corresponds(tokens(s1 + s2 + s3).get)(Token.equality)
            )
            assert(
              suffixTokens.corresponds(tokens(anchor + s4).get)(Token.equality)
            )
            val actualCandidates = alternatives.collect {
              case FullyMerged(altTokens) => reconstituteTextFrom(altTokens)
            }.toSet
            assert(actualCandidates == Set(insertA, insertB))
        end match
      }
  end convergingSplicesEmitConvergenceWhenDisagreeingAndCollapseWhenAgreeing

  @TestFactory
  def convergingOppositeSideMovesWhereOneSideHasMultipleCollidingEdits()
      : DynamicTests =
    val configuration = Configuration(
      minimumMatchSize = 4,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 4,
      ambiguousMatchesThreshold = 10
    )

    val s1     = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2     = "stationary two golf hotel india juliet kilo lima\n"
    val s3     = "stationary three mike november oscar papa quebec romeo\n"
    val s4     = "stationary four sierra tango uniform victor whiskey xray\n"
    val s5     = "stationary five yankee zulu amber beryl coral diamond\n"
    val moved  = "shared widget gadget sprocket\n"
    val editA  = "revised quartz topaz onyx\n"
    val editB1 = "changed sapphire emerald ruby\n"
    val editB2 = "altered garnet opal pearl\n"

    enum Scenario:
      case OtherSideUneditedCollapsesOuterConflict
      case OtherSideEditedNestsConvergenceInConflictArm
    end Scenario

    (Trials.api.choose(Scenario.values) and Trials.api.booleans)
      .withLimit(4)
      .dynamicTests { (scenario, mirrorImage) =>
        val path: FakePath = "oppositeSideMultiColliding.txt"

        // Base has three copies of `moved`.
        // Side A moves copy 1 and copy 3 to between s4 and s5, while leaving
        // copy 2 untouched (or editing copy 2 to `editA`).
        // Side B moves copy 2 to between s4 and s5 (forming a coincident
        // destination with Side A's moves of copies 1 and 3!), while editing
        // copy 1 to `editB1` and copy 3 to `editB2`.
        val baseText  = s1 + moved + s2 + moved + s3 + moved + s4 + s5
        val sideAText = scenario match
          case Scenario.OtherSideUneditedCollapsesOuterConflict =>
            s1 + s2 + moved + s3 + s4 + moved + s5
          case Scenario.OtherSideEditedNestsConvergenceInConflictArm =>
            s1 + s2 + editA + s3 + s4 + moved + s5
        val sideBText = s1 + editB1 + s2 + s3 + editB2 + s4 + moved + s5

        val (leftText, rightText) =
          if mirrorImage then sideBText -> sideAText
          else sideAText                -> sideBText

        val Right(sectionedCode) = SectionedCode.of(
          baseSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(baseText).get),
            label = "base"
          ),
          leftSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(leftText).get),
            label = "left"
          ),
          rightSources = MappedContentSourcesOfTokens(
            contentsByPath = Map(path -> tokens(rightText).get),
            label = "right"
          )
        )(configuration): @unchecked

        val (mergeResultsByPath, _) = sectionedCode.merge
        val mergeResult             = mergeResultsByPath(path)

        scenario match
          case Scenario.OtherSideUneditedCollapsesOuterConflict =>
            assert(mergeResult.hasConvergences)
            assert(!mergeResult.isConflicted)
            val Seq(
              MergeResult.Segment.Resolved(prefixTokens),
              MergeResult.Segment.Convergence(alternatives),
              MergeResult.Segment.Resolved(suffixTokens)
            ) = mergeResult.segments: @unchecked

            assert(
              prefixTokens.corresponds(tokens(s1 + s2 + s3 + s4).get)(
                Token.equality
              )
            )
            assert(suffixTokens.corresponds(tokens(s5).get)(Token.equality))
            val actualCandidates = alternatives.collect {
              case FullyMerged(altTokens) => reconstituteTextFrom(altTokens)
            }.toSet
            assert(actualCandidates == Set(editB1, editB2))

          case Scenario.OtherSideEditedNestsConvergenceInConflictArm =>
            assert(mergeResult.hasConvergences)
            assert(mergeResult.isConflicted)
            val Seq(
              MergeResult.Segment.Resolved(prefixTokens),
              MergeResult.Segment.Conflicted(
                FullyMerged(baseArmTokens),
                leftArm,
                rightArm
              ),
              MergeResult.Segment.Resolved(suffixTokens)
            ) = mergeResult.segments: @unchecked

            assert(
              prefixTokens.corresponds(tokens(s1 + s2 + s3 + s4).get)(
                Token.equality
              )
            )
            assert(suffixTokens.corresponds(tokens(s5).get)(Token.equality))
            assert(baseArmTokens.corresponds(tokens(moved).get)(Token.equality))

            val (singleEditArm, convergenceArm) =
              if mirrorImage then rightArm -> leftArm
              else leftArm                 -> rightArm

            val FullyMerged(singleEditTokens) = singleEditArm: @unchecked
            assert(
              singleEditTokens.corresponds(tokens(editA).get)(Token.equality)
            )

            val Seq(MergeResult.Segment.Convergence(alternatives)) =
              convergenceArm.segments: @unchecked
            val actualCandidates = alternatives.collect {
              case FullyMerged(altTokens) => reconstituteTextFrom(altTokens)
            }.toSet
            assert(actualCandidates == Set(editB1, editB2))
        end match
      }
  end convergingOppositeSideMovesWhereOneSideHasMultipleCollidingEdits

end SectionedCodeExtensionTest

trait ProseExamples:
  protected val issue23BugReproductionBase: String =
    """
      |chipsSAFEketchupSAFEnoodlesFIZZYsandwichSAFEpudding
      |""".stripMargin

  protected val issue23BugReproductionLeft: String =
    """
      |chipsSAFEketchupSAFEnoodlesBANGsandwichSAFEpudding
      |""".stripMargin

  protected val issue23BugReproductionRight: String =
    """
      |chipsINTRUDERketchupINTRUDERnoodlesFIZZYsandwichINTRUDERpudding
      |""".stripMargin

  protected val issue23BugReproductionExpectedMerge: String =
    """
      |chipsINTRUDERketchupINTRUDERnoodlesBANGsandwichINTRUDERpudding
      |""".stripMargin

  protected val migratedSurroundedInsertionExampleBase: String =
    """
      |FishChipsMushyPeasKetchupMuesliToastTeaKippersNoodlesSandwichCakePudding
      |""".stripMargin

  protected val migratedSurroundedInsertionExampleLeft: String =
    """
      |MuesliToastTeaKippersNoodlesSandwichCakeFishChipsMushyPeasKetchupPudding
      |""".stripMargin

  protected val migratedSurroundedInsertionExampleRight: String =
    """
      |FishChipsCurrySauceMushyPeasKetchupMuesliToastCoffeeKippersNoodlesSandwichCakePudding
      |""".stripMargin

  protected val migratedSurroundedInsertionExampleExpectedMerge: String =
    """
      |MuesliToastCoffeeKippersNoodlesSandwichCakeFishChipsCurrySauceMushyPeasKetchupPudding
      |""".stripMargin

  protected val migratedLeadingInsertionExampleBase: String =
    """
      |FishChipsMushyPeasKetchupMuesliToastTeaKippersNoodlesSandwichCakePudding
      |""".stripMargin

  protected val migratedLeadingInsertionExampleLeft: String =
    """
      |MuesliToastTeaKippersNoodlesSandwichCakeFishChipsMushyPeasKetchupPudding
      |""".stripMargin

  protected val migratedLeadingInsertionExampleRight: String =
    """
      |CurrySauceFishChipsMushyPeasKetchupMuesliToastCoffeeKippersNoodlesSandwichCakePudding
      |""".stripMargin

  protected val migratedLeadingInsertionExampleExpectedMerge: String =
    """
      |MuesliToastCoffeeKippersNoodlesSandwichCakeCurrySauceFishChipsMushyPeasKetchupPudding
      |""".stripMargin

  protected val migratedTrailingInsertionExampleBase: String =
    """
      |FishChipsMushyPeasKetchupMuesliToastTeaKippersNoodlesSandwichCakePudding
      |""".stripMargin

  protected val migratedTrailingInsertionExampleLeft: String =
    """
      |FishChipsMushyPeasKetchupSandwichCakePuddingMuesliToastTeaKippersNoodles
      |""".stripMargin

  protected val migratedTrailingInsertionExampleRight: String =
    """
      |FishChipsMushyPeasKetchupMuesliToastCoffeeKippersNoodlesSandwichCakePuddingFigs
      |""".stripMargin

  protected val migratedTrailingInsertionExampleExpectedMerge: String =
    """
      |FishChipsMushyPeasKetchupSandwichCakePuddingFigsMuesliToastCoffeeKippersNoodles
      |""".stripMargin

  protected val issue42BugReproductionTrailingTokenBase: String =
    """
      |FishChipsMushyPeasKetchupMuesliToastTeaKippers}
      |""".stripMargin

  protected val issue42BugReproductionTrailingTokenLeft: String =
    """
      |MuesliToastTeaKippersFishChipsMushyPeasKetchup
      |""".stripMargin

  protected val issue42BugReproductionTrailingTokenRight: String =
    """
      |FishChipsMushyPeasKetchupPorridge}
      |""".stripMargin

  protected val issue42BugReproductionTrailingTokenMerge: String =
    """
      |PorridgeFishChipsMushyPeasKetchup
      |""".stripMargin

  protected val issue42BugReproductionTrailingTokenAndThenRightEditBase
      : String =
    """
      |FishChipsMushyPeasKetchupMuesliToastTeaKippers}NoodlesSandwichCakePudding
      |""".stripMargin

  protected val issue42BugReproductionTrailingTokenAndThenRightEditLeft
      : String =
    """
      |MuesliToastTeaKippersFishChipsMushyPeasKetchupNoodlesSandwichCakePudding
      |""".stripMargin

  protected val issue42BugReproductionTrailingTokenAndThenRightEditRight
      : String =
    """
      |FishChipsMushyPeasKetchupPorridge}CakePudding
      |""".stripMargin

  protected val issue42BugReproductionTrailingTokenAndThenRightEditMerge
      : String =
    """
      |PorridgeFishChipsMushyPeasKetchupCakePudding
      |""".stripMargin

  protected val issue42BugReproductionLeadingTokenBase: String =
    """
      |FishChipsMushyPeasKetchup{MuesliToastTeaKippers
      |""".stripMargin

  protected val issue42BugReproductionLeadingTokenLeft: String =
    """
      |MuesliToastTeaKippersFishChipsMushyPeasKetchupBangers
      |""".stripMargin

  protected val issue42BugReproductionLeadingTokenRight: String =
    """
      |FishChipsMushyPeasKetchupBangers{Porridge
      |""".stripMargin

  protected val issue42BugReproductionLeadingTokenMerge: String =
    """
      |PorridgeFishChipsMushyPeasKetchupBangers
      |""".stripMargin

  protected val issue42BugReproductionRightEditAndThenLeadingTokenBase: String =
    """
      |FishChipsMushyPeasKetchupNoodlesSandwich{MuesliToastTeaKippersCakePudding
      |""".stripMargin

  protected val issue42BugReproductionRightEditAndThenLeadingTokenLeft: String =
    """
      |MuesliToastTeaKippersFishChipsMushyPeasKetchupNoodlesSandwichCakePudding
      |""".stripMargin

  protected val issue42BugReproductionRightEditAndThenLeadingTokenRight
      : String =
    """
      |FishChipsMushyPeasKetchup{PorridgeCakePudding
      |""".stripMargin

  protected val issue42BugReproductionRightEditAndThenLeadingTokenMerge
      : String =
    """
      |PorridgeFishChipsMushyPeasKetchupCakePudding
      |""".stripMargin

  protected val wordsworth: String =
    """
      |I wandered lonely as a cloud
      |That floats on high o'er vales and hills,
      |When all at once I saw a crowd,
      |A host, of golden daffodils;
      |Beside the lake, beneath the trees,
      |Fluttering and dancing in the breeze.
      |
      |Continuous as the stars that shine
      |And twinkle on the milky way,
      |They stretched in never-ending line
      |Along the margin of a bay:
      |Ten thousand saw I at a glance,
      |Tossing their heads in sprightly dance.
      |
      |The waves beside them danced; but they
      |Out-did the sparkling waves in glee:
      |A poet could not but be gay,
      |In such a jocund company:
      |I gazed—and gazed—but little thought
      |What wealth the show to me had brought:
      |
      |For oft, when on my couch I lie
      |In vacant or in pensive mood,
      |They flash upon that inward eye
      |Which is the bliss of solitude;
      |And then my heart with pleasure fills,
      |And dances with the daffodils.
      |""".stripMargin

  protected val jobsworth: String =
    """
      |I wandered lonely as a cloud
      |That floats on high o'er vales and hills,
      |When all at once I saw a crowd,
      |A host, of golden daffodils;
      |Beside the lake, beneath the trees,
      |Fluttering and dancing in the breeze.
      |
      |I thought, 'Was this part of the job role?'.
      |'Should I be expected to deal with flowers?'
      |The waves beside them danced; but they
      |Out-did the sparkling waves in glee:
      |A poet could not but be gay,
      |In such a jocund company:
      |I gazed—and gazed—but thought only of
      |raising this in the next Zoom meeting.
      |
      |For oft, when on my Aeron I slouch
      |In vacant or in pensive mood,
      |They flash upon that inward eye
      |Which is the bliss of solitude;
      |And then my heart with pleasure fills,
      |And sends an email to human resources.
      |""".stripMargin

  protected val emsworth: String =
    """
      |I wandered lonely as a cloud
      |That floats on high o'er vales and hills,
      |When all at once I saw a crowd,
      |A host, of small fishing boats;
      |Astride the sea, beneath the quay,
      |Rocking and swaying in the breeze.
      |
      |Why this allusion?
      |I Havant a clue!
      |Along the margin of a bay:
      |Ten thousand (well, maybe not quite) saw I at a glance,
      |Tossing their heads in sprightly dance.
      |
      |The waves beside them danced; but they
      |Out-did the sparkling waves in glee:
      |A poet could not but be gay,
      |In such a jocund company:
      |I gazed—and gazed—but little thought
      |What wealth the show to me had brought:
      |
      |For oft, when on my couch I lie
      |In vacant or in pensive mood,
      |They flash upon that inward eye
      |Which is the bliss of solitude;
      |And then my heart with pleasure fills,
      |And sashays with the fishing boats.
      |""".stripMargin

  protected val baseSbtBuild: String =
    """
      |import scala.sys.process.*
      |import scala.language.postfixOps
      |import sbtrelease.ReleaseStateTransformations.*
      |import xerial.sbt.Sonatype.*
      |
      |lazy val javaVersion = "14"
      |
      |ThisBuild / version := "0.1.0-SNAPSHOT"
      |
      |ThisBuild / scalaVersion := "3.3.0"
      |
      |ThisBuild / javacOptions ++= Seq("-source", javaVersion, "-target", javaVersion)
      |
      |lazy val packageExecutable =
      |  taskKey[String]("Package an executable with Coursier")
      |
      |lazy val root = (project in file("."))
      |  .settings(
      |    publishTo              := sonatypePublishToBundle.value,
      |    pomIncludeRepository   := { _ => false },
      |    sonatypeCredentialHost := "s01.oss.sonatype.org",
      |    publishMavenStyle      := true,
      |    licenses += ("MIT", url("https://opensource.org/licenses/MIT")),
      |    organization     := "com.sageserpent",
      |    organizationName := "sageserpent",
      |    description := "Merge branches in the presence of code motion within and between files.",
      |    sonatypeProjectHosting := Some(
      |      GitHubHosting(
      |        user = "sageserpent-open",
      |        repository = "kineticMerge",
      |        email = "gjmurphy1@icloud.com"
      |      )
      |    ),
      |    releaseCrossBuild := false, // No cross-building here - just Scala 3.
      |    releaseProcess := Seq[ReleaseStep](
      |      checkSnapshotDependencies,
      |      inquireVersions,
      |      runClean,
      |      runTest,
      |      setReleaseVersion,
      |      commitReleaseVersion,
      |      tagRelease,
      |      releaseStepCommandAndRemaining(
      |        "publishSigned"
      |      ), // ... finally the publishing step using SBT's own mechanism.
      |      releaseStepCommand("sonatypeBundleRelease"),
      |      releaseStepCommand("packageExecutable"),
      |      setNextVersion,
      |      commitNextVersion,
      |      pushChanges
      |    ),
      |    scalacOptions ++= List("-source:future"),
      |    name := "kinetic-merge",
      |    packageExecutable := {
      |      val _ = publishLocal.value; (rabinFingerprint / publishLocal).value
      |
      |      val localArtifactCoordinates =
      |        s"${organization.value}:${name.value}_${scalaBinaryVersion.value}:${version.value}"
      |
      |      val executablePath = s"${target.value}${Path.sep}${name.value}"
      |
      |      s"cs bootstrap --verbose --bat=true --scala-version ${scalaBinaryVersion.value} -f $localArtifactCoordinates -o $executablePath" !
      |
      |      name.value
      |    })
      |""".stripMargin

  protected val leftSbtBuild: String =
    """
      |import scala.sys.process.*
      |import scala.language.postfixOps
      |import sbtrelease.ReleaseStateTransformations.*
      |import xerial.sbt.Sonatype.*
      |import scala.xml.transform.{RuleTransformer, RewriteRule}
      |import scala.xml.{Node, Elem}
      |
      |enablePlugins(ShadingPlugin)
      |
      |lazy val javaVersion = "14"
      |
      |ThisBuild / version := "0.1.0-SNAPSHOT"
      |
      |ThisBuild / scalaVersion := "3.3.0"
      |
      |ThisBuild / javacOptions ++= Seq("-source", javaVersion, "-target", javaVersion)
      |
      |lazy val packageExecutable =
      |  taskKey[String]("Package an executable with Coursier")
      |
      |lazy val versionResource =
      |  settingKey[File]("Location of generated version resource file.")
      |
      |lazy val root = (project in file("."))
      |  .settings(
      |    publishTo              := sonatypePublishToBundle.value,
      |    pomIncludeRepository   := { _ => false },
      |    sonatypeCredentialHost := "s01.oss.sonatype.org",
      |    publishMavenStyle      := true,
      |    pomPostProcess := { node =>
      |      val rejectedDependencyArtifact =
      |        (rabinFingerprint / Compile / packageBin / artifact).value.name
      |
      |      object removeRejectedDependencyArtifact extends RewriteRule {
      |        override def transform(subtreeNode: Node): Seq[Node] =
      |          subtreeNode match {
      |            case element: Elem if element.label == "dependency" =>
      |              if (
      |                element.child
      |                  .filter(_.label == "artifactId")
      |                  .exists(rejectedDependencyArtifact == _.text)
      |              ) Seq.empty
      |              else Seq(subtreeNode)
      |            case _ => Seq(subtreeNode)
      |          }
      |      }
      |
      |      val transformer = new RuleTransformer(removeRejectedDependencyArtifact)
      |
      |      transformer.transform(node).head
      |    },
      |    licenses += ("MIT", url("https://opensource.org/licenses/MIT")),
      |    organization     := "com.sageserpent",
      |    organizationName := "sageserpent",
      |    description := "Merge branches in the presence of code motion within and between files.",
      |    sonatypeProjectHosting := Some(
      |      GitHubHosting(
      |        user = "sageserpent-open",
      |        repository = "kineticMerge",
      |        email = "gjmurphy1@icloud.com"
      |      )
      |    ),
      |    releaseCrossBuild := false, // No cross-building here - just Scala 3.
      |    releaseProcess := Seq[ReleaseStep](
      |      checkSnapshotDependencies,
      |      inquireVersions,
      |      runClean,
      |      runTest,
      |      setReleaseVersion,
      |      commitReleaseVersion,
      |      tagRelease,
      |      releaseStepCommand("packageExecutable"),
      |      releaseStepCommand(
      |        "publishSigned"
      |      ), // ... finally the publishing step using SBT's own mechanism.
      |      releaseStepCommand("sonatypeBundleRelease"),
      |      setNextVersion,
      |      commitNextVersion,
      |      pushChanges
      |    ),
      |    scalacOptions ++= List("-source:future"),
      |    name := "kinetic-merge",
      |    versionResource := {
      |      val additionalResourcesDirectory = (Compile / resourceManaged).value
      |
      |      additionalResourcesDirectory.toPath.resolve("version.txt").toFile
      |    },
      |    Compile / resourceGenerators += Def.task {
      |      val location = versionResource.value
      |
      |      val packagingVersion = (ThisBuild / version).value
      |
      |      println(
      |        s"Generating version resource: $location for version: $packagingVersion"
      |      )
      |
      |      IO.write(location, packagingVersion)
      |
      |      Seq(location)
      |    }.taskValue,
      |    packageExecutable := {
      |      val packagingVersion = (ThisBuild / version).value
      |
      |      println(s"Packaging executable with version: $packagingVersion")
      |
      |      val localArtifactCoordinates =
      |        s"${organization.value}:${name.value}_${scalaBinaryVersion.value}:$packagingVersion"
      |
      |      val executablePath = s"${target.value}${Path.sep}${name.value}"
      |
      |      s"cs bootstrap --verbose --bat=true --scala-version ${scalaBinaryVersion.value} -f $localArtifactCoordinates -o $executablePath" !
      |
      |      name.value
      |    })
      |""".stripMargin

  protected val rightSbtBuild: String =
    """
      |import scala.sys.process.*
      |import scala.language.postfixOps
      |import sbtrelease.ReleaseStateTransformations.*
      |import xerial.sbt.Sonatype.*
      |
      |lazy val javaVersion = "14"
      |
      |ThisBuild / version := "0.1.0-SNAPSHOT"
      |
      |ThisBuild / scalaVersion := "3.3.0"
      |
      |ThisBuild / javacOptions ++= Seq("-source", javaVersion, "-target", javaVersion)
      |
      |lazy val packageExecutable =
      |  taskKey[String]("Package an executable with Coursier")
      |
      |lazy val root = (project in file("."))
      |  .settings(
      |    publishTo              := sonatypePublishToBundle.value,
      |    pomIncludeRepository   := { _ => false },
      |    sonatypeCredentialHost := "s01.oss.sonatype.org",
      |    publishMavenStyle      := true,
      |    licenses += ("MIT", url("https://opensource.org/licenses/MIT")),
      |    organization     := "com.sageserpent",
      |    organizationName := "sageserpent",
      |    description := "Merge branches in the presence of code motion within and between files.",
      |    sonatypeProjectHosting := Some(
      |      GitHubHosting(
      |        user = "sageserpent-open",
      |        repository = "kineticMerge",
      |        email = "gjmurphy1@icloud.com"
      |      )
      |    ),
      |    releaseCrossBuild := false, // No cross-building here - just Scala 3.
      |    releaseProcess := Seq[ReleaseStep](
      |      checkSnapshotDependencies,
      |      inquireVersions,
      |      runClean,
      |      runTest,
      |      setReleaseVersion,
      |      commitReleaseVersion,
      |      tagRelease,
      |      releaseStepCommandAndRemaining(
      |        "publishSigned"
      |      ), // ... finally the publishing step using SBT's own mechanism.
      |      releaseStepCommand("sonatypeBundleRelease"),
      |      releaseStepCommand("packageExecutable"),
      |      setNextVersion,
      |      commitNextVersion,
      |      pushChanges
      |    ),
      |    scalacOptions ++= List("-source:future"),
      |    name := "kinetic-merge",
      |    packageExecutable := {
      |      val _ = publishLocal.value
      |
      |      val localArtifactCoordinates =
      |        s"${organization.value}:${name.value}_${scalaBinaryVersion.value}:${version.value}"
      |
      |      val executablePath = s"${target.value}${Path.sep}${name.value}"
      |
      |      s"cs bootstrap --verbose --bat=true --scala-version ${scalaBinaryVersion.value} -f $localArtifactCoordinates -o $executablePath" !
      |
      |      name.value
      |    })
      |""".stripMargin

  protected val codeMotionExampleBase: String =
    """
      |package com.sageserpent.kineticmerge.core
      |
      |import com.eed3si9n.expecty.Expecty
      |
      | // Using Kinetic Merge will improve your software engineering practices...
      |object ExpectyFlavouredAssert:
      |  val assert: Expecty = new Expecty:
      |    override val showLocation: Boolean = true
      |    override val showTypes: Boolean    = true
      |  end assert
      |end ExpectyFlavouredAssert
      |""".stripMargin

  protected val codeMotionExampleLeft: String =
    """
      |package com.sageserpent.kineticmerge.core
      |
      |import com.eed3si9n.expecty.Expecty
      |
      | // Using Kinetic Merge will help you improvise in your software engineering experience...
      |object ExpectyFlavouredAssert:
      |  val assert: Expecty = new Expecty:
      |    // Swapped the next two lines around...
      |    override val showTypes: Boolean    = true
      |    override val showLocation: Boolean = true
      |
      |  end assert
      |end ExpectyFlavouredAssert
      |""".stripMargin

  protected val codeMotionExampleRight: String =
    """
      |package com.sageserpent.kineticmerge.core
      |
      |import com.eed3si9n.expecty.Expecty
      |
      |object ExpectyFlavouredAssert:
      |  val assert: Expecty = new Expecty:
      |    override val showLocation: Boolean = true
      |    override val showTypes: Boolean    = false
      |  end assert
      |end ExpectyFlavouredAssert
      |  // Using Kinetic Merge will improve your software engineering practices...
      |""".stripMargin

  protected val codeMotionExampleExpectedMerge: String =
    """
      |package com.sageserpent.kineticmerge.core
      |
      |import com.eed3si9n.expecty.Expecty
      |
      |object ExpectyFlavouredAssert:
      |  val assert: Expecty = new Expecty:
      |    // Swapped the next two lines around...
      |    override val showTypes: Boolean    = false
      |    override val showLocation: Boolean = true
      |
      |  end assert
      |end ExpectyFlavouredAssert
      | // Using Kinetic Merge will help you improvise in your software engineering experience...
      |""".stripMargin

  protected val codeMotionExampleWithSplitOriginalBase: String =
    """
      |package com.sageserpent.americium.java;
      |
      |import com.google.common.base.Preconditions;
      |
      |import java.time.Duration;
      |import java.time.Instant;
      |import java.util.function.Consumer;
      |import java.util.function.Function;
      |import java.util.function.Predicate;
      |
      |import static scala.jdk.javaapi.DurationConverters.toJava;
      |
      |/**
      | * Strategy used to limit the emission of cases by the implementation of
      | * {@link Trials}. These are supplied by client code when calling
      | * {@link Trials#withStrategy(Function)}.
      | *
      | * @apiNote Instances are expected to be stateful, so they should not be
      | * reused when calling the aforementioned overloads.
      | */
      |public interface CasesLimitStrategy {
      |    /**
      |     * Limits test case emission using a time budget that starts when the
      |     * strategy is first consulted via {@link CasesLimitStrategy#moreToDo()}.
      |     *
      |     * @param timeBudget How long to allow a testing cycle to continue to
      |     *                   emit cases.
      |     * @return A fresh strategy instance - the time budget is not consumed
      |     * until the first call to {@link CasesLimitStrategy#moreToDo()}.
      |     */
      |    static CasesLimitStrategy timed(final Duration timeBudget) {
      |        return new CasesLimitStrategy() {
      |            Instant deadline = Instant.MAX;
      |
      |            @Override
      |            public boolean moreToDo() {
      |                if (deadline.equals(Instant.MAX)) {
      |                    deadline = Instant.now().plus(timeBudget);
      |                }
      |
      |                return !Instant.now().isAfter(deadline);
      |            }
      |
      |            @Override
      |            public void noteRejectionOfCase() {
      |
      |            }
      |
      |            @Override
      |            public void noteEmissionOfCase() {
      |
      |            }
      |
      |            @Override
      |            public void noteStarvation() {
      |
      |            }
      |
      |            @Override
      |            public boolean legacyMethod(int whatIsThisFor){ return true; }
      |        };
      |    }
      |
      |    /**
      |     * Limits test case emission using a time budget that starts when the
      |     * strategy is first consulted via {@link CasesLimitStrategy#moreToDo()}.
      |     *
      |     * @param timeBudget How long to allow a testing cycle to continue to
      |     *                   emit cases.
      |     * @return A fresh strategy instance - the time budget is not consumed
      |     * until the first call to {@link CasesLimitStrategy#moreToDo()}.
      |     */
      |    static CasesLimitStrategy timed(
      |            final scala.concurrent.duration.FiniteDuration timeBudget) {
      |        return timed(toJava(timeBudget));
      |    }
      |
      |    /**
      |     * Emulation of Scalacheck's approach to limiting emission of test cases.
      |     *
      |     * @param maximumNumberOfCases   *Upper* limit on the number of cases
      |     *                               emitted. <b>For Scalacheck aficionados:
      |     *                               the name reflects the fact that this is
      |     *                               a limit, contrast with Scalacheck's
      |     *                               {@code minSuccessfulTests}.</b>
      |     * @param maximumStarvationRatio Maximum ratio of case starvation versus
      |     *                               case emission.
      |     * @return A fresh strategy instance.
      |     * @implNote Like Scalacheck, the strategy will allow {@code
      |     * maximumNumberOfCases * maximumStarvationRatio} starvation to take
      |     * place before giving up.
      |     */
      |    static CasesLimitStrategy counted(int maximumNumberOfCases,
      |                                      double maximumStarvationRatio) {
      |        return new CasesLimitStrategy() {
      |            int numberOfCasesEmitted = 0;
      |            int starvationCount = 0;
      |
      |            {
      |                Preconditions.checkArgument(0 <= maximumNumberOfCases);
      |                Preconditions.checkArgument(0 <= maximumStarvationRatio);
      |            }
      |
      |            @Override
      |            public boolean moreToDo() {
      |                return maximumNumberOfCases > numberOfCasesEmitted &&
      |                       starvationCount <=
      |                       maximumNumberOfCases * maximumStarvationRatio;
      |            }
      |
      |            @Override
      |            public void noteRejectionOfCase() {
      |                numberOfCasesEmitted -= 1;
      |                starvationCount += 1;
      |            }
      |
      |            @Override
      |            public void noteEmissionOfCase() {
      |                numberOfCasesEmitted += 1;
      |            }
      |
      |            @Override
      |            public void noteStarvation() {
      |                starvationCount += 1;
      |            }
      |
      |            @Override
      |            public boolean legacyMethod(int whatIsThisFor){ return true; }
      |        };
      |    }
      |
      |    /**
      |     * Query used by the implementation of {@link Trials} to control the
      |     * emission of new cases.
      |     *
      |     * @return True to signal that more cases should be emitted, false to
      |     * stop emission.
      |     * @apiNote Once a call returns false, there should be no further
      |     * interaction with the strategy by the implementation of {@link Trials}
      |     * except for additional calls to this method.
      |     */
      |    boolean moreToDo();
      |
      |    /**
      |     * Notes that inlined case filtration in a test body has rejected a case.
      |     *
      |     * @apiNote This is <b>not</b> called when the filtration provided by
      |     * {@link Trials#filter(Predicate)} rejects a case. When this method is
      |     * called, there should have been a corresponding call to
      |     * {@link CasesLimitStrategy#noteEmissionOfCase} concerning the same
      |     * implied test case that is being backed out of by this method's call.
      |     */
      |    void noteRejectionOfCase();
      |
      |    /**
      |     * Notes that a case has been successfully emitted. The case is
      |     * guaranteed to have been constructed in a different way from all others
      |     * emitted within a call to
      |     * {@link Trials.SupplyToSyntax#supplyTo(Consumer)}.
      |     *
      |     * @apiNote Although each emitted case has been uniquely constructed,
      |     * this does not mean that it is definitely unique in terms of equality;
      |     * for one thing, the equality may be unable to distinguish between
      |     * instances constructed in different ways and for another, the rendition
      |     * of a test case may flatten information causing collisions between test
      |     * cases built in different ways.
      |     */
      |    void noteEmissionOfCase();
      |
      |    /**
      |     * Notes that a case has not been successfully emitted. This can be due
      |     * to it being a duplicate of an earlier case emitted previously in a
      |     * call to {@link Trials.SupplyToSyntax#supplyTo(Consumer)}, or may be
      |     * due to the filtration provided by {@link Trials#filter(Predicate)}
      |     * rejecting a case, or may be due to the complexity limit being breached.
      |     *
      |     * @apiNote This is  <b>not</b> called due to inlined test filtration -
      |     * that is handled by {@link CasesLimitStrategy#noteRejectionOfCase}.
      |     */
      |    void noteStarvation();
      |
      |    boolean legacyMethod(int whatIsThisFor);
      |}
      |""".stripMargin

  protected val codeMotionExampleWithSplitOriginalLeft: String =
    """
      |package com.sageserpent.americium.java;
      |
      |import com.google.common.base.Preconditions;
      |
      |import java.time.Duration;
      |import java.time.Instant;
      |import java.util.function.Consumer;
      |import java.util.function.Function;
      |import java.util.function.Predicate;
      |
      |import static scala.jdk.javaapi.DurationConverters.toJava;
      |
      |/**
      | * Strategy used to limit the emission of cases by the implementation of
      | * {@link Trials}. These are supplied by client code when calling
      | * {@link Trials#withStrategy(Function)}.
      | *
      | * @apiNote Instances are expected to be stateful, so they should not be
      | * reused when calling the aforementioned overloads.
      | */
      |public interface CasesLimitStrategy {
      |    /**
      |     * Limits test case emission using a time budget that starts when the
      |     * strategy is first consulted via
      |     * {@link CasesLimitStrategy#moreCasesToDo()}.
      |     *
      |     * @param timeBudget How long to allow a testing cycle to continue to
      |     *                   emit cases.
      |     * @return A fresh strategy instance - the time budget is not consumed
      |     * until the first call to {@link CasesLimitStrategy#moreCasesToDo()}.
      |     */
      |    static CasesLimitStrategy timed(final Duration timeBudget) {
      |        return new CasesLimitStrategy() {
      |            Instant deadline = null;
      |
      |            @Override
      |            public boolean moreCasesToDo() {
      |                if (null == deadline) {
      |                    deadline = Instant.now().plus(timeBudget);
      |                }
      |
      |                return !Instant.now().isAfter(deadline);
      |            }
      |
      |            @Override
      |            public void noteRejectionOfCase() {
      |
      |            }
      |
      |            @Override
      |            public void noteEmissionOfCase() {
      |
      |            }
      |
      |            @Override
      |            public void noteStarvation() {
      |
      |            }
      |        };
      |    }
      |
      |    /**
      |     * Limits test case emission using a time budget that starts when the
      |     * strategy is first consulted via
      |     * {@link CasesLimitStrategy#moreCasesToDo()}.
      |     *
      |     * @param timeBudget How long to allow a testing cycle to continue to
      |     *                   emit cases.
      |     * @return A fresh strategy instance - the time budget is not consumed
      |     * until the first call to {@link CasesLimitStrategy#moreCasesToDo()}.
      |     */
      |    static CasesLimitStrategy timed(
      |            final scala.concurrent.duration.FiniteDuration timeBudget) {
      |        return timed(toJava(timeBudget));
      |    }
      |
      |    /**
      |     * Emulation of Scalacheck's approach to limiting emission of test cases.
      |     *
      |     * @param maximumNumberOfCases   *Upper* limit on the number of cases
      |     *                               emitted. <b>For Scalacheck aficionados:
      |     *                               the name reflects the fact that this is
      |     *                               a limit, contrast with Scalacheck's
      |     *                               {@code minSuccessfulTests}.</b>
      |     * @param maximumStarvationRatio Maximum ratio of case starvation versus
      |     *                               case emission.
      |     * @return A fresh strategy instance.
      |     * @implNote Like Scalacheck, the strategy will allow {@code
      |     * maximumNumberOfCases * maximumStarvationRatio} starvation to take
      |     * place before giving up.
      |     */
      |    static CasesLimitStrategy counted(int maximumNumberOfCases,
      |                                      double maximumStarvationRatio) {
      |        return new CasesLimitStrategy() {
      |            int numberOfCasesEmitted = 0;
      |            int starvationCount = 0;
      |
      |            {
      |                Preconditions.checkArgument(0 <= maximumNumberOfCases);
      |                Preconditions.checkArgument(0 <= maximumStarvationRatio);
      |            }
      |
      |            @Override
      |            public boolean moreCasesToDo() {
      |                return maximumNumberOfCases > numberOfCasesEmitted &&
      |                       starvationCount <=
      |                       maximumNumberOfCases * maximumStarvationRatio;
      |            }
      |
      |            @Override
      |            public void noteRejectionOfCase() {
      |                numberOfCasesEmitted -= 1;
      |                starvationCount += 1;
      |            }
      |
      |            @Override
      |            public void noteEmissionOfCase() {
      |                numberOfCasesEmitted += 1;
      |            }
      |
      |            @Override
      |            public void noteStarvation() {
      |                starvationCount += 1;
      |            }
      |        };
      |    }
      |
      |    /**
      |     * Query used by the implementation of {@link Trials} to control the
      |     * emission of new cases.
      |     *
      |     * @return True to signal that more cases should be emitted, false to
      |     * stop emission.
      |     * @apiNote Once a call returns false, there should be no further
      |     * interaction with the strategy by the implementation of {@link Trials}
      |     * except for additional calls to this method.
      |     */
      |    boolean moreCasesToDo(); // This rename should migrate.
      |
      |    /**
      |     * Notes that inlined case filtration in a test body has rejected a case.
      |     *
      |     * @apiNote This is <b>not</b> called when the filtration provided by
      |     * {@link Trials#filter(Predicate)} rejects a case. When this method is
      |     * called, there should have been a corresponding call to
      |     * {@link CasesLimitStrategy#noteEmissionOfCase} concerning the same
      |     * implied test case that is being backed out of by this method's call.
      |     */
      |    void noteRejectionOfCase();
      |
      |    /**
      |     * Notes that a case has been successfully emitted. The case is
      |     * guaranteed to have been constructed in a different way from all others
      |     * emitted within a call to
      |     * {@link Trials.SupplyToSyntax#supplyTo(Consumer)}.
      |     *
      |     * @apiNote Although each emitted case has been uniquely constructed,
      |     * this does not mean that it is definitely unique in terms of equality;
      |     * for one thing, the equality may be unable to distinguish between
      |     * instances constructed in different ways and for another, the rendition
      |     * of a test case may flatten information causing collisions between test
      |     * cases built in different ways.
      |     */
      |    void noteEmissionOfCase();
      |
      |    /**
      |     * Notes that a case has not been successfully emitted. This can be due
      |     * to it being a duplicate of an earlier case emitted previously in a
      |     * call to {@link Trials.SupplyToSyntax#supplyTo(Consumer)}, or may be
      |     * due to the filtration provided by {@link Trials#filter(Predicate)}
      |     * rejecting a case, or may be due to the complexity limit being breached.
      |     *
      |     * @apiNote This is  <b>not</b> called due to inlined test filtration -
      |     * that is handled by {@link CasesLimitStrategy#noteRejectionOfCase}.
      |     */
      |    void noteStarvation();
      |}
      |""".stripMargin

  protected val codeMotionExampleWithSplitOriginalRight: String =
    """
      |package com.sageserpent.americium.java;
      |
      |import java.util.function.Consumer;
      |import java.util.function.Function;
      |import java.util.function.Predicate;
      |
      |/**
      | * Strategy used to limit the emission of cases by the implementation of
      | * {@link Trials}. These are supplied by client code when calling
      | * {@link Trials#withStrategy(Function)}.
      | *
      | * @apiNote Instances are expected to be stateful, so they should not be
      | * reused when calling the aforementioned overloads.
      | */
      |public interface CasesLimitStrategy {
      |    /**
      |     * Query used by the implementation of {@link Trials} to control the
      |     * emission of new cases.
      |     *
      |     * @return True to signal that more cases should be emitted, false to
      |     * stop emission.
      |     * @apiNote Once a call returns false, there should be no further
      |     * interaction with the strategy by the implementation of {@link Trials}
      |     * except for additional calls to this method.
      |     */
      |    boolean moreToDo();
      |
      |    /**
      |     * Notes that inlined case filtration in a test body has rejected a case.
      |     *
      |     * @apiNote This is <b>not</b> called when the filtration provided by
      |     * {@link Trials#filter(Predicate)} rejects a case. When this method is
      |     * called, there should have been a corresponding call to
      |     * {@link CasesLimitStrategy#noteEmissionOfCase} concerning the same
      |     * implied test case that is being backed out of by this method's call.
      |     */
      |    void noteRejectionOfCase();
      |
      |    /**
      |     * Notes that a case has been successfully emitted. The case is
      |     * guaranteed to have been constructed in a different way from all others
      |     * emitted within a call to
      |     * {@link Trials.SupplyToSyntax#supplyTo(Consumer)}.
      |     *
      |     * @apiNote Although each emitted case has been uniquely constructed,
      |     * this does not mean that it is definitely unique in terms of equality;
      |     * for one thing, the equality may be unable to distinguish between
      |     * instances constructed in different ways and for another, the rendition
      |     * of a test case may flatten information causing collisions between test
      |     * cases built in different ways.
      |     */
      |    void noteEmissionOfCase();
      |
      |    /**
      |     * Notes that a case has not been successfully emitted. This can be due
      |     * to it being a duplicate of an earlier case emitted previously in a
      |     * call to {@link Trials.SupplyToSyntax#supplyTo(Consumer)}, or may be
      |     * due to the filtration provided by {@link Trials#filter(Predicate)}
      |     * rejecting a case, or may be due to the complexity limit being breached.
      |     *
      |     * @apiNote This is  <b>not</b> called due to inlined test filtration -
      |     * that is handled by {@link CasesLimitStrategy#noteRejectionOfCase}.
      |     */
      |    void noteStarvation();
      |
      |    boolean legacyMethod(int whatIsThisFor);
      |}
      |""".stripMargin

  protected val codeMotionExampleWithSplitHivedOffRight: String =
    """
      |package com.sageserpent.americium.java;
      |
      |import com.google.common.base.Preconditions;
      |
      |import java.time.Duration;
      |import java.time.Instant;
      |
      |import static scala.jdk.javaapi.DurationConverters.toJava;
      |
      |public interface CasesLimitStrategies {
      |    /**
      |     * Limits test case emission using a time budget that starts when the
      |     * strategy is first consulted via {@link CasesLimitStrategy#moreToDo()}.
      |     *
      |     * @param timeBudget How long to allow a testing cycle to continue to
      |     *                   emit cases.
      |     * @return A fresh strategy instance - the time budget is not consumed
      |     * until the first call to {@link CasesLimitStrategy#moreToDo()}.
      |     */
      |    static CasesLimitStrategy timed(final Duration timeBudget) {
      |        return new CasesLimitStrategy() {
      |            Instant deadline = Instant.MAX;
      |
      |            @Override
      |            public boolean moreToDo() {
      |                if (deadline.equals(Instant.MAX)) {
      |                    deadline = Instant.now().plus(timeBudget);
      |                }
      |
      |                return !Instant.now().isAfter(deadline);
      |            }
      |
      |            @Override
      |            public void noteRejectionOfCase() {
      |
      |            }
      |
      |            @Override
      |            public void noteEmissionOfCase() {
      |
      |            }
      |
      |            @Override
      |            public void noteStarvation() {
      |
      |            }
      |
      |            @Override
      |            public boolean legacyMethod(int whatIsThisFor){ return true; }
      |        };
      |    }
      |
      |    /**
      |     * Limits test case emission using a time budget that starts when the
      |     * strategy is first consulted via {@link CasesLimitStrategy#moreToDo()}.
      |     *
      |     * @param timeBudget How long to allow a testing cycle to continue to
      |     *                   emit cases.
      |     * @return A fresh strategy instance - the time budget is not consumed
      |     * until the first call to {@link CasesLimitStrategy#moreToDo()}.
      |     */
      |    static CasesLimitStrategy timed(
      |            final scala.concurrent.duration.FiniteDuration timeBudget) {
      |        return timed(toJava(timeBudget));
      |    }
      |
      |    /**
      |     * Emulation of Scalacheck's approach to limiting emission of test cases.
      |     *
      |     * @param maximumNumberOfCases   *Upper* limit on the number of cases
      |     *                               emitted. <b>For Scalacheck aficionados:
      |     *                               the name reflects the fact that this is
      |     *                               a limit, contrast with Scalacheck's
      |     *                               {@code minSuccessfulTests}.</b>
      |     * @param maximumStarvationRatio Maximum ratio of case starvation versus
      |     *                               case emission.
      |     * @return A fresh strategy instance.
      |     * @implNote Like Scalacheck, the strategy will allow {@code
      |     * maximumNumberOfCases * maximumStarvationRatio} starvation to take
      |     * place before giving up.
      |     */
      |    static CasesLimitStrategy counted(int maximumNumberOfCases,
      |                                      double maximumStarvationRatio) {
      |        return new CasesLimitStrategy() {
      |            int numberOfCasesEmitted = 0;
      |            int starvationCount = 0;
      |
      |            {
      |                Preconditions.checkArgument(0 <= maximumNumberOfCases);
      |                Preconditions.checkArgument(0 <= maximumStarvationRatio);
      |            }
      |
      |            @Override
      |            public boolean moreToDo() {
      |                return maximumNumberOfCases > numberOfCasesEmitted &&
      |                       starvationCount <=
      |                       maximumNumberOfCases * maximumStarvationRatio;
      |            }
      |
      |            @Override
      |            public void noteRejectionOfCase() {
      |                numberOfCasesEmitted -= 1;
      |                starvationCount += 1;
      |            }
      |
      |            @Override
      |            public void noteEmissionOfCase() {
      |                numberOfCasesEmitted += 1;
      |            }
      |
      |            @Override
      |            public void noteStarvation() {
      |                starvationCount += 1;
      |            }
      |
      |            @Override
      |            public boolean legacyMethod(int whatIsThisFor){ return true; }
      |        };
      |    }
      |
      |
      |}
      |""".stripMargin

  protected val codeMotionExampleWithSplitOriginalExpectedMerge: String =
    """
      |package com.sageserpent.americium.java;
      |
      |import java.util.function.Consumer;
      |import java.util.function.Function;
      |import java.util.function.Predicate;
      |
      |/**
      | * Strategy used to limit the emission of cases by the implementation of
      | * {@link Trials}. These are supplied by client code when calling
      | * {@link Trials#withStrategy(Function)}.
      | *
      | * @apiNote Instances are expected to be stateful, so they should not be
      | * reused when calling the aforementioned overloads.
      | */
      |public interface CasesLimitStrategy {
      |    /**
      |     * Query used by the implementation of {@link Trials} to control the
      |     * emission of new cases.
      |     *
      |     * @return True to signal that more cases should be emitted, false to
      |     * stop emission.
      |     * @apiNote Once a call returns false, there should be no further
      |     * interaction with the strategy by the implementation of {@link Trials}
      |     * except for additional calls to this method.
      |     */
      |    boolean moreCasesToDo(); // This rename should migrate.
      |
      |    /**
      |     * Notes that inlined case filtration in a test body has rejected a case.
      |     *
      |     * @apiNote This is <b>not</b> called when the filtration provided by
      |     * {@link Trials#filter(Predicate)} rejects a case. When this method is
      |     * called, there should have been a corresponding call to
      |     * {@link CasesLimitStrategy#noteEmissionOfCase} concerning the same
      |     * implied test case that is being backed out of by this method's call.
      |     */
      |    void noteRejectionOfCase();
      |
      |    /**
      |     * Notes that a case has been successfully emitted. The case is
      |     * guaranteed to have been constructed in a different way from all others
      |     * emitted within a call to
      |     * {@link Trials.SupplyToSyntax#supplyTo(Consumer)}.
      |     *
      |     * @apiNote Although each emitted case has been uniquely constructed,
      |     * this does not mean that it is definitely unique in terms of equality;
      |     * for one thing, the equality may be unable to distinguish between
      |     * instances constructed in different ways and for another, the rendition
      |     * of a test case may flatten information causing collisions between test
      |     * cases built in different ways.
      |     */
      |    void noteEmissionOfCase();
      |
      |    /**
      |     * Notes that a case has not been successfully emitted. This can be due
      |     * to it being a duplicate of an earlier case emitted previously in a
      |     * call to {@link Trials.SupplyToSyntax#supplyTo(Consumer)}, or may be
      |     * due to the filtration provided by {@link Trials#filter(Predicate)}
      |     * rejecting a case, or may be due to the complexity limit being breached.
      |     *
      |     * @apiNote This is  <b>not</b> called due to inlined test filtration -
      |     * that is handled by {@link CasesLimitStrategy#noteRejectionOfCase}.
      |     */
      |    void noteStarvation();
      |}
      |""".stripMargin

  protected val codeMotionExampleWithSplitHivedOffExpectedMerge: String =
    """
      |package com.sageserpent.americium.java;
      |
      |import com.google.common.base.Preconditions;
      |
      |import java.time.Duration;
      |import java.time.Instant;
      |
      |import static scala.jdk.javaapi.DurationConverters.toJava;
      |
      |public interface CasesLimitStrategies {
      |    /**
      |     * Limits test case emission using a time budget that starts when the
      |     * strategy is first consulted via
      |     * {@link CasesLimitStrategy#moreCasesToDo()}.
      |     *
      |     * @param timeBudget How long to allow a testing cycle to continue to
      |     *                   emit cases.
      |     * @return A fresh strategy instance - the time budget is not consumed
      |     * until the first call to {@link CasesLimitStrategy#moreCasesToDo()}.
      |     */
      |    static CasesLimitStrategy timed(final Duration timeBudget) {
      |        return new CasesLimitStrategy() {
      |            Instant deadline = null;
      |
      |            @Override
      |            public boolean moreCasesToDo() {
      |                if (null == deadline) {
      |                    deadline = Instant.now().plus(timeBudget);
      |                }
      |
      |                return !Instant.now().isAfter(deadline);
      |            }
      |
      |            @Override
      |            public void noteRejectionOfCase() {
      |
      |            }
      |
      |            @Override
      |            public void noteEmissionOfCase() {
      |
      |            }
      |
      |            @Override
      |            public void noteStarvation() {
      |
      |            }
      |        };
      |    }
      |
      |    /**
      |     * Limits test case emission using a time budget that starts when the
      |     * strategy is first consulted via
      |     * {@link CasesLimitStrategy#moreCasesToDo()}.
      |     *
      |     * @param timeBudget How long to allow a testing cycle to continue to
      |     *                   emit cases.
      |     * @return A fresh strategy instance - the time budget is not consumed
      |     * until the first call to {@link CasesLimitStrategy#moreCasesToDo()}.
      |     */
      |    static CasesLimitStrategy timed(
      |            final scala.concurrent.duration.FiniteDuration timeBudget) {
      |        return timed(toJava(timeBudget));
      |    }
      |
      |    /**
      |     * Emulation of Scalacheck's approach to limiting emission of test cases.
      |     *
      |     * @param maximumNumberOfCases   *Upper* limit on the number of cases
      |     *                               emitted. <b>For Scalacheck aficionados:
      |     *                               the name reflects the fact that this is
      |     *                               a limit, contrast with Scalacheck's
      |     *                               {@code minSuccessfulTests}.</b>
      |     * @param maximumStarvationRatio Maximum ratio of case starvation versus
      |     *                               case emission.
      |     * @return A fresh strategy instance.
      |     * @implNote Like Scalacheck, the strategy will allow {@code
      |     * maximumNumberOfCases * maximumStarvationRatio} starvation to take
      |     * place before giving up.
      |     */
      |    static CasesLimitStrategy counted(int maximumNumberOfCases,
      |                                      double maximumStarvationRatio) {
      |        return new CasesLimitStrategy() {
      |            int numberOfCasesEmitted = 0;
      |            int starvationCount = 0;
      |
      |            {
      |                Preconditions.checkArgument(0 <= maximumNumberOfCases);
      |                Preconditions.checkArgument(0 <= maximumStarvationRatio);
      |            }
      |
      |            @Override
      |            public boolean moreCasesToDo() {
      |                return maximumNumberOfCases > numberOfCasesEmitted &&
      |                       starvationCount <=
      |                       maximumNumberOfCases * maximumStarvationRatio;
      |            }
      |
      |            @Override
      |            public void noteRejectionOfCase() {
      |                numberOfCasesEmitted -= 1;
      |                starvationCount += 1;
      |            }
      |
      |            @Override
      |            public void noteEmissionOfCase() {
      |                numberOfCasesEmitted += 1;
      |            }
      |
      |            @Override
      |            public void noteStarvation() {
      |                starvationCount += 1;
      |            }
      |        };
      |    }
      |
      |
      |}
      |""".stripMargin

  protected val whitespaceOnlyChangeExampleBase: String =
    """
      |{
      |  "array": [
      |    1,
      |    2,
      |    3
      |  ],
      |  "boolean": true,
      |  "color": "gold",
      |  "null": null,
      |  "number": 123,
      |  "object": {
      |    "a": "b",
      |    "c": "d"
      |  },
      |  "string": "Hello World"
      |}
      |""".stripMargin

  protected val whitespaceOnlyChangeExampleLeftEdited: String =
    """
        |{
        |  "array": [
        |    1,
        |    2,
        |    3
        |  ],
        |  "boolean": true,
        |    "color": "gold",
        |  "null": null,
        |  "number": 123,
        |      "object": {
        |        "a": "b",
        |        "c": "d"
        |      },
        |  "string": "Hello World"
        |}
        |""".stripMargin

  protected val whitespaceOnlyChangeExampleRightEdited: String =
    """
      |{
      |  "array": [
      |    1,
      |    2,
      |    3
      |  ],
      |      "boolean": true,
      |        "color": "gold",
      |  "null": null,
      |  "number": 123,
      |  "object": {
      |    "a": "b",
      |    "c": "d"
      |  },
      |    "string": "Hello World"
      |}
      |""".stripMargin

  protected val whitespaceOnlyChangeExampleBothEdited: String =
    """
      |{
      |  "array": [
      |    1,
      |    2,
      |    3
      |  ],
      |      "boolean": true,
      |    "color": "gold",
      |  "null": null,
      |  "number": 123,
      |      "object": {
      |        "a": "b",
      |        "c": "d"
      |      },
      |    "string": "Hello World"
      |}
      |""".stripMargin

  protected val heyDiddleDiddleInModernForm: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jumped over the moon;
      |The little dog laughed
      |To see such sport,
      |And the dish ran away with the spoon.
      |""".stripMargin

  protected val heyDiddleDiddleInArchaicForm: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jump'd over the moon;
      |The little dog laugh'd
      |To see such craft,
      |And the fork ran away with the spoon.
      |""".stripMargin

  protected val heyDiddleDiddleWithInsertions: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jumped over the moon;
      |The little dog laughed
      |To see such sport, (they know how to have a party)
      |And the dish ran away with the spoon.
      |""".stripMargin

  protected val heyDiddleDiddleWithInsertionsExpectedMerge: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jump'd over the moon;
      |The little dog laugh'd
      |To see such craft, (they know how to have a party)
      |And the fork ran away with the spoon.
      |""".stripMargin

  protected val heyDiddleDiddleWithIntraFileMove: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jumped!
      |The little dog laughed
      |To see such sport,
      |And the dish ran away with the spoon over the moon.
      |""".stripMargin

  protected val heyDiddleDiddleWithIntraFileMoveExpectedMerge: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jump'd!
      |The little dog laugh'd
      |To see such craft,
      |And the fork ran away with the spoon over the moon.
      |""".stripMargin

  protected val heyDiddleDiddleWithIntraFileMoveAndSurroundingInsertions
      : String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jumped!
      |The little dog laughed
      |To see such sport, (in fact he was over the moon)
      |And the dish ran away with the spoon.
      |""".stripMargin

  protected val heyDiddleDiddleWithIntraFileMoveAndSurroundingInsertionsExpectedMerge
      : String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jump'd!
      |The little dog laugh'd
      |To see such craft, (in fact he was over the moon)
      |And the fork ran away with the spoon.
      |""".stripMargin

  protected val heyDiddleDiddleInPsychoticForm: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow, laughing madly, ran away with the spoon and then jump'd over the moon;
      |The little dog laugh'd
      |To see such craft,
      |And the fork ran away with the spoon.
      |""".stripMargin

  protected val heyDiddleDiddleInPsychoticFormExpectedMerge: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow, laughing madly, ran away with the spoon and then jump'd!
      |The little dog laugh'd
      |To see such craft,
      |And the fork ran away with the spoon over the moon.
      |""".stripMargin

  protected val heyDiddleDiddleWithDeletionAtDestination: String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jumped over the moon;
      |The little dog laughed
      |To see such
      |And the dish ran away with the spoon.
      |""".stripMargin

  protected val heyDiddleDiddleWithInsertionsAndADeletionAtDestinationExpectedMerge
      : String =
    """
      |Hey diddle diddle,
      |The cat and the fiddle,
      |The cow jumped over the moon;
      |The little dog laughed
      |To see such (they know how to have a party)
      |And the dish ran away with the spoon.
      |""".stripMargin

  protected val proverbs: String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine.
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |""".stripMargin

  protected val palindromes: String =
    // Thank you, Wikipedia, for the last two entries! :-)
    """
      |Able was I ere I saw Elba
      |A man, a plan, a canal, Panama
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val proverbsMeetAgileConsultant: String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine (but you aren't going to need it).
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |""".stripMargin

  protected val palindromesMeetAgileConsultant: String =
    """
      |Able was I ere I saw Elba
      |A man, a plan (but you aren't going to need it), a canal, Panama
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val concatenatedWordPlay: String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine.
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |Able was I ere I saw Elba
      |A man, a plan, a canal, Panama
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val concatenatedWordPlayExpectedMerge: String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine (but you aren't going to need it).
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |Able was I ere I saw Elba
      |A man, a plan (but you aren't going to need it), a canal, Panama
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val jumbledWordPlay: String =
    // NOTE: the first line is not preceded by a linebreak, this is just to work
    // around the finicky treatment of a leading whitespace token when comparing
    // sequences of tokens for equality.
    """Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine, a canal, Panama.
      |Able was I ere I saw Elba
      |A man, a plan
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val jumbledWordPlayExpectedMerge: String =
    // NOTE: the first line is not preceded by a linebreak, this is just to work
    // around the finicky treatment of a leading whitespace token when comparing
    // sequences of tokens for equality.
    """(but you aren't going to need it) Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine (but you aren't going to need it), a canal, Panama.
      |Able was I ere I saw Elba
      |A man, a plan (but you aren't going to need it)
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val moveToTheEndWordPlay: String =
    """
      |A bird in hand is worth two in the bush.
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |Able was I ere I saw Elba
      |A man, a plan, a canal, Panama
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |A stitch in time saves nine.
      |""".stripMargin

  protected val moveToTheEndWordPlayExpectedMerge: String =
    """
      |A bird in hand is worth two in the bush (but you aren't going to need it).
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |Able was I ere I saw Elba
      |A man, a plan (but you aren't going to need it), a canal, Panama
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |A stitch in time saves nine (but you aren't going to need it).
      |""".stripMargin

  protected val makeLeadingLinesFromBothHalvesAdjacentWordPlay: String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine.
      |A man, a plan, a canal, Panama
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |Able was I ere I saw Elba
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val makeLeadingLinesFromBothHalvesAdjacentWordPlayExpectedMerge
      : String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine (but you aren't going to need it).
      |A man, a plan (but you aren't going to need it), a canal, Panama
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |Able was I ere I saw Elba
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val makeLeadingLinesFromBothHalvesAdjacentWithSomeLeadingDeletionWordPlay
      : String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves.
      |A man, a plan, a canal, Panama
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |Able was I ere I saw Elba
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val makeLeadingLinesFromBothHalvesAdjacentWithSomeLeadingDeletionWordPlayExpectedMerge
      : String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves (but you aren't going to need it).
      |A man, a plan (but you aren't going to need it), a canal, Panama
      |Fools rush in.
      |All's well that ends well.
      |Better a gramme than a damn.
      |Able was I ere I saw Elba
      |Rats live on no evil star
      |No one made killer apparel like Dame Noon
      |""".stripMargin

  protected val proverbsWithIntraFileMove: String =
    """
      |A bird in hand is worth two in the bush.
      |Better a gramme than a damn.
      |A stitch in time saves nine.
      |Fools rush in.
      |All's well that ends well.
      |""".stripMargin

  protected val leftoverProverbsWithEdit: String =
    """Fools rush in.
      |All's well that ends well.
      |Better eat gram flour, not the damned flowers.
      |""".stripMargin

  protected val excisedProverbs: String =
    """
      |A bird in hand is worth two in the bush.
      |A stitch in time saves nine.
      |""".stripMargin

  protected val excisedProverbsExpectedMerge: String =
    """
      |A bird in hand is worth two in the bush.
      |Better eat gram flour, not the damned flowers.
      |A stitch in time saves nine.
      |""".stripMargin

  protected val leftOverProverbsExpectedMerge: String =
    """Fools rush in.
      |All's well that ends well.
      |""".stripMargin

  protected val coincidencesBase: String =
    """
      |Fancy meeting you here!
      |I've got to drop from this call and jump on another - oh, you too?
      |Many of these new employees happen to be a relative of the same person.
      |""".stripMargin

  protected val coincidencesLeft: String =
    """
      |I support the left...
      |I've got to drop from this call and jump on another - oh, you too?
      |Many of these new employees happen to be a relative of the same person.
      |It seems everyone wants to pay less tax and expects better council repairs.
      |Fancy meeting you here!
      |""".stripMargin

  protected val coincidencesRight: String =
    """
      |I've got to drop from this call and jump on another - oh, you too?
      |... although I'm leaning to the right.
      |Many of these new employees happen to be a relative of the same person.
      |It seems everyone wants to pay less tax and expects better council repairs.
      |Fancy meeting you here!
      |""".stripMargin

  protected val coincidencesExpectedMerge: String =
    """
      |I support the left...
      |I've got to drop from this call and jump on another - oh, you too?
      |... although I'm leaning to the right.
      |Many of these new employees happen to be a relative of the same person.
      |It seems everyone wants to pay less tax and expects better council repairs.
      |Fancy meeting you here!
      |""".stripMargin

  protected val storyPrologue: String =
    """
      |This is the prologue; it sets the scene for the main plot, and conveys a mood for the entire story.
      |Usually, a prologue is either sad, or has a sense of adversity - this is because nobody wants to read a story that is happy all the way through, and they certainly don’t want things to start off looking promising and then go downhill.
      |The viewers in the US will be incensed to see how I have spelt ‘prologue’ - on more than one level!
      |""".stripMargin

  protected val storyPlot: String =
    """
      |Git merge and Kinetic Merge were issued various challenges…
      |""".stripMargin

  protected val baselineStory: String =
    storyPrologue + "\n\n" + storyPlot

  protected val storyPrologueWithSpellingChanged: String =
    """
      |This is the prolog; it sets the scene for the main plot, and conveys a mood for the entire story.
      |Usually, a prolog is either sad, or has a sense of adversity - this is because nobody wants to read a story that is happy all the way through, and they certainly don’t want things to start off looking promising and then go downhill.
      |The viewers in the US will be delighted to see how I have spelled ‘prolog’ - on more than one level!
      |""".stripMargin

  protected val storyWithSpellingChanged: String =
    storyPrologueWithSpellingChanged + "\n\n" + storyPlot

  protected val filmTrailer: String = storyPrologue

  protected val filmScript: String = storyPrologue + "\n\n" + storyPlot

  protected val expectedFilmScript: String =
    storyPrologueWithSpellingChanged + "\n\n" + storyPlot

  protected val expectedFilmTrailer: String =
    storyPrologueWithSpellingChanged
end ProseExamples
