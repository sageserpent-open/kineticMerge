package com.sageserpent.kineticmerge.gitCliApplication

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Resource}
import com.sageserpent.americium.Trials
import com.sageserpent.americium.Trials.api as trialsApi
import com.sageserpent.americium.junit5.*
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.{
  ConsoleProgressRecording,
  ProseExamples
}
import com.sageserpent.kineticmerge.core.Token.{
  tokens,
  equality as tokenEquality
}
import com.sageserpent.kineticmerge.gitCliApplication.Main
import com.sageserpent.kineticmerge.gitCliApplication.Main.{
  ApplicationRequest,
  Tags
}
import com.sageserpent.kineticmerge.gitCliApplication.MainTest.*
import com.softwaremill.tagging.*
import org.junit.jupiter.api.TestFactory
import os.{Path, RelPath}

import _root_.java.io.ByteArrayOutputStream
import _root_.java.nio.file.attribute.PosixFilePermission
import scala.util.Random
import com.typesafe.scalalogging.StrictLogging

object MainTest extends ProseExamples, StrictLogging:
  private type ImperativeResource[Payload] = Resource[IO, Payload]

  private val mainBranch = "main"

  private val binary = RelPath("pathPrefix1") / "binary.file"

  private val arthur = RelPath("pathPrefix1") / "arthur.txt"

  private val sandra = RelPath("pathPrefix1") / "pathPrefix2" / "sandra.txt"

  private val tyson = RelPath("pathPrefix1") / "pathPrefix2" / "tyson.txt"

  private val casesLimitStrategy =
    RelPath("pathPrefix1") / "CasesLimitStrategy.java"
  private val movedCasesLimitStrategy =
    RelPath("pathPrefix1") / "pathPrefix2" / "CasesLimitStrategy.java"
  private val excisedCasesLimitStrategies =
    RelPath("pathPrefix1") / "CasesLimitStrategies.java"
  private val expectyFlavouredAssert =
    RelPath("pathPrefix1") / "pathPrefix2" / "ExpectyFlavouredAssert.scala"

  private val arthurFirstVariation  = "chap"
  private val arthurSecondVariation = "boy"

  private val tysonResponse       = "Alright marra?"
  private val evilTysonExultation = "Ha, ha, ha, ha, hah!"

  private val optionalSubdirectories: Trials[Option[RelPath]] =
    trialsApi.only("runMergeInHere").map(RelPath.apply).options

  private val baseCasesLimitStrategyContent =
    codeMotionExampleWithSplitOriginalBase
  private val replacementCasesLimitStrategyContent =
    "... and now for something completely different."
  private val editedCasesLimitStrategyContent =
    codeMotionExampleWithSplitOriginalLeft
  private val justTheInterfaceForCasesLimitStrategyContent =
    codeMotionExampleWithSplitOriginalRight
  private val excisedCasesLimitStrategiesContent =
    codeMotionExampleWithSplitHivedOffRight
  private val justTheInterfaceForCasesLimitStrategyExpectedContent =
    codeMotionExampleWithSplitOriginalExpectedMerge
  private val excisedCasesLimitStrategiesExpectedContent =
    codeMotionExampleWithSplitHivedOffExpectedMerge
  private val baseExpectyFlavouredAssertContent   = codeMotionExampleBase
  private val editedExpectyFlavouredAssertContent = codeMotionExampleRight
  private val arthurIsMarkedWithConflictingUpdateAndDeletionInTheIndex =
    pathIsMarkedWithConflictingUpdateAndDeletionInTheIndex(arthur)

  private def executeAndLogResult(command: => String): Unit =
    val result = command
    logger.info(s"$result")
  end executeAndLogResult

  private def introduceBinaryFileFromSeed(path: Path)(seed: Int): Array[Byte] =
    val content = byteArrayFromSeed(seed)

    os.write(path / binary, content, createFolders = true)

    executeAndLogResult(os.proc("git", "add", binary).call(path).out.text())
    executeAndLogResult(
      os.proc(
        "git",
        "commit",
        "-m",
        s"'Introducing a binary file using seed: $seed.'"
      ).call(path)
        .out
        .text()
    )

    content
  end introduceBinaryFileFromSeed

  private def modifyBinaryFileWithSeed(path: Path)(seed: Int): Array[Byte] =
    val content = byteArrayFromSeed(seed)

    os.write.over(path / binary, content, createFolders = true)

    executeAndLogResult(
      os.proc(
        "git",
        "commit",
        "-am",
        s"'Modifying a binary file using seed: $seed.'"
      ).call(path)
        .out
        .text()
    )

    content
  end modifyBinaryFileWithSeed

  private def byteArrayFromSeed(seed: Int): Array[Byte] =
    val random = new Random(seed)

    // NOTE: don't be tempted to shorten the length too much - otherwise Git
    // will think the content is text after all, even though the Unix `file`
    // command isn't fooled.
    val length = (1 + random.nextInt(1000)) min 100

    random.nextBytes(length)
  end byteArrayFromSeed

  private def removeBinaryFile(path: Path): Unit =
    executeAndLogResult(os.proc("git", "rm", binary).call(path).out.text())
    executeAndLogResult(
      os.proc(s"git", "commit", "-m", "'Removing the binary file.'")
        .call(path)
        .out
        .text()
    )
  end removeBinaryFile

  private def introducingArthur(path: Path): Unit =
    os.write(path / arthur, "Hello, my old mucker!\n", createFolders = true)
    executeAndLogResult(os.proc("git", "add", arthur).call(path).out.text())
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Introducing Arthur.'")
        .call(path)
        .out
        .text()
    )
  end introducingArthur

  private def arthurContinues(path: Path): Unit =
    os.write.append(
      path / arthur,
      s"Pleased to see you, old $arthurSecondVariation.\n"
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Arthur continues...'")
        .call(path)
        .out
        .text()
    )
  end arthurContinues

  private def arthurElaborates(path: Path): Unit =
    os.write.append(
      path / arthur,
      s"Pleased to see you, old $arthurFirstVariation.\n"
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Arthur elaborates.'")
        .call(path)
        .out
        .text()
    )
  end arthurElaborates

  private def arthurCorrectsHimself(path: Path): Unit =
    os.write.over(
      path / arthur,
      "Hello, all and sundry!\n"
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Arthur corrects himself.'")
        .call(path)
        .out
        .text()
    )
  end arthurCorrectsHimself

  private def arthurClearsHisThroat(path: Path): Unit =
    os.write.append(
      path / arthur,
      "\n"
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Arthur clears his throat.'")
        .call(path)
        .out
        .text()
    )
  end arthurClearsHisThroat

  private def exeuntArthur(path: Path): Unit =
    executeAndLogResult(os.proc("git", "rm", arthur).call(path).out.text())
    executeAndLogResult(
      os.proc(s"git", "commit", "-m", "'Exeunt Arthur.'").call(path).out.text()
    )
  end exeuntArthur

  private def arthurExcusesHimself(path: Path): Unit =
    executeAndLogResult(os.proc("git", "rm", arthur).call(path).out.text())
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Arthur excuses himself.'")
        .call(path)
        .out
        .text()
    )
  end arthurExcusesHimself

  private def arthurDeniesHavingSaidAnything(path: Path): Unit =
    os.write.over(path / arthur, "")
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Arthur denies having said anything.'")
        .call(path)
        .out
        .text()
    )
  end arthurDeniesHavingSaidAnything

  private def enterTysonStageLeft(path: Path): Unit =
    os.write(path / tyson, s"$tysonResponse\n", createFolders = true)
    executeAndLogResult(os.proc("git", "add", tyson).call(path).out.text())
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Tyson responds.'").call(path).out.text()
    )
  end enterTysonStageLeft

  private def evilTysonMakesDramaticEntranceExulting(path: Path): Unit =
    os.write(path / tyson, s"$evilTysonExultation\n", createFolders = true)
    executeAndLogResult(os.proc("git", "add", tyson).call(path).out.text())
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Evil Tyson exults.'")
        .call(path)
        .out
        .text()
    )
  end evilTysonMakesDramaticEntranceExulting

  private def sandraHeadsOffHome(path: Path): Unit =
    executeAndLogResult(os.proc("git", "rm", sandra).call(path).out.text())
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Sandra heads off home.'")
        .call(path)
        .out
        .text()
    )
  end sandraHeadsOffHome

  private def sandraStopsByBriefly(path: Path): Unit =
    os.write(
      path / sandra,
      "Hiya - just gan yam now...\n",
      createFolders = true
    )
    executeAndLogResult(os.proc("git", "add", sandra).call(path).out.text())
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Sandra stops by briefly...'")
        .call(path)
        .out
        .text()
    )
  end sandraStopsByBriefly

  private def noUpdatesInIndexForArthur(status: String): Unit =
    assert(!status.contains(arthur))

  private def arthurIsMarkedWithConflictingUpdatesInTheIndex(
      status: String
  ): Unit =
    assert(
      s"UU\\s+$arthur".r.findFirstIn(status).isDefined
    )

  private def binaryFileIsMarkedWithConflictingUpdatesInTheIndex(
      status: String
  ): Unit =
    assert(
      s"UU\\s+$binary".r.findFirstIn(status).isDefined
    )

  private def binaryFileIsMarkedWithConflictingAdditionsInTheIndex(
      status: String
  ): Unit =
    assert(
      s"AA\\s+$binary".r.findFirstIn(status).isDefined
    )

  private def arthurSaidConflictingThings(path: Path): Unit =
    val arthurSaid = os.read(path / arthur)

    assert(
      arthurSaid.contains(arthurFirstVariation) && arthurSaid
        .contains(arthurSecondVariation)
    )
  end arthurSaidConflictingThings

  private def arthurTakesOnAPseudonym(path: Path): Unit =
    os.move(
      path / arthur,
      path / movedCasesLimitStrategy,
      createFolders = true
    )

    executeAndLogResult(os.proc("git", "rm", arthur).call(path).out.text())
    executeAndLogResult(
      os.proc("git", "add", movedCasesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Moving `arthur`.'")
        .call(path)
        .out
        .text()
    )
  end arthurTakesOnAPseudonym

  private def tysonSaidConflictingThings(path: Path): Unit =
    val tysonSaid = os.read(path / tyson)

    assert(
      tysonSaid.contains(tysonResponse) && tysonSaid
        .contains(evilTysonExultation)
    )
  end tysonSaidConflictingThings

  private def pathIsMarkedWithConflictingUpdateAndDeletionInTheIndex(
      path: RelPath
  )(flipBranches: Boolean, status: String): Unit =
    assert(
      s"${if flipBranches then "DU" else "UD"}\\s+$path".r
        .findFirstIn(status)
        .isDefined
    )

  private def pathIsMarkedWithConflictingDeletionAndRenameInTheIndex(
      path: RelPath
  )(flipBranches: Boolean, status: String): Unit =
    assert(
      s"${if flipBranches then "AU" else "UA"}\\s+$path".r
        .findFirstIn(status)
        .isDefined
    )

  private def pathIsMarkedWithConflictingAdditionAndAdditionInTheIndex(
      path: RelPath
  )(status: String): Unit =
    assert(
      s"AA\\s+$path".r
        .findFirstIn(status)
        .isDefined
    )

  private def noUpdatesInIndexForTyson(status: String): Unit =
    assert(!status.contains(tyson))

  private def tysonIsMarkedAsAddedInTheIndex(status: String): Unit =
    assert(s"A\\s+$tyson.*".r.findFirstIn(status).isDefined)

  private def tysonIsMarkedWithConflictingAdditionsInTheIndex(
      status: String
  ): Unit =
    assert(s"AA\\s+$tyson".r.findFirstIn(status).isDefined)

  private def noUpdatesInIndexForSandra(status: String): Unit =
    assert(!status.contains(sandra))

  private def sandraIsMarkedAsDeletedInTheIndex(status: String): Unit =
    assert(s"D\\s+$sandra".r.findFirstIn(status).isDefined)

  private def introducingCasesLimitStrategy(path: Path): Unit =
    os.write(
      path / casesLimitStrategy,
      baseCasesLimitStrategyContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "add", casesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Introducing `CasesLimitStrategy`.'")
        .call(path)
        .out
        .text()
    )
  end introducingCasesLimitStrategy

  private def introducingInterfaceOnlyCasesLimitStrategy(path: Path): Unit =
    os.write(
      path / casesLimitStrategy,
      justTheInterfaceForCasesLimitStrategyExpectedContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "add", casesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Introducing `CasesLimitStrategy`.'")
        .call(path)
        .out
        .text()
    )
  end introducingInterfaceOnlyCasesLimitStrategy

  private def introducingCasesLimitStrategies(path: Path): Unit =
    os.write(
      path / excisedCasesLimitStrategies,
      excisedCasesLimitStrategiesExpectedContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "add", excisedCasesLimitStrategies).call(path).out.text()
    )
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Introducing `CasesLimitStrategies`.'")
        .call(path)
        .out
        .text()
    )
  end introducingCasesLimitStrategies

  private def editingInterfaceOnlyCasesLimitStrategy(path: Path): Unit =
    os.write.over(
      path / casesLimitStrategy,
      justTheInterfaceForCasesLimitStrategyContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Editing `CasesLimitStrategy`.'")
        .call(path)
        .out
        .text()
    )
  end editingInterfaceOnlyCasesLimitStrategy

  private def editingCasesLimitStrategies(path: Path): Unit =
    os.write.over(
      path / excisedCasesLimitStrategies,
      excisedCasesLimitStrategiesContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Editing `CasesLimitStrategies`.'")
        .call(path)
        .out
        .text()
    )
  end editingCasesLimitStrategies

  private def editingCasesLimitStrategy(path: Path): Unit =
    os.write.over(
      path / casesLimitStrategy,
      editedCasesLimitStrategyContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Editing `CasesLimitStrategy`.'")
        .call(path)
        .out
        .text()
    )
  end editingCasesLimitStrategy

  private def removingCasesLimitStrategy(path: Path): Unit =
    os.remove(path / casesLimitStrategy)
    executeAndLogResult(
      os.proc("git", "rm", casesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc(s"git", "commit", "-m", "'Removing `CasesLimitStrategy`.'")
        .call(path)
        .out
        .text()
    )
  end removingCasesLimitStrategy

  private def emptyingCasesLimitStrategy(path: Path): Unit =
    os.write.over(path / casesLimitStrategy, "")
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Emptying `CasesLimitStrategy`.")
        .call(path)
        .out
        .text()
    )
  end emptyingCasesLimitStrategy

  private def splittingCasesLimitStrategy(path: Path): Unit =
    os.write.over(
      path / casesLimitStrategy,
      justTheInterfaceForCasesLimitStrategyContent,
      createFolders = true
    )
    os.write(
      path / excisedCasesLimitStrategies,
      excisedCasesLimitStrategiesContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "add", excisedCasesLimitStrategies).call(path).out.text()
    )
    executeAndLogResult(
      os.proc(
        "git",
        "commit",
        "-am",
        "'Excising `CasesLimitStrategies` from `CasesLimitStrategy`.'"
      ).call(path)
        .out
        .text()
    )
  end splittingCasesLimitStrategy

  private def condensingCasesLimitStrategy(path: Path): Unit =
    os.write.over(
      path / casesLimitStrategy,
      editedCasesLimitStrategyContent,
      createFolders = true
    )
    os.remove(
      path / excisedCasesLimitStrategies
    )
    executeAndLogResult(
      os.proc("git", "rm", excisedCasesLimitStrategies).call(path).out.text()
    )
    executeAndLogResult(
      os.proc(
        "git",
        "commit",
        "-am",
        "'Condensing `CasesLimitStrategies` in with `CasesLimitStrategy`.'"
      ).call(path)
        .out
        .text()
    )
  end condensingCasesLimitStrategy

  private def moveCasesLimitStrategy(path: Path): Unit =
    os.move(
      path / casesLimitStrategy,
      path / movedCasesLimitStrategy,
      createFolders = true
    )

    executeAndLogResult(
      os.proc("git", "rm", casesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc("git", "add", movedCasesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Moving `CasesLimitStrategy`.'")
        .call(path)
        .out
        .text()
    )
  end moveCasesLimitStrategy

  private def reintroducingCasesLimitStrategy(path: Path): Unit =
    os.write(
      path / casesLimitStrategy,
      replacementCasesLimitStrategyContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "add", casesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Reintroducing `CasesLimitStrategy`.'")
        .call(path)
        .out
        .text()
    )
  end reintroducingCasesLimitStrategy

  private def arthurBecomesAnExpertOnCasesLimitStrategy(path: Path): Unit =
    os.write.append(
      path / arthur,
      baseCasesLimitStrategyContent
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Arthur declaims on software.'")
        .call(path)
        .out
        .text()
    )
  end arthurBecomesAnExpertOnCasesLimitStrategy

  private def reintroducingBinaryCasesLimitStrategy(
      path: Path
  ): Array[Byte] =
    val content = byteArrayFromSeed("Inspired by Andrew Koenig...".hashCode)

    os.write(path / casesLimitStrategy, content, createFolders = true)
    executeAndLogResult(
      os.proc("git", "add", casesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc(
        "git",
        "commit",
        "-m",
        "'`CasesLimitStrategy` is now a virus that makes the compiler replicate it.'"
      ).call(path)
        .out
        .text()
    )

    content
  end reintroducingBinaryCasesLimitStrategy

  private def introducingBinaryMovedCasesLimitStrategy(
      path: Path
  ): Array[Byte] =
    val content = byteArrayFromSeed("Inspired by Andrew Koenig...".hashCode)

    os.write(path / movedCasesLimitStrategy, content, createFolders = true)
    executeAndLogResult(
      os.proc("git", "add", movedCasesLimitStrategy).call(path).out.text()
    )
    executeAndLogResult(
      os.proc(
        "git",
        "commit",
        "-m",
        "'`CasesLimitStrategy` is now a virus that makes the compiler replicate it.'"
      ).call(path)
        .out
        .text()
    )

    content
  end introducingBinaryMovedCasesLimitStrategy

  private def introducingExpectyFlavouredAssert(path: Path): Unit =
    os.write(
      path / expectyFlavouredAssert,
      baseExpectyFlavouredAssertContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "add", expectyFlavouredAssert).call(path).out.text()
    )
    executeAndLogResult(
      os.proc("git", "commit", "-m", "'Introducing `ExpectyFlavouredAssert`.'")
        .call(path)
        .out
        .text()
    )
  end introducingExpectyFlavouredAssert

  private def editingExpectyFlavouredAssert(path: Path): Unit =
    os.write.over(
      path / expectyFlavouredAssert,
      editedExpectyFlavouredAssertContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc("git", "commit", "-am", "'Editing `ExpectyFlavouredAssert`.'")
        .call(path)
        .out
        .text()
    )
  end editingExpectyFlavouredAssert

  private def swapTheTwoFiles(path: Path): Unit =
    os.write.over(
      path / casesLimitStrategy,
      baseExpectyFlavouredAssertContent,
      createFolders = true
    )
    os.write.over(
      path / expectyFlavouredAssert,
      baseCasesLimitStrategyContent,
      createFolders = true
    )
    executeAndLogResult(
      os.proc(
        "git",
        "commit",
        "-am",
        "'Swapping the contents of `CasesLimitStrategy` and `ExpectyFlavouredAssert`.'"
      ).call(path)
        .out
        .text()
    )
  end swapTheTwoFiles

  private def verifyTrivialMergeMovesToTheMostAdvancedCommitWithACleanIndex(
      path: Path
  )(
      commitOfAdvancedBranch: String,
      ourBranch: String,
      exitCode: Int @@ Main.Tags.ExitCode
  ): Unit =
    assert(exitCode == 0)

    val branchName = currentBranch(path)

    assert(branchName == ourBranch)

    val postMergeCommitOfAdvancedBranch =
      currentCommit(path)

    assert(postMergeCommitOfAdvancedBranch == commitOfAdvancedBranch)

    assert(currentStatus(path).isEmpty)
  end verifyTrivialMergeMovesToTheMostAdvancedCommitWithACleanIndex

  private def verifyMergeMakesANewCommitWithACleanIndex(path: Path)(
      commitOfOneBranch: String,
      commitOfTheOtherBranch: String,
      ourBranch: String,
      exitCode: Int @@ Main.Tags.ExitCode
  ): Unit =
    assert(exitCode == 0)

    val branchName = currentBranch(path)

    assert(branchName == ourBranch)

    val (postMergeCommit, parents) = currentMergeCommit(path)

    assert(parents.size == 2)

    assert(postMergeCommit != commitOfOneBranch)
    assert(postMergeCommit != commitOfTheOtherBranch)

    val commitOfOneBranchIsAncestor =
      os.proc(
        "git",
        "merge-base",
        "--is-ancestor",
        commitOfOneBranch,
        postMergeCommit
      ).call(path, check = false)
        .exitCode == 0

    assert(commitOfOneBranchIsAncestor)

    val commitOfTheOtherBranchIsAncestor =
      os.proc(
        "git",
        "merge-base",
        "--is-ancestor",
        commitOfTheOtherBranch,
        postMergeCommit
      ).call(path, check = false)
        .exitCode == 0

    assert(commitOfTheOtherBranchIsAncestor)

    assert(currentStatus(path).isEmpty)
  end verifyMergeMakesANewCommitWithACleanIndex

  private def currentStatus(path: Path) =
    os.proc(s"git", "status", "--short").call(path).out.text().strip

  private def currentBranch(path: Path) =
    os.proc("git", "branch", "--show-current").call(path).out.text().strip()

  private def currentMergeCommit(path: Path): (String, Seq[String]) =
    os
      .proc(s"git", "log", "-1", "--format=tformat:%H %P")
      .call(path)
      .out
      .text()
      .strip
      .split("\\s+") match
      case Array(postMergeCommit, parents*) => postMergeCommit -> parents
    : @unchecked

  private def verifyATrivialNoFastForwardNoChangesMergeDoesNotMakeACommit(
      path: Path
  )(
      commitOfAdvancedBranch: String,
      ourBranch: String,
      exitCode: Int @@ Main.Tags.ExitCode
  ): Unit =
    assert(exitCode == 0)

    val branchName = currentBranch(path)

    assert(branchName == ourBranch)

    val postMergeCommit =
      currentCommit(path)

    assert(
      postMergeCommit == commitOfAdvancedBranch
    )

    assert(!os.exists(mergeHeadPath(path)))

    val status = os.proc("git", "status", "--short").call(path).out.text().strip

    assert(status.isEmpty)
  end verifyATrivialNoFastForwardNoChangesMergeDoesNotMakeACommit

  private def verifyATrivialNoFastForwardNoCommitMergeDoesNotMakeACommit(
      path: Path
  )(
      commitOfAdvancedBranch: String,
      commitOfRetardedBranch: String,
      ourBranch: String,
      exitCode: Int @@ Main.Tags.ExitCode
  ): Unit =
    assert(exitCode == 1)

    val branchName = currentBranch(path)

    assert(branchName == ourBranch)

    val postMergeCommit =
      currentCommit(path)

    assert(
      postMergeCommit == commitOfRetardedBranch
    )

    assert(
      mergeHead(path) == commitOfAdvancedBranch
    )

    assert(currentStatus(path).nonEmpty)
  end verifyATrivialNoFastForwardNoCommitMergeDoesNotMakeACommit

  private def verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
      path: Path
  )(
      flipBranches: Boolean,
      commitOfNonMasterFileBranch: String,
      commitOfMasterBranch: String,
      ourBranch: String,
      exitCode: Int @@ Main.Tags.ExitCode
  ): String =
    assert(exitCode == 1)

    val branchName = currentBranch(path)

    assert(branchName == ourBranch)

    val postMergeCommit = currentCommit(path)

    assert(
      postMergeCommit == (if flipBranches then commitOfNonMasterFileBranch
                          else commitOfMasterBranch)
    )

    assert(
      mergeHead(path) == (if flipBranches then commitOfMasterBranch
                          else commitOfNonMasterFileBranch)
    )

    assert(currentStatus(path).nonEmpty)

    currentStatus(path)
  end verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex

  private def currentCommit(path: Path) =
    os.proc("git", "log", "-1", "--format=tformat:%H")
      .call(path)
      .out
      .text()
      .strip

  private def mergeHead(path: Path) =
    os.read(mergeHeadPath(path)).strip()

  private def mergeHeadPath(path: Path) =
    path / ".git" / "MERGE_HEAD"

  private def gitRepository(): ImperativeResource[Path] =
    for
      temporaryDirectory <- Resource.make(IO {
        os.temp.dir(prefix = "toyGitRepository")
      })(temporaryDirectory => IO { os.remove.all.apply(temporaryDirectory) })
      _ <- Resource.eval(IO {
        os.proc("git", "init", "--quiet").call(temporaryDirectory).out.text()
      })
      _ <- Resource.eval(IO {
        os.proc("git", "config", "user.name", "MainTest")
          .call(temporaryDirectory)
          .out
          .text()
      })
      _ <- Resource.eval(IO {
        os.proc("git", "config", "user.email", "non-existent@dev.null")
          .call(temporaryDirectory)
          .out
          .text()
      })
      _ <- Resource.eval(IO {
        makeNewBranch(temporaryDirectory)(mainBranch)
      })
    yield temporaryDirectory
    end for
  end gitRepository

  private def makeNewBranch(path: Path)(evilTwinBranch: String): Unit =
    executeAndLogResult(
      os.proc("git", "checkout", "-b", evilTwinBranch)
        .call(path)
        .out
        .text()
    )

  private def checkoutBranch(path: Path)(evilTwinBranch: String): Unit =
    executeAndLogResult(
      os.proc("git", "checkout", evilTwinBranch)
        .call(path)
        .out
        .text()
    )

  private def contentMatches(expected: String)(actual: String) =
    tokens(actual).get.corresponds(
      tokens(
        expected
      ).get
    )(tokenEquality)
end MainTest

class MainTest:
  @TestFactory
  def trivialMerge(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans and trialsApi.booleans)
      .withLimit(14)
      .dynamicTests {
        case (
              optionalSubdirectory,
              ourBranchIsBehindTheirs,
              noFastForward,
              noCommit
            ) =>
          gitRepository()
            .use(path =>
              IO {
                optionalSubdirectory
                  .foreach(subdirectory => os.makeDir(path / subdirectory))

                introducingArthur(path)

                val commitOfMasterBranch = currentCommit(path)

                val advancedBranch = "advancedBranch"

                makeNewBranch(path)(advancedBranch)

                arthurContinues(path)

                val commitOfAdvancedBranch = currentCommit(path)

                if ourBranchIsBehindTheirs then checkoutBranch(path)(mainBranch)
                end if

                val (ourBranch, theirBranch) =
                  if ourBranchIsBehindTheirs then mainBranch -> advancedBranch
                  else advancedBranch                        -> mainBranch

                val exitCode = Main.mergeTheirBranch(
                  ApplicationRequest.default.copy(
                    theirBranchHead =
                      theirBranch.taggedWith[Tags.CommitOrBranchName],
                    noCommit = noCommit,
                    noFastForward = noFastForward,
                    minimumAmbiguousMatchSize = 0
                  )
                )(workingDirectory =
                  optionalSubdirectory.fold(ifEmpty = path)(path / _)
                )

                if noFastForward then
                  if !ourBranchIsBehindTheirs then
                    verifyATrivialNoFastForwardNoChangesMergeDoesNotMakeACommit(
                      path
                    )(
                      commitOfAdvancedBranch,
                      ourBranch,
                      exitCode
                    )
                  else if noCommit then
                    verifyATrivialNoFastForwardNoCommitMergeDoesNotMakeACommit(
                      path
                    )(
                      commitOfAdvancedBranch,
                      commitOfMasterBranch,
                      ourBranch,
                      exitCode
                    )

                    executeAndLogResult(
                      os.proc("git", "commit", "-m", "'Completing merge.'")
                        .call(path)
                        .out
                        .text()
                    )

                    verifyMergeMakesANewCommitWithACleanIndex(path)(
                      commitOfMasterBranch,
                      commitOfAdvancedBranch,
                      ourBranch,
                      exitCode =
                        0.taggedWith[Tags.ExitCode] // Placeholder as Kinetic Merge hasn't actually done the merge.
                    )
                  else
                    verifyMergeMakesANewCommitWithACleanIndex(path)(
                      commitOfMasterBranch,
                      commitOfAdvancedBranch,
                      ourBranch,
                      exitCode
                    )
                else
                  verifyTrivialMergeMovesToTheMostAdvancedCommitWithACleanIndex(
                    path
                  )(
                    commitOfAdvancedBranch,
                    ourBranch,
                    exitCode
                  )
                end if
              }
            )
            .unsafeRunSync()
      }
  end trivialMerge

  @TestFactory
  def cleanMergeBringingInANewFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              val newFileBranch = "newFileBranch"

              makeNewBranch(path)(newFileBranch)

              enterTysonStageLeft(path)

              val commitOfNewFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              arthurContinues(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(newFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then newFileBranch -> mainBranch
                else mainBranch                    -> newFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfNewFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfNewFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeBringingInANewFile

  @TestFactory
  def cleanMergeDeletingAFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              val deletedFileBranch = "deletedFileBranch"

              makeNewBranch(path)(deletedFileBranch)

              exeuntArthur(path)

              val commitOfDeletedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              enterTysonStageLeft(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(deletedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then deletedFileBranch -> mainBranch
                else mainBranch                        -> deletedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(!os.exists(path / arthur))
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeDeletingAFile

  @TestFactory
  def cleanMergeOfAFileAddedInBothBranches(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              sandraStopsByBriefly(path)

              val benignTwinBranch = "benignTwin"

              makeNewBranch(path)(benignTwinBranch)

              introducingArthur(path)

              arthurContinues(path)

              val commitOfBenignTwinBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              // This is purely to prevent the following call to
              // `introducingArthur` from making a *duplicate commit* of the one
              // already done on the main branch. Otherwise, if Git infers a
              // duplicate commit, then the common ancestor will include the
              // Arthur file; thus we will not be testing file addition, rather
              // *modification*.
              enterTysonStageLeft(path)

              introducingArthur(path)

              sandraHeadsOffHome(path)

              arthurClearsHisThroat(path)

              val commitOfMasterBranch = currentCommit(path).strip

              if flipBranches then checkoutBranch(path)(benignTwinBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then benignTwinBranch -> mainBranch
                else mainBranch                       -> benignTwinBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfBenignTwinBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfBenignTwinBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeOfAFileAddedInBothBranches

  @TestFactory
  def conflictingAdditionOfTheSameFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans)
      .withLimit(4)
      .dynamicTests { case (optionalSubdirectory, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              sandraStopsByBriefly(path)

              val evilTwinBranch = "evilTwin"

              makeNewBranch(path)(evilTwinBranch)

              evilTysonMakesDramaticEntranceExulting(path)

              val commitOfEvilTwinBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              enterTysonStageLeft(path)

              val commitOfMasterBranch = currentCommit(path).strip

              if flipBranches then checkoutBranch(path)(evilTwinBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then evilTwinBranch -> mainBranch
                else mainBranch                     -> evilTwinBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfEvilTwinBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              noUpdatesInIndexForArthur(status)

              tysonIsMarkedWithConflictingAdditionsInTheIndex(status)

              tysonSaidConflictingThings(path)

              if flipBranches then sandraIsMarkedAsDeletedInTheIndex(status)
              else noUpdatesInIndexForSandra(status)
              end if
            }
          )
          .unsafeRunSync()
      }
  end conflictingAdditionOfTheSameFile

  @TestFactory
  def conflictingInsertModificationAndDeletionOfTheSameFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans)
      .withLimit(4)
      .dynamicTests { case (optionalSubdirectory, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              sandraStopsByBriefly(path)

              val deletedFileBranch = "deletedFileBranch"

              makeNewBranch(path)(deletedFileBranch)

              enterTysonStageLeft(path)

              exeuntArthur(path)

              val commitOfDeletedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              arthurContinues(path)

              val commitOfMasterBranch = currentCommit(path)

              val arthurOnTheRecord = os.read(path / arthur)

              if flipBranches then checkoutBranch(path)(deletedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then deletedFileBranch -> mainBranch
                else mainBranch                        -> deletedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              arthurIsMarkedWithConflictingUpdateAndDeletionInTheIndex(
                flipBranches,
                status
              )

              assert(
                contentMatches(expected = arthurOnTheRecord)(
                  os.read(path / arthur)
                )
              )

              if flipBranches then
                sandraIsMarkedAsDeletedInTheIndex(status)
                noUpdatesInIndexForTyson(status)
              else
                noUpdatesInIndexForSandra(status)
                tysonIsMarkedAsAddedInTheIndex(status)
              end if
            }
          )
          .unsafeRunSync()
      }
  end conflictingInsertModificationAndDeletionOfTheSameFile

  @TestFactory
  def conflictingEditModificationAndDeletionOfTheSameFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans)
      .withLimit(4)
      .dynamicTests { case (optionalSubdirectory, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              sandraStopsByBriefly(path)

              val deletedFileBranch = "deletedFileBranch"

              makeNewBranch(path)(deletedFileBranch)

              enterTysonStageLeft(path)

              exeuntArthur(path)

              val commitOfDeletedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              // NOTE: this keeps the *original* content; we need to be sure
              // that isn't lost in the merge.
              arthurBecomesAnExpertOnCasesLimitStrategy(path)

              val commitOfMasterBranch = currentCommit(path)

              val arthurOnTheRecord = os.read(path / arthur)

              if flipBranches then checkoutBranch(path)(deletedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then deletedFileBranch -> mainBranch
                else mainBranch                        -> deletedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              arthurIsMarkedWithConflictingUpdateAndDeletionInTheIndex(
                flipBranches,
                status
              )

              assert(
                contentMatches(expected = arthurOnTheRecord)(
                  os.read(path / arthur)
                )
              )

              if flipBranches then
                sandraIsMarkedAsDeletedInTheIndex(status)
                noUpdatesInIndexForTyson(status)
              else
                noUpdatesInIndexForSandra(status)
                tysonIsMarkedAsAddedInTheIndex(status)
              end if
            }
          )
          .unsafeRunSync()
      }
  end conflictingEditModificationAndDeletionOfTheSameFile

  @TestFactory
  def conflictingContentClearanceModificationAndDeletionOfTheSameFile()
      : DynamicTests =
    (optionalSubdirectories and trialsApi.booleans)
      .withLimit(4)
      .dynamicTests { case (optionalSubdirectory, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              sandraStopsByBriefly(path)

              val deletedFileBranch = "deletedFileBranch"

              makeNewBranch(path)(deletedFileBranch)

              enterTysonStageLeft(path)

              exeuntArthur(path)

              val commitOfDeletedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              arthurDeniesHavingSaidAnything(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(deletedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then deletedFileBranch -> mainBranch
                else mainBranch                        -> deletedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              arthurIsMarkedWithConflictingUpdateAndDeletionInTheIndex(
                flipBranches,
                status
              )

              assert(0 == os.size(path / arthur))

              if flipBranches then
                sandraIsMarkedAsDeletedInTheIndex(status)
                noUpdatesInIndexForTyson(status)
              else
                noUpdatesInIndexForSandra(status)
                tysonIsMarkedAsAddedInTheIndex(status)
              end if
            }
          )
          .unsafeRunSync()
      }
  end conflictingContentClearanceModificationAndDeletionOfTheSameFile

  @TestFactory
  def conflictingModificationOfTheSameFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans)
      .withLimit(4)
      .dynamicTests { case (optionalSubdirectory, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              sandraStopsByBriefly(path)

              val concurrentlyModifiedFileBranch =
                "concurrentlyModifiedFileBranch"

              makeNewBranch(path)(concurrentlyModifiedFileBranch)

              enterTysonStageLeft(path)

              arthurElaborates(path)

              val commitOfConcurrentlyModifiedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              arthurContinues(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then
                checkoutBranch(path)(concurrentlyModifiedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then
                  concurrentlyModifiedFileBranch -> mainBranch
                else mainBranch -> concurrentlyModifiedFileBranch

              val capturedOutput = new ByteArrayOutputStream()
              val exitCode       = Console.withOut(capturedOutput) {
                Main.mergeTheirBranch(
                  ApplicationRequest.default.copy(
                    theirBranchHead =
                      theirBranch.taggedWith[Tags.CommitOrBranchName],
                    minimumAmbiguousMatchSize = 0
                  )
                )(workingDirectory =
                  optionalSubdirectory.fold(ifEmpty = path)(path / _)
                )
              }
              val plainOutput =
                fansi.Str(capturedOutput.toString("UTF-8")).plainText

              assert(
                plainOutput.contains(
                  "Merge conflicts found, handing over for manual resolution..."
                )
              )
              assert(!plainOutput.contains("Convergence - file "))
              assert(
                !plainOutput.contains("Merge conflicts and converging moves")
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfConcurrentlyModifiedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              arthurIsMarkedWithConflictingUpdatesInTheIndex(status)

              arthurSaidConflictingThings(path)

              if flipBranches then
                sandraIsMarkedAsDeletedInTheIndex(status)
                noUpdatesInIndexForTyson(status)
              else
                noUpdatesInIndexForSandra(status)
                tysonIsMarkedAsAddedInTheIndex(status)
              end if
            }
          )
          .unsafeRunSync()
      }
  end conflictingModificationOfTheSameFile

  @TestFactory
  def cleanMergeOfAFileDeletedInBothBranches(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              sandraStopsByBriefly(path)

              val concurrentlyDeletedFileBranch =
                "concurrentlyDeletedFileBranch"

              makeNewBranch(path)(concurrentlyDeletedFileBranch)

              enterTysonStageLeft(path)

              exeuntArthur(path)

              val commitOfConcurrentlyDeletedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              arthurContinues(path)

              arthurExcusesHimself(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then
                checkoutBranch(path)(concurrentlyDeletedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then concurrentlyDeletedFileBranch -> mainBranch
                else mainBranch -> concurrentlyDeletedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfConcurrentlyDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfConcurrentlyDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(!os.exists(path / arthur))
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeOfAFileDeletedInBothBranches

  @TestFactory
  def cleanMergeOfAFileModifiedInBothBranches(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingArthur(path)

              sandraStopsByBriefly(path)

              val concurrentlyModifiedFileBranch =
                "concurrentlyModifiedFileBranch"

              makeNewBranch(path)(concurrentlyModifiedFileBranch)

              enterTysonStageLeft(path)

              arthurCorrectsHimself(path)

              val commitOfConcurrentlyModifiedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              arthurContinues(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then
                checkoutBranch(path)(concurrentlyModifiedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then
                  concurrentlyModifiedFileBranch -> mainBranch
                else mainBranch -> concurrentlyModifiedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfConcurrentlyModifiedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfConcurrentlyModifiedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeOfAFileModifiedInBothBranches

  @TestFactory
  def anEditAndADeletionPropagatingThroughAFileMove(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)

              val movedFileBranch = "movedFileBranch"

              makeNewBranch(path)(movedFileBranch)

              moveCasesLimitStrategy(path)

              val commitOfMovedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              editingCasesLimitStrategy(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(movedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then movedFileBranch -> mainBranch
                else mainBranch                      -> movedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(
                contentMatches(expected = editedCasesLimitStrategyContent)(
                  os.read(path / movedCasesLimitStrategy)
                )
              )
              assert(!os.exists(path / casesLimitStrategy))
            }
          )
          .unsafeRunSync()
      }
  end anEditAndADeletionPropagatingThroughAFileMove

  @TestFactory
  def anEditAndADeletionPropagatingThroughAFileSplit(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans and trialsApi.booleans)
      .withLimit(20)
      .dynamicTests {
        case (
              optionalSubdirectory,
              flipBranches,
              noCommit,
              loseOriginalFileInSplit
            ) =>
          gitRepository()
            .use(path =>
              IO {
                optionalSubdirectory
                  .foreach(subdirectory => os.makeDir(path / subdirectory))

                introducingCasesLimitStrategy(path)

                val splitFileBranch = "splitFileBranch"

                makeNewBranch(path)(splitFileBranch)

                splittingCasesLimitStrategy(path)

                if loseOriginalFileInSplit then moveCasesLimitStrategy(path)
                end if

                val commitOfSplitFileBranch = currentCommit(path)

                checkoutBranch(path)(mainBranch)

                editingCasesLimitStrategy(path)

                val commitOfMasterBranch = currentCommit(path)

                if flipBranches then checkoutBranch(path)(splitFileBranch)
                end if

                val (ourBranch, theirBranch) =
                  if flipBranches then splitFileBranch -> mainBranch
                  else mainBranch                      -> splitFileBranch

                val exitCode = Main.mergeTheirBranch(
                  ApplicationRequest.default.copy(
                    theirBranchHead =
                      theirBranch.taggedWith[Tags.CommitOrBranchName],
                    noCommit = noCommit,
                    minimumAmbiguousMatchSize = 5
                  )
                )(workingDirectory =
                  optionalSubdirectory.fold(ifEmpty = path)(path / _)
                )

                if noCommit then
                  verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                    path
                  )(
                    flipBranches,
                    commitOfSplitFileBranch,
                    commitOfMasterBranch,
                    ourBranch,
                    exitCode
                  )
                else
                  verifyMergeMakesANewCommitWithACleanIndex(path)(
                    commitOfSplitFileBranch,
                    commitOfMasterBranch,
                    ourBranch,
                    exitCode
                  )
                end if

                assert(
                  contentMatches(
                    expected =
                      justTheInterfaceForCasesLimitStrategyExpectedContent
                  )(
                    os.read(
                      path / (if loseOriginalFileInSplit then
                                movedCasesLimitStrategy
                              else casesLimitStrategy)
                    )
                  )
                )
                assert(
                  contentMatches(expected =
                    excisedCasesLimitStrategiesExpectedContent
                  )(
                    os.read(path / excisedCasesLimitStrategies)
                  )
                )
              }
            )
            .unsafeRunSync()
      }
  end anEditAndADeletionPropagatingThroughAFileSplit

  @TestFactory
  def anEditAndADeletionPropagatingThroughAFileCondensation(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans and trialsApi.booleans)
      .withLimit(20)
      .dynamicTests {
        case (
              optionalSubdirectory,
              flipBranches,
              noCommit,
              loseBothOriginalFilesInJoin
            ) =>
          gitRepository()
            .use(path =>
              IO {
                optionalSubdirectory
                  .foreach(subdirectory => os.makeDir(path / subdirectory))

                // What follows is
                // `anEditAndADeletionPropagatingThroughAFileSplit` in
                // reverse...

                introducingInterfaceOnlyCasesLimitStrategy(path)
                introducingCasesLimitStrategies(path)

                val condensedFilesBranch = "condensedFilesBranch"

                makeNewBranch(path)(condensedFilesBranch)

                condensingCasesLimitStrategy(path)

                if loseBothOriginalFilesInJoin then moveCasesLimitStrategy(path)
                end if

                val commitOfCondensedFilesBranch = currentCommit(path)

                checkoutBranch(path)(mainBranch)

                editingInterfaceOnlyCasesLimitStrategy(path)
                editingCasesLimitStrategies(path)

                val commitOfMasterBranch = currentCommit(path)

                if flipBranches then checkoutBranch(path)(condensedFilesBranch)
                end if

                val (ourBranch, theirBranch) =
                  if flipBranches then condensedFilesBranch -> mainBranch
                  else mainBranch -> condensedFilesBranch

                val exitCode = Main.mergeTheirBranch(
                  ApplicationRequest.default.copy(
                    theirBranchHead =
                      theirBranch.taggedWith[Tags.CommitOrBranchName],
                    noCommit = noCommit,
                    minimumAmbiguousMatchSize = 5
                  )
                )(workingDirectory =
                  optionalSubdirectory.fold(ifEmpty = path)(path / _)
                )

                if noCommit then
                  verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                    path
                  )(
                    flipBranches,
                    commitOfCondensedFilesBranch,
                    commitOfMasterBranch,
                    ourBranch,
                    exitCode
                  )
                else
                  verifyMergeMakesANewCommitWithACleanIndex(path)(
                    commitOfCondensedFilesBranch,
                    commitOfMasterBranch,
                    ourBranch,
                    exitCode
                  )
                end if

                assert(
                  contentMatches(expected = baseCasesLimitStrategyContent)(
                    os.read(
                      path / (if loseBothOriginalFilesInJoin then
                                movedCasesLimitStrategy
                              else casesLimitStrategy)
                    )
                  )
                )
              }
            )
            .unsafeRunSync()
      }
  end anEditAndADeletionPropagatingThroughAFileCondensation

  @TestFactory
  def twoFilesSwappingAroundWithModificationOfOne(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)
              introducingExpectyFlavouredAssert(path)

              val swappedFilesBranch = "swappedFileBranch"

              makeNewBranch(path)(swappedFilesBranch)

              swapTheTwoFiles(path)

              val commitOfSwappedFilesBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              editingExpectyFlavouredAssert(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(swappedFilesBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then swappedFilesBranch -> mainBranch
                else mainBranch                         -> swappedFilesBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfSwappedFilesBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfSwappedFilesBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(
                contentMatches(expected = editedExpectyFlavouredAssertContent)(
                  os.read(path / casesLimitStrategy)
                )
              )
              assert(
                contentMatches(expected = baseCasesLimitStrategyContent)(
                  os.read(path / expectyFlavouredAssert)
                )
              )
            }
          )
          .unsafeRunSync()
      }
  end twoFilesSwappingAroundWithModificationOfOne

  @TestFactory
  def twoFilesSwappingAroundWithModificationsToBoth(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)
              introducingExpectyFlavouredAssert(path)

              val swappedFilesBranch = "swappedFileBranch"

              makeNewBranch(path)(swappedFilesBranch)

              swapTheTwoFiles(path)

              val commitOfSwappedFilesBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              editingCasesLimitStrategy(path)
              editingExpectyFlavouredAssert(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(swappedFilesBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then swappedFilesBranch -> mainBranch
                else mainBranch                         -> swappedFilesBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfSwappedFilesBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfSwappedFilesBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(
                contentMatches(expected = editedExpectyFlavouredAssertContent)(
                  os.read(path / casesLimitStrategy)
                )
              )
              assert(
                contentMatches(expected = editedCasesLimitStrategyContent)(
                  os.read(path / expectyFlavouredAssert)
                )
              )
            }
          )
          .unsafeRunSync()
      }
  end twoFilesSwappingAroundWithModificationsToBoth

  @TestFactory
  def issue48BugReproduction(): DynamicTests =
    (trialsApi.booleans and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (flipBranches, noCommit, emptyRenamedFileInBase) =>
        gitRepository()
          .use(path =>
            IO {
              val originalFilename = "aFile.txt"
              val renamedFilename  = "theRenamedFile.txt"

              {
                os.write(
                  path / originalFilename,
                  """
                    |This is the first line,
                    |followed by the second.
                    |
                    |Can you see where this is going?
                    |Need a hint?
                    |THE END.
                    |""".stripMargin
                )
                executeAndLogResult(
                  os.proc("git", "add", originalFilename).call(path).out.text()
                )

                if emptyRenamedFileInBase then
                  os.write(path / renamedFilename, "")
                  executeAndLogResult(
                    os.proc("git", "add", renamedFilename).call(path).out.text()
                  )
                end if

                executeAndLogResult(
                  os.proc(
                    "git",
                    "commit",
                    "-m",
                    s"'Introducing `$originalFilename`${
                        if emptyRenamedFileInBase
                        then s" (and an empty `$renamedFilename`)"
                        else ""
                      }.'"
                  ).call(path)
                    .out
                    .text()
                )
              }

              val movedFileBranch = "renamedFileBranch"

              makeNewBranch(path)(movedFileBranch)

              {
                os.remove(
                  path / originalFilename
                )
                val renamedFileContent =
                  """
                    |This is the first line,
                    |followed by the second.
                    |
                    |Can you see where this is going?
                    |Need a hint? No, good - you're a quick study.
                    |THE END.
                    |""".stripMargin

                if emptyRenamedFileInBase then
                  os.write.over(
                    path / renamedFilename,
                    renamedFileContent
                  )
                else
                  os.write(
                    path / renamedFilename,
                    renamedFileContent
                  )
                end if

                executeAndLogResult(
                  os.proc("git", "rm", originalFilename).call(path).out.text()
                )
                executeAndLogResult(
                  os.proc("git", "add", renamedFilename).call(path).out.text()
                )
                executeAndLogResult(
                  os.proc(
                    "git",
                    "commit",
                    "-m",
                    s"'Renaming `$originalFilename` to ${
                        if emptyRenamedFileInBase then "existing " else ""
                      }`$renamedFilename` with an edit.'"
                  ).call(path)
                    .out
                    .text()
                )
              }

              checkoutBranch(path)(mainBranch)

              {
                os.write.over(
                  path / originalFilename,
                  """
                    |This is the obligatory zeroth line.
                    |Can you see where this is going?
                    |Need a hint?
                    |This was the first line,
                    |followed by the second.
                    |
                    |THE END.
                    |""".stripMargin,
                  createFolders = true
                )
                executeAndLogResult(
                  os.proc(
                    "git",
                    "commit",
                    "-am",
                    s"'Editing `$originalFilename`.'"
                  ).call(path)
                    .out
                    .text()
                )
              }

              if flipBranches then checkoutBranch(path)(movedFileBranch)
              end if

              val theirBranch =
                if flipBranches then mainBranch
                else movedFileBranch

              val _ = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumMatchSize = 3
                )
              )(workingDirectory = path)

              assert(os.exists(path / renamedFilename))
              assert(!os.exists(path / originalFilename))
            }
          )
          .unsafeRunSync()
      }
  end issue48BugReproduction

  @TestFactory
  def contentClearancePropagatingThroughAFileMove(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)

              val movedFileBranch = "movedFileBranch"

              makeNewBranch(path)(movedFileBranch)

              moveCasesLimitStrategy(path)

              val commitOfMovedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              emptyingCasesLimitStrategy(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(movedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then movedFileBranch -> mainBranch
                else mainBranch                      -> movedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(0 == os.size(path / movedCasesLimitStrategy))
              assert(!os.exists(path / casesLimitStrategy))
            }
          )
          .unsafeRunSync()
      }
  end contentClearancePropagatingThroughAFileMove

  @TestFactory
  def conflictingDeletionAndFileMoveOfTheSameFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)

              val movedFileBranch = "movedFileBranch"

              makeNewBranch(path)(movedFileBranch)

              moveCasesLimitStrategy(path)

              val commitOfMovedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              removingCasesLimitStrategy(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(movedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then movedFileBranch -> mainBranch
                else mainBranch                      -> movedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              pathIsMarkedWithConflictingDeletionAndRenameInTheIndex(
                movedCasesLimitStrategy
              )(flipBranches, status)

              assert(
                contentMatches(expected = baseCasesLimitStrategyContent)(
                  os.read(path / movedCasesLimitStrategy)
                )
              )
              assert(!os.exists(path / casesLimitStrategy))
            }
          )
          .unsafeRunSync()
      }
  end conflictingDeletionAndFileMoveOfTheSameFile

  @TestFactory
  def conflictingDeletionAndEditedFileMoveOfTheSameFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)

              val movedFileBranch = "movedFileBranch"

              makeNewBranch(path)(movedFileBranch)

              editingCasesLimitStrategy(path)

              moveCasesLimitStrategy(path)

              val commitOfMovedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              removingCasesLimitStrategy(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(movedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then movedFileBranch -> mainBranch
                else mainBranch                      -> movedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              pathIsMarkedWithConflictingDeletionAndRenameInTheIndex(
                movedCasesLimitStrategy
              )(flipBranches, status)

              assert(
                contentMatches(expected = editedCasesLimitStrategyContent)(
                  os.read(path / movedCasesLimitStrategy)
                )
              )
              assert(!os.exists(path / casesLimitStrategy))
            }
          )
          .unsafeRunSync()
      }
  end conflictingDeletionAndEditedFileMoveOfTheSameFile

  @TestFactory
  def cleanMergeOfDeletionAndFileCondensationOfTheSameFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)

              introducingArthur(path)

              val condensedFileBranch = "condensedFileBranch"

              makeNewBranch(path)(condensedFileBranch)

              removingCasesLimitStrategy(path)

              arthurBecomesAnExpertOnCasesLimitStrategy(path)

              val commitOfCondensedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraStopsByBriefly(path)

              removingCasesLimitStrategy(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(condensedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then condensedFileBranch -> mainBranch
                else mainBranch                          -> condensedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfCondensedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfCondensedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(!os.exists(path / casesLimitStrategy))
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeOfDeletionAndFileCondensationOfTheSameFile

  @TestFactory
  def conflictingDeletionAndReplacementWithFileMoveOfTheSameFile()
      : DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)

              val movedFileBranch = "movedFileBranch"

              makeNewBranch(path)(movedFileBranch)

              moveCasesLimitStrategy(path)

              reintroducingCasesLimitStrategy(path)

              val commitOfMovedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              removingCasesLimitStrategy(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(movedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then movedFileBranch -> mainBranch
                else mainBranch                      -> movedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              pathIsMarkedWithConflictingUpdateAndDeletionInTheIndex(
                casesLimitStrategy
              )(!flipBranches, status)

              assert(
                contentMatches(expected = replacementCasesLimitStrategyContent)(
                  os.read(path / casesLimitStrategy)
                )
              )

              assert(
                contentMatches(expected = baseCasesLimitStrategyContent)(
                  os.read(path / movedCasesLimitStrategy)
                )
              )
            }
          )
          .unsafeRunSync()
      }
  end conflictingDeletionAndReplacementWithFileMoveOfTheSameFile

  @TestFactory
  def conflictingDeletionAndReplacementWithEditedFileMoveOfTheSameFile()
      : DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)

              val movedFileBranch = "movedFileBranch"

              makeNewBranch(path)(movedFileBranch)

              editingCasesLimitStrategy(path)

              moveCasesLimitStrategy(path)

              reintroducingCasesLimitStrategy(path)

              val commitOfMovedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              removingCasesLimitStrategy(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(movedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then movedFileBranch -> mainBranch
                else mainBranch                      -> movedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              pathIsMarkedWithConflictingUpdateAndDeletionInTheIndex(
                casesLimitStrategy
              )(!flipBranches, status)

              assert(
                contentMatches(expected = replacementCasesLimitStrategyContent)(
                  os.read(path / casesLimitStrategy)
                )
              )

              assert(
                contentMatches(expected = editedCasesLimitStrategyContent)(
                  os.read(path / movedCasesLimitStrategy)
                )
              )
            }
          )
          .unsafeRunSync()
      }
  end conflictingDeletionAndReplacementWithEditedFileMoveOfTheSameFile

  @TestFactory
  def conflictingConvergingFileMovesFromDifferentFiles(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introducingCasesLimitStrategy(path)

              introducingArthur(path)

              val casesLimitStrategyMovesBranch =
                "casesLimitStrategyMovesBranch"

              makeNewBranch(path)(casesLimitStrategyMovesBranch)

              moveCasesLimitStrategy(path)

              val commitOfMovedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              arthurTakesOnAPseudonym(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then
                checkoutBranch(path)(casesLimitStrategyMovesBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then casesLimitStrategyMovesBranch -> mainBranch
                else mainBranch -> casesLimitStrategyMovesBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 5
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfMovedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              pathIsMarkedWithConflictingAdditionAndAdditionInTheIndex(
                movedCasesLimitStrategy
              )(status)
            }
          )
          .unsafeRunSync()
      }
  end conflictingConvergingFileMovesFromDifferentFiles

  @TestFactory
  def cleanMergeOfABinaryFileModifiedInOneBranch(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introduceBinaryFileFromSeed(path)("original".hashCode)

              sandraStopsByBriefly(path)

              val modifiedFileBranch = "modifiedFileBranch"

              makeNewBranch(path)(modifiedFileBranch)

              enterTysonStageLeft(path)

              val modifiedContent =
                modifyBinaryFileWithSeed(path)("modified".hashCode)

              val commitOfModifiedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(modifiedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then modifiedFileBranch -> mainBranch
                else mainBranch                         -> modifiedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfModifiedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfModifiedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(
                modifiedContent sameElements os.read.bytes(path / binary)
              )
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeOfABinaryFileModifiedInOneBranch

  @TestFactory
  def conflictingModificationOfTheSameBinaryFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans)
      .withLimit(4)
      .dynamicTests { case (optionalSubdirectory, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introduceBinaryFileFromSeed(path)(
                "original".hashCode
              )

              sandraStopsByBriefly(path)

              val concurrentlyModifiedFileBranch =
                "concurrentlyModifiedFileBranch"

              makeNewBranch(path)(concurrentlyModifiedFileBranch)

              enterTysonStageLeft(path)

              val concurrentlyModifiedContent = modifyBinaryFileWithSeed(path)(
                "concurrentlyModified".hashCode
              )

              val commitOfConcurrentlyModifiedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              val modifiedOnMasterContent = modifyBinaryFileWithSeed(path)(
                "modifiedOnMaster".hashCode
              )

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then
                checkoutBranch(path)(concurrentlyModifiedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then
                  concurrentlyModifiedFileBranch -> mainBranch
                else mainBranch -> concurrentlyModifiedFileBranch

              val capturedOutput = new ByteArrayOutputStream()
              val exitCode       = Console.withOut(capturedOutput) {
                Main.mergeTheirBranch(
                  ApplicationRequest.default.copy(
                    theirBranchHead =
                      theirBranch.taggedWith[Tags.CommitOrBranchName],
                    minimumAmbiguousMatchSize = 0
                  )
                )(workingDirectory =
                  optionalSubdirectory.fold(ifEmpty = path)(path / _)
                )
              }
              val plainOutput =
                fansi.Str(capturedOutput.toString("UTF-8")).plainText

              assert(
                plainOutput.contains(
                  "Merge conflicts found, handing over for manual resolution..."
                )
              )
              assert(!plainOutput.contains("Convergence - file "))
              assert(
                !plainOutput.contains("Merge conflicts and converging moves")
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfConcurrentlyModifiedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              binaryFileIsMarkedWithConflictingUpdatesInTheIndex(status)

              if flipBranches then
                assert(
                  concurrentlyModifiedContent sameElements os.read
                    .bytes(path / binary)
                )
              else
                assert(
                  modifiedOnMasterContent sameElements os.read
                    .bytes(path / binary)
                )
              end if

              if flipBranches then
                sandraIsMarkedAsDeletedInTheIndex(status)
                noUpdatesInIndexForTyson(status)
              else
                noUpdatesInIndexForSandra(status)
                tysonIsMarkedAsAddedInTheIndex(status)
              end if
            }
          )
          .unsafeRunSync()
      }

  @TestFactory
  def anEditAndADeletionPropagatingThroughAFileMoveWithTheOriginalFileReplacedByABinary()
      : DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests {
        case (
              optionalSubdirectory,
              flipBranches,
              noCommit,
              theMovedFileIsShadowedWithABinaryToo
            ) =>
          gitRepository()
            .use(path =>
              IO {
                optionalSubdirectory
                  .foreach(subdirectory => os.makeDir(path / subdirectory))

                introducingCasesLimitStrategy(path)

                val movedFileBranch = "movedFileBranch"

                makeNewBranch(path)(movedFileBranch)

                moveCasesLimitStrategy(path)

                val replacementContent =
                  reintroducingBinaryCasesLimitStrategy(path)

                val commitOfMovedFileBranch = currentCommit(path)

                checkoutBranch(path)(mainBranch)

                editingCasesLimitStrategy(path)

                val shadowingContent = Option.when(
                  theMovedFileIsShadowedWithABinaryToo
                )(introducingBinaryMovedCasesLimitStrategy(path))

                val commitOfMasterBranch = currentCommit(path)

                if flipBranches then checkoutBranch(path)(movedFileBranch)
                end if

                val (ourBranch, theirBranch) =
                  if flipBranches then movedFileBranch -> mainBranch
                  else mainBranch                      -> movedFileBranch

                val exitCode = Main.mergeTheirBranch(
                  ApplicationRequest.default.copy(
                    theirBranchHead =
                      theirBranch.taggedWith[Tags.CommitOrBranchName],
                    noCommit = noCommit,
                    minimumAmbiguousMatchSize = 5
                  )
                )(workingDirectory =
                  optionalSubdirectory.fold(ifEmpty = path)(path / _)
                )

                if noCommit || theMovedFileIsShadowedWithABinaryToo then
                  verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                    path
                  )(
                    flipBranches,
                    commitOfMovedFileBranch,
                    commitOfMasterBranch,
                    ourBranch,
                    exitCode
                  )
                else
                  verifyMergeMakesANewCommitWithACleanIndex(path)(
                    commitOfMovedFileBranch,
                    commitOfMasterBranch,
                    ourBranch,
                    exitCode
                  )
                end if

                shadowingContent match
                  case Some(shadow) if !flipBranches =>
                    // Our side has put the shadowing binary file at the same
                    // path used by the file move on their side, so it remains
                    // in the worktree...
                    assert(
                      shadow sameElements os.read
                        .bytes(path / movedCasesLimitStrategy)
                    )
                  case _ =>
                    // Regardless of whether their side put a shadowing binary
                    // file at the file move destination path, ours has the
                    // moved file *with migrated changes* in the worktree...
                    assert(
                      contentMatches(expected =
                        editedCasesLimitStrategyContent
                      )(
                        os.read(path / movedCasesLimitStrategy)
                      )
                    )
                end match

                // NOTE: because the textual content *moved* to another path, we
                // expect the replacement binary content to take over as a clean
                // merge of the original path.
                assert(
                  replacementContent sameElements os.read
                    .bytes(path / casesLimitStrategy)
                )
              }
            )
            .unsafeRunSync()
      }
  end anEditAndADeletionPropagatingThroughAFileMoveWithTheOriginalFileReplacedByABinary

  @TestFactory
  def conflictingAdditionOfTheSameBinaryFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans)
      .withLimit(4)
      .dynamicTests { case (optionalSubdirectory, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              sandraStopsByBriefly(path)

              val evilTwinBranch =
                "evilTwin"

              makeNewBranch(path)(evilTwinBranch)

              enterTysonStageLeft(path)

              val evilTwinContent = introduceBinaryFileFromSeed(path)(
                "evil incarnate...".hashCode
              )

              val commitOfEvilTwinBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              val goodTwinContent = introduceBinaryFileFromSeed(path)(
                "goodness, gracious".hashCode
              )

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(evilTwinBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then evilTwinBranch -> mainBranch
                else mainBranch                     -> evilTwinBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfEvilTwinBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              binaryFileIsMarkedWithConflictingAdditionsInTheIndex(status)

              if flipBranches then
                assert(
                  evilTwinContent sameElements os.read
                    .bytes(path / binary)
                )
              else
                assert(
                  goodTwinContent sameElements os.read
                    .bytes(path / binary)
                )
              end if

              if flipBranches then
                sandraIsMarkedAsDeletedInTheIndex(status)
                noUpdatesInIndexForTyson(status)
              else
                noUpdatesInIndexForSandra(status)
                tysonIsMarkedAsAddedInTheIndex(status)
              end if
            }
          )
          .unsafeRunSync()
      }

  @TestFactory
  def cleanMergeDeletingABinaryFile(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introduceBinaryFileFromSeed(path)("Going, going, gone!".hashCode)

              val deletedFileBranch = "deletedFileBranch"

              makeNewBranch(path)(deletedFileBranch)

              removeBinaryFile(path)

              val commitOfDeletedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              enterTysonStageLeft(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(deletedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then deletedFileBranch -> mainBranch
                else mainBranch                        -> deletedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(!os.exists(path / binary))
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeDeletingABinaryFile

  @TestFactory
  def conflictingEditModificationAndDeletionOfTheSameBinaryFile()
      : DynamicTests =
    (optionalSubdirectories and trialsApi.booleans)
      .withLimit(4)
      .dynamicTests { case (optionalSubdirectory, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introduceBinaryFileFromSeed(path)(
                "original".hashCode
              )

              sandraStopsByBriefly(path)

              val deletedFileBranch = "deletedFileBranch"

              makeNewBranch(path)(deletedFileBranch)

              enterTysonStageLeft(path)

              removeBinaryFile(path)

              val commitOfDeletedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              val modifiedContent =
                modifyBinaryFileWithSeed(path)("modified".hashCode)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then checkoutBranch(path)(deletedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then deletedFileBranch -> mainBranch
                else mainBranch                        -> deletedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              val status =
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )

              pathIsMarkedWithConflictingUpdateAndDeletionInTheIndex(binary)(
                flipBranches,
                status
              )

              assert(
                modifiedContent sameElements os.read.bytes(path / binary)
              )

              if flipBranches then
                sandraIsMarkedAsDeletedInTheIndex(status)
                noUpdatesInIndexForTyson(status)
              else
                noUpdatesInIndexForSandra(status)
                tysonIsMarkedAsAddedInTheIndex(status)
              end if
            }
          )
          .unsafeRunSync()
      }
  end conflictingEditModificationAndDeletionOfTheSameBinaryFile

  @TestFactory
  def cleanMergeOfABinaryFileDeletedInBothBranches(): DynamicTests =
    (optionalSubdirectories and trialsApi.booleans and trialsApi.booleans)
      .withLimit(10)
      .dynamicTests { case (optionalSubdirectory, flipBranches, noCommit) =>
        gitRepository()
          .use(path =>
            IO {
              optionalSubdirectory
                .foreach(subdirectory => os.makeDir(path / subdirectory))

              introduceBinaryFileFromSeed(path)("Going, going, gone!".hashCode)

              sandraStopsByBriefly(path)

              val concurrentlyDeletedFileBranch =
                "concurrentlyDeletedFileBranch"

              makeNewBranch(path)(concurrentlyDeletedFileBranch)

              enterTysonStageLeft(path)

              removeBinaryFile(path)

              val commitOfConcurrentlyDeletedFileBranch = currentCommit(path)

              checkoutBranch(path)(mainBranch)

              sandraHeadsOffHome(path)

              modifyBinaryFileWithSeed(path)("modifiedOnMaster".hashCode)

              removeBinaryFile(path)

              val commitOfMasterBranch = currentCommit(path)

              if flipBranches then
                checkoutBranch(path)(concurrentlyDeletedFileBranch)
              end if

              val (ourBranch, theirBranch) =
                if flipBranches then concurrentlyDeletedFileBranch -> mainBranch
                else mainBranch -> concurrentlyDeletedFileBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = noCommit,
                  minimumAmbiguousMatchSize = 0
                )
              )(workingDirectory =
                optionalSubdirectory.fold(ifEmpty = path)(path / _)
              )

              if noCommit then
                verifyAConflictedOrNoCommitMergeDoesNotMakeACommitAndLeavesADirtyIndex(
                  path
                )(
                  flipBranches,
                  commitOfConcurrentlyDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              else
                verifyMergeMakesANewCommitWithACleanIndex(path)(
                  commitOfConcurrentlyDeletedFileBranch,
                  commitOfMasterBranch,
                  ourBranch,
                  exitCode
                )
              end if

              assert(!os.exists(path / binary))
            }
          )
          .unsafeRunSync()
      }
  end cleanMergeOfABinaryFileDeletedInBothBranches

  @TestFactory
  def issue247ConflictedMergePreservesBoundaryWhitespace(): DynamicTests =
    trialsApi.booleans.withLimit(2).dynamicTests { flipBranches =>
      gitRepository()
        .use(path =>
          IO {
            val readmeFilename = "README.md"
            val baseText       =
              "Merge a heavily refactored codebase and stay sane.\n"
            val commaSideText =
              "Merge a heavily refactored codebase and stay in, lame.\n"
            val spaceSideText =
              "Merge a heavily refactored codebase and stay in lane.\n"

            os.write(path / readmeFilename, baseText)
            executeAndLogResult(
              os.proc("git", "add", readmeFilename).call(path).out.text()
            )
            executeAndLogResult(
              os.proc("git", "commit", "-m", "Add README").call(path).out.text()
            )

            val baseCommitId = currentCommit(path)

            val sideBranch = "sideBranch"
            makeNewBranch(path)(sideBranch)

            os.write.over(path / readmeFilename, spaceSideText)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Edit on sideBranch")
                .call(path)
                .out
                .text()
            )

            checkoutBranch(path)(mainBranch)

            os.write.over(path / readmeFilename, commaSideText)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Edit on main")
                .call(path)
                .out
                .text()
            )

            if flipBranches then checkoutBranch(path)(sideBranch)
            end if

            val (ourBranch, theirBranch) =
              if flipBranches then sideBranch -> mainBranch
              else mainBranch                 -> sideBranch

            val (expectedLeftText, expectedRightText) =
              if flipBranches then spaceSideText -> commaSideText
              else commaSideText                 -> spaceSideText

            val exitCode = Main.mergeTheirBranch(
              ApplicationRequest.default.copy(
                theirBranchHead =
                  theirBranch.taggedWith[Tags.CommitOrBranchName],
                noCommit = true
              )
            )(workingDirectory = path)

            assert(exitCode == 1)

            val stage1 = os
              .proc("git", "show", s":1:$readmeFilename")
              .call(path)
              .out
              .text()
            val stage2 = os
              .proc("git", "show", s":2:$readmeFilename")
              .call(path)
              .out
              .text()
            val stage3 = os
              .proc("git", "show", s":3:$readmeFilename")
              .call(path)
              .out
              .text()

            val expectedBaseText =
              "Merge a heavily refactored codebase and stay in.\n"

            assert(stage1 == expectedBaseText)
            assert(stage2 == expectedLeftText)
            assert(stage3 == expectedRightText)

            val workingTreeContent         = os.read(path / readmeFilename)
            val expectedWorkingTreeContent =
              s"""<<<<<<< $ourBranch
                 |${expectedLeftText.stripSuffix("\n")}
                 |||||||| $baseCommitId
                 |${expectedBaseText.stripSuffix("\n")}
                 |=======
                 |${expectedRightText.stripSuffix("\n")}
                 |>>>>>>> $theirBranch
                 |""".stripMargin

            assert(workingTreeContent == expectedWorkingTreeContent)
          }
        )
        .unsafeRunSync()
    }
  end issue247ConflictedMergePreservesBoundaryWhitespace

  @TestFactory
  def convergingMovesWithoutConflictsLeaveUnmergedIndexAndConvergenceMarkers()
      : DynamicTests =
    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"

    trialsApi.booleans.withLimit(2).dynamicTests { flipBranches =>
      gitRepository()
        .use(path =>
          IO {
            val filename         = "converging.txt"
            val baseText         = s1 + moved + s2 + moved + s3 + s4
            val moveSideText     = s1 + s2 + s3 + moved + s4
            val oppositeSideText = s1 + editA + s2 + s3 + s4

            os.write(path / filename, baseText)
            executeAndLogResult(
              os.proc("git", "add", filename).call(path).out.text()
            )
            executeAndLogResult(
              os.proc("git", "commit", "-m", "Add base converging file")
                .call(path)
                .out
                .text()
            )

            val sideBranch = "sideBranch"
            makeNewBranch(path)(sideBranch)

            os.write.over(path / filename, oppositeSideText)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Edit and delete copies")
                .call(path)
                .out
                .text()
            )

            checkoutBranch(path)(mainBranch)

            os.write.over(path / filename, moveSideText)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Move both copies together")
                .call(path)
                .out
                .text()
            )

            if flipBranches then checkoutBranch(path)(sideBranch)
            end if

            val (_, theirBranch) =
              if flipBranches then sideBranch -> mainBranch
              else mainBranch                 -> sideBranch

            val headBeforeMerge = currentCommit(path)

            val capturedOutput = new ByteArrayOutputStream()
            val exitCode       = Console.withOut(capturedOutput) {
              Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumMatchSize = 4,
                  minimumMoveSize = 4,
                  minimumAmbiguousMatchSize = 4
                )
              )(workingDirectory = path)
            }
            val plainOutput =
              fansi.Str(capturedOutput.toString("UTF-8")).plainText
            val canonicalFilePath =
              os.Path(path.toNIO.toRealPath()) / filename

            // Convergence prevents an automatic merge commit even without
            // `--no-commit`.
            assert(exitCode == 1)
            assert(currentCommit(path) == headBeforeMerge)
            assert(!plainOutput.contains("Conflict - file "))
            assert(
              plainOutput.contains(
                s"Convergence - file $canonicalFilePath has converging moves requiring manual resolution."
              )
            )
            assert(
              plainOutput.contains(
                "Converging moves found, handing over for manual resolution..."
              )
            )

            val porcelain = os
              .proc("git", "status", "--porcelain")
              .call(path)
              .out
              .text()
            assert(porcelain.contains(s"UU $filename"))

            val workingTreeContent = os.read(path / filename)
            assert(
              workingTreeContent.contains(
                "{{{{{{{ convergence (candidate 1 of 2) (deletion)"
              )
            )
            assert(workingTreeContent.contains("~~~~~~~ candidate 2 of 2"))
            assert(workingTreeContent.contains(editA))
            assert(workingTreeContent.contains("}}}}}}} convergence"))
            assert(!workingTreeContent.contains("<<<<<<<"))

            val stage1 = os
              .proc("git", "show", s":1:$filename")
              .call(path)
              .out
              .text()
            val stage2 = os
              .proc("git", "show", s":2:$filename")
              .call(path)
              .out
              .text()
            val stage3 = os
              .proc("git", "show", s":3:$filename")
              .call(path)
              .out
              .text()
            assert(stage1 == workingTreeContent)
            assert(stage2 == workingTreeContent)
            assert(stage3 == workingTreeContent)

            executeAndLogResult(
              os.proc("git", "merge", "--abort").call(path).out.text()
            )
          }
        )
        .unsafeRunSync()
    }
  end convergingMovesWithoutConflictsLeaveUnmergedIndexAndConvergenceMarkers

  @TestFactory
  def convergingMovesIntoAddedFileLeaveTwoStageUnmergedIndex(): DynamicTests =
    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val a1    = "added header alpha bravo charlie delta echo foxtrot\n"
    val a2    = "added footer golf hotel india juliet kilo lima\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"

    trialsApi.booleans.withLimit(2).dynamicTests { flipBranches =>
      gitRepository()
        .use(path =>
          IO {
            val sourceFilename = "source.txt"
            val addedFilename  = "added.txt"
            val baseSourceText = s1 + moved + s2 + moved + s3 + s4
            val moveSourceText = s1 + s2 + s3 + s4
            val addedText      = a1 + moved + a2
            val oppositeSource = s1 + editA + s2 + s3 + s4

            os.write(path / sourceFilename, baseSourceText)
            executeAndLogResult(
              os.proc("git", "add", sourceFilename).call(path).out.text()
            )
            executeAndLogResult(
              os.proc("git", "commit", "-m", "Add base source file")
                .call(path)
                .out
                .text()
            )

            val sideBranch = "sideBranch"
            makeNewBranch(path)(sideBranch)

            os.write.over(path / sourceFilename, oppositeSource)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Edit and delete copies")
                .call(path)
                .out
                .text()
            )

            checkoutBranch(path)(mainBranch)

            os.write.over(path / sourceFilename, moveSourceText)
            os.write(path / addedFilename, addedText)
            executeAndLogResult(
              os.proc("git", "add", sourceFilename, addedFilename)
                .call(path)
                .out
                .text()
            )
            executeAndLogResult(
              os.proc(
                "git",
                "commit",
                "-m",
                "Move both copies into newly added file"
              ).call(path)
                .out
                .text()
            )

            if flipBranches then checkoutBranch(path)(sideBranch)
            end if

            val (_, theirBranch) =
              if flipBranches then sideBranch -> mainBranch
              else mainBranch                 -> sideBranch

            val headBeforeMerge = currentCommit(path)

            val capturedOutput = new ByteArrayOutputStream()
            val exitCode       = Console.withOut(capturedOutput) {
              Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumMatchSize = 4,
                  minimumMoveSize = 4,
                  minimumAmbiguousMatchSize = 4
                )
              )(workingDirectory = path)
            }
            val plainOutput =
              fansi.Str(capturedOutput.toString("UTF-8")).plainText
            val canonicalAddedPath =
              os.Path(path.toNIO.toRealPath()) / addedFilename

            assert(exitCode == 1)
            assert(currentCommit(path) == headBeforeMerge)
            assert(!plainOutput.contains("Conflict - file "))
            assert(
              plainOutput.contains(
                s"Convergence - file $canonicalAddedPath has converging moves requiring manual resolution."
              )
            )
            assert(
              plainOutput.contains(
                "Converging moves found, handing over for manual resolution..."
              )
            )

            val porcelain = os
              .proc("git", "status", "--porcelain")
              .call(path)
              .out
              .text()
            assert(porcelain.contains(s"AA $addedFilename"))

            val unmergedStages = os
              .proc("git", "ls-files", "--unmerged", "--", addedFilename)
              .call(path)
              .out
              .lines()
              .filter(_.nonEmpty)
              .map(_.split("\\s+")(2))
              .toSet
            assert(unmergedStages == Set("2", "3"))

            val workingTreeContent = os.read(path / addedFilename)
            assert(workingTreeContent.contains(a1))
            assert(workingTreeContent.contains(a2))
            assert(
              workingTreeContent.contains(
                "{{{{{{{ convergence (candidate 1 of 2) (deletion)"
              )
            )
            assert(workingTreeContent.contains("~~~~~~~ candidate 2 of 2"))
            assert(workingTreeContent.contains(editA))
            assert(workingTreeContent.contains("}}}}}}} convergence"))
            assert(!workingTreeContent.contains("<<<<<<<"))

            val stage2 = os
              .proc("git", "show", s":2:$addedFilename")
              .call(path)
              .out
              .text()
            val stage3 = os
              .proc("git", "show", s":3:$addedFilename")
              .call(path)
              .out
              .text()
            assert(stage2 == workingTreeContent)
            assert(stage3 == workingTreeContent)

            assert(os.read(path / sourceFilename) == moveSourceText)

            executeAndLogResult(
              os.proc("git", "merge", "--abort").call(path).out.text()
            )
          }
        )
        .unsafeRunSync()
    }
  end convergingMovesIntoAddedFileLeaveTwoStageUnmergedIndex

  @TestFactory
  def convergingMovesCombinedWithConflictsNestConvergenceAndDiff3Markers()
      : DynamicTests =
    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val s5    = "stationary five yankee zulu amber beryl coral diamond\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"
    val editB = "changed sapphire emerald ruby\n"

    trialsApi.booleans.withLimit(2).dynamicTests { flipBranches =>
      gitRepository()
        .use(path =>
          IO {
            val filename  = "combined.txt"
            val baseText  = s1 + moved + s2 + moved + s3 + moved + s4 + s5
            val sideAText = s1 + s2 + editA + s3 + s4 + moved + s5
            val sideBText = s1 + editB + s2 + s3 + s4 + moved + s5

            os.write(path / filename, baseText)
            executeAndLogResult(
              os.proc("git", "add", filename).call(path).out.text()
            )
            executeAndLogResult(
              os.proc("git", "commit", "-m", "Add base combined file")
                .call(path)
                .out
                .text()
            )

            val sideBranch = "sideBranch"
            makeNewBranch(path)(sideBranch)

            os.write.over(path / filename, sideBText)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Side B coincident + edit")
                .call(path)
                .out
                .text()
            )

            checkoutBranch(path)(mainBranch)

            os.write.over(path / filename, sideAText)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Side A coincident + edit")
                .call(path)
                .out
                .text()
            )

            if flipBranches then checkoutBranch(path)(sideBranch)
            end if

            val (_, theirBranch) =
              if flipBranches then sideBranch -> mainBranch
              else mainBranch                 -> sideBranch

            val capturedOutput = new ByteArrayOutputStream()
            val exitCode       = Console.withOut(capturedOutput) {
              Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  minimumMatchSize = 4,
                  minimumMoveSize = 4,
                  minimumAmbiguousMatchSize = 4
                )
              )(workingDirectory = path)
            }
            val plainOutput =
              fansi.Str(capturedOutput.toString("UTF-8")).plainText
            val canonicalFilePath =
              os.Path(path.toNIO.toRealPath()) / filename

            assert(exitCode == 1)
            assert(!plainOutput.contains("Conflict and convergence"))
            val conflictIndex =
              plainOutput.indexOf(s"Conflict - file $canonicalFilePath ")
            val convergenceIndex = plainOutput.indexOf(
              s"Convergence - file $canonicalFilePath has converging moves requiring manual resolution."
            )
            assert(conflictIndex >= 0)
            assert(convergenceIndex > conflictIndex)
            assert(
              plainOutput.contains(
                "Merge conflicts and converging moves found, handing over for manual resolution..."
              )
            )

            val porcelain = os
              .proc("git", "status", "--porcelain")
              .call(path)
              .out
              .text()
            assert(porcelain.contains(s"UU $filename"))

            val stage1 = os
              .proc("git", "show", s":1:$filename")
              .call(path)
              .out
              .text()
            val stage2 = os
              .proc("git", "show", s":2:$filename")
              .call(path)
              .out
              .text()
            val stage3 = os
              .proc("git", "show", s":3:$filename")
              .call(path)
              .out
              .text()

            assert(!stage1.contains("{{{{{{{ convergence"))
            assert(stage1.contains(moved))
            assert(stage2.contains("{{{{{{{ convergence"))
            assert(stage3.contains("{{{{{{{ convergence"))
            if flipBranches then
              assert(stage2.contains(editB))
              assert(stage3.contains(editA))
            else
              assert(stage2.contains(editA))
              assert(stage3.contains(editB))
            end if

            val workingTreeContent = os.read(path / filename)
            assert(workingTreeContent.contains("<<<<<<<"))
            assert(workingTreeContent.contains("|||||||"))
            assert(workingTreeContent.contains("======="))
            assert(workingTreeContent.contains(">>>>>>>"))
            assert(workingTreeContent.contains("{{{{{{{ convergence"))
            assert(workingTreeContent.contains("}}}}}}} convergence"))
            assert(workingTreeContent.contains(editA))
            assert(workingTreeContent.contains(editB))

            executeAndLogResult(
              os.proc("git", "merge", "--abort").call(path).out.text()
            )
          }
        )
        .unsafeRunSync()
    }
  end convergingMovesCombinedWithConflictsNestConvergenceAndDiff3Markers

  private def isPosixFileSystem(path: Path): Boolean =
    path.toNIO.getFileSystem.supportedFileAttributeViews().contains("posix")

  private def setExecutableInRepo(
      repoPath: Path,
      relativePath: String,
      executable: Boolean
  ): Unit =
    val filePath = repoPath / RelPath(relativePath)
    if isPosixFileSystem(filePath) then
      val current = os.perms(filePath)
      val updated =
        if executable then current + PosixFilePermission.OWNER_EXECUTE
        else current -- os.PermSet.fromString("--x--x--x")
      os.perms.set(filePath, updated)
    end if
    val chmodFlag = if executable then "--chmod=+x" else "--chmod=-x"
    executeAndLogResult(
      os.proc("git", "update-index", chmodFlag, relativePath)
        .call(repoPath)
        .out
        .text()
    )
  end setExecutableInRepo

  private def assertExecutableOnPosix(
      filePath: Path,
      expectedExecutable: Boolean
  ): Unit =
    if isPosixFileSystem(filePath) then
      assert(
        os.perms(filePath)
          .contains(PosixFilePermission.OWNER_EXECUTE) == expectedExecutable
      )
    end if
  end assertExecutableOnPosix

  @TestFactory
  def executableFileModeIsPreservedForAddedAndRenamedFiles(): DynamicTests =
    trialsApi.booleans.withLimit(2).dynamicTests { flipBranches =>
      gitRepository()
        .use(path =>
          IO {
            val oldScript   = "old-script"
            val newScript   = "new-script.sh"
            val addedScript = "scripts/generate-script.sh"
            val otherFile   = "README.txt"

            val scriptBody =
              "#!/bin/sh\necho alpha bravo charlie delta echo foxtrot\n"
            os.write(path / oldScript, scriptBody)
            os.write(path / otherFile, "initial line\n")
            executeAndLogResult(
              os.proc("git", "add", oldScript, otherFile).call(path).out.text()
            )
            setExecutableInRepo(path, oldScript, executable = true)
            executeAndLogResult(
              os.proc("git", "commit", "-m", "Add executable base script")
                .call(path)
                .out
                .text()
            )

            val sideBranch = "sideBranch"
            makeNewBranch(path)(sideBranch)

            // Rename existing 100755 script and add a new 100755 script in a
            // subdirectory.
            executeAndLogResult(
              os.proc("git", "mv", oldScript, newScript).call(path).out.text()
            )
            os.write(
              path / RelPath(addedScript),
              "#!/bin/sh\necho generated\n",
              createFolders = true
            )
            executeAndLogResult(
              os.proc("git", "add", addedScript).call(path).out.text()
            )
            setExecutableInRepo(path, addedScript, executable = true)
            executeAndLogResult(
              os.proc(
                "git",
                "commit",
                "-m",
                "Rename and add executable scripts"
              ).call(path)
                .out
                .text()
            )

            checkoutBranch(path)(mainBranch)
            os.write.over(path / otherFile, "initial line\nupdated on main\n")
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Update README on main")
                .call(path)
                .out
                .text()
            )

            if flipBranches then checkoutBranch(path)(sideBranch)
            end if

            val theirBranch = if flipBranches then mainBranch else sideBranch

            val exitCode = Main.mergeTheirBranch(
              ApplicationRequest.default.copy(
                theirBranchHead =
                  theirBranch.taggedWith[Tags.CommitOrBranchName],
                noCommit = true
              )
            )(workingDirectory = path)

            assert(exitCode == 1)

            // No unstaged working-tree diffs (in particular no 100755 -> 100644
            // mode drift).
            val unstagedDiff = os
              .proc("git", "diff", "--no-ext-diff")
              .call(path)
              .out
              .text()
            assert(unstagedDiff.isEmpty)

            val porcelainLines = os
              .proc("git", "status", "--porcelain")
              .call(path)
              .out
              .lines()
            assert(
              porcelainLines.forall(line => line.length >= 2 && line(1) == ' ')
            )

            val stagedModes = os
              .proc("git", "ls-files", "--stage", newScript, addedScript)
              .call(path)
              .out
              .lines()
            assert(stagedModes.size == 2)
            assert(stagedModes.forall(_.startsWith("100755 ")))

            assertExecutableOnPosix(path / newScript, expectedExecutable = true)
            assertExecutableOnPosix(
              path / RelPath(addedScript),
              expectedExecutable = true
            )
          }
        )
        .unsafeRunSync()
    }
  end executableFileModeIsPreservedForAddedAndRenamedFiles

  @TestFactory
  def fileModeTransitionsBetweenExecutableAndNonExecutableArePreserved()
      : DynamicTests =
    (trialsApi.booleans and trialsApi.booleans).withLimit(4).dynamicTests {
      (makeExecutable, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              val scriptName = "tool.sh"
              val baseText   =
                "#!/bin/sh\nline one\nline two\nline three\nline four\n"

              os.write(path / scriptName, baseText)
              executeAndLogResult(
                os.proc("git", "add", scriptName).call(path).out.text()
              )
              setExecutableInRepo(
                path,
                scriptName,
                executable = !makeExecutable
              )
              executeAndLogResult(
                os.proc("git", "commit", "-m", "Add base script")
                  .call(path)
                  .out
                  .text()
              )

              val sideBranch = "sideBranch"
              makeNewBranch(path)(sideBranch)

              // Flip mode on sideBranch and edit top line.
              os.write.over(
                path / scriptName,
                "#!/bin/sh\nline one edited on side\nline two\nline three\nline four\n"
              )
              executeAndLogResult(
                os.proc("git", "add", scriptName).call(path).out.text()
              )
              setExecutableInRepo(path, scriptName, executable = makeExecutable)
              executeAndLogResult(
                os.proc("git", "commit", "-m", "Change mode and edit top line")
                  .call(path)
                  .out
                  .text()
              )

              checkoutBranch(path)(mainBranch)
              // Edit bottom line on main without changing mode.
              os.write.over(
                path / scriptName,
                "#!/bin/sh\nline one\nline two\nline three\nline four edited on main\n"
              )
              executeAndLogResult(
                os.proc("git", "commit", "-am", "Edit bottom line on main")
                  .call(path)
                  .out
                  .text()
              )

              if flipBranches then checkoutBranch(path)(sideBranch)
              end if

              val theirBranch = if flipBranches then mainBranch else sideBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = true
                )
              )(workingDirectory = path)

              assert(exitCode == 1)

              val unstagedDiff = os
                .proc("git", "diff", "--no-ext-diff")
                .call(path)
                .out
                .text()
              assert(unstagedDiff.isEmpty)

              val expectedMode = if makeExecutable then "100755" else "100644"
              val stageLine    = os
                .proc("git", "ls-files", "--stage", scriptName)
                .call(path)
                .out
                .text()
                .trim
              assert(stageLine.startsWith(s"$expectedMode "))

              assertExecutableOnPosix(
                path / scriptName,
                expectedExecutable = makeExecutable
              )
            }
          )
          .unsafeRunSync()
    }
  end fileModeTransitionsBetweenExecutableAndNonExecutableArePreserved

  @TestFactory
  def conflictedMergeOfExecutableFilePreservesModeInWorkingTree()
      : DynamicTests =
    (trialsApi.booleans and trialsApi.booleans).withLimit(4).dynamicTests {
      (isAddedConflict, flipBranches) =>
        gitRepository()
          .use(path =>
            IO {
              val scriptName = "conflict.sh"
              val dummyFile  = "dummy.txt"

              os.write(path / dummyFile, "placeholder\n")
              if !isAddedConflict then
                os.write(path / scriptName, "#!/bin/sh\necho base\n")
                executeAndLogResult(
                  os.proc("git", "add", dummyFile, scriptName)
                    .call(path)
                    .out
                    .text()
                )
                setExecutableInRepo(path, scriptName, executable = true)
              else
                executeAndLogResult(
                  os.proc("git", "add", dummyFile).call(path).out.text()
                )
              end if
              executeAndLogResult(
                os.proc("git", "commit", "-m", "Base commit")
                  .call(path)
                  .out
                  .text()
              )

              val sideBranch = "sideBranch"
              makeNewBranch(path)(sideBranch)

              os.write.over(
                path / scriptName,
                "#!/bin/sh\necho side alpha bravo\n"
              )
              executeAndLogResult(
                os.proc("git", "add", scriptName).call(path).out.text()
              )
              setExecutableInRepo(path, scriptName, executable = true)
              executeAndLogResult(
                os.proc("git", "commit", "-m", "Side executable change")
                  .call(path)
                  .out
                  .text()
              )

              checkoutBranch(path)(mainBranch)
              os.write.over(
                path / scriptName,
                "#!/bin/sh\necho main charlie delta\n"
              )
              executeAndLogResult(
                os.proc("git", "add", scriptName).call(path).out.text()
              )
              setExecutableInRepo(path, scriptName, executable = true)
              executeAndLogResult(
                os.proc("git", "commit", "-m", "Main executable change")
                  .call(path)
                  .out
                  .text()
              )

              if flipBranches then checkoutBranch(path)(sideBranch)
              end if

              val theirBranch = if flipBranches then mainBranch else sideBranch

              val exitCode = Main.mergeTheirBranch(
                ApplicationRequest.default.copy(
                  theirBranchHead =
                    theirBranch.taggedWith[Tags.CommitOrBranchName],
                  noCommit = true
                )
              )(workingDirectory = path)

              assert(exitCode == 1)

              val workingTreeContent = os.read(path / scriptName)
              assert(workingTreeContent.contains("<<<<<<<"))
              assert(workingTreeContent.contains(">>>>>>>"))

              val stageLines = os
                .proc("git", "ls-files", "--stage", scriptName)
                .call(path)
                .out
                .lines()
              assert(stageLines.nonEmpty)
              assert(stageLines.forall(_.startsWith("100755 ")))

              assertExecutableOnPosix(
                path / scriptName,
                expectedExecutable = true
              )

              executeAndLogResult(
                os.proc("git", "merge", "--abort").call(path).out.text()
              )
            }
          )
          .unsafeRunSync()
    }
  end conflictedMergeOfExecutableFilePreservesModeInWorkingTree

  @TestFactory
  def convergedMergeOfExecutableFilePreservesModeInWorkingTree(): DynamicTests =
    val s1    = "stationary one alpha bravo charlie delta echo foxtrot\n"
    val s2    = "stationary two golf hotel india juliet kilo lima\n"
    val s3    = "stationary three mike november oscar papa quebec romeo\n"
    val s4    = "stationary four sierra tango uniform victor whiskey xray\n"
    val moved = "shared widget gadget sprocket\n"
    val editA = "revised quartz topaz onyx\n"

    trialsApi.booleans.withLimit(2).dynamicTests { flipBranches =>
      gitRepository()
        .use(path =>
          IO {
            val scriptName   = "converging.sh"
            val baseText     = "#!/bin/sh\n" + s1 + moved + s2 + moved + s3 + s4
            val moveSideText = "#!/bin/sh\n" + s1 + s2 + s3 + moved + s4
            val oppositeSideText = "#!/bin/sh\n" + s1 + editA + s2 + s3 + s4

            os.write(path / scriptName, baseText)
            executeAndLogResult(
              os.proc("git", "add", scriptName).call(path).out.text()
            )
            setExecutableInRepo(path, scriptName, executable = true)
            executeAndLogResult(
              os.proc("git", "commit", "-m", "Add executable converging script")
                .call(path)
                .out
                .text()
            )

            val sideBranch = "sideBranch"
            makeNewBranch(path)(sideBranch)

            os.write.over(path / scriptName, moveSideText)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Converging move on sideBranch")
                .call(path)
                .out
                .text()
            )

            checkoutBranch(path)(mainBranch)
            os.write.over(path / scriptName, oppositeSideText)
            executeAndLogResult(
              os.proc("git", "commit", "-am", "Edit on main")
                .call(path)
                .out
                .text()
            )

            if flipBranches then checkoutBranch(path)(sideBranch)
            end if

            val theirBranch = if flipBranches then mainBranch else sideBranch

            val exitCode = Main.mergeTheirBranch(
              ApplicationRequest.default.copy(
                theirBranchHead =
                  theirBranch.taggedWith[Tags.CommitOrBranchName],
                minimumMatchSize = 4,
                minimumMoveSize = 4,
                minimumAmbiguousMatchSize = 4,
                noCommit = true
              )
            )(workingDirectory = path)

            assert(exitCode == 1)

            val workingTreeContent = os.read(path / scriptName)
            assert(workingTreeContent.contains("{{{{{{{ convergence"))
            assert(workingTreeContent.contains("}}}}}}} convergence"))

            val stageLines = os
              .proc("git", "ls-files", "--stage", scriptName)
              .call(path)
              .out
              .lines()
            assert(stageLines.size == 3)
            assert(stageLines.forall(_.startsWith("100755 ")))

            assertExecutableOnPosix(
              path / scriptName,
              expectedExecutable = true
            )

            executeAndLogResult(
              os.proc("git", "merge", "--abort").call(path).out.text()
            )
          }
        )
        .unsafeRunSync()
    }
  end convergedMergeOfExecutableFilePreservesModeInWorkingTree

  @TestFactory
  def conflictedAndCleanMergesUnderAutoCrlfPreserveLineEndingsAndMinimalConflictHunks()
      : DynamicTests =
    trialsApi.booleans.withLimit(2).dynamicTests { flipBranches =>
      gitRepository()
        .use(path =>
          IO {
            executeAndLogResult(
              os.proc("git", "config", "core.autocrlf", "true")
                .call(path)
                .out
                .text()
            )

            val cleanFile         = "clean.txt"
            val conflictedFile    = "conflicted.txt"
            val addedFile         = "added.txt"
            val disjointAddedFile = "disjoint-added.txt"

            val cleanBase =
              "alpha one two\n" +
                "beta three four\n" +
                "gamma five six\n" +
                "delta seven eight\n" +
                "epsilon nine ten\n" +
                "zeta eleven twelve\n"
            val cleanMain =
              "alpha-main one two\n" +
                "beta three four\n" +
                "gamma five six\n" +
                "delta seven eight\n" +
                "epsilon nine ten\n" +
                "zeta eleven twelve\n"
            val cleanSide =
              "alpha one two\n" +
                "beta three four\n" +
                "gamma five six\n" +
                "delta seven eight\n" +
                "epsilon nine ten\n" +
                "zeta-side eleven twelve\n"

            val headerLine     = "header alpha bravo charlie\n"
            val footerLine     = "footer mike november oscar\n"
            val conflictedBase =
              headerLine +
                "context delta echo foxtrot\n" +
                "target golf hotel india\n" +
                "middle juliet kilo lima\n" +
                "trailer papa quebec romeo\n" +
                footerLine
            val conflictedMain =
              headerLine +
                "context delta echo foxtrot\n" +
                "ourschange sierra tango uniform\n" +
                "middle juliet kilo lima\n" +
                "trailer papa quebec romeo\n" +
                footerLine
            val conflictedSide =
              headerLine +
                "context delta echo foxtrot\n" +
                "theirschange victor whiskey xray\n" +
                "middle juliet kilo lima\n" +
                "trailer papa quebec romeo\n" +
                footerLine

            val addedTop    = "added-top quartz topaz onyx\n"
            val addedBottom = "added-bottom ruby sapphire emerald\n"
            val addedMain   =
              addedTop + "added-main amber jade pearl\n" + addedBottom
            val addedSide =
              addedTop + "added-side opal garnet beryl\n" + addedBottom

            val disjointAddedMain = "disjoint-main maple birch cedar\n"
            val disjointAddedSide = "disjoint-side willow spruce alder\n"

            os.write(path / cleanFile, cleanBase)
            os.write(path / conflictedFile, conflictedBase)
            executeAndLogResult(
              os.proc("git", "add", cleanFile, conflictedFile)
                .call(path)
                .out
                .text()
            )
            executeAndLogResult(
              os.proc("git", "commit", "-m", "Add base files under autocrlf")
                .call(path)
                .out
                .text()
            )

            val sideBranch = "sideBranch"
            makeNewBranch(path)(sideBranch)

            os.write.over(path / cleanFile, cleanSide)
            os.write.over(path / conflictedFile, conflictedSide)
            os.write(path / addedFile, addedSide)
            os.write(path / disjointAddedFile, disjointAddedSide)
            executeAndLogResult(
              os.proc(
                "git",
                "add",
                cleanFile,
                conflictedFile,
                addedFile,
                disjointAddedFile
              ).call(path)
                .out
                .text()
            )
            executeAndLogResult(
              os.proc(
                "git",
                "commit",
                "-m",
                "Side branch changes under autocrlf"
              ).call(path)
                .out
                .text()
            )

            checkoutBranch(path)(mainBranch)
            os.write.over(path / cleanFile, cleanMain)
            os.write.over(path / conflictedFile, conflictedMain)
            os.write(path / addedFile, addedMain)
            os.write(path / disjointAddedFile, disjointAddedMain)
            executeAndLogResult(
              os.proc(
                "git",
                "add",
                cleanFile,
                conflictedFile,
                addedFile,
                disjointAddedFile
              ).call(path)
                .out
                .text()
            )
            executeAndLogResult(
              os.proc(
                "git",
                "commit",
                "-m",
                "Main branch changes under autocrlf"
              ).call(path)
                .out
                .text()
            )

            if flipBranches then checkoutBranch(path)(sideBranch)
            end if

            val theirBranch = if flipBranches then mainBranch else sideBranch

            val exitCode = Main.mergeTheirBranch(
              ApplicationRequest.default.copy(
                theirBranchHead =
                  theirBranch.taggedWith[Tags.CommitOrBranchName],
                noCommit = true
              )
            )(workingDirectory = path)

            assert(exitCode == 1)

            def readExactUtf8(fileName: String): String =
              new String(
                os.read.bytes(path / fileName),
                _root_.java.nio.charset.StandardCharsets.UTF_8
              )

            val mergedClean = readExactUtf8(cleanFile)
            assert(mergedClean.contains("\r\n"))
            assert(mergedClean.contains("alpha-main one two"))
            assert(mergedClean.contains("zeta-side eleven twelve"))
            val unstagedCleanDiff = os
              .proc("git", "diff", "--no-ext-diff", "--", cleanFile)
              .call(path)
              .out
              .text()
            assert(unstagedCleanDiff.isEmpty)

            val mergedConflicted = readExactUtf8(conflictedFile)
            assert(mergedConflicted.contains("\r\n"))
            val conflictStart = mergedConflicted.indexOf("<<<<<<<")
            val conflictEnd   = mergedConflicted.indexOf(">>>>>>>")
            val headerIndex   =
              mergedConflicted.indexOf("header alpha bravo charlie")
            val footerIndex =
              mergedConflicted.indexOf("footer mike november oscar")
            assert(conflictStart >= 0)
            assert(conflictEnd > conflictStart)
            assert(headerIndex >= 0 && headerIndex < conflictStart)
            assert(footerIndex > conflictEnd)

            val mergedAdded = readExactUtf8(addedFile)
            assert(mergedAdded.contains("\r\n"))
            assert(mergedAdded.contains("<<<<<<<"))
            assert(mergedAdded.contains(">>>>>>>"))

            val mergedDisjointAdded = readExactUtf8(disjointAddedFile)
            assert(mergedDisjointAdded.contains("\r\n"))
            assert(mergedDisjointAdded.contains("<<<<<<<"))
            assert(mergedDisjointAdded.contains(">>>>>>>"))

            val leftoverTempFiles =
              os.list(path).filter(_.last.startsWith(".merge_file_"))
            assert(leftoverTempFiles.isEmpty)

            executeAndLogResult(
              os.proc("git", "merge", "--abort").call(path).out.text()
            )
          }
        )
        .unsafeRunSync()
    }
  end conflictedAndCleanMergesUnderAutoCrlfPreserveLineEndingsAndMinimalConflictHunks

end MainTest
