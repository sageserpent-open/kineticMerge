package com.sageserpent.kineticmerge.gitCliApplication

import cats.data.{EitherT, WriterT}
import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.foldable.toFoldableOps
import cats.syntax.functor.toFunctorOps
import cats.syntax.traverse.toTraverseOps
import cats.{Monad, Order}
import com.google.common.hash.{Funnel, HashFunction, Hashing}
import com.sageserpent.kineticmerge.core.*
import com.sageserpent.kineticmerge.core.MatchAnalysis.Configuration
import com.sageserpent.kineticmerge.core.SectionedCodeExtension.*
import com.sageserpent.kineticmerge.core.Token.tokens
import com.sageserpent.kineticmerge.gitCliApplication.Main.MergeInput.*
import com.softwaremill.tagging.*
import com.typesafe.scalalogging.StrictLogging
import cps.*
import fansi.Str
import os.{Path, RelPath}
import scopt.{DefaultOEffectSetup, OParser}

import scala.annotation.varargs
import scala.collection.BuildFrom
import scala.collection.decorators.mapDecorator
import scala.util.Try

object Main extends StrictLogging:
  object Tags:
    trait Mode
    trait BlobId
    trait Content
    trait CommitOrBranchName
    trait ErrorMessage
    trait ExitCode
    trait StageIndex
  end Tags

  // NOTE: the use of Git below is based on spike work on MacOS - the version of
  // Git shipped tends to be a *long* way behind the latest release, so the
  // latest and greatest versions of commands are not always available. At time
  // of writing, Mac OS Ventura 13.5.2 ships Git 2.24.3, contrast with Git
  // 2.42.0 being the latest stable release.
  private type ErrorOrOperationMessage =
    Either[String @@ Tags.ErrorMessage, String]
  private type WorkflowLog                = List[ErrorOrOperationMessage]
  private type WorkflowLogWriter[Payload] = WriterT[IO, WorkflowLog, Payload]
  private type Workflow[Payload]          =
    EitherT[WorkflowLogWriter, String @@ Tags.ErrorMessage, Payload]

  given workflowCpsMonad(using
      M: Monad[Workflow]
  ): CpsMonad[Workflow] with CpsPureMonadInstanceContext[Workflow] with
    override def pure[T](x: T): Workflow[T]                         = M.pure(x)
    override def map[A, B](fa: Workflow[A])(f: A => B): Workflow[B] =
      M.map(fa)(f)
    override def flatMap[A, B](
        fa: Workflow[A]
    )(f: A => Workflow[B]): Workflow[B] = M.flatMap(fa)(f)
  end workflowCpsMonad
  private case class MergeOutcome(
      hasConflicts: Boolean,
      hasConvergences: Boolean
  ):
    def goodForAMergeCommit: Boolean = !hasConflicts && !hasConvergences
  end MergeOutcome

  private val whitespaceRun                                       = "\\s+"
  private val noBranchProvided: String @@ Tags.CommitOrBranchName =
    "".taggedWith[Tags.CommitOrBranchName]
  private val fakeModeForDeletion: String @@ Tags.Mode =
    "0".taggedWith[Tags.Mode]
  private val fakeBlobIdForDeletion: String @@ Tags.BlobId =
    "0000000000000000000000000000000000000000".taggedWith[Tags.BlobId]
  private val successfulMerge: Int @@ Tags.ExitCode =
    0.taggedWith[Tags.ExitCode]
  private val conflictedMerge: Int @@ Tags.ExitCode =
    1.taggedWith[Tags.ExitCode]
  private val incorrectCommandLine: Int @@ Tags.ExitCode =
    2.taggedWith[Tags.ExitCode]
  private val error: Int @@ Tags.ExitCode = 3.taggedWith[Tags.ExitCode]
  private val bestCommonAncestorStageIndex: Int @@ Tags.StageIndex =
    1.taggedWith[Tags.StageIndex]
  private val ourStageIndex: Int @@ Tags.StageIndex =
    2.taggedWith[Tags.StageIndex]
  private val theirStageIndex: Int @@ Tags.StageIndex =
    3.taggedWith[Tags.StageIndex]
  // NOTE: allow a degree of overlap between the alternate groups, this avoids
  // doing any downstream disambiguation between a percentage and either an
  // implied or an explicit fraction in the range [0, 1].
  private val matchThresholdRegex = raw"(\d{1,3})%|(\d+)|([01]\.\d+)".r.anchored

  /** Entry point for the application. In contrast with [[apply]], it will pass
    * an exit code via [[System.exit]] and thus force a shutdown of the
    * application.
    * @param commandLineArguments
    *   Command line arguments as an array, as per Scala's entry point
    *   specification.
    */
  def main(commandLineArguments: Array[String]): Unit =
    System.exit(
      apply(progressRecording = ConsoleProgressRecording, commandLineArguments*)
    )
  end main

  /** @param progressRecording
    * @param commandLineArguments
    *   Command line arguments as varargs.
    * @return
    *   The exit code as a plain integer, suitable for consumption by both Scala
    *   and Java client code.
    */
  @varargs
  def apply(
      progressRecording: ProgressRecording,
      commandLineArguments: String*
  ): Int =
    val logbackRootLevelLoggingJavaPropertyName = "logback-root-level"

    val parser =
      val builder = OParser.builder[ApplicationRequest]
      import builder.*

      val kineticMergeVersion = AboutKineticMerge.version

      OParser.sequence(
        programName("kinetic-merge"),
        head("kinetic-merge", s"$kineticMergeVersion"),
        help(name = "help").text("Output this summary."),
        version(name = "version").text("Show the version of this command."),
        opt[Unit](name = "no-commit")
          .action((noCommit, commandLineArguments) =>
            commandLineArguments.copy(noCommit = true)
          )
          .text(
            """Do not commit a successful merge - leave merged changes staged in the index for review.
              |Off by default.""".stripMargin
          ),
        opt[Unit](name = "no-ff")
          .action((noFastForward, commandLineArguments) =>
            commandLineArguments.copy(noFastForward = true)
          )
          .text(
            """Prevent fast-forward merge - make a merge commit instead.
              |Off by default.""".stripMargin
          ),
        opt[Unit](name = "no-progress")
          .action((_, commandLineArguments) =>
            commandLineArguments.copy(noProgressBar = true)
          )
          .text(
            """Suppress the displayed progress bar as the application runs, but still print a timing summary once a task is finished.
              |Default is to display the progress bar, unless standard output is redirected.""".stripMargin
          ),
        opt[Unit](name = "no-diagram")
          .action((_, commandLineArguments) =>
            commandLineArguments.copy(noDiagram = true)
          )
          .text(
            """Suppress the terminal code-motion diagram displayed at the end of a merge.
              |Default is to display the diagram when running in an interactive terminal, unless standard output is redirected.""".stripMargin
          ),
        opt[String](name = "diagram-style")
          .validate(raw => DiagramStyle.parse(raw).fold(failure, _ => success))
          .action((raw, commandLineArguments) =>
            commandLineArguments
              .copy(diagramStyle = DiagramStyle.parse(raw).toOption.get)
          )
          .text(
            s"""Layout style for the terminal code-motion diagram: 'auto', 'flow', 'columns', 'strips', or 'boxes'.
               |Default of ${DiagramStyle.nameOf(
                ApplicationRequest.default.diagramStyle
              )}.""".stripMargin
          ),
        opt[Unit](name = "report")
          .action((_, commandLineArguments) =>
            commandLineArguments.copy(report = true)
          )
          .text(
            """Output the detailed textual report of all detected code motion destinations.
              |Off by default.""".stripMargin
          ),
        opt[Int](name = "minimum-match-size")
          .validate(minimumMatchSize =>
            if 0 < minimumMatchSize then success
            else failure(s"Minimum match size must be positive.")
          )
          .action((minimumMatchSize, commandLineArguments) =>
            commandLineArguments
              .copy(minimumMatchSize = minimumMatchSize)
          )
          .text(
            s"""Minimum number of tokens for a match to be considered.
               |Default of ${ApplicationRequest.default.minimumMatchSize}.""".stripMargin
          ),
        opt[Int](name = "minimum-move-size")
          .validate(minimumMoveSize =>
            if 0 < minimumMoveSize then success
            else failure("Minimum move size must be positive.")
          )
          .action((minimumMoveSize, commandLineArguments) =>
            commandLineArguments
              .copy(minimumMoveSize = minimumMoveSize)
          )
          .text(
            s"""Minimum number of tokens for a standalone matched section to qualify as a move (smaller matches still move when accompanying a qualifying match in the same parallel-matches group).
               |Default of ${ApplicationRequest.default.minimumMoveSize}.""".stripMargin
          ),
        opt[String](name = "match-threshold")
          .validate(matchThreshold =>
            if matchThresholdRegex.matches(matchThreshold) then success
            else
              failure(
                s"Match threshold ${underline(matchThreshold)} must be a percentage, or digits to the right of the decimal point of a non-negative fraction less than one, or a non-negative fraction at most one."
              )
          )
          .action { (matchThreshold, commandLineArguments) =>
            val thresholdSizeFractionForMatching = matchThreshold match
              case matchThresholdRegex(
                    percentage,
                    impliedFraction,
                    explicitFraction
                  ) =>
                ((
                  Option(percentage),
                  Option(impliedFraction),
                  Option(explicitFraction)
                ): @unchecked) match
                  case (Some(percentage), None, None) =>
                    // Parse as an integer first.
                    percentage.toInt.toDouble / 100
                  case (None, Some(impliedFraction), None) =>
                    val numberOfDigits = impliedFraction.size
                    // Push all the digits to the right of the decimal point.
                    impliedFraction.toInt * Math.pow(10, -numberOfDigits)
                  case (None, None, Some(explicitFraction)) =>
                    explicitFraction.toDouble

            commandLineArguments.copy(thresholdSizeFractionForMatching =
              thresholdSizeFractionForMatching
            )
          }
          .text(
            s"""Minimum fraction of a containing file's size for a section of text to qualify for matching; zero implying no restriction.
               |Default of ${ApplicationRequest.default.thresholdSizeFractionForMatching}.""".stripMargin
          ),
        opt[Int](name = "minimum-ambiguous-match-size")
          .validate(minimumAmbiguousMatchSize =>
            if 0 <= minimumAmbiguousMatchSize then success
            else
              failure(
                "Minimum ambiguous match size must be zero or positive."
              )
          )
          .action((minimumAmbiguousMatchSize, commandLineArguments) =>
            commandLineArguments
              .copy(minimumAmbiguousMatchSize = minimumAmbiguousMatchSize)
          )
          .text(
            s"""Minimum number of tokens for an ambiguous match to be considered.
               |Default of ${ApplicationRequest.default.minimumAmbiguousMatchSize}.""".stripMargin
          ),
        opt[Int](name = "ambiguous-matches-threshold")
          .validate(ambiguousMatchesThreshold =>
            if 0 < ambiguousMatchesThreshold then success
            else failure(s"Ambiguous matches threshold must be positive.")
          )
          .action((ambiguousMatchesThreshold, commandLineArguments) =>
            commandLineArguments
              .copy(ambiguousMatchesThreshold = ambiguousMatchesThreshold)
          )
          .text(
            s"""Maximum number of matches of the same kind that can refer to the same matched content.
               |Default of ${ApplicationRequest.default.ambiguousMatchesThreshold}.""".stripMargin
          ),
        arg[String](name = "<their branch to merge into ours>")
          .action((theirBranch, commandLineArguments) =>
            commandLineArguments.copy(theirBranchHead =
              theirBranch.taggedWith[Tags.CommitOrBranchName]
            )
          )
          .required()
          .maxOccurs(1),
        checkConfig(commandLineArguments =>
          if 0 > commandLineArguments.thresholdSizeFractionForMatching || 1 < commandLineArguments.thresholdSizeFractionForMatching
          then
            failure(
              s"Match threshold fraction ${underline(commandLineArguments.thresholdSizeFractionForMatching)} should be at least zero and at most one."
            )
          else success
        ),
        note(
          "Utility to merge another Git branch's changes ('their branch') into the active Git branch in the current working directory ('our branch')."
        ),
        note(
          s"Exits with code $successfulMerge on completed successful merge."
        ),
        note(
          s"Exits with code $conflictedMerge on completed merge with conflicts."
        ),
        note(
          s"Exits with code $incorrectCommandLine if command line is incorrect."
        ),
        note(
          s"Exits with code $error if Git porcelain or the filesystem experiences an error; any changes are rolled back."
        ),
        note {
          val example =
            underline(
              s"JAVA_OPTS=-D$logbackRootLevelLoggingJavaPropertyName=INFO kinetic-merge --no-progress ..."
            )
          s"Logging is via Logback and is disabled by default - set the root logging level via the Java system property: ${underline(logbackRootLevelLoggingJavaPropertyName)}, eg: $example."
        }
      )
    end parser

    val applicationRequest: Try[Option[ApplicationRequest]] = Try {
      OParser
        .parse(
          parser,
          commandLineArguments,
          ApplicationRequest.default,
          new DefaultOEffectSetup:
            // Don't terminate the application, let execution return back to the
            // caller via a glorified long-jump.
            override def terminate(exitState: Either[String, Unit]): Unit =
              throw EarlyTermination(exitState match
                case Left(_)  => 1.taggedWith[Tags.ExitCode]
                case Right(_) => 0.taggedWith[Tags.ExitCode])
        )
    }

    applicationRequest.fold(
      {
        case EarlyTermination(exitCode) => exitCode
        case exception: Exception       =>
          exception.printStackTrace()
          error
      },
      _.fold(ifEmpty = incorrectCommandLine)(request =>
        mergeTheirBranch(request)(
          workingDirectory = os.pwd,
          if request.noProgressBar then NoProgressRecording
          else progressRecording
        )
      )
    )
  end apply

  def mergeTheirBranch(applicationRequest: ApplicationRequest)(
      workingDirectory: Path,
      progressRecording: ProgressRecording = NoProgressRecording,
      terminalCapabilities: Option[TerminalCapabilities] =
        TerminalCapabilities.detect()
  ): Int @@ Main.Tags.ExitCode =
    import applicationRequest.*

    val configuration = Configuration(
      minimumMatchSize,
      thresholdSizeFractionForMatching,
      minimumAmbiguousMatchSize,
      ambiguousMatchesThreshold,
      progressRecording
    )

    val workflow = reify {
      IO {
        os.proc("git", "--version").call(workingDirectory)
      }.labelExceptionWith(errorMessage = "Git is not available.").reflect

      val topLevel = IO {
        os.proc("git", "rev-parse", "--show-toplevel")
          .call(workingDirectory)
          .out
          .text()
          .strip()
      }.labelExceptionWith(errorMessage =
        "The current working directory is not part of a Git working tree."
      ).reflect

      val topLevelWorkingDirectory = IO { Path(topLevel) }
        .labelExceptionWith(errorMessage =
          s"Unexpected error: top level of Git repository ${underline(topLevel)} is not a valid path."
        )
        .reflect

      val inTopLevelWorkingDirectory =
        InWorkingDirectory(topLevelWorkingDirectory)

      val ourBranchHead = inTopLevelWorkingDirectory.ourBranchHead().reflect

      inTopLevelWorkingDirectory.theirCommitId(theirBranchHead).reflect

      val oursAlreadyContainsTheirs = inTopLevelWorkingDirectory
        .firstBranchIsContainedBySecond(
          theirBranchHead,
          ourBranchHead
        )
        .reflect

      val theirsAlreadyContainsOurs = inTopLevelWorkingDirectory
        .firstBranchIsContainedBySecond(
          ourBranchHead,
          theirBranchHead
        )
        .reflect

      if oursAlreadyContainsTheirs
      then
        // Nothing to do, our branch has all their commits already.
        right(successfulMerge)
          .logOperation(
            s"Nothing to do - our branch ${underline(ourBranchHead)} already contains ${underline(theirBranchHead)}."
          )
          .reflect
      else if theirsAlreadyContainsOurs && !noFastForward
      then
        inTopLevelWorkingDirectory
          .fastForwardToTheirs(
            ourBranchHead,
            theirBranchHead
          )
          .reflect
      else // Perform a real merge...
        inTopLevelWorkingDirectory
          .confirmThereAreNoUncommittedChanges(
            ourBranchHead
          )
          .reflect

        val bestAncestorCommitId = inTopLevelWorkingDirectory
          .bestAncestorCommitId(ourBranchHead, theirBranchHead)
          .reflect

        val ourChanges = inTopLevelWorkingDirectory
          .changes(
            ourBranchHead,
            bestAncestorCommitId,
            possessive = "our"
          )
          .reflect

        val theirChanges = inTopLevelWorkingDirectory
          .changes(
            theirBranchHead,
            bestAncestorCommitId,
            possessive = "their"
          )
          .reflect

        val mergeInputs = inTopLevelWorkingDirectory
          .mergeInputsOf(
            bestAncestorCommitId,
            ourBranchHead,
            theirBranchHead
          )(ourChanges, theirChanges)
          .reflect

        inTopLevelWorkingDirectory
          .mergeWithRollback(
            bestAncestorCommitId,
            ourBranchHead,
            theirBranchHead,
            noCommit,
            noFastForward,
            configuration,
            minimumMoveSize,
            report,
            diagramCapabilities =
              if noDiagram then None else terminalCapabilities,
            diagramStyle = diagramStyle
          )(mergeInputs)
          .reflect
      end if
    }

    val (log, exitCode) = workflow
      .foldF(
        errorMessage =>
          for _ <- WriterT.tell(List(Left(errorMessage)))
          yield error,
        WriterT.value
      )
      .run
      .unsafeRunSync()

    log.foreach {
      case Left(errorMessage)      => Console.err.println(errorMessage)
      case Right(operationMessage) => Console.println(operationMessage)
    }

    exitCode
  end mergeTheirBranch

  private def right[Payload](payload: Payload): Workflow[Payload] =
    EitherT.rightT[WorkflowLogWriter, String @@ Tags.ErrorMessage](payload)

  private def underline(anything: Any): Str =
    fansi.Underlined.On(anything.toString)

  extension [Payload](fallible: IO[Payload])
    private def labelExceptionWith(errorMessage: String): Workflow[Payload] =
      // Welcome to Mount Cats: have you got your high-altitude gear ready...
      EitherT
        .liftAttemptK[WorkflowLogWriter, Throwable]
        .apply(WriterT.liftF(fallible))
        .leftSemiflatMap /*A mislaid, compromised and misspelt totem of being from the North of England, perchance?*/ (
          exception =>
            WriterT.liftF(IO {
              // ... I think I can see the summit now ...
              logger.error(errorMessage, exception)
            })
        )
        .leftMap(_ => errorMessage.taggedWith[Tags.ErrorMessage])
      // ...did we all get back down alright?
  end extension

  extension [Payload](workflow: Workflow[Payload])
    private def logOperation(message: String): Workflow[Payload] =
      workflow.semiflatTap(_ => WriterT.tell(List(Right(message))))
  end extension

  extension (content: String @@ Tags.Content)
    private def asTokens: Vector[Token] = tokens(content).get
  end extension

  private def left[Payload](errorMessage: String): Workflow[Payload] =
    EitherT.leftT[WorkflowLogWriter, Payload](
      errorMessage.taggedWith[Tags.ErrorMessage]
    )

  private def temporaryFile(
      suffix: String,
      content: String @@ Tags.Content
  ): Workflow[Path] =
    IO {
      os.temp(
        contents = content,
        prefix = "kinetic-merge-",
        suffix = ".base",
        deleteOnExit = true
      )
    }.labelExceptionWith(
      s"Unexpected error: could not create temporary file."
    )

  case class ApplicationRequest(
      theirBranchHead: String @@ Main.Tags.CommitOrBranchName,
      noCommit: Boolean,
      noFastForward: Boolean,
      noProgressBar: Boolean,
      noDiagram: Boolean,
      diagramStyle: DiagramStyle,
      report: Boolean,
      minimumMatchSize: Int,
      minimumMoveSize: Int,
      thresholdSizeFractionForMatching: Double,
      minimumAmbiguousMatchSize: Int,
      ambiguousMatchesThreshold: Int
  )

  enum Change:
    case Modification(
        mode: String @@ Tags.Mode,
        blobId: String @@ Tags.BlobId,
        content: Option[String @@ Tags.Content]
    )
    case Addition(
        mode: String @@ Tags.Mode,
        blobId: String @@ Tags.BlobId,
        content: Option[String @@ Tags.Content]
    )
    case Deletion(binaryContentDeleted: Boolean)
  end Change

  enum MergeInput:
    case JustOurModification(
        ourModification: Change.Modification,
        bestAncestorCommitIdMode: String @@ Tags.Mode,
        bestAncestorCommitIdContent: Option[String @@ Tags.Content]
    )
    case JustTheirModification(
        theirModification: Change.Modification,
        bestAncestorCommitIdMode: String @@ Tags.Mode,
        bestAncestorCommitIdContent: Option[String @@ Tags.Content]
    )
    case JustOurAddition(ourAddition: Change.Addition)
    case JustTheirAddition(theirAddition: Change.Addition)
    case JustOurDeletion(
        bestAncestorCommitIdContent: Option[String @@ Tags.Content]
    )
    case JustTheirDeletion(
        bestAncestorCommitIdContent: Option[String @@ Tags.Content]
    )
    case OurModificationAndTheirDeletion(
        ourModification: Change.Modification,
        bestAncestorCommitIdMode: String @@ Tags.Mode,
        bestAncestorCommitIdBlobId: String @@ Tags.BlobId,
        bestAncestorCommitIdContent: Option[String @@ Tags.Content]
    )
    case TheirModificationAndOurDeletion(
        theirModification: Change.Modification,
        bestAncestorCommitIdMode: String @@ Tags.Mode,
        bestAncestorCommitIdBlobId: String @@ Tags.BlobId,
        bestAncestorCommitIdContent: Option[String @@ Tags.Content]
    )
    case BothContributeAnAddition(
        ourAddition: Change.Addition,
        theirAddition: Change.Addition,
        mergedFileMode: String @@ Tags.Mode
    )
    case BothContributeAModification(
        ourModification: Change.Modification,
        theirModification: Change.Modification,
        bestAncestorCommitIdMode: String @@ Tags.Mode,
        bestAncestorCommitIdBlobId: String @@ Tags.BlobId,
        bestAncestorCommitIdContent: Option[String @@ Tags.Content],
        mergedFileMode: String @@ Tags.Mode
    )
    case BothContributeADeletion(
        bestAncestorCommitIdContent: Option[String @@ Tags.Content]
    )
  end MergeInput

  private case class EarlyTermination(exitCode: Int @@ Tags.ExitCode)
      extends RuntimeException

  private case class InWorkingDirectory(
      workingDirectory: Path
  ):
    private val numberOfDigitsForShortFormOfCommitId = 8

    def ourBranchHead(): Workflow[String @@ Main.Tags.CommitOrBranchName] =
      IO {
        val branchName = os
          .proc("git", "branch", "--show-current")
          .call(workingDirectory)
          .out
          .text()
          .strip()
          .taggedWith[Tags.CommitOrBranchName]

        if branchName.nonEmpty then branchName
        else
          // Handle a detached commit.
          os.proc("git", "rev-parse", "HEAD")
            .call(workingDirectory)
            .out
            .text()
            .strip()
            .taggedWith[Tags.CommitOrBranchName]
        end if
      }.labelExceptionWith(errorMessage =
        s"Could not determine a branch name or commit id for our branch head."
      )

    def firstBranchIsContainedBySecond(
        firstBranchHead: String @@ Tags.CommitOrBranchName,
        secondBranchHead: String @@ Tags.CommitOrBranchName
    ): Workflow[Boolean] =
      IO {
        os.proc(
          "git",
          "merge-base",
          "--is-ancestor",
          firstBranchHead,
          secondBranchHead
        ).call(workingDirectory, check = false)
          .exitCode
      }.labelExceptionWith(errorMessage =
        s"Unexpected error: could not determine whether branch ${underline(firstBranchHead)} is an ancestor of branch ${underline(secondBranchHead)}."
      ).map(0 == _)

    def fastForwardToTheirs(
        ourBranchHead: String @@ Main.Tags.CommitOrBranchName,
        theirBranchHead: String @@ Main.Tags.CommitOrBranchName
    ): Workflow[Int @@ Main.Tags.ExitCode] =
      IO {
        os.proc("git", "reset", "--hard", theirBranchHead)
          .call(workingDirectory): Unit
        successfulMerge
      }
        .labelExceptionWith(errorMessage =
          s"Unexpected error: could not fast-forward our branch ${underline(ourBranchHead)} to their branch ${underline(theirBranchHead)}."
        )
        .logOperation(
          s"Fast forward our branch ${underline(ourBranchHead)} to their branch ${underline(theirBranchHead)}."
        )

    def confirmThereAreNoUncommittedChanges(
        ourBranchHead: String @@ Main.Tags.CommitOrBranchName
    ): Workflow[Unit] =
      IO {
        val _ = os
          .proc("git", "diff-index", "--exit-code", ourBranchHead)
          .call(workingDirectory)
      }
        .labelExceptionWith(errorMessage =
          "There are uncommitted changes prior to commencing the merge."
        )

    def bestAncestorCommitId(
        ourBranchHead: String @@ Main.Tags.CommitOrBranchName,
        theirBranchHead: String @@ Main.Tags.CommitOrBranchName
    ): Workflow[String @@ Main.Tags.CommitOrBranchName] =
      IO {
        os.proc("git", "merge-base", ourBranchHead, theirBranchHead)
          .call(workingDirectory)
          .out
          .text()
          .strip()
          .taggedWith[Tags.CommitOrBranchName]
      }.labelExceptionWith(errorMessage =
        s"Could not determine a best ancestor commit between our branch ${underline(ourBranchHead)} and their branch ${underline(theirBranchHead)}."
      )

    def changes(
        branchOrCommit: String @@ Main.Tags.CommitOrBranchName,
        bestAncestorCommitId: String @@ Main.Tags.CommitOrBranchName,
        possessive: String
    ): Workflow[Map[Path, Change]] =
      reify {
        val statusLines = IO {
          os.proc(
            "git",
            "diff",
            "--no-renames",
            "--name-status",
            bestAncestorCommitId,
            branchOrCommit
          ).call(workingDirectory)
            .out
            .lines()
        }.labelExceptionWith(errorMessage =
          s"Could not determine status for changes made on $possessive branch ${underline(branchOrCommit)} since ancestor commit ${underline(bestAncestorCommitId)}."
        ).reflect

        val binaryFiles =
          IO {
            // NOTE: this is imprecise for *modified* files, as we don't know
            // modified into a binary file or started out as and remains binary.
            // To some extent we muddle through this where two changes from our
            // or their branch can be combined to pin down whether the *base*
            // file is textual, but otherwise it is possible for either our or
            // their file to be considered binary when it is textual.
            os.proc(
              "git",
              "diff",
              "--no-renames",
              "--numstat",
              bestAncestorCommitId,
              branchOrCommit
            ).call(workingDirectory)
              .out
              .lines()
              .collect {
                _.split(whitespaceRun) match
                  case Array("-", "-", file) =>
                    workingDirectory / RelPath(file)
              }
              .toSet
          }.labelExceptionWith(errorMessage =
            s"Could not determine if binary content was involved for changes made on $possessive branch ${underline(branchOrCommit)} since ancestor commit ${underline(bestAncestorCommitId)}."
          ).reflect

        statusLines
          .traverse(pathChangeFor(branchOrCommit)(_, binaryFiles.contains))
          .map(_.toMap)
          .reflect
      }
    end changes

    private def pathChangeFor(
        commitIdOrBranchName: String @@ Tags.CommitOrBranchName
    )(
        line: String,
        binaryContentInvolvedFor: Path => Boolean
    ): Workflow[(Path, Change)] =
      IO {
        line.split(whitespaceRun) match
          case Array("M", changedFile) =>
            val path = workingDirectory / RelPath(changedFile)
            path -> blobFor(commitIdOrBranchName)(
              path
            ).flatMap { case (mode, blobId) =>
              Option
                .unless(binaryContentInvolvedFor(path))(
                  contentFor(commitIdOrBranchName, path)(blobId)
                )
                .sequence
                .map(Change.Modification(mode, blobId, _))
            }
          case Array("A", addedFile) =>
            val path = workingDirectory / RelPath(addedFile)
            path -> blobFor(commitIdOrBranchName)(
              path
            ).flatMap { case (mode, blobId) =>
              Option
                .unless(binaryContentInvolvedFor(path))(
                  contentFor(commitIdOrBranchName, path)(blobId)
                )
                .sequence
                .map(Change.Addition(mode, blobId, _))
            }
          case Array("D", deletedFile) =>
            val path = workingDirectory / RelPath(deletedFile)
            path -> right(
              Change.Deletion(binaryContentInvolvedFor(path))
            )
        end match
      }.labelExceptionWith(errorMessage =
        s"Unexpected error - can't parse changes reported by Git ${underline(line)}."
      ).flatMap { case (path, changed) => changed.map(path -> _) }

    def mergeInputsOf(
        bestAncestorCommitId: String @@ Tags.CommitOrBranchName,
        ourBranchHead: String @@ Tags.CommitOrBranchName,
        theirBranchHead: String @@ Tags.CommitOrBranchName
    )(
        ourChanges: Map[Path, Change],
        theirChanges: Map[Path, Change]
    ): Workflow[List[(Path, MergeInput)]] =

      val outerJoin = ourChanges.mergeByKey(theirChanges)

      outerJoin.toList
        .traverse {
          case (path, (None, None)) =>
            throw IllegalStateException(s"Neither side present for path $path")

          case (
                path,
                (
                  Some(_: Change.Addition),
                  Some(_: Change.Deletion | _: Change.Modification)
                )
              ) =>
            left(
              s"Unexpected error: file ${underline(path)} has been added on our branch ${underline(ourBranchHead)} and either deleted or modified on their branch ${underline(theirBranchHead)}."
            )

          case (
                path,
                (
                  Some(_: Change.Deletion | _: Change.Modification),
                  Some(_: Change.Addition)
                )
              ) =>
            left(
              s"Unexpected error: file ${underline(path)} has been either deleted or modified on our branch ${underline(ourBranchHead)} and added on their branch ${underline(theirBranchHead)}."
            )

          case (
                path,
                (Some(ourModification: Change.Modification), None)
              ) =>
            reify {
              val (
                bestAncestorCommitIdMode,
                bestAncestorCommitIdBlobId
              ) = blobFor(bestAncestorCommitId)(path).reflect
              val bestAncestorCommitIdContent = ourModification.content
                .as(
                  contentFor(bestAncestorCommitId, path)(
                    bestAncestorCommitIdBlobId
                  )
                )
                .sequence
                .reflect
              path -> JustOurModification(
                ourModification,
                bestAncestorCommitIdMode,
                bestAncestorCommitIdContent
              )
            }

          case (
                path,
                (None, Some(theirModification: Change.Modification))
              ) =>
            reify {
              val (
                bestAncestorCommitIdMode,
                bestAncestorCommitIdBlobId
              ) = blobFor(bestAncestorCommitId)(path).reflect
              val bestAncestorCommitIdContent = theirModification.content
                .as(
                  contentFor(bestAncestorCommitId, path)(
                    bestAncestorCommitIdBlobId
                  )
                )
                .sequence
                .reflect
              path -> JustTheirModification(
                theirModification,
                bestAncestorCommitIdMode,
                bestAncestorCommitIdContent
              )
            }

          case (
                path,
                (Some(ourAddition: Change.Addition), None)
              ) =>
            right(path -> JustOurAddition(ourAddition))

          case (
                path,
                (None, Some(theirAddition: Change.Addition))
              ) =>
            right(path -> JustTheirAddition(theirAddition))

          case (
                path,
                (Some(Change.Deletion(binaryContentDeleted)), None)
              ) =>
            reify {
              val (
                _,
                bestAncestorCommitIdBlobId
              ) = blobFor(bestAncestorCommitId)(path).reflect
              val bestAncestorCommitIdContent = Option
                .unless(binaryContentDeleted)(
                  contentFor(bestAncestorCommitId, path)(
                    bestAncestorCommitIdBlobId
                  )
                )
                .sequence
                .reflect
              path -> JustOurDeletion(bestAncestorCommitIdContent)
            }

          case (
                path,
                (None, Some(Change.Deletion(binaryContentDeleted)))
              ) =>
            reify {
              val (
                _,
                bestAncestorCommitIdBlobId
              ) = blobFor(bestAncestorCommitId)(path).reflect
              val bestAncestorCommitIdContent = Option
                .unless(binaryContentDeleted)(
                  contentFor(bestAncestorCommitId, path)(
                    bestAncestorCommitIdBlobId
                  )
                )
                .sequence
                .reflect
              path -> JustTheirDeletion(bestAncestorCommitIdContent)
            }

          case (
                path,
                (
                  Some(ourModification: Change.Modification),
                  Some(Change.Deletion(binaryContentDeleted))
                )
              ) =>
            reify {
              val (
                bestAncestorCommitIdMode,
                bestAncestorCommitIdBlobId
              ) = blobFor(bestAncestorCommitId)(path).reflect
              val bestAncestorCommitIdContent = Option
                .unless(binaryContentDeleted)(
                  contentFor(bestAncestorCommitId, path)(
                    bestAncestorCommitIdBlobId
                  )
                )
                .sequence
                .reflect
              path -> OurModificationAndTheirDeletion(
                ourModification,
                bestAncestorCommitIdMode,
                bestAncestorCommitIdBlobId,
                bestAncestorCommitIdContent
              )
            }

          case (
                path,
                (
                  Some(Change.Deletion(binaryContentDeleted)),
                  Some(theirModification: Change.Modification)
                )
              ) =>
            reify {
              val (
                bestAncestorCommitIdMode,
                bestAncestorCommitIdBlobId
              ) = blobFor(bestAncestorCommitId)(path).reflect
              val bestAncestorCommitIdContent = Option
                .unless(binaryContentDeleted)(
                  contentFor(bestAncestorCommitId, path)(
                    bestAncestorCommitIdBlobId
                  )
                )
                .sequence
                .reflect
              path -> TheirModificationAndOurDeletion(
                theirModification,
                bestAncestorCommitIdMode,
                bestAncestorCommitIdBlobId,
                bestAncestorCommitIdContent
              )
            }

          case (
                path,
                (
                  Some(ourAddition: Change.Addition),
                  Some(theirAddition: Change.Addition)
                )
              ) =>
            reify {
              val mergedFileMode =
                if ourAddition.mode == theirAddition.mode then ourAddition.mode
                else
                  left(
                    s"Conflicting file modes for file ${underline(path)}; on our branch head ${underline(ourAddition.mode)} and on their branch head ${underline(theirAddition.mode)}."
                  ).reflect
              path -> BothContributeAnAddition(
                ourAddition,
                theirAddition,
                mergedFileMode
              )
            }

          case (
                path,
                (
                  Some(ourModification: Change.Modification),
                  Some(theirModification: Change.Modification)
                )
              ) =>
            reify {
              val (
                bestAncestorCommitIdMode,
                bestAncestorCommitIdBlobId
              ) = blobFor(bestAncestorCommitId)(path).reflect
              val bestAncestorCommitIdContent =
                (ourModification.content orElse theirModification.content)
                  .as(
                    contentFor(bestAncestorCommitId, path)(
                      bestAncestorCommitIdBlobId
                    )
                  )
                  .sequence
                  .reflect
              val mergedFileMode =
                if bestAncestorCommitIdMode == ourModification.mode then
                  theirModification.mode
                else if bestAncestorCommitIdMode == theirModification.mode then
                  ourModification.mode
                else if ourModification.mode == theirModification.mode then
                  ourModification.mode
                else
                  left(
                    s"Conflicting file modes for file ${underline(path)}; on best ancestor commit ${underline(bestAncestorCommitIdMode)}, on our branch head ${underline(ourModification.mode)} and on their branch head ${underline(theirModification.mode)}."
                  ).reflect
              path -> BothContributeAModification(
                ourModification,
                theirModification,
                bestAncestorCommitIdMode,
                bestAncestorCommitIdBlobId,
                bestAncestorCommitIdContent,
                mergedFileMode
              )
            }

          case (
                path,
                (
                  Some(Change.Deletion(binaryContentDeletedOnLeft)),
                  Some(Change.Deletion(binaryContentDeletedOnRight))
                )
              ) =>
            reify {
              val (
                _,
                bestAncestorCommitIdBlobId
              ) = blobFor(bestAncestorCommitId)(path).reflect
              if binaryContentDeletedOnLeft != binaryContentDeletedOnRight then
                def description(isBinary: Boolean) =
                  if isBinary then "binary" else "text"

                left(
                  s"Unexpected error: file ${underline(path)} is deleted on both our branch and their branch, " +
                    s"but our branch thinks the original is ${description(binaryContentDeletedOnLeft)} " +
                    s"and their branch thinks the original is ${description(binaryContentDeletedOnRight)}."
                ).reflect
              end if
              val bestAncestorCommitIdContent = Option
                .unless(binaryContentDeletedOnLeft)(
                  contentFor(bestAncestorCommitId, path)(
                    bestAncestorCommitIdBlobId
                  )
                )
                .sequence
                .reflect
              path -> BothContributeADeletion(bestAncestorCommitIdContent)
            }
        }
    end mergeInputsOf

    private def contentFor(
        commitIdOrBranchName: String @@ Tags.CommitOrBranchName,
        path: Path
    )(
        blobId: String @@ Tags.BlobId
    ): Workflow[String @@ Tags.Content] =
      IO {
        os
          .proc("git", "cat-file", "blob", blobId)
          .call(workingDirectory)
          .out
          .text()
          .taggedWith[Tags.Content]
      }.labelExceptionWith(
        s"Unexpected error - can't retrieve content for path ${underline(path)} in commit or branch ${underline(commitIdOrBranchName)} using blob id: ${underline(blobId)}."
      )
    end contentFor

    private def blobFor(
        commitIdOrBranchName: String @@ Tags.CommitOrBranchName
    )(
        path: Path
    ): Workflow[
      (String @@ Tags.Mode, String @@ Tags.BlobId)
    ] =
      reify {
        val Array(mode, entryType, entryId, _) = IO {
          val line = os
            .proc("git", "ls-tree", commitIdOrBranchName, path)
            .call(workingDirectory)
            .out
            .text()

          line.split(whitespaceRun)
        }.labelExceptionWith(errorMessage =
          s"Unexpected error - can't determine blob id for path ${underline(path)} in commit or branch ${underline(commitIdOrBranchName)}."
        ).reflect

        entryType match
          case "blob"   =>
          case "commit" =>
            left(
              s"Submodule changes not supported: encountered a submodule commit when trying to retrieve blob for path ${underline(path)} in commit or branch ${underline(commitIdOrBranchName)}, the commit id is: ${underline(entryId)}."
            ).reflect
          case _ =>
            left(
              s"Unexpected error - Git reports an unsupported type ${underline(entryType)} when trying to retrieve blob for path ${underline(path)} in commit or branch ${underline(commitIdOrBranchName)}, the id is: ${underline(entryId)}."
            ).reflect
        end match

        (
          mode.taggedWith[Tags.Mode],
          entryId.taggedWith[Tags.BlobId]
        )
      }
    end blobFor

    def mergeWithRollback(
        bestAncestorCommitId: String @@ Tags.CommitOrBranchName,
        ourBranchHead: String @@ Tags.CommitOrBranchName,
        theirBranchHead: String @@ Tags.CommitOrBranchName,
        noCommit: Boolean,
        noFastForward: Boolean,
        configuration: Configuration,
        minimumMoveSize: Int,
        report: Boolean = false,
        diagramCapabilities: Option[TerminalCapabilities] = None,
        diagramStyle: DiagramStyle = DiagramStyle.Auto
    )(mergeInputs: List[(Path, MergeInput)]): Workflow[Int @@ Tags.ExitCode] =
      val workflow = reify {
        val mergeOutcome = indexUpdates(
          bestAncestorCommitId,
          ourBranchHead,
          theirBranchHead,
          configuration,
          minimumMoveSize,
          report,
          diagramCapabilities,
          diagramStyle
        )(mergeInputs).reflect

        val commitMessage =
          // No underlining here, please...
          s"Merge from $theirBranchHead into $ourBranchHead."

        if mergeOutcome.goodForAMergeCommit && !noCommit then
          val treeId = IO {
            os.proc("git", "write-tree")
              .call(workingDirectory)
              .out
              .text()
              .strip()
          }.labelExceptionWith(errorMessage =
            s"Unexpected error: could not write a tree object from the index."
          ).reflect
          val commitId = IO {
            os.proc(
              "git",
              "commit-tree",
              "-p",
              ourBranchHead,
              "-p",
              theirBranchHead,
              "-m",
              s"'$commitMessage'",
              treeId
            ).call(workingDirectory)
              .out
              .text()
              .strip()
          }.labelExceptionWith(errorMessage =
            s"Unexpected error: could not create a commit from tree object ${underline(treeId)}"
          ).reflect
          IO {
            os.proc("git", "reset", "--soft", commitId)
              .call(workingDirectory)
              .out
              .text()
          }.labelExceptionWith(errorMessage =
            s"Unexpected error: could not advance branch ${underline(ourBranchHead)} to commit ${underline(commitId)}."
          ).reflect
          right(())
            .logOperation(
              s"Successful merge, made a new commit ${underline(commitId)}."
            )
            .reflect
          successfulMerge
        else
          val gitDir = IO {
            os.proc("git", "rev-parse", "--absolute-git-dir")
              .call(workingDirectory)
              .out
              .text()
              .strip()
          }.labelExceptionWith(errorMessage =
            "Could not determine location of `GIT_DIR`."
          ).reflect
          val gitDirPath = IO {
            Path(gitDir)
          }.labelExceptionWith(errorMessage =
            s"Unexpected error: `GIT_DIR` reported by Git ${underline(gitDir)} is not a valid path."
          ).reflect
          val theirCommitIdVal = theirCommitId(theirBranchHead).reflect
          IO {
            os.write.over(gitDirPath / "MERGE_HEAD", theirCommitIdVal)
          }.labelExceptionWith(errorMessage =
            s"Unexpected error: could not write `MERGE_HEAD` to reference their branch ${underline(theirBranchHead)}."
          ).reflect
          val mergeMode = if noFastForward then "no-ff" else ""
          IO {
            os.write.over(gitDirPath / "MERGE_MODE", mergeMode)
          }.labelExceptionWith(errorMessage =
            s"Unexpected error: could not write `MERGE_MODE` to propagate the merge mode ${underline(mergeMode)}."
          ).reflect
          IO {
            os.write.over(gitDirPath / "MERGE_MSG", commitMessage)
          }.labelExceptionWith(errorMessage =
            s"Unexpected error: could not write `MERGE_MSG` to prepare the commit message ${underline(commitMessage)}."
          ).reflect
          right(())
            .logOperation(
              if mergeOutcome.goodForAMergeCommit then
                "Successful merge, leaving merged changes in the index for review..."
              else
                (mergeOutcome.hasConflicts, mergeOutcome.hasConvergences) match
                  case (true, true) =>
                    "Merge conflicts and converging moves found, handing over for manual resolution..."
                  case (true, false) =>
                    "Merge conflicts found, handing over for manual resolution..."
                  case (false, true) =>
                    "Converging moves found, handing over for manual resolution..."
                  case (false, false) =>
                    "Successful merge, leaving merged changes in the index for review..."
            )
            .reflect
          conflictedMerge
        end if
      }

      val workflowWithWorkaround = reify {
        val payload = workflow.reflect
        IO {
          // Do this to work around the issue mentioned here:
          // https://stackoverflow.com/questions/51146392/cannot-git-merge-abort-until-git-status,
          // this has been observed when `git merge-file` successfully writes
          // a non-conflicted file after Kinetic Merge has reported a conflict
          // for that file.
          os.proc("git", "status")
            .call(workingDirectory)
        }.labelExceptionWith(errorMessage =
          s"Unexpected error: could not check the status of the working tree."
        ).reflect
        payload
      }

      // NASTY HACK: hokey cleanup, need to think about the best approach...
      workflowWithWorkaround.leftMap(label =>
        try os.proc("git", "reset", "--hard").call(workingDirectory)
        catch
          case exception =>
            println(s"Failed to rollback changes after unexpected error.")
        end try

        label
      )
    end mergeWithRollback

    def theirCommitId(
        theirBranchHead: String @@ Main.Tags.CommitOrBranchName
    ): Workflow[String @@ Tags.CommitOrBranchName] =
      IO {
        os.proc(
          "git",
          "rev-parse",
          "--verify",
          "--end-of-options",
          theirBranchHead
        ).call(workingDirectory)
          .out
          .text()
          .taggedWith[Tags.CommitOrBranchName]
      }.labelExceptionWith(errorMessage =
        s"Ref ${underline(theirBranchHead)} is not a valid branch or commit."
      )

    private def indexUpdates(
        bestAncestorCommitId: String @@ Tags.CommitOrBranchName,
        ourBranchHead: String @@ Tags.CommitOrBranchName,
        theirBranchHead: String @@ Tags.CommitOrBranchName,
        configuration: Configuration,
        minimumMoveSize: Int,
        report: Boolean,
        diagramCapabilities: Option[TerminalCapabilities],
        diagramStyle: DiagramStyle
    )(
        mergeInputs: List[(Path, MergeInput)]
    ): Workflow[MergeOutcome] =
      given Order[Token] with
        override def compare(x: Token, y: Token): Int =
          Token.comparison(x, y)
        override def eqv(x: Token, y: Token): Boolean =
          Token.equality(x, y)
      end given
      given Funnel[Token] = Token.funnel(_, _)
      given HashFunction  = Hashing.murmur3_32_fixed()

      enum PresentInMergeOutcome:
        case Added
        case Modified
      end PresentInMergeOutcome

      val (
        baseContentsByPath,
        leftContentsByPath,
        rightContentsByPath,
        newOrModifiedPathsOnLeftOrRight
      ) =
        mergeInputs.foldLeft(
          (
            Map.empty[Path, IndexedSeq[Token]],
            Map.empty[Path, IndexedSeq[Token]],
            Map.empty[Path, IndexedSeq[Token]],
            Map.empty[Path, PresentInMergeOutcome]
          )
        ) {
          case (
                passThrough @ (
                  baseContentsByPath,
                  leftContentsByPath,
                  rightContentsByPath,
                  newOrModifiedPathsOnLeftOrRight
                ),
                (path, mergeInput)
              ) =>
            mergeInput match
              case JustOurModification(
                    ourModification,
                    _,
                    bestAncestorCommitIdContent
                  ) =>
                (bestAncestorCommitIdContent, ourModification.content) match
                  case (Some(baseContent), Some(ourContent)) =>
                    val baseContentTokens = baseContent.asTokens

                    (
                      baseContentsByPath + (path  -> baseContentTokens),
                      leftContentsByPath + (path  -> ourContent.asTokens),
                      rightContentsByPath + (path -> baseContentTokens),
                      newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                    )
                  case _ => passThrough

              case JustTheirModification(
                    theirModification,
                    _,
                    bestAncestorCommitIdContent
                  ) =>
                (bestAncestorCommitIdContent, theirModification.content) match
                  case (Some(baseContent), Some(theirContent)) =>
                    val baseContentTokens = baseContent.asTokens

                    (
                      baseContentsByPath + (path  -> baseContentTokens),
                      leftContentsByPath + (path  -> baseContentTokens),
                      rightContentsByPath + (path -> theirContent.asTokens),
                      newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                    )
                  case _ => passThrough

              case JustOurAddition(ourAddition) =>
                ourAddition.content.fold(ifEmpty = passThrough)(ourContent =>
                  (
                    baseContentsByPath,
                    leftContentsByPath + (path -> ourContent.asTokens),
                    rightContentsByPath,
                    newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Added)
                  )
                )

              case JustTheirAddition(theirAddition) =>
                theirAddition.content.fold(ifEmpty = passThrough)(
                  theirContent =>
                    (
                      baseContentsByPath,
                      leftContentsByPath,
                      rightContentsByPath + (path -> theirContent.asTokens),
                      newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Added)
                    )
                )

              case JustOurDeletion(bestAncestorCommitIdContent) =>
                bestAncestorCommitIdContent.fold(ifEmpty = passThrough) {
                  baseContent =>
                    val baseContentTokens = baseContent.asTokens

                    (
                      baseContentsByPath + (path -> baseContentTokens),
                      leftContentsByPath,
                      rightContentsByPath + (path -> baseContentTokens),
                      newOrModifiedPathsOnLeftOrRight
                    )
                }

              case JustTheirDeletion(bestAncestorCommitIdContent) =>
                bestAncestorCommitIdContent.fold(ifEmpty = passThrough) {
                  baseContent =>
                    val baseContentTokens = baseContent.asTokens

                    (
                      baseContentsByPath + (path -> baseContentTokens),
                      leftContentsByPath + (path -> baseContentTokens),
                      rightContentsByPath,
                      newOrModifiedPathsOnLeftOrRight
                    )
                }

              case OurModificationAndTheirDeletion(
                    ourModification,
                    _,
                    _,
                    bestAncestorCommitIdContent
                  ) =>
                (
                  bestAncestorCommitIdContent.fold(ifEmpty =
                    baseContentsByPath
                  )(baseContent =>
                    baseContentsByPath + (path -> baseContent.asTokens)
                  ),
                  ourModification.content.fold(ifEmpty = leftContentsByPath)(
                    ourContent =>
                      leftContentsByPath + (path -> ourContent.asTokens)
                  ),
                  rightContentsByPath,
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                )

              case TheirModificationAndOurDeletion(
                    theirModification,
                    _,
                    _,
                    bestAncestorCommitIdContent
                  ) =>
                (
                  bestAncestorCommitIdContent.fold(ifEmpty =
                    baseContentsByPath
                  )(baseContent =>
                    baseContentsByPath + (path -> baseContent.asTokens)
                  ),
                  leftContentsByPath,
                  theirModification.content.fold(ifEmpty = rightContentsByPath)(
                    theirContent =>
                      rightContentsByPath + (path -> theirContent.asTokens)
                  ),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                )

              case BothContributeAnAddition(
                    ourAddition,
                    theirAddition,
                    _
                  ) =>
                (
                  baseContentsByPath,
                  ourAddition.content.fold(ifEmpty = leftContentsByPath)(
                    ourContent =>
                      leftContentsByPath + (path -> ourContent.asTokens)
                  ),
                  theirAddition.content.fold(ifEmpty = rightContentsByPath)(
                    theirContent =>
                      rightContentsByPath + (path -> theirContent.asTokens)
                  ),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Added)
                )

              case BothContributeAModification(
                    ourModification,
                    theirModification,
                    _,
                    _,
                    bestAncestorCommitIdContent,
                    _
                  ) =>
                (
                  bestAncestorCommitIdContent.fold(ifEmpty =
                    baseContentsByPath
                  )(baseContent =>
                    baseContentsByPath + (path -> baseContent.asTokens)
                  ),
                  ourModification.content.fold(ifEmpty = leftContentsByPath)(
                    ourContent =>
                      leftContentsByPath + (path -> ourContent.asTokens)
                  ),
                  theirModification.content.fold(ifEmpty = rightContentsByPath)(
                    theirContent =>
                      rightContentsByPath + (path -> theirContent.asTokens)
                  ),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                )

              case BothContributeADeletion(bestAncestorCommitIdContent) =>
                bestAncestorCommitIdContent.fold(ifEmpty = passThrough)(
                  baseContent =>
                    (
                      baseContentsByPath + (path -> baseContent.asTokens),
                      leftContentsByPath,
                      rightContentsByPath,
                      newOrModifiedPathsOnLeftOrRight
                    )
                )
        }

      val baseSources = MappedContentSourcesOfTokens(
        baseContentsByPath,
        label =
          s"BASE: ${bestAncestorCommitId.take(numberOfDigitsForShortFormOfCommitId)}"
      )

      val leftSources = MappedContentSourcesOfTokens(
        leftContentsByPath,
        label = s"OURS: $ourBranchHead"
      )

      val rightSources = MappedContentSourcesOfTokens(
        rightContentsByPath,
        label = s"THEIRS: $theirBranchHead"
      )

      case class AccumulatedMergeState(
          hasConflicts: Boolean,
          hasConvergences: Boolean,
          deletedPathsByLeftRenamePath: Map[Path, Path],
          deletedPathsByRightRenamePath: Map[Path, Path],
          conflictingDeletedPathsByLeftRenamePath: Map[Path, Path],
          conflictingDeletedPathsByRightRenamePath: Map[Path, Path],
          conflictingAdditionPathsAndTheirResolutions: Map[
            Path,
            (Boolean, Boolean)
          ]
      ):
        def mergeOutcome: MergeOutcome =
          MergeOutcome(
            hasConflicts = hasConflicts,
            hasConvergences = hasConvergences
          )

        // NOTE: no need to yield an updated `AccumulatedMergeState` with
        // `hasConflicts` as true - this is done upstream already.
        def reportConflictingAdditionsTakingRenamesIntoAccount: Workflow[Unit] =
          conflictingAdditionPathsAndTheirResolutions.toSeq
            .traverse_ {
              case (path, (lastMinuteResolution, pathHasConvergences)) =>
                val prefix =
                  if pathHasConvergences then "Conflict and convergence"
                  else "Conflict"
                val suffix =
                  if pathHasConvergences then
                    ", with converging moves requiring manual resolution"
                  else lastMinuteResolutionNotes(lastMinuteResolution)

                (
                  deletedPathsByLeftRenamePath
                    .get(path)
                    .orElse(conflictingDeletedPathsByLeftRenamePath.get(path)),
                  deletedPathsByRightRenamePath
                    .get(path)
                    .orElse(conflictingDeletedPathsByRightRenamePath.get(path))
                ) match
                  case (None, None) =>
                    right(()).logOperation(
                      s"$prefix - file ${underline(path)} was added on our branch ${underline(ourBranchHead)} and added on their branch ${underline(theirBranchHead)}$suffix."
                    )
                  case (Some(originalPathRenamedOnTheLeft), None) =>
                    right(()).logOperation(
                      s"$prefix - file ${underline(path)} is a rename on our branch ${underline(ourBranchHead)} of ${underline(originalPathRenamedOnTheLeft)} and added on their branch ${underline(theirBranchHead)}$suffix."
                    )
                  case (None, Some(originalPathRenamedOnTheRight)) =>
                    right(()).logOperation(
                      s"$prefix - file ${underline(path)} was added on our branch ${underline(ourBranchHead)} and is a rename on their branch ${underline(theirBranchHead)} of ${underline(originalPathRenamedOnTheRight)}$suffix."
                    )
                  case (
                        Some(originalPathRenamedOnTheLeft),
                        Some(originalPathRenamedOnTheRight)
                      ) =>
                    right(()).logOperation(
                      s"$prefix - file ${underline(path)} is a rename on our branch ${underline(ourBranchHead)} of ${underline(originalPathRenamedOnTheLeft)} and is a rename on their branch ${underline(theirBranchHead)} of ${underline(originalPathRenamedOnTheRight)}$suffix."
                    )
                end match
            }

        def reportLeftRenamesConflictingWithRightDeletions
            : Workflow[AccumulatedMergeState] =
          conflictingDeletedPathsByLeftRenamePath.toSeq
            .foldM(this) {
              case (partialResult, (leftRenamedPath, conflictingDeletedPath)) =>
                reify {
                  recordDeletionInIndex(leftRenamedPath).reflect
                  val (mode, blobId) = blobFor(ourBranchHead)(
                    leftRenamedPath
                  ).reflect
                  recordConflictModificationInIndex(ourStageIndex)(
                    ourBranchHead,
                    leftRenamedPath,
                    mode,
                    blobId
                  ).logOperation(
                    s"Conflict - file ${underline(conflictingDeletedPath)} was renamed on our branch ${underline(ourBranchHead)} to ${underline(leftRenamedPath)} and deleted on their branch ${underline(theirBranchHead)}."
                  ).reflect
                  partialResult.copy(hasConflicts = true)
                }
            }

        def reportLeftDeletionsConflictingWithRightRenames
            : Workflow[AccumulatedMergeState] =
          conflictingDeletedPathsByRightRenamePath.toSeq
            .foldM(this) {
              case (
                    partialResult,
                    (rightRenamedPath, conflictingDeletedPath)
                  ) =>
                reify {
                  recordDeletionInIndex(rightRenamedPath).reflect
                  val (mode, blobId) = blobFor(theirBranchHead)(
                    rightRenamedPath
                  ).reflect
                  recordConflictModificationInIndex(theirStageIndex)(
                    theirBranchHead,
                    rightRenamedPath,
                    mode,
                    blobId
                  ).logOperation(
                    s"Conflict - file ${underline(conflictingDeletedPath)} was deleted on our branch ${underline(ourBranchHead)} and renamed on their branch ${underline(theirBranchHead)} to ${underline(rightRenamedPath)}."
                  ).reflect
                  partialResult.copy(hasConflicts = true)
                }
            }
      end AccumulatedMergeState

      object AccumulatedMergeState:
        def initial: AccumulatedMergeState = AccumulatedMergeState(
          hasConflicts = false,
          hasConvergences = false,
          deletedPathsByLeftRenamePath = Map.empty,
          deletedPathsByRightRenamePath = Map.empty,
          conflictingDeletedPathsByLeftRenamePath = Map.empty,
          conflictingDeletedPathsByRightRenamePath = Map.empty,
          conflictingAdditionPathsAndTheirResolutions = Map.empty
        )
      end AccumulatedMergeState

      case class FileRelocationReport(
          description: String,
          leftRenamePaths: Set[Path],
          rightRenamePaths: Set[Path]
      )

      def fileRenamingReportUsing(
          sectionedCode: SectionedCode[Path, Token],
          moveDestinationsReport: MoveDestinationsReport[Section[Token]]
      )(path: Path): Option[FileRelocationReport] =
        val baseSections = sectionedCode.base(path).sections

        val (leftDestinationPaths, baseSectionsMovingLeftToNewFiles) =
          baseSections
            .flatMap(baseSection =>
              moveDestinationsReport.moveDestinationsBySources
                .get(baseSection)
                .map(
                  _.allOnTheLeft
                    .map(leftSources.pathFor)
                    .filter(path != _)
                    .filter(newOrModifiedPathsOnLeftOrRight.contains)
                    .map(_ -> baseSection)
                )
            )
            .flatten
            .unzip match
            case (paths, sections) => paths.toSet -> sections.toSet

        val (rightDestinationPaths, baseSectionsMovingRightToNewFiles) =
          baseSections
            .flatMap(baseSection =>
              moveDestinationsReport.moveDestinationsBySources
                .get(baseSection)
                .map(
                  _.allOnTheRight
                    .map(rightSources.pathFor)
                    .filter(path != _)
                    .filter(newOrModifiedPathsOnLeftOrRight.contains)
                    .map(_ -> baseSection)
                )
            )
            .flatten
            .unzip match
            case (paths, sections) => paths.toSet -> sections.toSet

        val baseSectionsThatHaveMovedToNewFiles =
          baseSectionsMovingLeftToNewFiles union baseSectionsMovingRightToNewFiles

        val totalContentSize = baseSections.map(_.size).sum

        val movedContentSize =
          baseSectionsThatHaveMovedToNewFiles.map(_.size).sum

        val enoughContentHasMovedToConsiderAsRenaming =
          baseSectionsThatHaveMovedToNewFiles.nonEmpty && 2 * movedContentSize >= totalContentSize

        Option.when(enoughContentHasMovedToConsiderAsRenaming) {
          def destinationPathIsForARename(path: Path) =
            PresentInMergeOutcome.Added == newOrModifiedPathsOnLeftOrRight(path)

          val (leftRenamePaths, leftTransplantPaths) =
            leftDestinationPaths.partition(destinationPathIsForARename)

          val (rightRenamePaths, rightTransplantPaths) =
            rightDestinationPaths.partition(destinationPathIsForARename)

          def destinationDetailsFor(
              possessive: String,
              branchHead: String @@ Tags.CommitOrBranchName
          )(
              destinationPaths: Set[Path]
          ): Option[String] = Option.unless(destinationPaths.isEmpty)(
            s"on $possessive branch ${underline(branchHead)} " ++ (if 1 < destinationPaths.size
                                                                   then
                                                                     s"into files ${destinationPaths.map(underline).mkString(", ")}"
                                                                   else
                                                                     s"to file ${underline(destinationPaths.head)}")
          )

          val leftRenamingDetails =
            destinationDetailsFor(possessive = "our", ourBranchHead)(
              leftRenamePaths
            )

          val leftTransplantationDetails =
            destinationDetailsFor(possessive = "our", ourBranchHead)(
              leftTransplantPaths
            )

          val rightRenamingDetails =
            destinationDetailsFor(possessive = "their", theirBranchHead)(
              rightRenamePaths
            )

          val rightTransplantationDetails =
            destinationDetailsFor(possessive = "their", theirBranchHead)(
              rightTransplantPaths
            )

          val description =
            def assembleDetails(action: String)(
                leftDetails: Option[String],
                rightDetails: Option[String]
            ): Option[String] =
              (leftDetails, rightDetails) match
                case (Some(leftDetailPayload), None) =>
                  Some(
                    s"$action $leftDetailPayload"
                  )
                case (None, Some(rightDetailPayload)) =>
                  Some(
                    s"$action $rightDetailPayload"
                  )
                case (Some(leftDetailPayload), Some(rightDetailPayload)) =>
                  Some(
                    s"$action $leftDetailPayload and $rightDetailPayload"
                  )
                case (None, None) => None

            val renamingDescription = assembleDetails(action = "renamed")(
              leftRenamingDetails,
              rightRenamingDetails
            )

            val transplantationDescription =
              assembleDetails(action = "transplanted")(
                leftTransplantationDetails,
                rightTransplantationDetails
              )

            assume(
              renamingDescription.nonEmpty || transplantationDescription.nonEmpty
            )

            ((
              renamingDescription,
              transplantationDescription
            ): @unchecked) match
              case (Some(renaming), Some(transplantation)) =>
                s"File ${underline(path)} was $renaming; it was also $transplantation."
              case (Some(renaming), None) =>
                s"File ${underline(path)} was $renaming."
              case (None, Some(transplantation)) =>
                s"File ${underline(path)} was $transplantation."
            end match
          end description

          FileRelocationReport(
            description,
            leftRenamePaths,
            rightRenamePaths
          )
        }
      end fileRenamingReportUsing

      def lastMinuteResolution(
          path: Path,
          baseFile: Path,
          leftFile: Path,
          rightFile: Path,
          baseLabel: String,
          leftLabel: String,
          rightLabel: String
      ) =
        val exitCode =
          os.proc(
            "git",
            "merge-file",
            "--diff3",
            "-L",
            leftLabel,
            "-L",
            baseLabel,
            "-L",
            rightLabel,
            leftFile,
            baseFile,
            rightFile
          ).call(workingDirectory, check = false)
            .exitCode

        if 0 <= exitCode then right(0 == exitCode)
        else
          left(
            s"Unexpected error: could not generate conflicted file contents on behalf of ${underline(path)} in temporary file ${underline(leftFile)}"
          )
        end if
      end lastMinuteResolution

      def writeConflictedIndexEntriesForModification(
          accumulatedMergeState: AccumulatedMergeState,
          path: Path,
          bestAncestorCommitIdMode: String @@ Tags.Mode,
          mode: String @@ Tags.Mode,
          lastMinuteResolution: Boolean,
          baseBlobId: String @@ Tags.BlobId,
          leftBlobId: String @@ Tags.BlobId,
          rightBlobId: String @@ Tags.BlobId,
          hasConvergences: Boolean = false
      ) = reify {
        recordDeletionInIndex(path).reflect
        recordConflictModificationInIndex(
          stageIndex = bestCommonAncestorStageIndex
        )(
          bestAncestorCommitId,
          path,
          bestAncestorCommitIdMode,
          baseBlobId
        ).reflect
        recordConflictModificationInIndex(
          stageIndex = ourStageIndex
        )(
          ourBranchHead,
          path,
          mode,
          leftBlobId
        ).reflect
        val prefix =
          if hasConvergences then "Conflict and convergence" else "Conflict"
        val suffix =
          if hasConvergences then
            ", with converging moves requiring manual resolution"
          else lastMinuteResolutionNotes(lastMinuteResolution)
        recordConflictModificationInIndex(
          stageIndex = theirStageIndex
        )(
          theirBranchHead,
          path,
          mode,
          rightBlobId
        ).logOperation(
          s"$prefix - file ${underline(path)} was modified on our branch ${underline(
              ourBranchHead
            )} and modified on their branch ${underline(theirBranchHead)}$suffix."
        ).reflect
        accumulatedMergeState.copy(
          hasConflicts = true,
          hasConvergences =
            accumulatedMergeState.hasConvergences || hasConvergences
        )
      }
      end writeConflictedIndexEntriesForModification

      def writeConflictedIndexEntriesForAddition(
          accumulatedMergeState: AccumulatedMergeState,
          path: Path,
          mode: String @@ Tags.Mode,
          lastMinuteResolution: Boolean,
          leftBlobId: String @@ Tags.BlobId,
          rightBlobId: String @@ Tags.BlobId,
          hasConvergences: Boolean = false
      ) = reify {
        recordDeletionInIndex(path).reflect
        recordConflictModificationInIndex(
          stageIndex = ourStageIndex
        )(
          ourBranchHead,
          path,
          mode,
          leftBlobId
        ).reflect
        recordConflictModificationInIndex(
          stageIndex = theirStageIndex
        )(
          theirBranchHead,
          path,
          mode,
          rightBlobId
        ).reflect
        accumulatedMergeState.copy(
          hasConflicts = true,
          hasConvergences =
            accumulatedMergeState.hasConvergences || hasConvergences,
          conflictingAdditionPathsAndTheirResolutions =
            accumulatedMergeState.conflictingAdditionPathsAndTheirResolutions + (path -> (
              lastMinuteResolution,
              hasConvergences
            ))
        )
      }
      end writeConflictedIndexEntriesForAddition

      for
        sectionedCode: SectionedCode[Path, Token] <- EitherT
          .fromEither[WorkflowLogWriter] {
            SectionedCode.of(baseSources, leftSources, rightSources)(
              configuration.copy(label = "Match analysis")
            )
          }
          .leftMap(_.toString.taggedWith[Tags.ErrorMessage])

        (mergeResultsByPath, moveDestinationsReport) =
          given ProgressRecording = configuration.progressRecording

          sectionedCode.merge(minimumMoveSize = minimumMoveSize)

        _ <-
          if report then
            moveDestinationsReport.summarizeInText.foldLeft(right(()))(
              _ `logOperation` _
            )
          else right(())

        fileRenamingReport = fileRenamingReportUsing(
          sectionedCode,
          moveDestinationsReport
        )

        accumulatedMergeState <- mergeInputs.foldM(
          AccumulatedMergeState.initial
        ) { case (partialResult, (path, mergeInput)) =>
          def recordConflictedMergeOfAddedFile(
              accumulatedMergeState: AccumulatedMergeState,
              path: Path,
              mode: String @@ Tags.Mode,
              leftContent: String @@ Tags.Content,
              rightContent: String @@ Tags.Content,
              hasConvergences: Boolean = false
          ) = reify {
            val fakeBaseTemporaryFile = temporaryFile(
              suffix = ".base",
              content = "".taggedWith[Tags.Content]
            ).reflect

            val leftTemporaryFile = temporaryFile(
              suffix = ".left",
              content = leftContent
            ).reflect

            val rightTemporaryFile = temporaryFile(
              suffix = ".right",
              content = rightContent
            ).reflect

            val lastMinuteResolutionVal = lastMinuteResolution(
              path,
              fakeBaseTemporaryFile,
              leftTemporaryFile,
              rightTemporaryFile,
              baseLabel = bestAncestorCommitId,
              leftLabel = ourBranchHead,
              rightLabel = theirBranchHead
            ).reflect
            IO {
              os.copy.over(leftTemporaryFile, path)
            }.labelExceptionWith(errorMessage =
              s"Unexpected error: could not copy results of conflicted merge in ${underline(leftTemporaryFile)} to working directory tree file ${underline(path)}."
            ).reflect

            val leftBlobId  = storeBlobFor(path, leftContent).reflect
            val rightBlobId = storeBlobFor(path, rightContent).reflect
            writeConflictedIndexEntriesForAddition(
              accumulatedMergeState,
              path,
              mode,
              lastMinuteResolutionVal,
              leftBlobId,
              rightBlobId,
              hasConvergences = hasConvergences
            ).reflect
          }
          end recordConflictedMergeOfAddedFile

          def recordConflictedMergeOfModifiedFile(
              accumulatedMergeState: AccumulatedMergeState,
              path: Path,
              bestAncestorCommitIdMode: String @@ Tags.Mode,
              mode: String @@ Tags.Mode,
              baseContent: String @@ Tags.Content,
              leftContent: String @@ Tags.Content,
              rightContent: String @@ Tags.Content,
              hasConvergences: Boolean = false
          ) = reify {
            val baseTemporaryFile = temporaryFile(
              suffix = ".base",
              content = baseContent
            ).reflect

            val leftTemporaryFile = temporaryFile(
              suffix = ".left",
              content = leftContent
            ).reflect

            val rightTemporaryFile = temporaryFile(
              suffix = ".right",
              content = rightContent
            ).reflect

            val lastMinuteResolutionVal = lastMinuteResolution(
              path,
              baseTemporaryFile,
              leftTemporaryFile,
              rightTemporaryFile,
              baseLabel = bestAncestorCommitId,
              leftLabel = ourBranchHead,
              rightLabel = theirBranchHead
            ).reflect
            IO {
              os.copy.over(leftTemporaryFile, path)
            }.labelExceptionWith(errorMessage =
              s"Unexpected error: could not copy results of conflicted merge in ${underline(leftTemporaryFile)} to working directory tree file ${underline(path)}."
            ).reflect

            val baseBlobId  = storeBlobFor(path, baseContent).reflect
            val leftBlobId  = storeBlobFor(path, leftContent).reflect
            val rightBlobId = storeBlobFor(path, rightContent).reflect

            writeConflictedIndexEntriesForModification(
              accumulatedMergeState,
              path,
              bestAncestorCommitIdMode,
              mode,
              lastMinuteResolutionVal,
              baseBlobId,
              leftBlobId,
              rightBlobId,
              hasConvergences = hasConvergences
            ).reflect
          }
          end recordConflictedMergeOfModifiedFile

          def recordConvergedMergeOfAddedFile(
              accumulatedMergeState: AccumulatedMergeState,
              path: Path,
              mode: String @@ Tags.Mode,
              convergedFileContent: String @@ Tags.Content
          ) = reify {
            val blobId = storeBlobFor(path, convergedFileContent).reflect
            restoreFileFromBlobId(path, blobId).reflect
            recordDeletionInIndex(path).reflect
            recordConflictModificationInIndex(
              stageIndex = ourStageIndex
            )(
              ourBranchHead,
              path,
              mode,
              blobId
            ).reflect
            recordConflictModificationInIndex(
              stageIndex = theirStageIndex
            )(
              theirBranchHead,
              path,
              mode,
              blobId
            ).logOperation(
              s"Convergence - file ${underline(path)} has converging moves requiring manual resolution."
            ).reflect
            accumulatedMergeState.copy(hasConvergences = true)
          }
          end recordConvergedMergeOfAddedFile

          def recordConvergedMergeOfModifiedFile(
              accumulatedMergeState: AccumulatedMergeState,
              path: Path,
              bestAncestorCommitIdMode: String @@ Tags.Mode,
              mode: String @@ Tags.Mode,
              convergedFileContent: String @@ Tags.Content
          ) = reify {
            val blobId = storeBlobFor(path, convergedFileContent).reflect
            restoreFileFromBlobId(path, blobId).reflect
            recordDeletionInIndex(path).reflect
            recordConflictModificationInIndex(
              stageIndex = bestCommonAncestorStageIndex
            )(
              bestAncestorCommitId,
              path,
              bestAncestorCommitIdMode,
              blobId
            ).reflect
            recordConflictModificationInIndex(
              stageIndex = ourStageIndex
            )(
              ourBranchHead,
              path,
              mode,
              blobId
            ).reflect
            recordConflictModificationInIndex(
              stageIndex = theirStageIndex
            )(
              theirBranchHead,
              path,
              mode,
              blobId
            ).logOperation(
              s"Convergence - file ${underline(path)} has converging moves requiring manual resolution."
            ).reflect
            accumulatedMergeState.copy(hasConvergences = true)
          }
          end recordConvergedMergeOfModifiedFile

          def recordCleanMergeOfFile(
              accumulatedMergeState: AccumulatedMergeState,
              path: Path,
              mergedFileContent: String @@ Tags.Content,
              mode: String @@ Tags.Mode
          ) = reify {
            val blobId = storeBlobFor(path, mergedFileContent).reflect
            restoreFileFromBlobId(
              path,
              blobId
            ).reflect
            recordModificationInIndex(
              path,
              mode,
              blobId
            ).reflect
            accumulatedMergeState
          }

          def bringInFileContentFromTheirBranch(
              accumulatedMergeState: AccumulatedMergeState,
              path: Path,
              mode: String @@ Tags.Mode,
              blobId: String @@ Tags.BlobId
          ) = reify {
            restoreFileFromBlobId(
              path,
              blobId
            ).reflect
            recordModificationInIndex(
              path,
              mode,
              blobId
            ).reflect
            accumulatedMergeState
          }

          def captureRenamesOfPathModified(
              accumulatedMergeState: AccumulatedMergeState
          ) =
            fileRenamingReport(path)
              .map(_.description)
              .fold(ifEmpty = right(accumulatedMergeState))(
                right(accumulatedMergeState).logOperation
              )

          def captureRenamesOfPathDeletedOnJustOneSide(
              accumulatedMergeState: AccumulatedMergeState
          ) =
            fileRenamingReport(path)
              .fold(ifEmpty = right(accumulatedMergeState)) {
                case FileRelocationReport(
                      description,
                      leftRenamePaths,
                      rightRenamePaths
                    ) =>
                  right(
                    accumulatedMergeState.copy(
                      deletedPathsByLeftRenamePath =
                        accumulatedMergeState.deletedPathsByLeftRenamePath ++ leftRenamePaths
                          .map(_ -> path),
                      deletedPathsByRightRenamePath =
                        accumulatedMergeState.deletedPathsByRightRenamePath ++ rightRenamePaths
                          .map(_ -> path)
                    )
                  ).logOperation(description)
              }

          def justOurSidesViewOfTheMergedContentAt(path: Path) =
            (mergeResultsByPath(path): @unchecked) match
              case FullyMerged(mergedTokens)                  => mergedTokens
              case MergedWithConflicts(_, ourMergedTokens, _) => ourMergedTokens
              case MergedWithConvergences(mergedTokens)       => mergedTokens
              case MergedWithConflictsAndConvergences(_, ourMergedTokens, _) =>
                ourMergedTokens

          def justTheirSidesViewOfTheMergedContentAt(path: Path) =
            (mergeResultsByPath(path): @unchecked) match
              case FullyMerged(mergedTokens)                    => mergedTokens
              case MergedWithConflicts(_, _, theirMergedTokens) =>
                theirMergedTokens
              case MergedWithConvergences(mergedTokens) => mergedTokens
              case MergedWithConflictsAndConvergences(
                    _,
                    _,
                    theirMergedTokens
                  ) =>
                theirMergedTokens

          mergeInput match
            case JustOurModification(
                  ourModification,
                  bestAncestorCommitIdMode,
                  _
                ) =>
              ourModification.content.fold(ifEmpty = right(partialResult))(
                ourContent =>
                  {
                    (mergeResultsByPath(path): @unchecked) match
                      case FullyMerged(tokens) =>
                        val mergedFileContent = reconstituteContentFrom(tokens)

                        val ourModificationWasTweakedByTheMerge =
                          mergedFileContent != ourContent

                        if ourModificationWasTweakedByTheMerge then
                          recordCleanMergeOfFile(
                            partialResult,
                            path,
                            mergedFileContent,
                            ourModification.mode
                          )
                        else right(partialResult)
                        end if

                      case MergedWithConvergences(tokens) =>
                        recordConvergedMergeOfModifiedFile(
                          partialResult,
                          path,
                          bestAncestorCommitIdMode,
                          ourModification.mode,
                          reconstituteContentFrom(tokens)
                        )

                      case MergedWithConflicts(
                            baseTokens,
                            leftTokens,
                            rightTokens
                          ) =>
                        val baseContent  = reconstituteContentFrom(baseTokens)
                        val leftContent  = reconstituteContentFrom(leftTokens)
                        val rightContent = reconstituteContentFrom(rightTokens)

                        recordConflictedMergeOfModifiedFile(
                          partialResult,
                          path,
                          bestAncestorCommitIdMode,
                          ourModification.mode,
                          baseContent,
                          leftContent,
                          rightContent
                        )

                      case MergedWithConflictsAndConvergences(
                            baseTokens,
                            leftTokens,
                            rightTokens
                          ) =>
                        val baseContent  = reconstituteContentFrom(baseTokens)
                        val leftContent  = reconstituteContentFrom(leftTokens)
                        val rightContent = reconstituteContentFrom(rightTokens)

                        recordConflictedMergeOfModifiedFile(
                          partialResult,
                          path,
                          bestAncestorCommitIdMode,
                          ourModification.mode,
                          baseContent,
                          leftContent,
                          rightContent,
                          hasConvergences = true
                        )
                  }.flatMap(captureRenamesOfPathModified)
              )

            case JustTheirModification(
                  theirModification,
                  bestAncestorCommitIdMode,
                  _
                ) =>
              theirModification.content.fold(ifEmpty =
                bringInFileContentFromTheirBranch(
                  partialResult,
                  path,
                  theirModification.mode,
                  theirModification.blobId
                )
              )(theirContent =>
                {
                  (mergeResultsByPath(path): @unchecked) match
                    case FullyMerged(tokens) =>
                      val mergedFileContent = reconstituteContentFrom(tokens)

                      val theirModificationWasTweakedByTheMerge =
                        mergedFileContent != theirContent

                      if theirModificationWasTweakedByTheMerge then
                        recordCleanMergeOfFile(
                          partialResult,
                          path,
                          mergedFileContent,
                          theirModification.mode
                        )
                      else
                        bringInFileContentFromTheirBranch(
                          partialResult,
                          path,
                          theirModification.mode,
                          theirModification.blobId
                        )
                      end if

                    case MergedWithConvergences(tokens) =>
                      recordConvergedMergeOfModifiedFile(
                        partialResult,
                        path,
                        bestAncestorCommitIdMode,
                        theirModification.mode,
                        reconstituteContentFrom(tokens)
                      )

                    case MergedWithConflicts(
                          baseTokens,
                          leftTokens,
                          rightTokens
                        ) =>
                      val baseContent  = reconstituteContentFrom(baseTokens)
                      val leftContent  = reconstituteContentFrom(leftTokens)
                      val rightContent = reconstituteContentFrom(rightTokens)

                      recordConflictedMergeOfModifiedFile(
                        partialResult,
                        path,
                        bestAncestorCommitIdMode,
                        theirModification.mode,
                        baseContent,
                        leftContent,
                        rightContent
                      )

                    case MergedWithConflictsAndConvergences(
                          baseTokens,
                          leftTokens,
                          rightTokens
                        ) =>
                      val baseContent  = reconstituteContentFrom(baseTokens)
                      val leftContent  = reconstituteContentFrom(leftTokens)
                      val rightContent = reconstituteContentFrom(rightTokens)

                      recordConflictedMergeOfModifiedFile(
                        partialResult,
                        path,
                        bestAncestorCommitIdMode,
                        theirModification.mode,
                        baseContent,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                }.flatMap(captureRenamesOfPathModified)
              )

            case JustOurAddition(ourAddition) =>
              ourAddition.content.fold(ifEmpty = right(partialResult))(
                ourContent =>
                  (mergeResultsByPath(path): @unchecked) match
                    case FullyMerged(tokens) =>
                      val mergedFileContent = reconstituteContentFrom(tokens)

                      val ourAdditionWasTweakedByTheMerge =
                        mergedFileContent != ourContent

                      if ourAdditionWasTweakedByTheMerge then
                        recordCleanMergeOfFile(
                          partialResult,
                          path,
                          mergedFileContent,
                          ourAddition.mode
                        )
                      else right(partialResult)
                      end if

                    case MergedWithConvergences(tokens) =>
                      recordConvergedMergeOfAddedFile(
                        partialResult,
                        path,
                        ourAddition.mode,
                        reconstituteContentFrom(tokens)
                      )

                    case MergedWithConflicts(
                          baseTokens,
                          leftTokens,
                          rightTokens
                        ) =>
                      val leftContent  = reconstituteContentFrom(leftTokens)
                      val rightContent = reconstituteContentFrom(rightTokens)

                      if baseTokens.nonEmpty then
                        val baseContent = reconstituteContentFrom(baseTokens)

                        recordConflictedMergeOfModifiedFile(
                          partialResult,
                          path,
                          ourAddition.mode,
                          ourAddition.mode,
                          baseContent,
                          leftContent,
                          rightContent
                        )
                      else
                        recordConflictedMergeOfAddedFile(
                          partialResult,
                          path,
                          ourAddition.mode,
                          leftContent,
                          rightContent
                        )
                      end if

                    case MergedWithConflictsAndConvergences(
                          baseTokens,
                          leftTokens,
                          rightTokens
                        ) =>
                      val leftContent  = reconstituteContentFrom(leftTokens)
                      val rightContent = reconstituteContentFrom(rightTokens)

                      if baseTokens.nonEmpty then
                        val baseContent = reconstituteContentFrom(baseTokens)

                        recordConflictedMergeOfModifiedFile(
                          partialResult,
                          path,
                          ourAddition.mode,
                          ourAddition.mode,
                          baseContent,
                          leftContent,
                          rightContent,
                          hasConvergences = true
                        )
                      else
                        recordConflictedMergeOfAddedFile(
                          partialResult,
                          path,
                          ourAddition.mode,
                          leftContent,
                          rightContent,
                          hasConvergences = true
                        )
                      end if
              )

            case JustTheirAddition(theirAddition) =>
              theirAddition.content.fold(ifEmpty =
                bringInFileContentFromTheirBranch(
                  partialResult,
                  path,
                  theirAddition.mode,
                  theirAddition.blobId
                )
              )(theirContent =>
                (mergeResultsByPath(path): @unchecked) match
                  case FullyMerged(tokens) =>
                    val mergedFileContent = reconstituteContentFrom(tokens)

                    val theirAdditionWasTweakedByTheMerge =
                      mergedFileContent != theirContent

                    if theirAdditionWasTweakedByTheMerge then
                      recordCleanMergeOfFile(
                        partialResult,
                        path,
                        mergedFileContent,
                        theirAddition.mode
                      )
                    else
                      bringInFileContentFromTheirBranch(
                        partialResult,
                        path,
                        theirAddition.mode,
                        theirAddition.blobId
                      )
                    end if

                  case MergedWithConvergences(tokens) =>
                    recordConvergedMergeOfAddedFile(
                      partialResult,
                      path,
                      theirAddition.mode,
                      reconstituteContentFrom(tokens)
                    )

                  case MergedWithConflicts(
                        baseTokens,
                        leftTokens,
                        rightTokens
                      ) =>
                    val leftContent  = reconstituteContentFrom(leftTokens)
                    val rightContent = reconstituteContentFrom(rightTokens)

                    if baseTokens.nonEmpty then
                      val baseContent = reconstituteContentFrom(baseTokens)

                      recordConflictedMergeOfModifiedFile(
                        partialResult,
                        path,
                        theirAddition.mode,
                        theirAddition.mode,
                        baseContent,
                        leftContent,
                        rightContent
                      )
                    else
                      recordConflictedMergeOfAddedFile(
                        partialResult,
                        path,
                        theirAddition.mode,
                        leftContent,
                        rightContent
                      )
                    end if

                  case MergedWithConflictsAndConvergences(
                        baseTokens,
                        leftTokens,
                        rightTokens
                      ) =>
                    val leftContent  = reconstituteContentFrom(leftTokens)
                    val rightContent = reconstituteContentFrom(rightTokens)

                    if baseTokens.nonEmpty then
                      val baseContent = reconstituteContentFrom(baseTokens)

                      recordConflictedMergeOfModifiedFile(
                        partialResult,
                        path,
                        theirAddition.mode,
                        theirAddition.mode,
                        baseContent,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                    else
                      recordConflictedMergeOfAddedFile(
                        partialResult,
                        path,
                        theirAddition.mode,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                    end if
              )

            case JustOurDeletion(bestAncestorCommitIdContent) =>
              // NOTE: we don't consult `mergeResultsByPath` because we know the
              // outcome already. This is important, because deletion of an
              // entire file on just one side is treated as a special case by
              // `SectionedCodeExtension.merge` and does not necessarily remove
              // the content.
              if bestAncestorCommitIdContent.isDefined then
                captureRenamesOfPathDeletedOnJustOneSide(partialResult)
              else right(partialResult)

            case JustTheirDeletion(bestAncestorCommitIdContent) =>
              // NOTE: we don't consult `mergeResultsByPath` because we know the
              // outcome already. This is important, because deletion of an
              // entire file on just one side is treated as a special case by
              // `SectionedCodeExtension.merge` and does not necessarily remove
              // the content.
              for
                _                      <- recordDeletionInIndex(path)
                _                      <- deleteFile(path)
                decoratedPartialResult <-
                  if bestAncestorCommitIdContent.isDefined then
                    captureRenamesOfPathDeletedOnJustOneSide(partialResult)
                  else right(partialResult)
              yield decoratedPartialResult

            case OurModificationAndTheirDeletion(
                  ourModification,
                  bestAncestorCommitIdMode,
                  bestAncestorCommitIdBlobId,
                  bestAncestorCommitIdContent
                ) =>
              val prelude =
                for
                  - <- recordDeletionInIndex(path)
                  - <- recordConflictModificationInIndex(
                    stageIndex = bestCommonAncestorStageIndex
                  )(
                    bestAncestorCommitId,
                    path,
                    bestAncestorCommitIdMode,
                    bestAncestorCommitIdBlobId
                  )
                yield ()

              def writeConflictingEntries =
                // The modified file would have been present on our branch;
                // given that we started with a clean working directory
                // tree, we just leave it there to match what Git merge
                // does.
                for
                  _ <- prelude
                  _ <- recordConflictModificationInIndex(
                    stageIndex = ourStageIndex
                  )(
                    ourBranchHead,
                    path,
                    ourModification.mode,
                    ourModification.blobId
                  ).logOperation(
                    s"Conflict - file ${underline(path)} was modified on our branch ${underline(ourBranchHead)} and deleted on their branch ${underline(theirBranchHead)}."
                  )
                yield partialResult.copy(hasConflicts = true)

              ourModification.content.fold(ifEmpty = writeConflictingEntries)(
                ourContent =>
                  val tokens = justOurSidesViewOfTheMergedContentAt(path)
                  val pathHasConvergences =
                    mergeResultsByPath(path).hasConvergences

                  val mergedFileContent = reconstituteContentFrom(tokens)
                  val ourModificationWasTweakedByTheMerge =
                    mergedFileContent != ourContent

                  if mergedFileContent.isEmpty && fileRenamingReport(
                      path
                    ).isDefined
                  then
                    // If our content was modified to being empty, this is
                    // taken to mean that all of our original content has been
                    // migrated to one or more other files. We can therefore
                    // resolve this as a deletion.
                    for
                      _               <- recordDeletionInIndex(path)
                      _               <- deleteFile(path)
                      decoratedResult <-
                        captureRenamesOfPathDeletedOnJustOneSide(partialResult)
                    yield decoratedResult
                  else
                    {
                      if ourModificationWasTweakedByTheMerge then
                        for
                          _      <- prelude
                          blobId <- storeBlobFor(path, mergedFileContent)
                          _      <- restoreFileFromBlobId(
                            path,
                            blobId
                          )
                          _ <- recordConflictModificationInIndex(
                            stageIndex = ourStageIndex
                          )(
                            ourBranchHead,
                            path,
                            ourModification.mode,
                            blobId
                          ).logOperation(
                            s"Conflict - file ${underline(path)} was modified on our branch ${underline(ourBranchHead)} and deleted on their branch ${underline(theirBranchHead)}."
                          )
                        yield partialResult.copy(
                          hasConflicts = true,
                          hasConvergences =
                            partialResult.hasConvergences || pathHasConvergences
                        )
                      else writeConflictingEntries
                    }.flatMap(captureRenamesOfPathModified)
                  end if
              )

            case TheirModificationAndOurDeletion(
                  theirModification,
                  bestAncestorCommitIdMode,
                  bestAncestorCommitIdBlobId,
                  bestAncestorCommitIdContent
                ) =>
              val prelude =
                for
                  _ <- recordDeletionInIndex(path)
                  _ <- recordConflictModificationInIndex(
                    stageIndex = bestCommonAncestorStageIndex
                  )(
                    bestAncestorCommitId,
                    path,
                    bestAncestorCommitIdMode,
                    bestAncestorCommitIdBlobId
                  )
                yield ()

              def writeConflictingEntries =
                for
                  _ <- prelude
                  _ <- restoreFileFromBlobId(
                    path,
                    theirModification.blobId
                  )
                  _ <- recordConflictModificationInIndex(
                    stageIndex = theirStageIndex
                  )(
                    theirBranchHead,
                    path,
                    theirModification.mode,
                    theirModification.blobId
                  ).logOperation(
                    s"Conflict - file ${underline(path)} was deleted on our branch ${underline(ourBranchHead)} and modified on their branch ${underline(theirBranchHead)}."
                  )
                yield partialResult.copy(hasConflicts = true)

              theirModification.content.fold(ifEmpty = writeConflictingEntries)(
                theirContent =>
                  val tokens = justTheirSidesViewOfTheMergedContentAt(path)
                  val pathHasConvergences =
                    mergeResultsByPath(path).hasConvergences

                  val mergedFileContent = reconstituteContentFrom(tokens)
                  val theirModificationWasTweakedByTheMerge =
                    mergedFileContent != theirContent

                  // Git's merge updates the working directory tree with *their*
                  // modified file which wouldn't have been present on our
                  // branch prior to the merge. So that's what we do too by
                  // default...
                  if mergedFileContent.isEmpty && fileRenamingReport(
                      path
                    ).isDefined
                  then
                    // ... however, if their content was modified to being
                    // empty, this is taken to mean that all of their original
                    // content has been migrated to one or more other files. We
                    // can therefore resolve this as a deletion.
                    for
                      _               <- recordDeletionInIndex(path)
                      decoratedResult <-
                        captureRenamesOfPathDeletedOnJustOneSide(partialResult)
                    yield decoratedResult
                  else
                    {
                      if theirModificationWasTweakedByTheMerge then
                        for
                          _      <- prelude
                          blobId <- storeBlobFor(path, mergedFileContent)
                          _      <- restoreFileFromBlobId(
                            path,
                            blobId
                          )
                          _ <- recordConflictModificationInIndex(
                            stageIndex = theirStageIndex
                          )(
                            theirBranchHead,
                            path,
                            theirModification.mode,
                            blobId
                          ).logOperation(
                            s"Conflict - file ${underline(path)} was deleted on our branch ${underline(ourBranchHead)} and modified on their branch ${underline(theirBranchHead)}."
                          )
                        yield partialResult.copy(
                          hasConflicts = true,
                          hasConvergences =
                            partialResult.hasConvergences || pathHasConvergences
                        )
                      else writeConflictingEntries
                    }.flatMap(captureRenamesOfPathModified)
                  end if
              )

            case BothContributeAnAddition(
                  ourAddition,
                  theirAddition,
                  mergedFileMode
                ) =>
              (ourAddition.content, theirAddition.content) match
                case (Some(_), Some(_)) =>
                  (mergeResultsByPath(path): @unchecked) match
                    case FullyMerged(tokens) =>
                      val mergedFileContent = reconstituteContentFrom(tokens)

                      recordCleanMergeOfFile(
                        partialResult,
                        path,
                        mergedFileContent,
                        mergedFileMode
                      )

                    case MergedWithConvergences(tokens) =>
                      recordConvergedMergeOfAddedFile(
                        partialResult,
                        path,
                        mergedFileMode,
                        reconstituteContentFrom(tokens)
                      )

                    case MergedWithConflicts(
                          baseTokens,
                          leftTokens,
                          rightTokens
                        ) =>
                      val leftContent  = reconstituteContentFrom(leftTokens)
                      val rightContent = reconstituteContentFrom(rightTokens)

                      if baseTokens.nonEmpty then
                        // Confabulate a base version of the file that captures
                        // what is common to the two additions.
                        val baseContent = reconstituteContentFrom(baseTokens)

                        recordConflictedMergeOfModifiedFile(
                          partialResult,
                          path,
                          mergedFileMode,
                          mergedFileMode,
                          baseContent,
                          leftContent,
                          rightContent
                        )
                      else
                        recordConflictedMergeOfAddedFile(
                          partialResult,
                          path,
                          mergedFileMode,
                          leftContent,
                          rightContent
                        )
                      end if

                    case MergedWithConflictsAndConvergences(
                          baseTokens,
                          leftTokens,
                          rightTokens
                        ) =>
                      val leftContent  = reconstituteContentFrom(leftTokens)
                      val rightContent = reconstituteContentFrom(rightTokens)

                      if baseTokens.nonEmpty then
                        // Confabulate a base version of the file that captures
                        // what is common to the two additions.
                        val baseContent = reconstituteContentFrom(baseTokens)

                        recordConflictedMergeOfModifiedFile(
                          partialResult,
                          path,
                          mergedFileMode,
                          mergedFileMode,
                          baseContent,
                          leftContent,
                          rightContent,
                          hasConvergences = true
                        )
                      else
                        recordConflictedMergeOfAddedFile(
                          partialResult,
                          path,
                          mergedFileMode,
                          leftContent,
                          rightContent,
                          hasConvergences = true
                        )
                      end if

                case (Some(ourContent), None) =>
                  val tokens = justOurSidesViewOfTheMergedContentAt(path)
                  val pathHasConvergences =
                    mergeResultsByPath(path).hasConvergences

                  val mergedFileContent = reconstituteContentFrom(tokens)
                  val ourAdditionWasTweakedByTheMerge =
                    mergedFileContent != ourContent

                  if ourAdditionWasTweakedByTheMerge then
                    for
                      blobId <- storeBlobFor(path, mergedFileContent)
                      _      <- restoreFileFromBlobId(
                        path,
                        blobId
                      )
                      result <- writeConflictedIndexEntriesForAddition(
                        partialResult,
                        path,
                        mergedFileMode,
                        lastMinuteResolution = false,
                        blobId,
                        theirAddition.blobId,
                        hasConvergences = pathHasConvergences
                      )
                    yield result
                  else
                    writeConflictedIndexEntriesForAddition(
                      partialResult,
                      path,
                      mergedFileMode,
                      lastMinuteResolution = false,
                      ourAddition.blobId,
                      theirAddition.blobId
                    )
                  end if

                case (None, Some(theirContent)) =>
                  val tokens = justTheirSidesViewOfTheMergedContentAt(path)
                  val pathHasConvergences =
                    mergeResultsByPath(path).hasConvergences

                  val mergedFileContent = reconstituteContentFrom(tokens)
                  val theirAdditionWasTweakedByTheMerge =
                    mergedFileContent != theirContent

                  if theirAdditionWasTweakedByTheMerge then
                    for
                      blobId <- storeBlobFor(path, mergedFileContent)
                      result <- writeConflictedIndexEntriesForAddition(
                        partialResult,
                        path,
                        mergedFileMode,
                        lastMinuteResolution = false,
                        ourAddition.blobId,
                        blobId,
                        hasConvergences = pathHasConvergences
                      )
                    yield result
                  else
                    writeConflictedIndexEntriesForAddition(
                      partialResult,
                      path,
                      mergedFileMode,
                      lastMinuteResolution = false,
                      ourAddition.blobId,
                      theirAddition.blobId
                    )
                  end if

                case (None, None) =>
                  writeConflictedIndexEntriesForAddition(
                    partialResult,
                    path,
                    mergedFileMode,
                    lastMinuteResolution = false,
                    ourAddition.blobId,
                    theirAddition.blobId
                  )

            case BothContributeAModification(
                  ourModification,
                  theirModification,
                  bestAncestorCommitIdMode,
                  bestAncestorCommitIdBlobId,
                  bestAncestorCommitIdContent,
                  mergedFileMode
                ) =>
              (ourModification.content, theirModification.content) match
                case (Some(_), Some(_)) =>
                  {
                    (mergeResultsByPath(path): @unchecked) match
                      case FullyMerged(tokens) =>
                        val mergedFileContent = reconstituteContentFrom(tokens)

                        recordCleanMergeOfFile(
                          partialResult,
                          path,
                          mergedFileContent,
                          mergedFileMode
                        )

                      case MergedWithConvergences(tokens) =>
                        recordConvergedMergeOfModifiedFile(
                          partialResult,
                          path,
                          bestAncestorCommitIdMode,
                          mergedFileMode,
                          reconstituteContentFrom(tokens)
                        )

                      case MergedWithConflicts(
                            baseTokens,
                            leftTokens,
                            rightTokens
                          ) =>
                        val baseContent  = reconstituteContentFrom(baseTokens)
                        val leftContent  = reconstituteContentFrom(leftTokens)
                        val rightContent = reconstituteContentFrom(rightTokens)

                        recordConflictedMergeOfModifiedFile(
                          partialResult,
                          path,
                          bestAncestorCommitIdMode,
                          mergedFileMode,
                          baseContent,
                          leftContent,
                          rightContent
                        )

                      case MergedWithConflictsAndConvergences(
                            baseTokens,
                            leftTokens,
                            rightTokens
                          ) =>
                        val baseContent  = reconstituteContentFrom(baseTokens)
                        val leftContent  = reconstituteContentFrom(leftTokens)
                        val rightContent = reconstituteContentFrom(rightTokens)

                        recordConflictedMergeOfModifiedFile(
                          partialResult,
                          path,
                          bestAncestorCommitIdMode,
                          mergedFileMode,
                          baseContent,
                          leftContent,
                          rightContent,
                          hasConvergences = true
                        )

                  }.flatMap(captureRenamesOfPathModified)
                case (Some(ourContent), None) =>
                  val tokens = justOurSidesViewOfTheMergedContentAt(path)
                  val pathHasConvergences =
                    mergeResultsByPath(path).hasConvergences

                  val mergedFileContent = reconstituteContentFrom(tokens)
                  val ourModificationWasTweakedByTheMerge =
                    mergedFileContent != ourContent

                  if ourModificationWasTweakedByTheMerge then
                    if mergedFileContent.nonEmpty then
                      for
                        blobId <- storeBlobFor(path, mergedFileContent)
                        _      <- restoreFileFromBlobId(
                          path,
                          blobId
                        )
                        result <- writeConflictedIndexEntriesForModification(
                          partialResult,
                          path,
                          bestAncestorCommitIdMode,
                          mergedFileMode,
                          lastMinuteResolution = false,
                          bestAncestorCommitIdBlobId,
                          blobId,
                          theirModification.blobId,
                          hasConvergences = pathHasConvergences
                        )
                        decoratedResult <- captureRenamesOfPathModified(result)
                      yield decoratedResult
                    else
                      // If our content is modified to being empty, this is
                      // taken to mean that all of our original content has been
                      // migrated to one or more other files. We can therefore
                      // resolve this as a modification into binary content on
                      // their side only.
                      bringInFileContentFromTheirBranch(
                        partialResult,
                        path,
                        theirModification.mode,
                        theirModification.blobId
                      ).flatMap(captureRenamesOfPathDeletedOnJustOneSide)
                  else
                    writeConflictedIndexEntriesForModification(
                      partialResult,
                      path,
                      bestAncestorCommitIdMode,
                      mergedFileMode,
                      lastMinuteResolution = false,
                      bestAncestorCommitIdBlobId,
                      ourModification.blobId,
                      theirModification.blobId
                    ).flatMap(captureRenamesOfPathModified)
                  end if

                case (None, Some(theirContent)) =>
                  val tokens = justTheirSidesViewOfTheMergedContentAt(path)
                  val pathHasConvergences =
                    mergeResultsByPath(path).hasConvergences

                  val mergedFileContent = reconstituteContentFrom(tokens)
                  val theirModificationWasTweakedByTheMerge =
                    mergedFileContent != theirContent

                  if theirModificationWasTweakedByTheMerge then
                    if mergedFileContent.nonEmpty then
                      for
                        blobId <- storeBlobFor(path, mergedFileContent)
                        result <- writeConflictedIndexEntriesForModification(
                          partialResult,
                          path,
                          bestAncestorCommitIdMode,
                          mergedFileMode,
                          lastMinuteResolution = false,
                          bestAncestorCommitIdBlobId,
                          ourModification.blobId,
                          blobId,
                          hasConvergences = pathHasConvergences
                        )
                        decoratedResult <- captureRenamesOfPathModified(result)
                      yield decoratedResult
                    else
                      // If their content is modified to being empty, this is
                      // taken to mean that all of their original content has
                      // been migrated to one or more other files. We can
                      // therefore resolve this as a modification into binary
                      // content on our side only.
                      right(partialResult).flatMap(
                        captureRenamesOfPathDeletedOnJustOneSide
                      )
                  else
                    writeConflictedIndexEntriesForModification(
                      partialResult,
                      path,
                      bestAncestorCommitIdMode,
                      mergedFileMode,
                      lastMinuteResolution = false,
                      bestAncestorCommitIdBlobId,
                      ourModification.blobId,
                      theirModification.blobId
                    ).flatMap(captureRenamesOfPathModified)
                  end if

                case (None, None) =>
                  writeConflictedIndexEntriesForModification(
                    partialResult,
                    path,
                    bestAncestorCommitIdMode,
                    mergedFileMode,
                    lastMinuteResolution = false,
                    bestAncestorCommitIdBlobId,
                    ourModification.blobId,
                    theirModification.blobId
                  )

            case BothContributeADeletion(bestAncestorCommitIdContent) =>
              // We already have the deletion in our branch, so no need
              // to update the index on behalf of this path, whatever happens...
              if bestAncestorCommitIdContent.isDefined then
                fileRenamingReport(path).fold(ifEmpty =
                  right(partialResult).logOperation(
                    s"Coincidental deletion of file ${underline(path)} on our branch ${underline(ourBranchHead)} and on their branch ${underline(theirBranchHead)}."
                  )
                ) {
                  case FileRelocationReport(
                        description,
                        leftRenamePaths,
                        rightRenamePaths
                      ) =>
                    (leftRenamePaths.nonEmpty, rightRenamePaths.nonEmpty) match
                      case (true, false) | (false, true) =>
                        // If all the moved content from `path` going into new
                        // files ends up on just one side, then this is a
                        // conflict because it implies an isolated deletion on
                        // the other side.
                        right(
                          partialResult.copy(
                            conflictingDeletedPathsByLeftRenamePath =
                              partialResult.conflictingDeletedPathsByLeftRenamePath ++ leftRenamePaths
                                .map(_ -> path),
                            conflictingDeletedPathsByRightRenamePath =
                              partialResult.conflictingDeletedPathsByRightRenamePath ++ rightRenamePaths
                                .map(_ -> path)
                          )
                        ).logOperation(description)
                      case (true, true) | (false, false) =>
                        // The content has moved out into new files on both
                        // sides, or existing files on either or both sides.
                        // This might involve divergent or coincident moves,
                        // however no special action needs to be taken here.
                        right(partialResult).logOperation(description)
                }
              else right(partialResult)
          end match
        }

        _ <-
          accumulatedMergeState.reportConflictingAdditionsTakingRenamesIntoAccount

        withRenameVersusDeletionConflicts <-
          accumulatedMergeState.reportLeftRenamesConflictingWithRightDeletions
            .flatMap(_.reportLeftDeletionsConflictingWithRightRenames)

        _ <- diagramCapabilities match
          case Some(caps) =>
            val summary = CodeMotionSummary.from(
              sectionedCode = sectionedCode,
              moveDestinationsReport = moveDestinationsReport,
              lineLookup = CodeMotionSummary.LineLookup.fromTokenSources(
                baseSources,
                leftSources,
                rightSources
              )
            )
            CodeMotionDiagram
              .render(
                summary,
                formatPath =
                  (p: Path) => (p relativeTo workingDirectory).toString,
                options = DiagramRenderOptions(
                  width = caps.width,
                  style = diagramStyle,
                  useColor = caps.useColor,
                  useUnicode = caps.useUnicode
                )
              )
              .fold(ifEmpty = right(()))(diagram =>
                right(()).logOperation(diagram)
              )
          case None => right(())
      yield withRenameVersusDeletionConflicts.mergeOutcome
      end for
    end indexUpdates

    private def deleteFile(path: Path): Workflow[Unit] = IO {
      os.remove(path): Unit
    }.labelExceptionWith(errorMessage =
      s"Unexpected error: could not update working directory tree by deleting file ${underline(path)}."
    )

    private def restoreFileFromBlobId(
        path: Path,
        blobId: String @@ Main.Tags.BlobId
    ) =
      IO {
        os.write.over(
          path,
          os.proc(
            "git",
            "cat-file",
            "blob",
            blobId
          ).spawn(workingDirectory)
            .stdout,
          createFolders = true
        )
      }.labelExceptionWith(errorMessage =
        s"Unexpected error: could not update working directory tree with file ${underline(path)}."
      )

    private def reconstituteContentFrom(
        tokens: Seq[Token]
    ): String @@ Main.Tags.Content =
      tokens.map(_.text).mkString.taggedWith[Tags.Content]

    private def recordModificationInIndex(
        path: Path,
        mode: String @@ Tags.Mode,
        blobId: String @@ Tags.BlobId
    ): Workflow[Unit] =
      IO {
        val _ = os
          .proc("git", "update-index", "--index-info")
          .call(
            workingDirectory,
            stdin = s"$mode $blobId\t${path relativeTo workingDirectory}"
          )
      }.labelExceptionWith(
        s"Unexpected error: could not update index for modified file ${underline(path)}."
      )

    private def storeBlobFor(
        path: Path,
        content: String @@ Tags.Content
    ): Workflow[String @@ Tags.BlobId] =
      IO {
        val line = os
          .proc("git", "hash-object", "-t", "blob", "-w", "--stdin")
          .call(workingDirectory, stdin = content)
          .out
          .text()

        line.split(whitespaceRun) match
          case Array(blobId) => blobId.taggedWith[Tags.BlobId]
        end match
      }.labelExceptionWith(errorMessage =
        s"Unexpected error - could not create a blob for file ${underline(path)}."
      )

    private def recordDeletionInIndex(
        path: Path
    ): Workflow[Unit] =
      IO {
        val _ = os
          .proc("git", "update-index", "--index-info")
          .call(
            workingDirectory,
            stdin =
              s"$fakeModeForDeletion $fakeBlobIdForDeletion\t${path relativeTo workingDirectory}"
          )
      }.labelExceptionWith(
        s"Unexpected error: could not update index for deleted file ${underline(path)}."
      )

    private def recordConflictModificationInIndex(
        stageIndex: Int @@ Tags.StageIndex
    )(
        commitIdOrBranchName: String @@ Tags.CommitOrBranchName,
        path: Path,
        mode: String @@ Tags.Mode,
        blobId: String @@ Tags.BlobId
    ): Workflow[Unit] =
      IO {
        val _ = os
          .proc("git", "update-index", "--index-info")
          .call(
            workingDirectory,
            stdin =
              s"$mode $blobId $stageIndex\t${path relativeTo workingDirectory}"
          )
      }.labelExceptionWith(
        s"Unexpected error: could not update conflict stage #${underline(stageIndex)} index for modified file ${underline(path)} from commit or branch ${underline(commitIdOrBranchName)}."
      )
    end recordConflictModificationInIndex

    private def lastMinuteResolutionNotes(lastMinuteResolution: Boolean) =
      if lastMinuteResolution then
        ", but was resolved trivially when creating the conflicted file - leaving it marked as unresolved for now"
      else ""

  end InWorkingDirectory

  object ApplicationRequest:
    val default: ApplicationRequest = ApplicationRequest(
      theirBranchHead = noBranchProvided,
      noCommit = false,
      noFastForward = false,
      noProgressBar = false,
      noDiagram = false,
      diagramStyle = DiagramStyle.Auto,
      report = false,
      minimumMatchSize =
        // Don't allow monograph matches - these would bombard the merge with
        // useless all-sides matches that create a *lot* of overhead.
        2,
      minimumMoveSize = 7,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20
    )
  end ApplicationRequest

end Main
