package com.sageserpent.kineticmerge.toolCliApplication

import cats.Order
import cats.data.{EitherT, WriterT}
import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.foldable.toFoldableOps
import cats.syntax.traverse.toTraverseOps
import com.google.common.hash.{Funnel, HashFunction, Hashing}
import com.sageserpent.kineticmerge.core.*
import com.sageserpent.kineticmerge.core.MatchAnalysis.Configuration
import com.sageserpent.kineticmerge.core.SectionedCodeExtension.*
import com.sageserpent.kineticmerge.core.Token.tokens
import com.sageserpent.kineticmerge.toolCliApplication.Main.MergeInput.*
import com.softwaremill.tagging.*
import com.typesafe.scalalogging.StrictLogging
import cps.*
import fansi.Str
import os.{FilePath, Path, RelPath}
import scopt.{DefaultOEffectSetup, OParser}

import scala.annotation.varargs
import scala.collection.BuildFrom
import scala.collection.decorators.mapDecorator
import scala.util.Try

object Main extends StrictLogging:
  private type ErrorOrOperationMessage =
    Either[String @@ Tags.ErrorMessage, String]
  private type WorkflowLog                = List[ErrorOrOperationMessage]
  private type WorkflowLogWriter[Payload] = WriterT[IO, WorkflowLog, Payload]
  private type Workflow[Payload]          =
    EitherT[WorkflowLogWriter, String @@ Tags.ErrorMessage, Payload]

  given workflowCpsMonad(using catsMonad: cats.Monad[Workflow]): CpsMonad[
    Workflow
  ] with CpsPureMonadInstanceContext[Workflow] with
    override def pure[T](t: T): Workflow[T] = catsMonad.pure(t)
    override def map[A, B](fa: Workflow[A])(f: A => B): Workflow[B] =
      catsMonad.map(fa)(f)
    override def flatMap[A, B](fa: Workflow[A])(
        f: A => Workflow[B]
    ): Workflow[B] = catsMonad.flatMap(fa)(f)
  end workflowCpsMonad

  private case class MergeOutcome(
      hasConflicts: Boolean,
      hasConvergences: Boolean
  ):
    def cleanlyMerged: Boolean = !hasConflicts && !hasConvergences
  end MergeOutcome

  private val whitespaceRun                         = "\\s+"
  private val successfulMerge: Int @@ Tags.ExitCode =
    0.taggedWith[Tags.ExitCode]
  private val conflictedMerge: Int @@ Tags.ExitCode =
    1.taggedWith[Tags.ExitCode]
  private val incorrectCommandLine: Int @@ Tags.ExitCode =
    2.taggedWith[Tags.ExitCode]
  private val error: Int @@ Tags.ExitCode = 3.taggedWith[Tags.ExitCode]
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
        programName("kinetic-merge-tool"),
        head("kinetic-merge-tool", s"$kineticMergeVersion"),
        help(name = "help").text("Output this summary."),
        version(name = "version").text("Show the version of this command."),
        opt[Unit](name = "quiet")
          .action((noCommit, commandLineArguments) =>
            commandLineArguments.copy(quiet = true)
          )
          .text(
            "Do not report anything on standard output; just write the final output into the directories."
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
        arg[String](name =
          "<directories for the files on each of the three sides of the merge in order: base, left and right>..."
        )
          .validate(directory =>
            Try { os.Path(directory): Unit }.toEither.left.map(_.getMessage)
          )
          .action((directory, commandLineArguments) =>
            commandLineArguments.copy(mergeSideDirectories =
              commandLineArguments.mergeSideDirectories :+ FilePath(directory)
            )
          )
          .required()
          .minOccurs(3)
          .maxOccurs(3),
        checkConfig(commandLineArguments =>
          if 0 > commandLineArguments.thresholdSizeFractionForMatching || 1 < commandLineArguments.thresholdSizeFractionForMatching
          then
            failure(
              s"Match threshold fraction ${underline(commandLineArguments.thresholdSizeFractionForMatching)} should be at least zero and at most one."
            )
          else success
        ),
        note(
          "Utility to perform a global three-way merge between directories, taking code motion into account."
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
          s"Exits with code $error if the filesystem experiences an error; any changes are rolled back."
        ),
        note {
          val example =
            underline(
              s"JAVA_OPTS=-D$logbackRootLevelLoggingJavaPropertyName=INFO kinetic-merge-tool --no-progress ..."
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
        mergeSides(request)(
          workingDirectory = os.pwd,
          if request.noProgressBar then NoProgressRecording
          else progressRecording
        )
      )
    )
  end apply

  def mergeSides(applicationRequest: ApplicationRequest)(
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

    val workflow =
      val inTopLevelWorkingDirectory = InWorkingDirectory(workingDirectory)

      val Seq(baseDirectory, leftDirectory, rightDirectory) =
        mergeSideDirectories

      reify {
        val (baseContents, baseAbsolutePath) = inTopLevelWorkingDirectory
          .contentsOf(
            baseDirectory
          )
          .reflect

        val (leftContents, leftAbsolutePath) = inTopLevelWorkingDirectory
          .contentsOf(
            leftDirectory
          )
          .reflect

        val (rightContents, rightAbsolutePath) = inTopLevelWorkingDirectory
          .contentsOf(
            rightDirectory
          )
          .reflect

        val ourChanges = inTopLevelWorkingDirectory.changes(
          before = baseContents,
          after = leftContents
        )

        val theirChanges = inTopLevelWorkingDirectory.changes(
          before = baseContents,
          after = rightContents
        )

        val mergeInputs = inTopLevelWorkingDirectory
          .mergeInputsOf(
            baseAbsolutePath,
            leftAbsolutePath,
            rightAbsolutePath
          )(baseContents, ourChanges, theirChanges)
          .reflect

        inTopLevelWorkingDirectory
          .mergeAndLogOutcome(
            baseAbsolutePath,
            leftAbsolutePath,
            rightAbsolutePath,
            configuration,
            minimumMoveSize,
            report,
            diagramCapabilities =
              if noDiagram || quiet then None else terminalCapabilities,
            diagramStyle = diagramStyle
          )(mergeInputs)
          .reflect
      }
    end workflow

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
      case Right(operationMessage) =>
        if !quiet then Console.println(operationMessage)
    }

    exitCode
  end mergeSides

  extension [Payload](fallible: IO[Payload])
    private def labelExceptionWith(errorMessage: String): Workflow[Payload] =
      EitherT
        .liftAttemptK[WorkflowLogWriter, Throwable]
        .apply(WriterT.liftF(fallible))
        .leftMap(exception =>
          // TODO: something pure, functional and wholesome that could be seen
          // at high church...
          logger.error(exception.getMessage)
          exception.printStackTrace()
          errorMessage.taggedWith[Tags.ErrorMessage]
        )
  end extension

  extension [Payload](workflow: Workflow[Payload])
    private def logOperation(message: String): Workflow[Payload] =
      workflow.semiflatTap(_ => WriterT.tell(List(Right(message))))
  end extension

  private def underline(anything: Any): Str =
    fansi.Underlined.On(anything.toString)

  extension (content: String @@ Tags.Content)
    private def asTokens: Vector[Token] = tokens(content).get
  end extension

  private def right[Payload](payload: Payload): Workflow[Payload] =
    EitherT.rightT[WorkflowLogWriter, String @@ Tags.ErrorMessage](payload)

  private def left[Payload](errorMessage: String): Workflow[Payload] =
    EitherT.leftT[WorkflowLogWriter, Payload](
      errorMessage.taggedWith[Tags.ErrorMessage]
    )

  private def temporaryFile(
      suffix: String,
      content: String @@ Tags.Content
  ): Workflow[Path] =
    reify {
      IO {
        os.temp(
          contents = content,
          prefix = "kinetic-merge-tool-",
          suffix = ".base",
          deleteOnExit = true
        )
      }.labelExceptionWith(
        s"Unexpected error: could not create temporary file."
      ).reflect
    }

  case class ApplicationRequest(
      mergeSideDirectories: Seq[FilePath],
      quiet: Boolean,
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
        content: String @@ Tags.Content
    )
    case Addition(
        content: String @@ Tags.Content
    )
    case Deletion
  end Change

  enum MergeInput:
    case JustOurModification(
        ourModification: Change.Modification,
        baseContent: String @@ Tags.Content
    )
    case JustTheirModification(
        theirModification: Change.Modification,
        baseContent: String @@ Tags.Content
    )
    case JustOurAddition(ourAddition: Change.Addition)
    case JustTheirAddition(theirAddition: Change.Addition)
    case JustOurDeletion(baseContent: String @@ Tags.Content)
    case JustTheirDeletion(baseContent: String @@ Tags.Content)
    case OurModificationAndTheirDeletion(
        ourModification: Change.Modification,
        baseContent: String @@ Tags.Content
    )
    case TheirModificationAndOurDeletion(
        theirModification: Change.Modification,
        baseContent: String @@ Tags.Content
    )
    case BothContributeAnAddition(
        ourAddition: Change.Addition,
        theirAddition: Change.Addition
    )
    case BothContributeAModification(
        ourModification: Change.Modification,
        theirModification: Change.Modification,
        baseContent: String @@ Tags.Content
    )
    case BothContributeADeletion(baseContent: String @@ Tags.Content)
  end MergeInput

  private case class EarlyTermination(exitCode: Int @@ Tags.ExitCode)
      extends RuntimeException

  private case class InWorkingDirectory(
      workingDirectory: Path
  ):
    def contentsOf(
        directory: FilePath
    ): Workflow[(Map[RelPath, String @@ Tags.Content], Path)] =
      reify {
        val absolutePathOfDirectory = IO { Path(directory, workingDirectory) }
          .labelExceptionWith(
            s"Directory ${underline(directory)} is not a valid path."
          )
          .reflect

        val isReallyADirectory = IO { os.isDir(absolutePathOfDirectory) }
          .labelExceptionWith(
            s"Could not determine whether path ${underline(absolutePathOfDirectory)} is a directory or not."
          )
          .reflect

        val containedFiles =
          if isReallyADirectory then
            IO {
              os.walk(absolutePathOfDirectory).filter(os.isFile): Seq[Path]
            }.labelExceptionWith(
              s"Could not list files within directory tree for ${underline(absolutePathOfDirectory)}."
            ).reflect
          else
            left(
              s"Path ${underline(absolutePathOfDirectory)} is not a directory."
            ).reflect

        val contents = containedFiles.traverse { path =>
          val relativePathWorkflow = IO {
            path.relativeTo(absolutePathOfDirectory)
          }.labelExceptionWith(
            s"Unexpected error: could not determine relative path of ${underline(path)} in relation to ${underline(absolutePathOfDirectory)}."
          )

          val contentWorkflow = IO {
            os.read(path).taggedWith[Tags.Content]
          }.labelExceptionWith(
            s"Could not read contents of file ${underline(path)}."
          )

          reify {
            relativePathWorkflow.reflect -> contentWorkflow.reflect
          }
        }.reflect

        Map.from(contents) -> absolutePathOfDirectory
      }
    end contentsOf

    def changes(
        before: Map[RelPath, String @@ Tags.Content],
        after: Map[RelPath, String @@ Tags.Content]
    ): Map[RelPath, Change] =
      val deletedPaths  = (before.keySet diff after.keySet).toSeq
      val addedPaths    = (after.keySet diff before.keySet).toSeq
      val modifiedPaths = (before.keySet intersect after.keySet).toSeq

      Map.from(
        deletedPaths.map(path => path -> Change.Deletion) ++ addedPaths.map(
          path => path -> Change.Addition(after(path))
        ) ++ modifiedPaths.collect({ (path: RelPath) =>
          val contentBefore = before(path)
          val contentAfter  = after(path)
          Option.when(contentAfter != contentBefore)(
            path -> Change.Modification(contentAfter)
          )
        }.unlift)
      )
    end changes

    def mergeInputsOf(
        baseDirectory: Path,
        ourDirectory: Path,
        theirDirectory: Path
    )(
        baseContents: Map[RelPath, String @@ Tags.Content],
        ourChanges: Map[RelPath, Change],
        theirChanges: Map[RelPath, Change]
    ): Workflow[List[(RelPath, MergeInput)]] =

      val outerJoin = ourChanges.mergeByKey(theirChanges)

      outerJoin.toList
        .traverse {
          case (path, (None, None)) =>
            throw IllegalStateException(s"Neither side present for path $path")

          case (
                path,
                (
                  Some(_: Change.Addition),
                  Some(Change.Deletion | _: Change.Modification)
                )
              ) =>
            left(
              s"Unexpected error: file ${underline(path)} has been added in our directory ${underline(ourDirectory)} and either deleted from or modified in their directory ${underline(theirDirectory)}."
            )

          case (
                path,
                (
                  Some(Change.Deletion | _: Change.Modification),
                  Some(_: Change.Addition)
                )
              ) =>
            left(
              s"Unexpected error: file ${underline(path)} has been either deleted from or modified in our directory ${underline(ourDirectory)} and added in their directory ${underline(theirDirectory)}."
            )

          case (
                path,
                (Some(ourModification: Change.Modification), None)
              ) =>
            val baseContent = baseContents(path)
            right(path -> JustOurModification(ourModification, baseContent))

          case (
                path,
                (None, Some(theirModification: Change.Modification))
              ) =>
            val baseContent = baseContents(path)
            right(path -> JustTheirModification(theirModification, baseContent))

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
                (Some(Change.Deletion), None)
              ) =>
            val baseContent = baseContents(path)
            right(path -> JustOurDeletion(baseContent))

          case (
                path,
                (None, Some(Change.Deletion))
              ) =>
            val baseContent = baseContents(path)
            right(path -> JustTheirDeletion(baseContent))

          case (
                path,
                (
                  Some(ourModification: Change.Modification),
                  Some(Change.Deletion)
                )
              ) =>
            val baseContent = baseContents(path)
            right(
              path -> OurModificationAndTheirDeletion(
                ourModification,
                baseContent
              )
            )

          case (
                path,
                (
                  Some(Change.Deletion),
                  Some(theirModification: Change.Modification)
                )
              ) =>
            val baseContent = baseContents(path)
            right(
              path -> TheirModificationAndOurDeletion(
                theirModification,
                baseContent
              )
            )

          case (
                path,
                (
                  Some(ourAddition: Change.Addition),
                  Some(theirAddition: Change.Addition)
                )
              ) =>
            right(path -> BothContributeAnAddition(ourAddition, theirAddition))

          case (
                path,
                (
                  Some(ourModification: Change.Modification),
                  Some(theirModification: Change.Modification)
                )
              ) =>

            val baseContent = baseContents(path)
            right(
              path -> BothContributeAModification(
                ourModification,
                theirModification,
                baseContent
              )
            )

          case (
                path,
                (
                  Some(Change.Deletion),
                  Some(Change.Deletion)
                )
              ) =>
            val baseContent = baseContents(path)
            right(path -> BothContributeADeletion(baseContent))
        }
    end mergeInputsOf

    def mergeAndLogOutcome(
        baseDirectory: Path,
        ourDirectory: Path,
        theirDirectory: Path,
        configuration: Configuration,
        minimumMoveSize: Int,
        report: Boolean = false,
        diagramCapabilities: Option[TerminalCapabilities] = None,
        diagramStyle: DiagramStyle = DiagramStyle.Auto
    )(
        mergeInputs: List[(RelPath, MergeInput)]
    ): Workflow[Int @@ Tags.ExitCode] =
      reify {
        val mergeOutcome = merge(
          baseDirectory,
          ourDirectory,
          theirDirectory,
          configuration,
          minimumMoveSize,
          report,
          diagramCapabilities,
          diagramStyle
        )(mergeInputs).reflect

        if mergeOutcome.cleanlyMerged then
          right(())
            .logOperation(
              "Successful merge."
            )
            .reflect
          successfulMerge
        else
          right(())
            .logOperation(
              (mergeOutcome.hasConflicts, mergeOutcome.hasConvergences) match
                case (true, true) =>
                  "Merge conflicts and converging moves found, handing over for further resolution..."
                case (true, false) =>
                  "Merge conflicts found, handing over for further resolution..."
                case (false, true) =>
                  "Converging moves found, handing over for further resolution..."
                case (false, false) =>
                  "Successful merge."
            )
            .reflect
          conflictedMerge
        end if
      }
    end mergeAndLogOutcome

    private def merge(
        baseDirectory: Path,
        ourDirectory: Path,
        theirDirectory: Path,
        configuration: Configuration,
        minimumMoveSize: Int,
        report: Boolean,
        diagramCapabilities: Option[TerminalCapabilities],
        diagramStyle: DiagramStyle
    )(
        mergeInputs: List[(RelPath, MergeInput)]
    ): Workflow[MergeOutcome] =
      given Order[Token] with
        override def compare(x: Token, y: Token): Int =
          Token.comparison(x, y)
        override def eqv(x: Token, y: Token): Boolean =
          Token.equality(x, y)
      end given
      given Funnel[Token] = Token.funnel
      given HashFunction  = Hashing.murmur3_32_fixed()

      enum PresentInMergeOutcome:
        case Added
        case Modified
      end PresentInMergeOutcome

      // TODO: why bother to *reconstruct* the content maps when the calling
      // context already has them, albeit in terms of raw content and not
      // tokens?

      val (
        baseContentsByPath,
        leftContentsByPath,
        rightContentsByPath,
        newOrModifiedPathsOnLeftOrRight
      ) =
        mergeInputs.foldLeft(
          (
            Map.empty[RelPath, IndexedSeq[Token]],
            Map.empty[RelPath, IndexedSeq[Token]],
            Map.empty[RelPath, IndexedSeq[Token]],
            Map.empty[RelPath, PresentInMergeOutcome]
          )
        ) {
          case (
                (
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
                    baseContent
                  ) =>
                val baseContentTokens = baseContent.asTokens

                (
                  baseContentsByPath + (path -> baseContentTokens),
                  leftContentsByPath + (path -> ourModification.content.asTokens),
                  rightContentsByPath + (path -> baseContentTokens),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                )

              case JustTheirModification(
                    theirModification,
                    baseContent
                  ) =>
                val baseContentTokens = baseContent.asTokens

                (
                  baseContentsByPath + (path -> baseContentTokens),
                  leftContentsByPath + (path -> baseContentTokens),
                  rightContentsByPath + (path -> theirModification.content.asTokens),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                )

              case JustOurAddition(ourAddition) =>
                (
                  baseContentsByPath,
                  leftContentsByPath + (path -> ourAddition.content.asTokens),
                  rightContentsByPath,
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Added)
                )

              case JustTheirAddition(theirAddition) =>
                (
                  baseContentsByPath,
                  leftContentsByPath,
                  rightContentsByPath + (path -> theirAddition.content.asTokens),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Added)
                )

              case JustOurDeletion(baseContent) =>
                val baseContentTokens = baseContent.asTokens

                (
                  baseContentsByPath + (path -> baseContentTokens),
                  leftContentsByPath,
                  rightContentsByPath + (path -> baseContentTokens),
                  newOrModifiedPathsOnLeftOrRight
                )

              case JustTheirDeletion(baseContent) =>
                val baseContentTokens = baseContent.asTokens

                (
                  baseContentsByPath + (path -> baseContentTokens),
                  leftContentsByPath + (path -> baseContentTokens),
                  rightContentsByPath,
                  newOrModifiedPathsOnLeftOrRight
                )

              case OurModificationAndTheirDeletion(
                    ourModification,
                    baseContent
                  ) =>
                (
                  baseContentsByPath + (path -> baseContent.asTokens),
                  leftContentsByPath + (path -> ourModification.content.asTokens),
                  rightContentsByPath,
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                )

              case TheirModificationAndOurDeletion(
                    theirModification,
                    baseContent
                  ) =>
                (
                  baseContentsByPath + (path -> baseContent.asTokens),
                  leftContentsByPath,
                  rightContentsByPath + (path -> theirModification.content.asTokens),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                )

              case BothContributeAnAddition(
                    ourAddition,
                    theirAddition
                  ) =>
                (
                  baseContentsByPath,
                  leftContentsByPath + (path -> ourAddition.content.asTokens),
                  rightContentsByPath + (path -> theirAddition.content.asTokens),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Added)
                )

              case BothContributeAModification(
                    ourModification,
                    theirModification,
                    baseContent
                  ) =>
                (
                  baseContentsByPath + (path -> baseContent.asTokens),
                  leftContentsByPath + (path -> ourModification.content.asTokens),
                  rightContentsByPath + (path -> theirModification.content.asTokens),
                  newOrModifiedPathsOnLeftOrRight + (path -> PresentInMergeOutcome.Modified)
                )

              case BothContributeADeletion(baseContent) =>
                (
                  baseContentsByPath + (path -> baseContent.asTokens),
                  leftContentsByPath,
                  rightContentsByPath,
                  newOrModifiedPathsOnLeftOrRight
                )
        }

      val baseSources = MappedContentSourcesOfTokens(
        baseContentsByPath,
        label = s"BASE: $baseDirectory"
      )

      val leftSources = MappedContentSourcesOfTokens(
        leftContentsByPath,
        label = s"OURS: $ourDirectory"
      )

      val rightSources = MappedContentSourcesOfTokens(
        rightContentsByPath,
        label = s"THEIRS: $theirDirectory"
      )

      case class AccumulatedMergeState(
          hasConflicts: Boolean,
          hasConvergences: Boolean,
          deletedPathsByLeftRenamePath: Map[RelPath, RelPath],
          deletedPathsByRightRenamePath: Map[RelPath, RelPath],
          conflictingDeletedPathsByLeftRenamePath: Map[RelPath, RelPath],
          conflictingDeletedPathsByRightRenamePath: Map[RelPath, RelPath],
          conflictingAdditionPathsAndConvergences: Map[RelPath, Boolean]
      ):
        def mergeOutcome: MergeOutcome =
          MergeOutcome(
            hasConflicts = hasConflicts,
            hasConvergences = hasConvergences
          )

        // NOTE: no need to yield an updated `AccumulatedMergeState` with
        // `hasConflicts` as true - this is done upstream already.
        def reportConflictingAdditionsTakingRenamesIntoAccount: Workflow[Unit] =
          conflictingAdditionPathsAndConvergences.toSeq
            .traverse_ { case (path, pathHasConvergences) =>
              val prefix =
                if pathHasConvergences then "Conflict and convergence"
                else "Conflict"
              val suffix =
                if pathHasConvergences then
                  ", with converging moves requiring further resolution"
                else ""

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
                    s"$prefix - file ${underline(path)} was added in our directory ${underline(ourDirectory)} and added in their directory ${underline(theirDirectory)}$suffix."
                  )
                case (Some(originalPathRenamedOnTheLeft), None) =>
                  right(()).logOperation(
                    s"$prefix - file ${underline(path)} is a rename in our directory ${underline(ourDirectory)} of ${underline(originalPathRenamedOnTheLeft)} and added in their directory ${underline(theirDirectory)}$suffix."
                  )
                case (None, Some(originalPathRenamedOnTheRight)) =>
                  right(()).logOperation(
                    s"$prefix - file ${underline(path)} was added in our directory ${underline(ourDirectory)} and is a rename in their directory ${underline(theirDirectory)} of ${underline(originalPathRenamedOnTheRight)}$suffix."
                  )
                case (
                      Some(originalPathRenamedOnTheLeft),
                      Some(originalPathRenamedOnTheRight)
                    ) =>
                  right(()).logOperation(
                    s"$prefix - file ${underline(path)} is a rename in our directory ${underline(ourDirectory)} of ${underline(originalPathRenamedOnTheLeft)} and is a rename in their directory ${underline(theirDirectory)} of ${underline(originalPathRenamedOnTheRight)}$suffix."
                  )
              end match
            }

        def reportLeftRenamesConflictingWithRightDeletions
            : Workflow[AccumulatedMergeState] =
          conflictingDeletedPathsByLeftRenamePath.toSeq
            .foldM(this) {
              case (partialResult, (leftRenamedPath, conflictingDeletedPath)) =>
                reify {
                  right(())
                    .logOperation(
                      s"Conflict - file ${underline(conflictingDeletedPath)} was renamed in our directory ${underline(ourDirectory)} to ${underline(leftRenamedPath)} and deleted in their directory ${underline(theirDirectory)}."
                    )
                    .reflect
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
                  right(())
                    .logOperation(
                      s"Conflict - file ${underline(conflictingDeletedPath)} was deleted in our directory ${underline(ourDirectory)} and renamed in their directory ${underline(theirDirectory)} to ${underline(rightRenamedPath)}."
                    )
                    .reflect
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
          conflictingAdditionPathsAndConvergences = Map.empty
        )
      end AccumulatedMergeState

      case class FileRelocationReport(
          description: String,
          leftRenamePaths: Set[RelPath],
          rightRenamePaths: Set[RelPath]
      )

      def fileRenamingReportUsing(
          sectionedCode: SectionedCode[RelPath, Token],
          moveDestinationsReport: MoveDestinationsReport[Section[Token]]
      )(path: RelPath): Option[FileRelocationReport] =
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
          def destinationPathIsForARename(path: RelPath) =
            PresentInMergeOutcome.Added == newOrModifiedPathsOnLeftOrRight(path)

          val (leftRenamePaths, leftTransplantPaths) =
            leftDestinationPaths.partition(destinationPathIsForARename)

          val (rightRenamePaths, rightTransplantPaths) =
            rightDestinationPaths.partition(destinationPathIsForARename)

          def destinationDetailsFor(possessive: String, directory: Path)(
              destinationPaths: Set[RelPath]
          ): Option[String] =
            Option.unless(destinationPaths.isEmpty)(
              s"in $possessive directory ${underline(directory)} " ++ (if 1 < destinationPaths.size
                                                                       then
                                                                         s"into files ${destinationPaths.map(underline).mkString(", ")}"
                                                                       else
                                                                         s"to file ${underline(destinationPaths.head)}")
            )

          val leftRenamingDetails =
            destinationDetailsFor(possessive = "our", ourDirectory)(
              leftRenamePaths
            )

          val leftTransplantationDetails =
            destinationDetailsFor(possessive = "our", ourDirectory)(
              leftTransplantPaths
            )

          val rightRenamingDetails =
            destinationDetailsFor(possessive = "their", theirDirectory)(
              rightRenamePaths
            )

          val rightTransplantationDetails =
            destinationDetailsFor(possessive = "their", theirDirectory)(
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

      reify {
        val sectionedCode: SectionedCode[RelPath, Token] = EitherT
          .fromEither[WorkflowLogWriter] {
            SectionedCode.of(baseSources, leftSources, rightSources)(
              configuration.copy(label = "Match analysis")
            )
          }
          .leftMap(_.toString.taggedWith[Tags.ErrorMessage])
          .reflect

        val (mergeResultsByPath, moveDestinationsReport) =
          given ProgressRecording = configuration.progressRecording

          sectionedCode.merge(minimumMoveSize = minimumMoveSize)
        end val

        if report then
          moveDestinationsReport.summarizeInText
            .foldLeft(right(()))(
              _ `logOperation` _
            )
            .reflect
        end if

        val fileRenamingReport = fileRenamingReportUsing(
          sectionedCode,
          moveDestinationsReport
        )

        val accumulatedMergeState = mergeInputs
          .foldM(
            AccumulatedMergeState.initial
          ) { case (partialResult, (path, mergeInput)) =>
            def recordConflictedMergeOfAddedFile(
                ourDirectory: Path,
                theirDirectory: Path
            )(
                partialResult: AccumulatedMergeState,
                path: RelPath,
                leftContent: String @@ Tags.Content,
                rightContent: String @@ Tags.Content,
                hasConvergences: Boolean = false
            ) =
              reify {
                writeFileFor(ourDirectory)(path, leftContent).reflect
                writeFileFor(theirDirectory)(path, rightContent).reflect
                partialResult.copy(
                  hasConflicts = true,
                  hasConvergences =
                    partialResult.hasConvergences || hasConvergences,
                  conflictingAdditionPathsAndConvergences =
                    partialResult.conflictingAdditionPathsAndConvergences + (path -> hasConvergences)
                )
              }

            def recordConflictedMergeOfModifiedFile(
                baseDirectory: Path,
                ourDirectory: Path,
                theirDirectory: Path
            )(
                partialResult: AccumulatedMergeState,
                path: RelPath,
                baseContent: String @@ Tags.Content,
                leftContent: String @@ Tags.Content,
                rightContent: String @@ Tags.Content,
                hasConvergences: Boolean = false
            ) =
              reify {
                writeFileFor(baseDirectory)(path, baseContent).reflect
                writeFileFor(ourDirectory)(path, leftContent).reflect
                val prefix =
                  if hasConvergences then "Conflict and convergence"
                  else "Conflict"
                val suffix =
                  if hasConvergences then
                    ", with converging moves requiring further resolution"
                  else ""
                writeFileFor(theirDirectory)(path, rightContent)
                  .logOperation(
                    s"$prefix - file ${underline(path)} was modified in our directory ${underline(
                        ourDirectory
                      )} and modified in their directory ${underline(theirDirectory)}$suffix."
                  )
                  .reflect
                partialResult.copy(
                  hasConflicts = true,
                  hasConvergences =
                    partialResult.hasConvergences || hasConvergences
                )
              }

            def recordConvergedMergeOfFile(
                baseDirectory: Path,
                ourDirectory: Path,
                theirDirectory: Path
            )(
                accumulatedMergeState: AccumulatedMergeState,
                path: RelPath,
                convergedFileContent: String @@ Tags.Content
            ) =
              reify {
                writeFileFor(baseDirectory)(path, convergedFileContent).reflect
                writeFileFor(ourDirectory)(path, convergedFileContent).reflect
                writeFileFor(theirDirectory)(
                  path,
                  convergedFileContent
                ).logOperation(
                  s"Convergence - file ${underline(path)} has converging moves requiring further resolution."
                ).reflect
                accumulatedMergeState.copy(hasConvergences = true)
              }

            def recordCleanMergeOfFile(
                baseDirectory: Path,
                ourDirectory: Path,
                theirDirectory: Path
            )(
                accumulatedMergeState: AccumulatedMergeState,
                path: RelPath,
                mergedFileContent: String @@ Tags.Content
            ) =
              reify {
                writeFileFor(baseDirectory)(path, mergedFileContent).reflect
                writeFileFor(ourDirectory)(path, mergedFileContent).reflect
                writeFileFor(theirDirectory)(
                  path,
                  mergedFileContent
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

            def justOurSidesViewOfTheMergedContentAt(path: RelPath) =
              (mergeResultsByPath(path): @unchecked) match
                case FullyMerged(mergedTokens)                  => mergedTokens
                case MergedWithConflicts(_, ourMergedTokens, _) =>
                  ourMergedTokens
                case MergedWithConvergences(mergedTokens) => mergedTokens
                case MergedWithConflictsAndConvergences(
                      _,
                      ourMergedTokens,
                      _
                    ) =>
                  ourMergedTokens

            def justTheirSidesViewOfTheMergedContentAt(path: RelPath) =
              (mergeResultsByPath(path): @unchecked) match
                case FullyMerged(mergedTokens) => mergedTokens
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
                    baseContent
                  ) =>
                (mergeResultsByPath(path): @unchecked) match
                  case FullyMerged(tokens) =>
                    val mergedFileContent = reconstituteContentFrom(tokens)

                    val ourModificationWasTweakedByTheMerge =
                      mergedFileContent != ourModification.content

                    if ourModificationWasTweakedByTheMerge then
                      recordCleanMergeOfFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        mergedFileContent
                      )
                    else
                      reify {
                        copyFileOver(ourDirectory, baseDirectory)(path).reflect
                        copyFileOver(ourDirectory, theirDirectory)(path).reflect
                        partialResult
                      }
                    end if

                  case MergedWithConvergences(tokens) =>
                    reify {
                      val recordedState = recordConvergedMergeOfFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        reconstituteContentFrom(tokens)
                      ).reflect

                      captureRenamesOfPathModified(recordedState).reflect
                    }

                  case MergedWithConflicts(
                        baseTokens,
                        leftTokens,
                        rightTokens
                      ) =>
                    val baseContent  = reconstituteContentFrom(baseTokens)
                    val leftContent  = reconstituteContentFrom(leftTokens)
                    val rightContent = reconstituteContentFrom(rightTokens)

                    reify {
                      val recordedState = recordConflictedMergeOfModifiedFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent
                      ).reflect

                      captureRenamesOfPathModified(recordedState).reflect
                    }

                  case MergedWithConflictsAndConvergences(
                        baseTokens,
                        leftTokens,
                        rightTokens
                      ) =>
                    val baseContent  = reconstituteContentFrom(baseTokens)
                    val leftContent  = reconstituteContentFrom(leftTokens)
                    val rightContent = reconstituteContentFrom(rightTokens)

                    reify {
                      val recordedState = recordConflictedMergeOfModifiedFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      ).reflect

                      captureRenamesOfPathModified(recordedState).reflect
                    }

              case JustTheirModification(
                    theirModification,
                    baseContent
                  ) =>
                (mergeResultsByPath(path): @unchecked) match
                  case FullyMerged(tokens) =>
                    val mergedFileContent = reconstituteContentFrom(tokens)

                    val theirModificationWasTweakedByTheMerge =
                      mergedFileContent != theirModification.content

                    if theirModificationWasTweakedByTheMerge then
                      recordCleanMergeOfFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        mergedFileContent
                      )
                    else
                      reify {
                        copyFileOver(theirDirectory, baseDirectory)(
                          path
                        ).reflect
                        copyFileOver(theirDirectory, ourDirectory)(path).reflect
                        partialResult
                      }
                    end if

                  case MergedWithConvergences(tokens) =>
                    reify {
                      val recordedState = recordConvergedMergeOfFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        reconstituteContentFrom(tokens)
                      ).reflect

                      captureRenamesOfPathModified(recordedState).reflect
                    }

                  case MergedWithConflicts(
                        baseTokens,
                        leftTokens,
                        rightTokens
                      ) =>
                    val baseContent  = reconstituteContentFrom(baseTokens)
                    val leftContent  = reconstituteContentFrom(leftTokens)
                    val rightContent = reconstituteContentFrom(rightTokens)

                    reify {
                      val recordedState = recordConflictedMergeOfModifiedFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent
                      ).reflect

                      captureRenamesOfPathModified(recordedState).reflect
                    }

                  case MergedWithConflictsAndConvergences(
                        baseTokens,
                        leftTokens,
                        rightTokens
                      ) =>
                    val baseContent  = reconstituteContentFrom(baseTokens)
                    val leftContent  = reconstituteContentFrom(leftTokens)
                    val rightContent = reconstituteContentFrom(rightTokens)

                    reify {
                      val recordedState = recordConflictedMergeOfModifiedFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      ).reflect

                      captureRenamesOfPathModified(recordedState).reflect
                    }

              case JustOurAddition(ourAddition) =>
                (mergeResultsByPath(path): @unchecked) match
                  case FullyMerged(tokens) =>
                    val mergedFileContent = reconstituteContentFrom(tokens)

                    val ourAdditionWasTweakedByTheMerge =
                      mergedFileContent != ourAddition.content

                    if ourAdditionWasTweakedByTheMerge then
                      recordCleanMergeOfFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        mergedFileContent
                      )
                    else
                      reify {
                        copyFileOver(ourDirectory, baseDirectory)(path).reflect
                        copyFileOver(ourDirectory, theirDirectory)(path).reflect
                        partialResult
                      }
                    end if

                  case MergedWithConvergences(tokens) =>
                    recordConvergedMergeOfFile(
                      baseDirectory,
                      ourDirectory,
                      theirDirectory
                    )(
                      partialResult,
                      path,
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
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent
                      )
                    else
                      recordConflictedMergeOfAddedFile(
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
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
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                    else
                      recordConflictedMergeOfAddedFile(
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                    end if

              case JustTheirAddition(theirAddition) =>
                (mergeResultsByPath(path): @unchecked) match
                  case FullyMerged(tokens) =>
                    val mergedFileContent = reconstituteContentFrom(tokens)

                    val theirAdditionWasTweakedByTheMerge =
                      mergedFileContent != theirAddition.content

                    if theirAdditionWasTweakedByTheMerge then
                      recordCleanMergeOfFile(
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        mergedFileContent
                      )
                    else
                      reify {
                        copyFileOver(theirDirectory, baseDirectory)(
                          path
                        ).reflect
                        copyFileOver(theirDirectory, ourDirectory)(path).reflect
                        partialResult
                      }
                    end if

                  case MergedWithConvergences(tokens) =>
                    recordConvergedMergeOfFile(
                      baseDirectory,
                      ourDirectory,
                      theirDirectory
                    )(
                      partialResult,
                      path,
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
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent
                      )
                    else
                      recordConflictedMergeOfAddedFile(
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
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
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                    else
                      recordConflictedMergeOfAddedFile(
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                    end if

              case JustOurDeletion(_) =>
                // NOTE: we don't consult `mergeResultsByPath` because we know
                // the outcome already. This is important, because deletion of
                // an entire file on just one side is treated as a special case
                // by `SectionedCodeExtension.merge` and does not necessarily
                // remove the content.
                reify {
                  deleteFile(baseDirectory)(path).reflect
                  deleteFile(theirDirectory)(path).reflect
                  captureRenamesOfPathDeletedOnJustOneSide(
                    partialResult
                  ).reflect
                }

              case JustTheirDeletion(_) =>
                // NOTE: we don't consult `mergeResultsByPath` because we know
                // the outcome already. This is important, because deletion of
                // an entire file on just one side is treated as a special case
                // by `SectionedCodeExtension.merge` and does not necessarily
                // remove the content.
                reify {
                  deleteFile(baseDirectory)(path).reflect
                  deleteFile(ourDirectory)(path).reflect
                  captureRenamesOfPathDeletedOnJustOneSide(
                    partialResult
                  ).reflect
                }

              case OurModificationAndTheirDeletion(
                    ourModification,
                    baseContent
                  ) =>
                val tokens = justOurSidesViewOfTheMergedContentAt(path)
                val pathHasConvergences =
                  mergeResultsByPath(path).hasConvergences

                val mergedFileContent = reconstituteContentFrom(tokens)
                val ourModificationWasTweakedByTheMerge =
                  mergedFileContent != ourModification.content

                if mergedFileContent.isEmpty && fileRenamingReport(
                    path
                  ).isDefined
                then
                  // If our content was modified to being empty, this is
                  // taken to mean that all of our original content has been
                  // migrated to one or more other files. We can therefore
                  // resolve this as a deletion.
                  reify {
                    deleteFile(baseDirectory)(path).reflect
                    deleteFile(ourDirectory)(path).reflect
                    captureRenamesOfPathDeletedOnJustOneSide(
                      partialResult
                    ).reflect
                  }
                else
                  reify {
                    val recordedState =
                      if ourModificationWasTweakedByTheMerge then
                        writeFileFor(ourDirectory)(path, mergedFileContent)
                          .logOperation(
                            s"Conflict - file ${underline(path)} was modified in our directory ${underline(ourDirectory)} and deleted from their directory ${underline(theirDirectory)}."
                          )
                          .reflect
                        partialResult.copy(
                          hasConflicts = true,
                          hasConvergences =
                            partialResult.hasConvergences || pathHasConvergences
                        )
                      else
                        // The modified file is already present in our
                        // directory; we just leave it there.
                        right(partialResult.copy(hasConflicts = true))
                          .logOperation(
                            s"Conflict - file ${underline(path)} was modified in our directory ${underline(ourDirectory)} and deleted from their directory ${underline(theirDirectory)}."
                          )
                          .reflect
                      end if
                    end recordedState

                    captureRenamesOfPathModified(recordedState).reflect
                  }
                end if

              case TheirModificationAndOurDeletion(theirModification, _) =>
                val tokens = justTheirSidesViewOfTheMergedContentAt(path)
                val pathHasConvergences =
                  mergeResultsByPath(path).hasConvergences

                val mergedFileContent = reconstituteContentFrom(tokens)
                val theirModificationWasTweakedByTheMerge =
                  mergedFileContent != theirModification.content

                if mergedFileContent.isEmpty && fileRenamingReport(
                    path
                  ).isDefined
                then
                  // If their content was modified to being empty, this is taken
                  // to mean that all of their original content has been
                  // migrated to one or more other files. We can therefore
                  // resolve this as a deletion.
                  reify {
                    deleteFile(baseDirectory)(path).reflect
                    deleteFile(theirDirectory)(path).reflect
                    captureRenamesOfPathDeletedOnJustOneSide(
                      partialResult
                    ).reflect
                  }
                else
                  reify {
                    val recordedState =
                      if theirModificationWasTweakedByTheMerge then
                        writeFileFor(theirDirectory)(path, mergedFileContent)
                          .logOperation(
                            s"Conflict - file ${underline(path)} was deleted from our directory ${underline(ourDirectory)} and modified in their directory ${underline(theirDirectory)}."
                          )
                          .reflect
                        partialResult.copy(
                          hasConflicts = true,
                          hasConvergences =
                            partialResult.hasConvergences || pathHasConvergences
                        )
                      else
                        // The modified file is already present in their
                        // directory; we just leave it there.
                        right(partialResult.copy(hasConflicts = true))
                          .logOperation(
                            s"Conflict - file ${underline(path)} was deleted from our directory ${underline(ourDirectory)} and modified in their directory ${underline(theirDirectory)}."
                          )
                          .reflect
                      end if
                    end recordedState

                    captureRenamesOfPathModified(recordedState).reflect
                  }
                end if

              case BothContributeAnAddition(_, _) =>
                (mergeResultsByPath(path): @unchecked) match
                  case FullyMerged(tokens) =>
                    val mergedFileContent = reconstituteContentFrom(tokens)

                    recordCleanMergeOfFile(
                      baseDirectory,
                      ourDirectory,
                      theirDirectory
                    )(
                      partialResult,
                      path,
                      mergedFileContent
                    )

                  case MergedWithConvergences(tokens) =>
                    recordConvergedMergeOfFile(
                      baseDirectory,
                      ourDirectory,
                      theirDirectory
                    )(
                      partialResult,
                      path,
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
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent
                      )
                    else
                      recordConflictedMergeOfAddedFile(
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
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
                        baseDirectory,
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        baseContent,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                    else
                      recordConflictedMergeOfAddedFile(
                        ourDirectory,
                        theirDirectory
                      )(
                        partialResult,
                        path,
                        leftContent,
                        rightContent,
                        hasConvergences = true
                      )
                    end if

              case BothContributeAModification(
                    _,
                    _,
                    _
                  ) =>
                (mergeResultsByPath(path): @unchecked) match
                  case FullyMerged(tokens) =>
                    val mergedFileContent = reconstituteContentFrom(tokens)

                    recordCleanMergeOfFile(
                      baseDirectory,
                      ourDirectory,
                      theirDirectory
                    )(
                      partialResult,
                      path,
                      mergedFileContent
                    )

                  case MergedWithConvergences(tokens) =>
                    recordConvergedMergeOfFile(
                      baseDirectory,
                      ourDirectory,
                      theirDirectory
                    )(
                      partialResult,
                      path,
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
                      baseDirectory,
                      ourDirectory,
                      theirDirectory
                    )(
                      partialResult,
                      path,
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
                      baseDirectory,
                      ourDirectory,
                      theirDirectory
                    )(
                      partialResult,
                      path,
                      baseContent,
                      leftContent,
                      rightContent,
                      hasConvergences = true
                    )

              case BothContributeADeletion(_) =>
                fileRenamingReport(path).fold(ifEmpty = reify {
                  deleteFile(baseDirectory)(path)
                    .logOperation(
                      s"Coincidental deletion of file ${underline(path)} from our directory ${underline(ourDirectory)} and from their directory ${underline(theirDirectory)}."
                    )
                    .reflect
                  partialResult
                }) {
                  case FileRelocationReport(
                        description,
                        leftRenamePaths,
                        rightRenamePaths
                      ) =>
                    (
                      leftRenamePaths.nonEmpty,
                      rightRenamePaths.nonEmpty
                    ) match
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
                        reify {
                          deleteFile(baseDirectory)(path)
                            .logOperation(
                              description
                            )
                            .reflect
                          partialResult
                        }
                }
            end match
          }
          .reflect

        accumulatedMergeState.reportConflictingAdditionsTakingRenamesIntoAccount.reflect

        val withRenameVersusDeletionConflicts =
          accumulatedMergeState.reportLeftRenamesConflictingWithRightDeletions
            .flatMap(_.reportLeftDeletionsConflictingWithRightRenames)
            .reflect

        diagramCapabilities match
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
            CodeMotionDiagram.render(
              summary,
              formatPath = (p: RelPath) => p.toString,
              options = DiagramRenderOptions(
                width = caps.width,
                style = diagramStyle,
                useColor = caps.useColor,
                useUnicode = caps.useUnicode
              )
            ) match
              case Some(diagram) => right(()).logOperation(diagram).reflect
              case None          =>
            end match
          case None =>
        end match

        withRenameVersusDeletionConflicts.mergeOutcome
      }
    end merge

    private def deleteFile(directory: Path)(path: RelPath): Workflow[Unit] =
      reify {
        IO {
          os.remove(directory / path): Unit
        }.labelExceptionWith(errorMessage =
          s"Unexpected error: could not delete file ${underline(path)} from directory tree ${underline(directory)}."
        ).reflect
      }

    private def copyFileOver(sourceDirectory: Path, targetDirectory: Path)(
        path: RelPath
    ): Workflow[Unit] =
      reify {
        IO {
          os.copy.over(
            sourceDirectory / path,
            targetDirectory / path,
            createFolders = true
          )
        }.labelExceptionWith(errorMessage =
          s"Unexpected error: could not copy file ${underline(path)} from ${underline(sourceDirectory)} into target directory ${underline(targetDirectory)}."
        ).reflect
      }

    private def reconstituteContentFrom(
        tokens: Seq[Token]
    ): String @@ Main.Tags.Content =
      tokens.map(_.text).mkString.taggedWith[Tags.Content]

    private def writeFileFor(directory: Path)(
        path: RelPath,
        content: String @@ Tags.Content
    ): Workflow[Unit] =
      reify {
        val absolutePath = IO { directory / path }
          .labelExceptionWith(
            s"Unexpected error: could not create absolute path for ${underline(path)} relative to directory ${underline(directory)}."
          )
          .reflect

        IO {
          os.write.over(absolutePath, content, createFolders = true)
        }.labelExceptionWith(errorMessage =
          s"Unexpected error - could not write to file ${underline(absolutePath)}."
        ).reflect
      }

  end InWorkingDirectory

  object ApplicationRequest:
    val default: ApplicationRequest = ApplicationRequest(
      mergeSideDirectories = Seq.empty,
      quiet = true,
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

  object Tags:
    trait Mode
    trait BlobId
    trait Content
    trait CommitOrBranchName
    trait ErrorMessage
    trait ExitCode
    trait StageIndex
  end Tags

end Main
