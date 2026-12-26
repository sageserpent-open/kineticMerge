package com.sageserpent.kineticmerge.core

import cats.kernel.Order
import com.google.common.hash.{Funnel, HashFunction, Hashing}
import com.sageserpent.kineticmerge.core.CodeMotionSummary.*
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.MatchAnalysis.Configuration
import com.sageserpent.kineticmerge.core.SectionedCodeExtension.*
import org.junit.jupiter.api.Test

class CodeMotionDiagramTest:
  given Order[Token] with
    override def compare(x: Token, y: Token): Int = Token.comparison(x, y)
    override def eqv(x: Token, y: Token): Boolean = Token.equality(x, y)
  end given
  given Funnel[Token]     = Token.funnel(_, _)
  given HashFunction      = Hashing.murmur3_32_fixed()
  given ProgressRecording = SilentProgressRecording

  private def tokenize(text: String): IndexedSeq[Token] =
    Token.tokens(text).get

  private def runMerge(
      base: Map[String, String],
      left: Map[String, String],
      right: Map[String, String],
      minimumMoveSize: Int = 5
  ): (
      SectionedCode[String, Token],
      MoveDestinationsReport[Section[Token]],
      LineLookup[String, Token]
  ) =
    val baseSources =
      MappedContentSourcesOfTokens(base.view.mapValues(tokenize).toMap, "base")
    val leftSources =
      MappedContentSourcesOfTokens(left.view.mapValues(tokenize).toMap, "left")
    val rightSources =
      MappedContentSourcesOfTokens(
        right.view.mapValues(tokenize).toMap,
        "right"
      )

    val config = Configuration(
      minimumMatchSize = 2,
      thresholdSizeFractionForMatching = 0,
      minimumAmbiguousMatchSize = 10,
      ambiguousMatchesThreshold = 20,
      progressRecording = SilentProgressRecording
    )

    val sectionedCode =
      SectionedCode.of(baseSources, leftSources, rightSources)(config).toTry.get

    val (_, report) = sectionedCode.merge(minimumMoveSize = minimumMoveSize)
    val lineLookup  =
      LineLookup.fromTokenSources(baseSources, leftSources, rightSources)

    (sectionedCode, report, lineLookup)
  end runMerge

  @Test
  def lineRangeAndLineCountHandleTrailingNewlinesAccurately(): Unit =
    val content = "alpha beta gamma\ndelta epsilon zeta\neta theta iota\n"
    val sources = MappedContentSourcesOfTokens(
      Map("a.txt" -> tokenize(content)),
      "test"
    )
    assert(sources.lineCountFor("a.txt") == Some(3))

    val firstLineTokens = tokenize("alpha beta gamma\n").size
    val firstSection    = sources.section("a.txt")(0, firstLineTokens)
    assert(sources.lineRangeFor(firstSection) == Some(1 -> 1))

    val secondLineTokens = tokenize("delta epsilon zeta\n").size
    val secondSection    =
      sources.section("a.txt")(firstLineTokens, secondLineTokens)
    assert(sources.lineRangeFor(secondSection) == Some(2 -> 2))

    val noTrailingNewline = MappedContentSourcesOfTokens(
      Map("b.txt" -> tokenize("one two\nthree four")),
      "test"
    )
    assert(noTrailingNewline.lineCountFor("b.txt") == Some(2))
  end lineRangeAndLineCountHandleTrailingNewlinesAccurately

  @Test
  def fileSplitCapturesBothMovedGroupAndStationaryLandmark(): Unit =
    val stayingHalf =
      """def stayingAlpha(x: Int): Int =
        |  val doubled = x * 2
        |  val shifted = doubled + 17
        |  shifted - 3
        |""".stripMargin
    val movedHalf =
      """def movedBeta(name: String): String =
        |  val trimmed = name.trim
        |  val upper = trimmed.toUpperCase
        |  s"hello $upper"
        |""".stripMargin
    val untouchedFile =
      """object Unrelated:
        |  val constantOne = 101
        |  val constantTwo = 202
        |""".stripMargin

    val base = Map(
      "src/core/Origin.scala"    -> (stayingHalf + "\n" + movedHalf),
      "src/core/Unrelated.scala" -> untouchedFile
    )
    val left = Map(
      "src/core/Origin.scala"    -> stayingHalf,
      "src/core/Extracted.scala" -> movedHalf,
      "src/core/Unrelated.scala" -> (untouchedFile + "  val constantThree = 303\n")
    )
    val right = Map(
      "src/core/Origin.scala"    -> (stayingHalf + "\n" + movedHalf),
      "src/core/Unrelated.scala" -> untouchedFile
    )

    val (sectionedCode, report, lineLookup) = runMerge(base, left, right)
    val summary = CodeMotionSummary.from(sectionedCode, report, lineLookup)

    assert(summary.selectedGroups.size == 1)
    assert(summary.omittedGroups.isEmpty)
    val group = summary.selectedGroups.head
    assert(group.kind == MoveKind.Ours)
    assert(group.source.path == "src/core/Origin.scala")
    assert(group.targetPaths == IndexedSeq("src/core/Extracted.scala"))

    // Active file Origin.scala keeps its stationary half as a landmark;
    // Unrelated.scala must NOT appear in stationaryRegionsByPath!
    assert(summary.stationaryRegionsByPath.contains("src/core/Origin.scala"))
    assert(
      !summary.stationaryRegionsByPath.contains("src/core/Unrelated.scala")
    )

    // Verify all styles render cleanly within width bounds
    for
      style <- Seq(
        DiagramStyle.Auto,
        DiagramStyle.Flow,
        DiagramStyle.Columns,
        DiagramStyle.Strips,
        DiagramStyle.Boxes
      )
      width      <- Seq(60, 80, 120, 160)
      useColor   <- Seq(true, false)
      useUnicode <- Seq(true, false)
    do
      val rendered = CodeMotionDiagram.render(
        summary,
        options = DiagramRenderOptions(
          width = width,
          style = style,
          useColor = useColor,
          useUnicode = useUnicode
        )
      )
      assert(rendered.isDefined)
      val lines = rendered.get.split("\n", -1)
      assert(lines.nonEmpty)
      lines.foreach { line =>
        val visibleLen = fansi.Str(line).length
        assert(visibleLen <= width)
      }
    end for
  end fileSplitCapturesBothMovedGroupAndStationaryLandmark

  @Test
  def nestedExtractionSplitsStationaryContextAroundCarvedOutMove(): Unit =
    val topBlock =
      """object Container:
        |  def topPart(a: Int, b: Int): Int =
        |    val sum = a + b
        |    val prod = a * b
        |    sum + prod + 42
        |""".stripMargin
    val middleExtracted =
      """  def extractedMiddle(input: List[String]): List[String] =
        |    val cleaned = input.map(_.trim).filter(_.nonEmpty)
        |    cleaned.distinct.sorted
        |""".stripMargin
    val bottomBlock =
      """  def bottomPart(flag: Boolean, value: Double): Double =
        |    if flag then value * 3.14159
        |    else value / 2.71828
        |""".stripMargin

    val base = Map(
      "Container.scala" -> (topBlock + "\n" + middleExtracted + "\n" + bottomBlock)
    )
    val left = Map(
      "Container.scala" -> (topBlock + "\n" + bottomBlock),
      "Helper.scala"    -> middleExtracted
    )
    val right = base

    val (sectionedCode, report, lineLookup) = runMerge(base, left, right)
    val summary = CodeMotionSummary.from(sectionedCode, report, lineLookup)

    assert(summary.selectedGroups.size == 1)
    assert(
      summary.selectedGroups.head.targetPaths == IndexedSeq("Helper.scala")
    )

    // Because `extractedMiddle` sits between `topBlock` and `bottomBlock` in
    // base, the stationary context must split into 2 regions (before and after)
    // rather than painting over the extracted move.
    val stationary = summary.stationaryRegionsByPath("Container.scala")
    assert(stationary.size == 2)
    val moveSpan = summary.selectedGroups.head.source
    assert(stationary(0).base.onePastEndOffset <= moveSpan.startOffset)
    assert(stationary(1).base.startOffset >= moveSpan.onePastEndOffset)
  end nestedExtractionSplitsStationaryContextAroundCarvedOutMove

  @Test
  def singletonFilteringRetainsNonSingletonsAndTopTokenMassSingletons(): Unit =
    def span(
        path: String,
        start: Int,
        size: Int,
        fileSize: Int
    ): CodeSpan[String] =
      CodeSpan(path, start, start + size, fileSize, None, None)

    // Construct a synthetic summary directly via `CodeMotionSummary` edge cases
    // by testing a realistic merge with 12 moved singletons (2 large, 10 small)
    // would be heavy; instead test `CodeMotionDiagram` + filtering via a real
    // small multi-file merge with 10 files (2 large moves + 8 tiny moves).
    val largeBodyA =
      (1 to 30).map(i => s"val largeAlpha$i = $i * 100").mkString("\n") + "\n"
    val largeBodyB =
      (1 to 25).map(i => s"val largeBeta$i = $i * 200").mkString("\n") + "\n"
    val smallBodies = (1 to 8).map(i =>
      s"small_$i.scala" -> s"def tinyFunc$i(arg$i: Int): Int = arg$i + ${1000 + i}\n"
    )

    val base = Map(
      "large_a.scala" -> largeBodyA,
      "large_b.scala" -> largeBodyB
    ) ++ smallBodies

    val left = Map(
      "moved_large_a.scala" -> largeBodyA,
      "moved_large_b.scala" -> largeBodyB
    ) ++ smallBodies.map { case (k, v) => s"moved_$k" -> v }

    val right = base

    val (sectionedCode, report, lineLookup) =
      runMerge(base, left, right, minimumMoveSize = 5)
    val summary = CodeMotionSummary.from(
      sectionedCode,
      report,
      lineLookup,
      filterConfig = FilterConfig(
        smallMergeBypassCount = 4,
        singletonCumulativeMassFraction = 0.75
      )
    )

    assert(summary.totalMovedGroups == 10)
    // The 2 large singletons dominate >75% of moved token mass, so the 8 tiny
    // singletons should be filtered into `omittedGroups`.
    assert(summary.selectedGroups.size == 2)
    assert(summary.omittedGroups.size == 8)
    assert(
      summary.selectedGroups.map(_.source.path).toSet == Set(
        "large_a.scala",
        "large_b.scala"
      )
    )

    val rendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(width = 100, useColor = false)
      )
      .get
    assert(rendered.contains("plus 8 smaller moves"))
    assert(rendered.contains("--report"))
  end singletonFilteringRetainsNonSingletonsAndTopTokenMassSingletons

  @Test
  def emptyMotionProducesNoDiagram(): Unit =
    val base = Map("A.scala" -> "val x = 1\nval y = 2\nval z = 3\n")
    val (sectionedCode, report, lineLookup) = runMerge(base, base, base)
    val summary = CodeMotionSummary.from(sectionedCode, report, lineLookup)
    assert(summary.isEmpty)
    assert(CodeMotionDiagram.render(summary).isEmpty)
  end emptyMotionProducesNoDiagram

  @Test
  def intraFileJumpCapturesStationaryAnchorAndRendersCleanly(): Unit =
    val movedMethod =
      """def alphaComputation(x: Int): Int =
        |  val step1 = x * 11
        |  val step2 = step1 + 29
        |  step2 - 7
        |""".stripMargin
    val stationaryChunk =
      """def stationaryAnchorOne(a: String): String =
        |  val s1 = a.trim.toLowerCase
        |  val s2 = s1.replace("foo", "bar")
        |  s2 + "_one"
        |
        |def stationaryAnchorTwo(b: String): String =
        |  val t1 = b.trim.toUpperCase
        |  val t2 = t1.replace("baz", "qux")
        |  t2 + "_two"
        |""".stripMargin

    val base  = Map("Reorder.scala" -> (movedMethod + "\n" + stationaryChunk))
    val left  = Map("Reorder.scala" -> (stationaryChunk + "\n" + movedMethod))
    val right = base

    val (sectionedCode, report, lineLookup) = runMerge(base, left, right)
    val summary = CodeMotionSummary.from(sectionedCode, report, lineLookup)

    assert(summary.selectedGroups.size == 1)
    assert(summary.selectedGroups.head.isIntraFile)
    assert(summary.stationaryRegionsByPath.contains("Reorder.scala"))

    // Auto style should select Strips for a single file with intra-file motion
    val chosen =
      CodeMotionDiagram.resolveStyle(summary, width = 100, DiagramStyle.Auto)
    assert(chosen == DiagramStyle.Strips)

    for style <- Seq(
        DiagramStyle.Flow,
        DiagramStyle.Columns,
        DiagramStyle.Strips,
        DiagramStyle.Boxes
      )
    do
      val rendered = CodeMotionDiagram
        .render(
          summary,
          options =
            DiagramRenderOptions(width = 100, style = style, useColor = false)
        )
        .get
      rendered.split("\n", -1).foreach(line => assert(line.length <= 100))
    end for
  end intraFileJumpCapturesStationaryAnchorAndRendersCleanly

  @Test
  def divergentAndCoincidentMovesRenderAcrossAllStyles(): Unit =
    val divergentCode =
      """def sharedUtility(n: Int): Int =
        |  val squared = n * n
        |  val cubed = squared * n
        |  cubed + squared + 19
        |""".stripMargin
    val coincidentCode =
      """def movedTogether(items: Seq[Int]): Int =
        |  val positive = items.filter(_ > 0)
        |  positive.map(_ * 3).sum
        |""".stripMargin
    val anchorCode =
      """object MainAnchor:
        |  val a1 = "anchor_value_one"
        |  val a2 = "anchor_value_two"
        |  val a3 = "anchor_value_three"
        |  val a4 = "anchor_value_four"
        |""".stripMargin

    val base = Map(
      "Source.scala" -> (anchorCode + "\n" + divergentCode + "\n" + coincidentCode)
    )
    val left = Map(
      "Source.scala"   -> anchorCode,
      "LeftDest.scala" -> divergentCode,
      "Common.scala"   -> coincidentCode
    )
    val right = Map(
      "Source.scala"    -> anchorCode,
      "RightDest.scala" -> divergentCode,
      "Common.scala"    -> coincidentCode
    )

    val (sectionedCode, report, lineLookup) = runMerge(base, left, right)
    val summary = CodeMotionSummary.from(sectionedCode, report, lineLookup)

    val kinds = summary.selectedGroups.map(_.kind).toSet
    assert(kinds.contains(MoveKind.Divergent))
    assert(kinds.contains(MoveKind.Coincident))

    for
      style <- Seq(
        DiagramStyle.Flow,
        DiagramStyle.Columns,
        DiagramStyle.Strips,
        DiagramStyle.Boxes,
        DiagramStyle.Auto
      )
      width <- Seq(80, 130)
    do
      val rendered = CodeMotionDiagram
        .render(
          summary,
          options =
            DiagramRenderOptions(width = width, style = style, useColor = true)
        )
        .get
      rendered
        .split("\n", -1)
        .foreach(line => assert(fansi.Str(line).length <= width))
    end for
  end divergentAndCoincidentMovesRenderAcrossAllStyles

  @Test
  def stripsHandlesOverHundredGroupsWithoutIndexOutOfBounds(): Unit =
    def span(
        path: String,
        start: Int,
        size: Int,
        fileSize: Int
    ): CodeSpan[String] =
      CodeSpan(
        path,
        start,
        start + size,
        fileSize,
        Some(start + 1 -> (start + size)),
        Some(fileSize)
      )

    val totalGroups = 110
    val fileSize    = totalGroups * 2
    val groups      = (1 to totalGroups).map { id =>
      val off = (id - 1) * 2
      MovedGroup(
        id = id,
        source = span("BigSource.scala", off, 2, fileSize),
        targets =
          IndexedSeq(MoveTarget.Ours(span("BigDest.scala", off, 2, fileSize))),
        movedTokens = 20,
        sectionCount = 1,
        isNonSingletonGroup = false,
        kind = MoveKind.Ours
      )
    }
    val summary = CodeMotionSummary(
      selectedGroups = groups,
      omittedGroups = IndexedSeq.empty,
      stationaryRegionsByPath = Map.empty,
      allStationaryRegionsByPath = Map.empty,
      fileInfoBySide = FileInfoBySide(
        base = Map("BigSource.scala" -> FileMetadata(fileSize, Some(fileSize))),
        left = Map("BigDest.scala" -> FileMetadata(fileSize, Some(fileSize))),
        right = Map.empty
      )
    )

    for
      style <- Seq(
        DiagramStyle.Strips,
        DiagramStyle.Boxes
      )
      width <- Seq(60, 80, 120)
    do
      val rendered = CodeMotionDiagram
        .render(
          summary,
          options = DiagramRenderOptions(
            width = width,
            style = style,
            useColor = true
          )
        )
        .get
      rendered
        .split("\n", -1)
        .foreach(line => assert(fansi.Str(line).length <= width))
    end for
  end stripsHandlesOverHundredGroupsWithoutIndexOutOfBounds

  @Test
  def stripsLegendAndMinorMoveShading(): Unit =
    val largeBodyA =
      (1 to 40).map(i => s"val alphaItem$i = $i * 100").mkString("\n") + "\n"
    val tinyMoved =
      "def tinyMovedHelper(z: Int): Int = z * 37 + 19\n"
    val staying =
      (1 to 10).map(i => s"val stayItem$i = $i + 5").mkString("\n") + "\n"
    val smallFiles = (1 to 7).map(i =>
      s"small_$i.scala" -> s"def smallOnly$i(x$i: Int): Int = x$i + ${500 + i}\n"
    )

    val base = Map(
      "Main.scala" -> (staying + "\n" + largeBodyA + "\n" + tinyMoved)
    ) ++ smallFiles
    val left = Map(
      "Main.scala" -> (staying + "\nval newlyAddedLine = 999\n"),
      "Dest.scala" -> largeBodyA,
      "Tiny.scala" -> tinyMoved
    ) ++ smallFiles.map { case (k, v) => s"moved_$k" -> v }
    val right = base

    val (sectionedCode, report, lineLookup) =
      runMerge(base, left, right, minimumMoveSize = 5)
    val summary = CodeMotionSummary.from(
      sectionedCode,
      report,
      lineLookup,
      filterConfig = FilterConfig(
        smallMergeBypassCount = 4,
        singletonCumulativeMassFraction = 0.60
      )
    )

    assert(summary.omittedGroups.nonEmpty)
    val rendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(
          width = 110,
          style = DiagramStyle.Strips,
          useColor = false
        )
      )
      .get
    assert(rendered.contains("edited/changed"))
    assert(rendered.contains("minor moves"))
    assert(rendered.contains("░"))
    rendered.split("\n", -1).foreach(line => assert(line.length <= 110))
  end stripsLegendAndMinorMoveShading

  @Test
  def boxesStyleHandlesIntraFileSwapAndInterFileAddenda(): Unit =
    val chunkA =
      """def alphaBlock(x: Int): Int =
        |  val p = x * 13
        |  val q = p + 29
        |  q - 5
        |""".stripMargin
    val chunkB =
      """def betaBlock(s: String): String =
        |  val t = s.trim.toUpperCase
        |  t + "_beta"
        |""".stripMargin
    val stationaryAnchor =
      """object AnchorRegion:
        |  val v1 = "anchor_alpha"
        |  val v2 = "anchor_beta"
        |  val v3 = "anchor_gamma"
        |  val v4 = "anchor_delta"
        |""".stripMargin
    val extracted =
      """def extractedFunc(items: List[Int]): Int =
        |  items.filter(_ > 10).map(_ * 7).sum
        |""".stripMargin

    val base = Map(
      "Core.scala" -> (stationaryAnchor + "\n" + chunkA + "\n" + chunkB + "\n" + extracted)
    )
    val left = Map(
      "Core.scala"   -> (stationaryAnchor + "\n" + chunkB + "\n" + chunkA),
      "Helper.scala" -> extracted
    )
    val right = base

    val (sectionedCode, report, lineLookup) = runMerge(base, left, right)
    val summary = CodeMotionSummary.from(sectionedCode, report, lineLookup)

    for
      width      <- Seq(60, 80, 120, 160)
      useColor   <- Seq(true, false)
      useUnicode <- Seq(true, false)
    do
      val rendered = CodeMotionDiagram
        .render(
          summary,
          options = DiagramRenderOptions(
            width = width,
            style = DiagramStyle.Boxes,
            useColor = useColor,
            useUnicode = useUnicode
          )
        )
        .get
      assert(rendered.contains("Inter-file Moves"))
      rendered
        .split("\n", -1)
        .foreach(line => assert(fansi.Str(line).length <= width))
    end for
  end boxesStyleHandlesIntraFileSwapAndInterFileAddenda

  @Test
  def boxesKeepsStationarySpineStraightOverUpwardMove(): Unit =
    val topAnchor =
      """object TopAnchor:
        |  val t1 = "top_alpha"
        |  val t2 = "top_beta"
        |  val t3 = "top_gamma"
        |""".stripMargin
    val middleAnchor =
      """object MiddleAnchor:
        |  val m1 = "mid_alpha"
        |  val m2 = "mid_beta"
        |  val m3 = "mid_gamma"
        |  val m4 = "mid_delta"
        |""".stripMargin
    val upwardMoved =
      """def jumpedUpward(n: Int): Int =
        |  val a = n * 17
        |  val b = a + 31
        |  b - 9
        |""".stripMargin

    val base = Map(
      "JumpUp.scala" -> (topAnchor + "\n" + middleAnchor + "\n" + upwardMoved)
    )
    val left = Map(
      "JumpUp.scala" -> (topAnchor + "\n" + upwardMoved + "\n" + middleAnchor)
    )
    val right = base

    val (sectionedCode, report, lineLookup) = runMerge(base, left, right)
    val summary = CodeMotionSummary.from(sectionedCode, report, lineLookup)

    val rendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(
          width = 120,
          style = DiagramStyle.Boxes,
          useColor = false
        )
      )
      .get

    val staysLines = rendered.split("\n", -1).filter(_.contains("stays"))
    assert(staysLines.nonEmpty)
    // Every stationary row must align straight across OURS, BASE, and THEIRS
    // rather than bending around the upward-jumping move.
    staysLines.foreach { line =>
      val occurrences = "stays".r.findAllIn(line).size
      assert(occurrences == 3)
      assert(!line.contains("┌·"))
      assert(!line.contains("·┘"))
    }
  end boxesKeepsStationarySpineStraightOverUpwardMove

  @Test
  def flowMiniBarsUseHalfCellSubBlocksForFinePositioning(): Unit =
    def span(
        path: String,
        start: Int,
        size: Int,
        fileSize: Int
    ): CodeSpan[String] =
      CodeSpan(
        path,
        start,
        start + size,
        fileSize,
        Some((start + 1) -> (start + size)),
        Some(fileSize)
      )

    // Exercise both left-half (`▌`) and right-half (`▐`) sub-blocks across
    // responsive mini-bar widths, plus scaling up with wider terminals.
    val fileSize     = 2400
    val leftHalfMove = MovedGroup(
      id = 1,
      source = span("Large.scala", 0, 10, fileSize),
      targets =
        IndexedSeq(MoveTarget.Ours(span("Dest.scala", 0, 10, fileSize))),
      movedTokens = 10,
      sectionCount = 1,
      isNonSingletonGroup = false,
      kind = MoveKind.Ours
    )
    val rightHalfMove = MovedGroup(
      id = 2,
      source = span("Large.scala", 2390, 10, fileSize),
      targets =
        IndexedSeq(MoveTarget.Ours(span("Dest.scala", 2390, 10, fileSize))),
      movedTokens = 10,
      sectionCount = 1,
      isNonSingletonGroup = false,
      kind = MoveKind.Ours
    )
    val summary = CodeMotionSummary(
      selectedGroups = IndexedSeq(leftHalfMove, rightHalfMove),
      omittedGroups = IndexedSeq.empty,
      stationaryRegionsByPath = Map.empty,
      allStationaryRegionsByPath = Map.empty,
      fileInfoBySide = FileInfoBySide(
        base = Map("Large.scala" -> FileMetadata(fileSize, Some(fileSize))),
        left = Map("Dest.scala" -> FileMetadata(fileSize, Some(fileSize))),
        right = Map.empty
      )
    )

    def extractFirstBar(rendered: String): String =
      val line  = rendered.split("\n", -1).find(_.contains("►")).get
      val start = line.indexOf('[')
      val end   = line.indexOf(']', start)
      line.substring(start + 1, end)
    end extractFirstBar

    val unicodeRendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(
          width = 140,
          style = DiagramStyle.Flow,
          useColor = false,
          useUnicode = true
        )
      )
      .get
    assert(unicodeRendered.contains("▌"))
    assert(unicodeRendered.contains("▐"))
    unicodeRendered
      .split("\n", -1)
      .foreach(line => assert(line.length <= 140))

    // Wider terminals should generously expand mini-bar resolution rather than
    // capping at 12 cells.
    val narrowBarLen = extractFirstBar(
      CodeMotionDiagram
        .render(
          summary,
          options = DiagramRenderOptions(
            width = 80,
            style = DiagramStyle.Flow,
            useColor = false,
            useUnicode = true
          )
        )
        .get
    ).length
    val mediumBarLen = extractFirstBar(unicodeRendered).length
    val wideRendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(
          width = 220,
          style = DiagramStyle.Flow,
          useColor = false,
          useUnicode = true
        )
      )
      .get
    val wideBarLen = extractFirstBar(wideRendered).length
    assert(narrowBarLen >= 6)
    assert(mediumBarLen > 20)
    assert(wideBarLen > mediumBarLen + 30)
    wideRendered.split("\n", -1).foreach(line => assert(line.length <= 220))

    val asciiRendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(
          width = 140,
          style = DiagramStyle.Flow,
          useColor = false,
          useUnicode = false
        )
      )
      .get
    assert(!asciiRendered.contains("▌"))
    assert(!asciiRendered.contains("▐"))
    assert(asciiRendered.contains("#"))
    asciiRendered.split("\n", -1).foreach(line => assert(line.length <= 140))
    // Adjacent stationary spans (0%..7% and 7.2%..18.5%) and adjacent moved
    // spans (including a tiny move straddling a cell boundary) must stay
    // cleanly disjoint without swallowing earlier spans or showing unrelated
    // stationary glyphs on moved rows.
    val stat1 = StationaryRegion(
      base = span("Large.scala", 0, 168, fileSize), // 0% .. 7%
      left = Some(span("Large.scala", 0, 168, fileSize)),
      right = Some(span("Large.scala", 0, 168, fileSize)),
      matchedTokens = 168
    )
    val stat2 = StationaryRegion(
      base = span("Large.scala", 173, 271, fileSize), // 7.2% .. 18.5%
      left = Some(span("Large.scala", 173, 271, fileSize)),
      right = Some(span("Large.scala", 173, 271, fileSize)),
      matchedTokens = 271
    )
    // Tiny 7-token move must stay a single half-cell rather than bloating into
    // a full block `█`.
    val tinyMove = MovedGroup(
      id = 3,
      source = span("Large.scala", 497, 7, fileSize),
      targets =
        IndexedSeq(MoveTarget.Ours(span("Dest.scala", 500, 7, fileSize))),
      movedTokens = 7,
      sectionCount = 1,
      isNonSingletonGroup = false,
      kind = MoveKind.Ours
    )
    val summaryWithStationary = summary.copy(
      selectedGroups = summary.selectedGroups :+ tinyMove,
      stationaryRegionsByPath = Map("Large.scala" -> IndexedSeq(stat1, stat2)),
      allStationaryRegionsByPath =
        Map("Large.scala" -> IndexedSeq(stat1, stat2))
    )
    val flowWithStationary = CodeMotionDiagram
      .render(
        summaryWithStationary,
        options = DiagramRenderOptions(
          width = 140,
          style = DiagramStyle.Flow,
          useColor = false,
          useUnicode = true
        )
      )
      .get
    val statLines =
      flowWithStationary.split("\n", -1).filter(_.contains("stays in place"))
    assert(statLines.length == 2)
    def extractBar(line: String): String =
      val start = line.indexOf('[')
      val end   = line.indexOf(']', start)
      line.substring(start + 1, end)
    end extractBar
    def halfCellBitmask(bar: String): IndexedSeq[Boolean] =
      bar.flatMap {
        case '▄' | '█' => Seq(true, true)
        case '▖' | '▌' => Seq(true, false)
        case '▗' | '▐' => Seq(false, true)
        case _         => Seq(false, false)
      }
    val statBar1 = extractBar(statLines(0))
    val statBar2 = extractBar(statLines(1))
    assert(statBar1.contains("▄"))
    assert(statBar2.contains("▄"))
    val bits1 = halfCellBitmask(statBar1)
    val bits2 = halfCellBitmask(statBar2)
    assert(bits1.size == bits2.size)
    // Every half-cell of stat1 strictly precedes stat2 (disjoint, monotonic)
    assert(bits1.lastIndexOf(true) < bits2.indexOf(true))
    val moveLines =
      flowWithStationary.split("\n", -1).filter(_.contains("►"))
    // Moved rows must have clean `░` tracks (no unrelated stationary backdrop)
    moveLines.foreach { line =>
      assert(!line.contains("═"))
      assert(!line.contains("▄"))
    }
    // The 7-token move must not bloat to a full `█`
    val straddleLine = moveLines.find(_.contains("7t")).get
    assert(!straddleLine.contains("█"))
  end flowMiniBarsUseHalfCellSubBlocksForFinePositioning

  @Test
  def stripsUsesBracketedPillsInColorAndBlockFillInMonochrome(): Unit =
    // Build a 1000-token file with 4 moves producing 1-, 2-, 3-, and 5-cell
    // chips on a ~70-cell strip (width = 100, labelW = 12, metaW = 9 => stripW
    // = 73):
    //   group 1: 1 cell  (0.05..0.06) -> "1"
    // group 2: 2 cells (0.20..0.23) -> "2 " (colour) / "2▓" (mono) / "2#"
    // (ASCII)
    //   group 3: 3 cells (0.40..0.44) -> "[3]"
    // group 4: 5 cells (0.60..0.67) -> "[ 4 ]" (colour) / "[▓4▓]" (mono) /
    // "[#4#]" (ASCII)
    val fileSize                                     = 1000
    def span(start: Int, end: Int): CodeSpan[String] =
      CodeSpan(
        "Source.scala",
        start,
        end,
        fileSize,
        Some((start + 1, end)),
        Some(fileSize)
      )
    def moved(id: Int, start: Int, end: Int): MovedGroup[String] =
      MovedGroup(
        id = id,
        source = span(start, end),
        targets = IndexedSeq(MoveTarget.Ours(span(start, end))),
        movedTokens = end - start,
        sectionCount = 1,
        isNonSingletonGroup = false,
        kind = MoveKind.Ours
      )

    val summary = CodeMotionSummary(
      selectedGroups = IndexedSeq(
        moved(1, 50, 60),
        moved(2, 200, 228),
        moved(3, 400, 441),
        moved(4, 600, 669)
      ),
      omittedGroups = IndexedSeq.empty,
      stationaryRegionsByPath = Map.empty,
      allStationaryRegionsByPath = Map.empty,
      fileInfoBySide = FileInfoBySide(
        base = Map("Source.scala" -> FileMetadata(fileSize, Some(fileSize))),
        left = Map("Source.scala" -> FileMetadata(fileSize, Some(fileSize))),
        right = Map.empty
      )
    )

    val colorRendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(
          width = 100,
          style = DiagramStyle.Strips,
          useColor = true,
          useUnicode = true
        )
      )
      .get
    val colorStripLine =
      colorRendered.split("\n", -1).find(_.contains("Source.scala")).get
    val colorPlain = fansi.Str(colorStripLine).plainText
    assert(colorPlain.contains("·1·"))
    assert(colorPlain.contains("·2 ·"))
    assert(colorPlain.contains("·[3]·"))
    assert(colorPlain.contains("·[ 4 ]·"))
    assert(!colorPlain.contains("="))
    // Background ANSI sequences are emitted for pills and reset before
    // following track cells
    assert(colorStripLine.contains("\u001b[4"))
    assert(
      colorStripLine.contains("\u001b[0m") || colorStripLine.contains(
        "\u001b[49m"
      )
    )

    val monoUnicodeRendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(
          width = 100,
          style = DiagramStyle.Strips,
          useColor = false,
          useUnicode = true
        )
      )
      .get
    val monoUnicodeStripLine =
      monoUnicodeRendered.split("\n", -1).find(_.contains("Source.scala")).get
    assert(monoUnicodeStripLine.contains("·1·"))
    assert(monoUnicodeStripLine.contains("·2▓·"))
    assert(monoUnicodeStripLine.contains("·[3]·"))
    assert(monoUnicodeStripLine.contains("·[▓4▓]·"))
    assert(!monoUnicodeStripLine.contains("="))

    val monoAsciiRendered = CodeMotionDiagram
      .render(
        summary,
        options = DiagramRenderOptions(
          width = 100,
          style = DiagramStyle.Strips,
          useColor = false,
          useUnicode = false
        )
      )
      .get
    val monoAsciiStripLine =
      monoAsciiRendered.split("\n", -1).find(_.contains("Source.scala")).get
    assert(monoAsciiStripLine.contains(".1."))
    assert(monoAsciiStripLine.contains(".2#."))
    assert(monoAsciiStripLine.contains(".[3]."))
    assert(monoAsciiStripLine.contains(".[#4#]."))
  end stripsUsesBracketedPillsInColorAndBlockFillInMonochrome

  @Test
  def diagramStyleParsingHandlesValidAndInvalidValues(): Unit =
    assert(DiagramStyle.parse("auto") == Right(DiagramStyle.Auto))
    assert(DiagramStyle.parse("FLOW") == Right(DiagramStyle.Flow))
    assert(DiagramStyle.parse("columns") == Right(DiagramStyle.Columns))
    assert(DiagramStyle.parse("strips") == Right(DiagramStyle.Strips))
    assert(DiagramStyle.parse("boxes") == Right(DiagramStyle.Boxes))
    assert(DiagramStyle.parse("bogus").isLeft)
  end diagramStyleParsingHandlesValidAndInvalidValues
end CodeMotionDiagramTest
