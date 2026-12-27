package com.sageserpent.kineticmerge.core

import com.sageserpent.kineticmerge.core.CodeMotionSummary.*

import scala.collection.mutable.ArrayBuffer

enum DiagramStyle:
  case Auto
  case Flow
  case Columns
  case Strips
  case Boxes
end DiagramStyle

object DiagramStyle:
  def parse(raw: String): Either[String, DiagramStyle] =
    raw.trim.toLowerCase match
      case "auto"    => Right(Auto)
      case "flow"    => Right(Flow)
      case "columns" => Right(Columns)
      case "strips"  => Right(Strips)
      case "boxes"   => Right(Boxes)
      case other     =>
        Left(
          s"Unknown diagram style '$other'. Expected one of: auto, flow, columns, strips, boxes."
        )

  def nameOf(style: DiagramStyle): String = style match
    case Auto    => "auto"
    case Flow    => "flow"
    case Columns => "columns"
    case Strips  => "strips"
    case Boxes   => "boxes"
end DiagramStyle

case class DiagramRenderOptions(
    width: Int = TerminalCapabilities.defaultWidth,
    style: DiagramStyle = DiagramStyle.Auto,
    useColor: Boolean = true,
    useUnicode: Boolean = true,
    oursLabel: String = "ours",
    theirsLabel: String = "theirs"
)

object CodeMotionDiagram:
  /** Renders a terminal-sized TUI diagram for `summary`, or `None` if no code
    * motion was detected. Every rendered line is guaranteed not to exceed
    * `options.width` visible columns.
    */
  def render[Path](
      summary: CodeMotionSummary[Path],
      formatPath: Path => String = (p: Path) => p.toString,
      options: DiagramRenderOptions = DiagramRenderOptions()
  ): Option[String] =
    if summary.isEmpty then None
    else
      val width       = options.width max TerminalCapabilities.minimumWidth
      val palette     = Palette(options.useColor, options.useUnicode)
      val chosenStyle = resolveStyle(summary, width, options.style)

      val allActivePaths: IndexedSeq[Path] =
        (summary.selectedGroups.flatMap(g => g.source.path +: g.targetPaths) ++
          summary.stationaryRegionsByPath.keys).distinct

      val (commonPrefix, displayPathByPath) =
        factorCommonPathPrefix(allActivePaths, formatPath)

      val styleTag = options.style match
        case DiagramStyle.Auto =>
          s"auto ${palette.arrowRightShort} ${DiagramStyle.nameOf(chosenStyle)}"
        case explicit => DiagramStyle.nameOf(explicit)

      val lines = ArrayBuffer.empty[fansi.Str]

      // Header
      val groupStats =
        if summary.omittedGroups.isEmpty then
          s"${summary.selectedGroups.size} ${plural(summary.selectedGroups.size, "group")} ${palette.bullet} ${formatNumber(summary.totalMovedTokens)} moved ${plural(summary.totalMovedTokens, "token")}"
        else
          s"${summary.selectedGroups.size} of ${summary.totalMovedGroups} groups ${palette.bullet} ${formatNumber(summary.selectedMovedTokens)} / ${formatNumber(summary.totalMovedTokens)} moved ${plural(summary.totalMovedTokens, "token")}"

      val headerTitle = s"Code Motion Summary ($groupStats) [$styleTag]"
      lines += palette.bold(fitPlain(headerTitle, width, palette.ellipsis))
      commonPrefix.foreach { prefix =>
        lines += palette.dim(
          fitPlain(s"Root: $prefix", width, palette.ellipsis)
        )
      }

      // Compact color/symbol legend for only the kinds actually present
      val legendLine =
        buildLegend(summary, chosenStyle, options, palette, width)
      if legendLine.length > 0 then lines += legendLine

      lines += palette.border(palette.hRule * width)

      val bodyLines = chosenStyle match
        case DiagramStyle.Flow =>
          renderFlow(summary, displayPathByPath, width, options, palette)
        case DiagramStyle.Columns =>
          renderColumns(summary, displayPathByPath, width, options, palette)
        case DiagramStyle.Strips =>
          renderStrips(summary, displayPathByPath, width, options, palette)
        case DiagramStyle.Boxes =>
          renderBoxes(summary, displayPathByPath, width, options, palette)
        case DiagramStyle.Auto =>
          // Already resolved above
          renderFlow(summary, displayPathByPath, width, options, palette)

      lines ++= bodyLines

      // Footer
      if summary.omittedGroups.nonEmpty then
        lines += palette.border(palette.hRule * width)
        val omittedCount = summary.omittedGroups.size
        val omittedFiles = summary.omittedFileCount
        val footerText   =
          s"${palette.ellipsis} plus $omittedCount smaller ${plural(omittedCount, "move")} (${formatNumber(summary.omittedMovedTokens)} ${plural(summary.omittedMovedTokens, "token")} across $omittedFiles ${plural(omittedFiles, "file")}); pass --report for full details."
        lines += palette.dim(fitPlain(footerText, width, palette.ellipsis))
      else lines += palette.border(palette.hRule * width)
      end if

      Some(lines.map(_.render).mkString("\n"))
  end render

  private[core] def resolveStyle[Path](
      summary: CodeMotionSummary[Path],
      width: Int,
      requested: DiagramStyle
  ): DiagramStyle =
    requested match
      case DiagramStyle.Auto =>
        val activeFileCount =
          summary.selectedGroups
            .flatMap(g => g.source.path +: g.targetPaths)
            .distinct
            .size
        val hasIntraFile = summary.selectedGroups.exists(_.isIntraFile)
        val hasOurs      = summary.selectedGroups.exists(
          _.targets.exists {
            case _: MoveTarget.Ours[Path] | _: MoveTarget.Coincident[Path] =>
              true
            case _ => false
          }
        )
        val hasTheirs = summary.selectedGroups.exists(
          _.targets.exists {
            case _: MoveTarget.Theirs[Path] | _: MoveTarget.Coincident[Path] =>
              true
            case _ => false
          }
        )

        if activeFileCount <= 6 && summary.selectedGroups.size <= 12 &&
          (hasIntraFile || summary.stationaryRegionsByPath.nonEmpty) &&
          width >= 72
        then DiagramStyle.Strips
        else if width >= 115 && hasOurs && hasTheirs && summary.selectedGroups.size <= 25
        then DiagramStyle.Columns
        else DiagramStyle.Flow
        end if
      case explicit => explicit

  private case class Palette(useColor: Boolean, useUnicode: Boolean):
    val hRule: String                  = if useUnicode then "─" else "-"
    val heavyRule: String              = if useUnicode then "━" else "="
    val doubleRule: String             = if useUnicode then "═" else "="
    val dotRule: String                = if useUnicode then "·" else "."
    val arrowRight: String             = if useUnicode then "►" else ">"
    val arrowLeft: String              = if useUnicode then "◄" else "<"
    val arrowRightShort: String        = if useUnicode then "→" else "->"
    val branchTee: String              = if useUnicode then "┬" else "+"
    val boxBottomTee: String           = if useUnicode then "┴" else "+"
    val branchMid: String              = if useUnicode then "├" else "+"
    val branchEnd: String              = if useUnicode then "└" else "+"
    val boxTL: String                  = if useUnicode then "┌" else "+"
    val boxTR: String                  = if useUnicode then "┐" else "+"
    val boxBL: String                  = if useUnicode then "└" else "+"
    val boxBR: String                  = if useUnicode then "┘" else "+"
    val boxCross: String               = if useUnicode then "┼" else "+"
    val boxLeftTee: String             = if useUnicode then "├" else "+"
    val boxRightTee: String            = if useUnicode then "┤" else "+"
    val roundTopLeft: String           = if useUnicode then "╭" else "/"
    val roundBottomLeft: String        = if useUnicode then "╰" else "\\"
    val roundTopRight: String          = if useUnicode then "╮" else "\\"
    val roundBottomRight: String       = if useUnicode then "╯" else "/"
    val convergeHook: String           = if useUnicode then "↳" else "->"
    val convergeMark: String           = if useUnicode then "≡" else "=="
    val vBar: String                   = if useUnicode then "│" else "|"
    val barFilled: String              = if useUnicode then "█" else "#"
    val barLeftHalf: String            = if useUnicode then "▌" else "#"
    val barRightHalf: String           = if useUnicode then "▐" else "#"
    val barStationary: String          = if useUnicode then "═" else "="
    val barStationaryFull: String      = if useUnicode then "▄" else "="
    val barStationaryLeftHalf: String  = if useUnicode then "▖" else "="
    val barStationaryRightHalf: String = if useUnicode then "▗" else "="
    val barEmpty: String               = if useUnicode then "░" else "."
    val stripEmpty: String             = if useUnicode then "·" else "."
    val stripChipFill: Char            = if useUnicode then '▓' else '#'
    val bullet: String                 = if useUnicode then "·" else "*"
    val enDash: String                 = if useUnicode then "–" else "-"
    val ellipsis: String               = if useUnicode then "…" else "..."

    private def applyAttr(attrs: fansi.Attrs, text: String): fansi.Str =
      if useColor then attrs(text) else fansi.Str(text)

    def plain(text: String): fansi.Str  = fansi.Str(text)
    def bold(text: String): fansi.Str   = applyAttr(fansi.Bold.On, text)
    def dim(text: String): fansi.Str    = applyAttr(fansi.Color.DarkGray, text)
    def border(text: String): fansi.Str = applyAttr(fansi.Color.DarkGray, text)

    def ours(text: String): fansi.Str   = applyAttr(fansi.Color.Cyan, text)
    def theirs(text: String): fansi.Str =
      applyAttr(fansi.Color.Magenta, text)
    def coincident(text: String): fansi.Str =
      applyAttr(fansi.Color.Green, text)
    def divergent(text: String): fansi.Str =
      applyAttr(fansi.Color.LightRed, text)
    def ambiguous(text: String): fansi.Str =
      applyAttr(fansi.Color.Yellow, text)
    def stationary(text: String): fansi.Str =
      applyAttr(fansi.Color.DarkGray, text)

    def forKind(kind: MoveKind, text: String): fansi.Str = kind match
      case MoveKind.Ours         => ours(text)
      case MoveKind.Theirs       => theirs(text)
      case MoveKind.Coincident   => coincident(text)
      case MoveKind.Divergent    => divergent(text)
      case MoveKind.Ambiguous(_) => ambiguous(text)

    private val chipPalette: IndexedSeq[fansi.Attrs] = IndexedSeq(
      fansi.Color.Cyan ++ fansi.Bold.On,
      fansi.Color.Magenta ++ fansi.Bold.On,
      fansi.Color.Green ++ fansi.Bold.On,
      fansi.Color.Yellow ++ fansi.Bold.On,
      fansi.Color.LightBlue ++ fansi.Bold.On,
      fansi.Color.LightRed ++ fansi.Bold.On,
      fansi.Color.LightCyan ++ fansi.Bold.On,
      fansi.Color.LightMagenta ++ fansi.Bold.On
    )

    def chipColor(groupId: Int): fansi.Attrs =
      if useColor then chipPalette((groupId - 1).abs % chipPalette.size)
      else fansi.Attrs.Empty

    def chip(groupId: Int, text: String): fansi.Str =
      applyAttr(chipColor(groupId), text)

    private val stripPillPalette: IndexedSeq[fansi.Attrs] = IndexedSeq(
      fansi.Back.Cyan ++ fansi.Color.Black ++ fansi.Bold.On,
      fansi.Back.Magenta ++ fansi.Color.White ++ fansi.Bold.On,
      fansi.Back.Green ++ fansi.Color.Black ++ fansi.Bold.On,
      fansi.Back.Yellow ++ fansi.Color.Black ++ fansi.Bold.On,
      fansi.Back.Blue ++ fansi.Color.White ++ fansi.Bold.On,
      fansi.Back.Red ++ fansi.Color.White ++ fansi.Bold.On,
      fansi.Back.LightCyan ++ fansi.Color.Black ++ fansi.Bold.On,
      fansi.Back.LightMagenta ++ fansi.Color.Black ++ fansi.Bold.On
    )

    def stripPillColor(groupId: Int): fansi.Attrs =
      if useColor then
        stripPillPalette((groupId - 1).abs % stripPillPalette.size)
      else fansi.Attrs.Empty

    def stripPill(groupId: Int, text: String): fansi.Str =
      applyAttr(stripPillColor(groupId), text)
  end Palette

  private enum TargetSide:
    case Left, Right
  end TargetSide

  private case class DestinationKey[Path](
      side: TargetSide,
      path: Path,
      startOffset: Int,
      onePastEndOffset: Int
  )

  private case class ConvergenceIndex[Path](
      idByDest: Map[DestinationKey[Path], Int],
      groupCountByDest: Map[DestinationKey[Path], Int]
  ):
    def nonEmpty: Boolean = idByDest.nonEmpty

    def tagFor(dest: DestinationKey[Path], palette: Palette): Option[String] =
      idByDest.get(dest).map { id =>
        if idByDest.size <= 1 then palette.convergeMark
        else s"${palette.convergeMark}$id"
      }

    def totalGroupsFor(dest: DestinationKey[Path]): Int =
      groupCountByDest.getOrElse(dest, 0)
  end ConvergenceIndex

  private def buildConvergenceIndex[Path](
      summary: CodeMotionSummary[Path]
  ): ConvergenceIndex[Path] =
    val groupIdsByDest =
      scala.collection.mutable.LinkedHashMap
        .empty[DestinationKey[Path], ArrayBuffer[Int]]

    def record(key: DestinationKey[Path], groupId: Int): Unit =
      val buf = groupIdsByDest.getOrElseUpdate(key, ArrayBuffer.empty)
      if !buf.contains(groupId) then buf += groupId
    end record

    summary.selectedGroups.foreach { group =>
      group.targets.foreach {
        case MoveTarget.Ours(s) =>
          record(
            DestinationKey(
              TargetSide.Left,
              s.path,
              s.startOffset,
              s.onePastEndOffset
            ),
            group.id
          )
        case MoveTarget.Theirs(s) =>
          record(
            DestinationKey(
              TargetSide.Right,
              s.path,
              s.startOffset,
              s.onePastEndOffset
            ),
            group.id
          )
        case MoveTarget.Coincident(l, r) =>
          record(
            DestinationKey(
              TargetSide.Left,
              l.path,
              l.startOffset,
              l.onePastEndOffset
            ),
            group.id
          )
          record(
            DestinationKey(
              TargetSide.Right,
              r.path,
              r.startOffset,
              r.onePastEndOffset
            ),
            group.id
          )
      }
    }

    val convergentCounts = groupIdsByDest.iterator.collect {
      case (dest, ids) if ids.size >= 2 => dest -> ids.size
    }.toIndexedSeq

    ConvergenceIndex(
      idByDest = convergentCounts.zipWithIndex.map { case ((dest, _), idx) =>
        dest -> (idx + 1)
      }.toMap,
      groupCountByDest = convergentCounts.toMap
    )
  end buildConvergenceIndex

  private def buildLegend[Path](
      summary: CodeMotionSummary[Path],
      chosenStyle: DiagramStyle,
      options: DiagramRenderOptions,
      palette: Palette,
      width: Int
  ): fansi.Str =
    val kinds = summary.selectedGroups.map(_.kind).toSet
    val parts = ArrayBuffer.empty[fansi.Str]

    chosenStyle match
      case DiagramStyle.Boxes | DiagramStyle.Strips =>
        val groupHint =
          if palette.useColor then "[id] move group (colour = group)"
          else "[id] move group"
        parts += palette.dim(groupHint)
      case _ =>
        if kinds.contains(MoveKind.Ours) then
          parts += palette.ours(s"${palette.barFilled} ${options.oursLabel}")
        end if
        if kinds.contains(MoveKind.Theirs) then
          parts += palette.theirs(
            s"${palette.barFilled} ${options.theirsLabel}"
          )
        end if
        if kinds.contains(MoveKind.Coincident) then
          parts += palette.coincident(s"${palette.barFilled} both (coincident)")
        end if
        if kinds.contains(MoveKind.Divergent) then
          parts += palette.divergent(s"${palette.barFilled} divergent")
        end if
        if kinds.exists(_.isInstanceOf[MoveKind.Ambiguous]) then
          parts += palette.ambiguous(s"${palette.barFilled} ambiguous")
        end if
    end match
    val hasStationary =
      if chosenStyle == DiagramStyle.Strips then
        summary.allStationaryRegionsByPath.nonEmpty
      else summary.stationaryRegionsByPath.nonEmpty
    if hasStationary then
      val stationaryGlyph = chosenStyle match
        case DiagramStyle.Flow | DiagramStyle.Auto => palette.barStationaryFull
        case DiagramStyle.Strips                   => palette.barStationary
        case DiagramStyle.Columns | DiagramStyle.Boxes => palette.dotRule * 3
      parts += palette.stationary(s"$stationaryGlyph stationary")
    end if
    if chosenStyle == DiagramStyle.Strips then
      if summary.omittedGroups.nonEmpty then
        parts += palette.dim(s"${palette.barEmpty} minor moves")
      end if
      parts += palette.dim(s"${palette.stripEmpty} edited/changed")
    end if
    val convergence = buildConvergenceIndex(summary)
    if convergence.nonEmpty then
      val cue = chosenStyle match
        case DiagramStyle.Strips => s"${palette.convergeHook} colliding"
        case DiagramStyle.Boxes  => s"${palette.convergeHook} same destination"
        case _                   =>
          s"${palette.convergeMark}/${palette.roundBottomRight} same destination"
      parts += palette.dim(cue)
    end if

    val sep    = palette.plain("  ")
    val joined = parts.foldLeft(fansi.Str("")) { (acc, item) =>
      if acc.length == 0 then item else acc ++ sep ++ item
    }
    truncateFansi(joined, width, palette.ellipsis)
  end buildLegend

  // =========================================================================
  // STYLE 1: FLOW (Option A — Flow Rows with Dual Position Sparklines)
  // =========================================================================

  private def renderFlow[Path](
      summary: CodeMotionSummary[Path],
      displayPathByPath: Map[Path, String],
      width: Int,
      options: DiagramRenderOptions,
      palette: Palette
  ): IndexedSeq[fansi.Str] =
    val out = ArrayBuffer.empty[fansi.Str]

    // Preserve highest-impact source file ordering from `selectedGroups`.
    val orderedBasePaths: IndexedSeq[Path] =
      summary.selectedGroups.map(_.source.path).distinct

    val groupsByBasePath = summary.selectedGroups.groupBy(_.source.path)

    // Responsive sizing based on terminal width: reserve room for line ranges,
    // arrow badge, and destination path, then split the remaining width evenly
    // between the source and destination mini-bars so wide terminals get finer
    // positional resolution.
    val showBars = width >= 76

    enum FlowEntry:
      def startOffset: Int = this match
        case Moved(group)       => group.source.startOffset
        case Stationary(region) => region.base.startOffset
      case Moved(group: MovedGroup[Path])
      case Stationary(region: StationaryRegion[Path])
    end FlowEntry

    val allLocs =
      summary.selectedGroups.map(g => formatLoc(g.source, palette)) ++
        summary.stationaryRegionsByPath.values.flatten.map(r =>
          formatLoc(r.base, palette)
        )
    val srcLocW = (allLocs.map(_.length).maxOption.getOrElse(4) min 11) max 5

    val maxDestLocW =
      summary.selectedGroups
        .flatMap(_.targets.map {
          case MoveTarget.Ours(s)          => formatLoc(s, palette).length
          case MoveTarget.Theirs(s)        => formatLoc(s, palette).length
          case MoveTarget.Coincident(l, _) => formatLoc(l, palette).length
        })
        .maxOption
        .getOrElse(6)
        .min(13)
        .max(5)

    val badgesByGroupId: Map[Int, String] =
      summary.selectedGroups
        .map(g => g.id -> buildMoveBadge(g, options, compact = width < 100))
        .toMap
    val maxBadgeLen =
      badgesByGroupId.values.map(_.length).maxOption.getOrElse(10)
    val hasMultiTarget = summary.selectedGroups.exists(_.targets.size > 1)
    val maxArrowCap    =
      if width >= 110 then 32 else if width >= 90 then 26 else 20
    val arrowPad = if hasMultiTarget then 7 else 5
    val arrowW   = ((maxBadgeLen + arrowPad) min maxArrowCap) max 14

    val maxDestNameLen =
      summary.selectedGroups
        .flatMap(_.targets.map { t =>
          val (sidePrefixLen, targetPath) = t match
            case MoveTarget.Ours(s) =>
              (
                if summary.selectedGroups.exists(_.targets.size > 1) then
                  options.oursLabel.length + 2
                else 0,
                s.path
              )
            case MoveTarget.Theirs(s) =>
              (
                if summary.selectedGroups.exists(_.targets.size > 1) then
                  options.theirsLabel.length + 2
                else 0,
                s.path
              )
            case MoveTarget.Coincident(l, _) =>
              (
                if summary.selectedGroups.exists(_.targets.size > 1) then 6
                else 0,
                l.path
              )
          val raw =
            if summary.selectedGroups.exists(g =>
                g.source.path == targetPath && g.targets.contains(t)
              )
            then "(same file)"
            else displayPathByPath(targetPath)
          sidePrefixLen + raw.length
        })
        .maxOption
        .getOrElse(11)

    val convergence     = buildConvergenceIndex(summary)
    val destNameReserve =
      (maxDestNameLen max 11) min ((width * 30) / 100).max(11)
    val convergenceReserve = if convergence.nonEmpty then 4 else 0
    // Fixed per-row overhead excluding the two `barInnerW` tracks:
    //   "  " (2) + srcLocW + " [" (2) + "] " (2) + arrowW + " " (1)
    //   + destNameReserve + " [" (2) + "] " (2) + maxDestLocW
    //   + convergenceReserve
    val fixedRowOverhead =
      srcLocW + arrowW + destNameReserve + maxDestLocW + 11 + convergenceReserve
    val barInnerW =
      if !showBars then 0
      else ((width - fixedRowOverhead) / 2) max 6
    val barFullW = if showBars then barInnerW + 2 else 0

    def targetDestKey(target: MoveTarget[Path]): DestinationKey[Path] =
      target match
        case MoveTarget.Ours(s) =>
          DestinationKey(
            TargetSide.Left,
            s.path,
            s.startOffset,
            s.onePastEndOffset
          )
        case MoveTarget.Theirs(s) =>
          DestinationKey(
            TargetSide.Right,
            s.path,
            s.startOffset,
            s.onePastEndOffset
          )
        case MoveTarget.Coincident(l, _) =>
          DestinationKey(
            TargetSide.Left,
            l.path,
            l.startOffset,
            l.onePastEndOffset
          )

    def flowTargetIdentity(
        entry: FlowEntry
    ): Option[
      (MoveTarget[Path], DestinationKey[Path], Option[DestinationKey[Path]])
    ] =
      entry match
        case FlowEntry.Moved(group) if group.targets.size == 1 =>
          group.targets.head match
            case t @ MoveTarget.Ours(s) =>
              Some(
                (
                  t,
                  DestinationKey(
                    TargetSide.Left,
                    s.path,
                    s.startOffset,
                    s.onePastEndOffset
                  ),
                  None
                )
              )
            case t @ MoveTarget.Theirs(s) =>
              Some(
                (
                  t,
                  DestinationKey(
                    TargetSide.Right,
                    s.path,
                    s.startOffset,
                    s.onePastEndOffset
                  ),
                  None
                )
              )
            case t @ MoveTarget.Coincident(l, r) =>
              Some(
                (
                  t,
                  DestinationKey(
                    TargetSide.Left,
                    l.path,
                    l.startOffset,
                    l.onePastEndOffset
                  ),
                  Some(
                    DestinationKey(
                      TargetSide.Right,
                      r.path,
                      r.startOffset,
                      r.onePastEndOffset
                    )
                  )
                )
              )
        case _ => None

    def sameFlowTarget(a: FlowEntry, b: FlowEntry): Boolean =
      (flowTargetIdentity(a), flowTargetIdentity(b)) match
        case (Some((_, k1a, k2a)), Some((_, k1b, k2b))) =>
          k1a == k1b && k2a == k2b
        case _ => false

    def renderElidedFlowDest(
        targetWidth: Int,
        connector: String,
        colorFn: String => fansi.Str
    ): fansi.Str =
      val label =
        if targetWidth >= 22 then "(same destination)"
        else if targetWidth >= 15 then "(same dest)"
        else if targetWidth >= 9 then "(same)"
        else ""
      val raw =
        if label.nonEmpty && targetWidth >= label.length + 3 then
          val dashes = targetWidth - label.length - 2
          s"$label ${palette.hRule * dashes}$connector"
        else if targetWidth >= 2 then
          s"${palette.hRule * (targetWidth - 1)}$connector"
        else connector
      colorFn(raw)
    end renderElidedFlowDest

    orderedBasePaths.zipWithIndex.foreach { case (basePath, fileIdx) =>
      if fileIdx > 0 then out += fansi.Str("")

      val fileName   = displayPathByPath(basePath)
      val fileMeta   = summary.fileInfoBySide.base.get(basePath)
      val metaText   = formatFileMeta(fileMeta, palette)
      val fileHeader =
        palette.bold(
          truncatePath(
            fileName,
            (width - metaText.length - 8) max 12,
            palette.ellipsis
          )
        ) ++ palette.dim(s" (base$metaText)")
      out += truncateFansi(fileHeader, width, palette.ellipsis)

      val fileGroups = groupsByBasePath.getOrElse(basePath, IndexedSeq.empty)
      val fileStationary =
        summary.stationaryRegionsByPath.getOrElse(basePath, IndexedSeq.empty)

      val entries: IndexedSeq[FlowEntry] =
        (fileGroups.map(FlowEntry.Moved.apply) ++
          fileStationary.map(FlowEntry.Stationary.apply))
          .sortBy(_.startOffset)

      // Compute contiguous run lengths of adjacent convergent rows
      val runLengthAt = Array.fill(entries.size)(1)
      var rScan       = 0
      while rScan < entries.size do
        var rEnd = rScan + 1
        while rEnd < entries.size && sameFlowTarget(
            entries(rScan),
            entries(rEnd)
          )
        do rEnd += 1
        end while
        val len = rEnd - rScan
        var k   = rScan
        while k < rEnd do
          runLengthAt(k) = len
          k += 1
        end while
        rScan = rEnd
      end while

      var activeBracketWidth = 0

      entries.zipWithIndex.foreach {
        case (FlowEntry.Stationary(region), _) =>
          activeBracketWidth = 0
          val locStr = padRight(formatLoc(region.base, palette), srcLocW)
          val barStr =
            if showBars then
              fansi.Str(" ") ++ renderMiniBar(
                highlight = region.base,
                barWidth = barInnerW,
                fillStyle = s => palette.stationary(s),
                isStationaryHighlight = true,
                palette = palette
              )
            else fansi.Str("")

          val pct =
            if region.base.fileTokenSize > 0 then
              s", ${(100 * region.matchedTokens) / region.base.fileTokenSize}% of file"
            else ""
          val staysWhere = (region.left.isDefined, region.right.isDefined) match
            case (true, true)  => "stays in place"
            case (true, false) => s"stays on ${options.oursLabel}"
            case (false, true) => s"stays on ${options.theirsLabel}"
            case _             => "stays in place"
          val staysLabel =
            s"$staysWhere (${formatNumber(region.matchedTokens)} ${plural(region.matchedTokens, "token")}$pct)"
          val prefix =
            palette.dim(s"  $locStr") ++ barStr ++ palette.dim(" ")
          val remaining    = (width - prefix.length) max 0
          val arrowAndDesc =
            if remaining >= staysLabel.length + 6 then
              palette.stationary(
                s"${palette.dotRule * 2} $staysLabel ${palette.dotRule * 2}"
              )
            else
              palette.stationary(
                fitPlain(staysLabel, remaining, palette.ellipsis)
              )

          out += truncateFansi(prefix ++ arrowAndDesc, width, palette.ellipsis)

        case (FlowEntry.Moved(group), eIdx) =>
          val locStr = padRight(formatLoc(group.source, palette), srcLocW)
          val srcBar =
            if showBars then
              fansi.Str(" ") ++ renderMiniBar(
                highlight = group.source,
                barWidth = barInnerW,
                fillStyle = s => palette.forKind(group.kind, s),
                isStationaryHighlight = false,
                palette = palette
              )
            else fansi.Str("")

          val prefixLen =
            2 + srcLocW + (if showBars then 1 + barFullW else 0) + 1
          val label = badgesByGroupId(group.id)

          def colorFnForTarget(target: MoveTarget[Path]): String => fansi.Str =
            target match
              case _: MoveTarget.Ours[Path]       => palette.ours
              case _: MoveTarget.Theirs[Path]     => palette.theirs
              case _: MoveTarget.Coincident[Path] => palette.coincident

          def renderTargetSuffix(
              target: MoveTarget[Path],
              availableWidth: Int,
              showSidePrefix: Boolean,
              convergenceTagOpt: Option[String],
              bracketTopOpt: Option[String]
          ): fansi.Str =
            val (sideTag, destSpan, sideColorFn) = target match
              case MoveTarget.Ours(span) =>
                val tag =
                  if showSidePrefix then s"${options.oursLabel}: " else ""
                (tag, span, (s: String) => palette.ours(s))
              case MoveTarget.Theirs(span) =>
                val tag =
                  if showSidePrefix then s"${options.theirsLabel}: " else ""
                (tag, span, (s: String) => palette.theirs(s))
              case MoveTarget.Coincident(leftSpan, _) =>
                val tag = if showSidePrefix then "both: " else ""
                (tag, leftSpan, (s: String) => palette.coincident(s))

            val destLoc     = formatLoc(destSpan, palette)
            val destNameRaw =
              if destSpan.path == group.source.path then "(same file)"
              else displayPathByPath(destSpan.path)

            val destBar =
              if showBars then
                renderMiniBar(
                  highlight = destSpan,
                  barWidth = barInnerW,
                  fillStyle = sideColorFn,
                  isStationaryHighlight = false,
                  palette = palette
                )
              else fansi.Str("")

            val cueSuffixLen =
              convergenceTagOpt.map(_.length + 1).getOrElse(0) +
                bracketTopOpt.map(_.length + 1).getOrElse(0)
            val tailLen =
              (if showBars then barFullW + 1
               else 0) + maxDestLocW + 1 + cueSuffixLen
            val destColBudget =
              ((availableWidth - tailLen) max 8) min (maxDestNameLen max 11)
            val nameBudget    = (destColBudget - sideTag.length) max 4
            val truncatedName =
              if destNameRaw == "(same file)" then
                fitPlain(destNameRaw, nameBudget, palette.ellipsis)
              else truncatePath(destNameRaw, nameBudget, palette.ellipsis)

            val paddedName = padRight(truncatedName, nameBudget)
            val tagStr     =
              if sideTag.nonEmpty then sideColorFn(sideTag) else fansi.Str("")
            val nameStr =
              if destNameRaw == "(same file)" then palette.dim(paddedName)
              else palette.plain(paddedName)

            val convTagStr = convergenceTagOpt match
              case Some(t) => sideColorFn(s" $t")
              case None    => fansi.Str("")
            val bracketStr = bracketTopOpt match
              case Some(b) => sideColorFn(s" $b")
              case None    => fansi.Str("")

            val result =
              if showBars then
                tagStr ++ nameStr ++ fansi.Str(" ") ++ destBar ++ palette.dim(
                  s" $destLoc"
                ) ++ convTagStr ++ bracketStr
              else
                tagStr ++ nameStr ++ palette.dim(
                  s" $destLoc"
                ) ++ convTagStr ++ bracketStr

            truncateFansi(result, availableWidth, palette.ellipsis)
          end renderTargetSuffix

          if group.targets.size == 1 then
            val target     = group.targets.head
            val destKey    = targetDestKey(target)
            val sameAsPrev =
              eIdx > 0 && sameFlowTarget(entries(eIdx), entries(eIdx - 1))
            val sameAsNext =
              eIdx + 1 < entries.size &&
                sameFlowTarget(entries(eIdx), entries(eIdx + 1))

            val ruleChar = group.kind match
              case MoveKind.Coincident => palette.doubleRule
              case _                   => palette.hRule
            val arrowStr = palette.forKind(
              group.kind,
              formatRightArrow(label, arrowW, ruleChar, palette.arrowRight)
            )
            val availForDest = (width - prefixLen - arrowW - 1) max 12

            val destStr =
              if sameAsPrev then
                val connector =
                  if sameAsNext then palette.boxRightTee
                  else palette.roundBottomRight
                val elidedW = (activeBracketWidth min availForDest) max 2
                renderElidedFlowDest(
                  elidedW,
                  connector,
                  colorFnForTarget(target)
                )
              else
                val needsNonAdjacentTag =
                  convergence.totalGroupsFor(destKey) > runLengthAt(eIdx)
                val convTag =
                  if needsNonAdjacentTag then
                    convergence.tagFor(destKey, palette)
                  else None
                val bracketTop =
                  if sameAsNext then Some(palette.roundTopRight) else None
                val rendered = renderTargetSuffix(
                  target,
                  availForDest,
                  showSidePrefix = false,
                  convergenceTagOpt = convTag,
                  bracketTopOpt = bracketTop
                )
                activeBracketWidth = if sameAsNext then rendered.length else 0
                rendered

            val line =
              palette.plain(s"  $locStr") ++ srcBar ++ fansi.Str(
                " "
              ) ++ arrowStr ++ fansi.Str(
                " "
              ) ++ destStr
            out += truncateFansi(line, width, palette.ellipsis)
          else
            activeBracketWidth = 0
            // Multi-target move (divergent or ambiguous): branch with ┬─► / ├─►
            // / └─►
            val stemW   = (arrowW - 3) max 8
            val stemStr = palette.forKind(
              group.kind,
              formatStem(label, stemW, palette.hRule)
            )
            val availForDest = (width - prefixLen - stemW - 4) max 12

            group.targets.zipWithIndex.foreach { case (target, tIdx) =>
              val isFirst   = tIdx == 0
              val isLast    = tIdx == group.targets.size - 1
              val connector =
                if isFirst then
                  s"${palette.branchTee}${palette.hRule}${palette.arrowRight}"
                else if isLast then
                  s"${palette.branchEnd}${palette.hRule}${palette.arrowRight}"
                else
                  s"${palette.branchMid}${palette.hRule}${palette.arrowRight}"

              val leftSide =
                if isFirst then
                  palette.plain(s"  $locStr") ++ srcBar ++ fansi.Str(
                    " "
                  ) ++ stemStr
                else fansi.Str(" " * (prefixLen + stemW))

              val convTag = convergence.tagFor(targetDestKey(target), palette)
              val destStr = renderTargetSuffix(
                target,
                availForDest,
                showSidePrefix = true,
                convergenceTagOpt = convTag,
                bracketTopOpt = None
              )
              val line =
                leftSide ++ palette.forKind(group.kind, connector) ++ fansi.Str(
                  " "
                ) ++ destStr
              out += truncateFansi(line, width, palette.ellipsis)
            }
          end if
      }
    }

    out.toIndexedSeq
  end renderFlow

  // =========================================================================
  // STYLE 2: COLUMNS (Option B — Tri-Column Ours ◄── Base ──► Theirs)
  // =========================================================================

  private def renderColumns[Path](
      summary: CodeMotionSummary[Path],
      displayPathByPath: Map[Path, String],
      width: Int,
      options: DiagramRenderOptions,
      palette: Palette
  ): IndexedSeq[fansi.Str] =
    val out = ArrayBuffer.empty[fansi.Str]

    val arrowW =
      if width >= 140 then 17
      else if width >= 110 then 14
      else if width >= 90 then 11
      else 9
    // Layout: [leftCol] [space] [leftArrow] [space] [baseCol] [space]
    // [rightArrow] [space] [rightCol]
    val fixedGaps = 2 * arrowW + 4
    val colBudget = (width - fixedGaps) max 24
    val baseColW  = colBudget / 3
    val leftColW  = (colBudget - baseColW) / 2
    val rightColW = colBudget - baseColW - leftColW

    // Column headings
    val leftHead = centerPlain(
      s"${options.oursLabel.toUpperCase} (left)",
      leftColW,
      palette.ellipsis
    )
    val baseHead  = centerPlain("BASE", baseColW, palette.ellipsis)
    val rightHead = centerPlain(
      s"${options.theirsLabel.toUpperCase} (right)",
      rightColW,
      palette.ellipsis
    )
    out += palette.ours(leftHead) ++
      fansi.Str(" " * (arrowW + 2)) ++
      palette.bold(baseHead) ++
      fansi.Str(" " * (arrowW + 2)) ++
      palette.theirs(rightHead)
    out += palette.border(palette.hRule * width)

    def formatColCell(span: CodeSpan[Path], colW: Int): String =
      val loc     = formatLoc(span, palette)
      val pathMax = (colW - loc.length - 1) max 4
      val name    =
        truncatePath(displayPathByPath(span.path), pathMax, palette.ellipsis)
      fitPlain(s"$name:$loc", colW, palette.ellipsis)
    end formatColCell

    def formatBiArrow(
        label: String,
        rule: String,
        pointingLeft: Boolean
    ): String =
      val spaceForText = arrowW - 3
      val raw          =
        if spaceForText >= label.length + 2 then
          val dashes = arrowW - 1 - label.length - 2
          val lD     = dashes / 2
          val rD     = dashes - lD
          if pointingLeft then
            s"${palette.arrowLeft}${rule * lD} $label ${rule * rD}"
          else s"${rule * lD} $label ${rule * rD}${palette.arrowRight}"
          end if
        else if spaceForText >= 1 then
          val clipped = fitPlain(label, spaceForText, "")
          val dashes  = (arrowW - 1 - clipped.length) max 0
          val lD      = dashes / 2
          val rD      = dashes - lD
          if pointingLeft then
            s"${palette.arrowLeft}${rule * lD}$clipped${rule * rD}"
          else s"${rule * lD}$clipped${rule * rD}${palette.arrowRight}"
          end if
        else if pointingLeft then s"${palette.arrowLeft}${rule * (arrowW - 1)}"
        else s"${rule * (arrowW - 1)}${palette.arrowRight}"
      padRight(raw, arrowW)
    end formatBiArrow

    def formatStaysConnector: String =
      val label  = if arrowW >= 9 then "stays" else "="
      val dashes = (arrowW - label.length - 2) max 0
      val lD     = dashes / 2
      val rD     = dashes - lD
      if arrowW >= label.length + 2 then
        s"${palette.dotRule * lD} $label ${palette.dotRule * rD}"
      else palette.dotRule * arrowW
      end if
    end formatStaysConnector

    val convergence      = buildConvergenceIndex(summary)
    val orderedBasePaths = summary.selectedGroups.map(_.source.path).distinct
    val groupsByBasePath = summary.selectedGroups.groupBy(_.source.path)

    enum ColEntry:
      def startOffset: Int = this match
        case Moved(group)       => group.source.startOffset
        case Stationary(region) => region.base.startOffset
      case Moved(group: MovedGroup[Path])
      case Stationary(region: StationaryRegion[Path])
    end ColEntry

    def singleRowSideDest(
        entry: ColEntry,
        side: TargetSide
    ): Option[DestinationKey[Path]] =
      entry match
        case ColEntry.Moved(group) =>
          val lefts = group.targets.collect {
            case MoveTarget.Ours(s)          => s
            case MoveTarget.Coincident(l, _) => l
          }
          val rights = group.targets.collect {
            case MoveTarget.Theirs(s)        => s
            case MoveTarget.Coincident(_, r) => r
          }
          if lefts.size <= 1 && rights.size <= 1 then
            val chosen =
              if side == TargetSide.Left then lefts.headOption
              else rights.headOption
            chosen.map(s =>
              DestinationKey(side, s.path, s.startOffset, s.onePastEndOffset)
            )
          else None
          end if
        case _ => None

    def formatElidedColCell(
        targetWidth: Int,
        connector: String,
        pointingLeft: Boolean
    ): String =
      val label =
        if targetWidth >= 21 then "(same destination)"
        else if targetWidth >= 14 then "(same dest)"
        else if targetWidth >= 9 then "(same)"
        else ""
      if label.nonEmpty && targetWidth >= label.length + 3 then
        val dashes = targetWidth - label.length - 2
        if pointingLeft then s"$connector${palette.hRule * dashes} $label"
        else s"$label ${palette.hRule * dashes}$connector"
        end if
      else if targetWidth >= 2 then
        if pointingLeft then s"$connector${palette.hRule * (targetWidth - 1)}"
        else s"${palette.hRule * (targetWidth - 1)}$connector"
      else connector
      end if
    end formatElidedColCell

    orderedBasePaths.zipWithIndex.foreach { case (basePath, fileIdx) =>
      if fileIdx > 0 then out += fansi.Str("")

      val entries: IndexedSeq[ColEntry] =
        (groupsByBasePath
          .getOrElse(basePath, IndexedSeq.empty)
          .map(ColEntry.Moved.apply) ++
          summary.stationaryRegionsByPath
            .getOrElse(basePath, IndexedSeq.empty)
            .map(ColEntry.Stationary.apply))
          .sortBy(_.startOffset)

      def computeRunLengths(side: TargetSide): Array[Int] =
        val lens = Array.fill(entries.size)(1)
        var i    = 0
        while i < entries.size do
          val kOpt = singleRowSideDest(entries(i), side)
          var j    = i + 1
          while kOpt.isDefined && j < entries.size &&
            singleRowSideDest(entries(j), side) == kOpt
          do j += 1
          end while
          val len = j - i
          var p   = i
          while p < j do
            lens(p) = len
            p += 1
          end while
          i = j
        end while
        lens
      end computeRunLengths

      val leftRunLengths  = computeRunLengths(TargetSide.Left)
      val rightRunLengths = computeRunLengths(TargetSide.Right)

      var activeLeftBracketW  = 0
      var activeRightBracketW = 0

      entries.zipWithIndex.foreach {
        case (ColEntry.Stationary(region), _) =>
          activeLeftBracketW = 0
          activeRightBracketW = 0
          val baseCell =
            padRight(formatColCell(region.base, baseColW), baseColW)
          val (leftCell, leftConn) = region.left match
            case Some(ls) =>
              (
                palette.stationary(
                  padLeft(formatColCell(ls, leftColW), leftColW)
                ),
                palette.stationary(formatStaysConnector)
              )
            case None =>
              (fansi.Str(" " * leftColW), fansi.Str(" " * arrowW))
          val (rightCell, rightConn) = region.right match
            case Some(rs) =>
              (
                palette.stationary(
                  padRight(formatColCell(rs, rightColW), rightColW)
                ),
                palette.stationary(formatStaysConnector)
              )
            case None =>
              (fansi.Str(" " * rightColW), fansi.Str(" " * arrowW))

          val line =
            leftCell ++ fansi.Str(" ") ++ leftConn ++ fansi.Str(" ") ++
              palette.stationary(baseCell) ++ fansi.Str(" ") ++
              rightConn ++ fansi.Str(" ") ++ rightCell
          out += truncateFansi(line, width, palette.ellipsis)

        case (ColEntry.Moved(group), eIdx) =>
          val leftTargets: IndexedSeq[(CodeSpan[Path], Boolean)] =
            group.targets.collect {
              case MoveTarget.Ours(span)          => (span, false)
              case MoveTarget.Coincident(left, _) => (left, true)
            }
          val rightTargets: IndexedSeq[(CodeSpan[Path], Boolean)] =
            group.targets.collect {
              case MoveTarget.Theirs(span)         => (span, false)
              case MoveTarget.Coincident(_, right) => (right, true)
            }

          val compactLabel =
            if group.matchCount > 1 && arrowW >= 13 then
              s"${formatCompactTokens(group.movedTokens)}(${group.matchCount}m)"
            else formatCompactTokens(group.movedTokens)

          val rowCount = (leftTargets.size max rightTargets.size) max 1
          if rowCount > 1 then
            activeLeftBracketW = 0
            activeRightBracketW = 0
          end if
          val baseCellText =
            padRight(formatColCell(group.source, baseColW), baseColW)

          val leftKeyOpt   = singleRowSideDest(entries(eIdx), TargetSide.Left)
          val sameLeftPrev =
            rowCount == 1 && leftKeyOpt.isDefined && eIdx > 0 &&
              singleRowSideDest(
                entries(eIdx - 1),
                TargetSide.Left
              ) == leftKeyOpt
          val sameLeftNext =
            rowCount == 1 && leftKeyOpt.isDefined && eIdx + 1 < entries.size &&
              singleRowSideDest(
                entries(eIdx + 1),
                TargetSide.Left
              ) == leftKeyOpt

          val rightKeyOpt   = singleRowSideDest(entries(eIdx), TargetSide.Right)
          val sameRightPrev =
            rowCount == 1 && rightKeyOpt.isDefined && eIdx > 0 &&
              singleRowSideDest(
                entries(eIdx - 1),
                TargetSide.Right
              ) == rightKeyOpt
          val sameRightNext =
            rowCount == 1 && rightKeyOpt.isDefined && eIdx + 1 < entries.size &&
              singleRowSideDest(
                entries(eIdx + 1),
                TargetSide.Right
              ) == rightKeyOpt

          if leftKeyOpt.isEmpty then activeLeftBracketW = 0
          if rightKeyOpt.isEmpty then activeRightBracketW = 0

          (0 until rowCount).foreach { rIdx =>
            val basePart =
              if rIdx == 0 then palette.bold(baseCellText)
              else fansi.Str(" " * baseColW)

            val (leftPart, leftArrowPart) =
              leftTargets.lift(rIdx) match
                case Some((span, isCoincident)) =>
                  val rule =
                    if isCoincident then palette.doubleRule
                    else if group.matchCount > 1 then palette.heavyRule
                    else palette.hRule
                  val arrow =
                    formatBiArrow(compactLabel, rule, pointingLeft = true)
                  val dk = DestinationKey(
                    TargetSide.Left,
                    span.path,
                    span.startOffset,
                    span.onePastEndOffset
                  )
                  val rawCell =
                    if rIdx == 0 && sameLeftPrev then
                      val conn =
                        if sameLeftNext then palette.boxLeftTee
                        else palette.roundBottomLeft
                      formatElidedColCell(
                        (activeLeftBracketW min leftColW) max 2,
                        conn,
                        pointingLeft = true
                      )
                    else
                      val needsTag =
                        convergence.totalGroupsFor(dk) >
                          (if rIdx == 0 && rowCount == 1 then
                             leftRunLengths(eIdx)
                           else 1)
                      val tagPrefix =
                        if needsTag then
                          convergence
                            .tagFor(dk, palette)
                            .map(_ + " ")
                            .getOrElse("")
                        else ""
                      val bracketPrefix =
                        if rIdx == 0 && sameLeftNext then
                          s"${palette.roundTopLeft} "
                        else ""
                      val prefix   = bracketPrefix + tagPrefix
                      val textRoom = (leftColW - prefix.length) max 6
                      val full     = prefix + formatColCell(span, textRoom)
                      if rIdx == 0 then
                        activeLeftBracketW =
                          if sameLeftNext then full.length else 0
                      end if
                      full
                  val cell = padLeft(
                    fitPlain(rawCell, leftColW, palette.ellipsis),
                    leftColW
                  )
                  val colorFn: String => fansi.Str =
                    if isCoincident then palette.coincident
                    else palette.forKind(group.kind, _)
                  (colorFn(cell), colorFn(arrow))
                case None =>
                  (fansi.Str(" " * leftColW), fansi.Str(" " * arrowW))

            val (rightPart, rightArrowPart) =
              rightTargets.lift(rIdx) match
                case Some((span, isCoincident)) =>
                  val rule =
                    if isCoincident then palette.doubleRule
                    else if group.matchCount > 1 then palette.heavyRule
                    else palette.hRule
                  val arrow =
                    formatBiArrow(compactLabel, rule, pointingLeft = false)
                  val dk = DestinationKey(
                    TargetSide.Right,
                    span.path,
                    span.startOffset,
                    span.onePastEndOffset
                  )
                  val rawCell =
                    if rIdx == 0 && sameRightPrev then
                      val conn =
                        if sameRightNext then palette.boxRightTee
                        else palette.roundBottomRight
                      formatElidedColCell(
                        (activeRightBracketW min rightColW) max 2,
                        conn,
                        pointingLeft = false
                      )
                    else
                      val needsTag =
                        convergence.totalGroupsFor(dk) >
                          (if rIdx == 0 && rowCount == 1 then
                             rightRunLengths(eIdx)
                           else 1)
                      val tagSuffix =
                        if needsTag then
                          convergence
                            .tagFor(dk, palette)
                            .map(" " + _)
                            .getOrElse("")
                        else ""
                      val bracketSuffix =
                        if rIdx == 0 && sameRightNext then
                          s" ${palette.roundTopRight}"
                        else ""
                      val suffix   = tagSuffix + bracketSuffix
                      val textRoom = (rightColW - suffix.length) max 6
                      val full     = formatColCell(span, textRoom) + suffix
                      if rIdx == 0 then
                        activeRightBracketW =
                          if sameRightNext then full.length else 0
                      end if
                      full
                  val cell = padRight(
                    fitPlain(rawCell, rightColW, palette.ellipsis),
                    rightColW
                  )
                  val colorFn: String => fansi.Str =
                    if isCoincident then palette.coincident
                    else palette.forKind(group.kind, _)
                  (colorFn(cell), colorFn(arrow))
                case None =>
                  (fansi.Str(" " * rightColW), fansi.Str(" " * arrowW))

            val line =
              leftPart ++ fansi.Str(" ") ++ leftArrowPart ++ fansi.Str(" ") ++
                basePart ++ fansi.Str(" ") ++
                rightArrowPart ++ fansi.Str(" ") ++ rightPart
            out += truncateFansi(line, width, palette.ellipsis)
          }
      }
    }

    out.toIndexedSeq
  end renderColumns

  // =========================================================================
  // STYLE 3: STRIPS (Option C — Proportional File-Strip Minimap + Chips)
  // =========================================================================

  private def renderStrips[Path](
      summary: CodeMotionSummary[Path],
      displayPathByPath: Map[Path, String],
      width: Int,
      options: DiagramRenderOptions,
      palette: Palette
  ): IndexedSeq[fansi.Str] =
    val out = ArrayBuffer.empty[fansi.Str]

    val stationaryMap = summary.allStationaryRegionsByPath

    val basePaths = summary.selectedGroups.map(_.source.path).distinct
    val leftPaths = summary.selectedGroups
      .flatMap(_.targets.collect {
        case MoveTarget.Ours(span)          => span.path
        case MoveTarget.Coincident(left, _) => left.path
      })
      .distinct
    val rightPaths = summary.selectedGroups
      .flatMap(_.targets.collect {
        case MoveTarget.Theirs(span)         => span.path
        case MoveTarget.Coincident(_, right) => right.path
      })
      .distinct

    val allStripPaths = (basePaths ++ leftPaths ++ rightPaths).distinct
    val maxPathLen    =
      allStripPaths
        .map(p => displayPathByPath(p).length)
        .maxOption
        .getOrElse(10)
    val labelW = (maxPathLen min ((width * 32) / 100)).max(12)
    val metaW  = 9 // e.g. " (620L)"
    // Layout: "  [labelW] |[stripW]| [metaW]"
    val stripW = (width - 2 - labelW - 1 - 2 - 1 - metaW) max 12

    case class StripSegment(
        groupId: Int,
        startFrac: Double,
        endFrac: Double,
        startOffset: Int,
        onePastEndOffset: Int
    )

    def renderStripCells(
        chars: Array[Char],
        attrs: Array[fansi.Attrs]
    ): fansi.Str =
      val stripBuilder = new ArrayBuffer[fansi.Str]()
      var idx          = 0
      while idx < stripW do
        val curAttr = attrs(idx)
        val sb      = new StringBuilder
        while idx < stripW && attrs(idx) == curAttr do
          sb.append(chars(idx))
          idx += 1
        end while
        stripBuilder += (if palette.useColor then curAttr(sb.toString)
                         else fansi.Str(sb.toString))
      end while
      stripBuilder.foldLeft(fansi.Str(""))(_ ++ _)
    end renderStripCells

    def paintSegment(
        chars: Array[Char],
        attrs: Array[fansi.Attrs],
        seg: StripSegment,
        s: Int,
        e: Int
    ): Unit =
      val cellSpan = e - s
      val idStr    = chipLabelFor(seg.groupId)
      val chipAttr = palette.stripPillColor(seg.groupId)
      val fillC    = if palette.useColor then ' ' else palette.stripChipFill

      val painted: String =
        if cellSpan >= idStr.length + 2 then
          val inner = cellSpan - 2
          val lPad  = (inner - idStr.length) / 2
          val rPad  = inner - idStr.length - lPad
          s"[${fillC.toString * lPad}$idStr${fillC.toString * rPad}]"
        else if cellSpan >= idStr.length then
          val pad = cellSpan - idStr.length
          idStr + (fillC.toString * pad)
        else idStr.take(cellSpan).padTo(cellSpan, fillC)

      var i = 0
      while i < cellSpan && (s + i) < stripW do
        chars(s + i) = painted.charAt(i)
        attrs(s + i) = chipAttr
        i += 1
      end while
    end paintSegment

    def renderFileStripRows(
        path: Path,
        movedSegments: IndexedSeq[StripSegment],
        stationarySpans: IndexedSeq[CodeSpan[Path]],
        minorMovedSpans: IndexedSeq[CodeSpan[Path]],
        metadata: Option[FileMetadata],
        oppositeSideMovedSpans: IndexedSeq[CodeSpan[Path]] = IndexedSeq.empty
    ): IndexedSeq[fansi.Str] =
      val chars = Array.fill(stripW)(palette.stripEmpty.charAt(0))
      val attrs = Array.fill[fansi.Attrs](stripW)(
        if palette.useColor then fansi.Color.DarkGray else fansi.Attrs.Empty
      )

      // 0. Leave spans that stayed in place on this side while the opposite
      // side moved them blank (` `) so they stay distinct from both per-file
      // edits (`·`) and genuinely stationary code (`═`).
      oppositeSideMovedSpans.foreach { span =>
        val (s, e) =
          fracToCellRange(span.startFraction, span.endFraction, stripW)
        var i = s
        while i < e do
          chars(i) = ' '
          attrs(i) = fansi.Attrs.Empty
          i += 1
        end while
      }

      // 1. Paint stationary landmarks underneath (dimmed)
      stationarySpans.foreach { span =>
        val (s, e) =
          fracToCellRange(span.startFraction, span.endFraction, stripW)
        var i = s
        while i < e do
          chars(i) = palette.barStationary.charAt(0)
          attrs(i) =
            if palette.useColor then fansi.Color.DarkGray else fansi.Attrs.Empty
          i += 1
        end while
      }

      // 2. Paint omitted/minor moves as subtle shaded cells so `·` strictly
      // represents per-file edits/additions/deletions.
      minorMovedSpans.foreach { span =>
        val (s, e) =
          fracToCellRange(span.startFraction, span.endFraction, stripW)
        var i = s
        while i < e do
          chars(i) = palette.barEmpty.charAt(0)
          attrs(i) =
            if palette.useColor then fansi.Color.DarkGray else fansi.Attrs.Empty
          i += 1
        end while
      }

      // 3. Pack selected moved group pills into non-overlapping lanes so
      // colliding/converging chips hang vertically underneath lane 0 rather
      // than overwriting each other.
      val positioned = movedSegments
        .map { seg =>
          val (s, e) = fracToCellRange(seg.startFrac, seg.endFrac, stripW)
          (seg, s, e)
        }
        .sortBy { case (seg, s, e) => (s, -(e - s), seg.groupId) }

      val laneOccupancy = ArrayBuffer.empty[Array[Boolean]]
      val laneSegments  =
        ArrayBuffer.empty[ArrayBuffer[(StripSegment, Int, Int)]]

      positioned.foreach { case item @ (_, s, e) =>
        var placedIdx = -1
        var l         = 0
        while l < laneOccupancy.size && placedIdx < 0 do
          val occ  = laneOccupancy(l)
          var free = true
          var c    = s
          while c < e && free do
            if c < stripW && occ(c) then free = false
            c += 1
          end while
          if free then placedIdx = l
          l += 1
        end while
        if placedIdx < 0 then
          laneOccupancy += Array.fill(stripW)(false)
          laneSegments += ArrayBuffer.empty
          placedIdx = laneOccupancy.size - 1
        end if
        val occ = laneOccupancy(placedIdx)
        var c   = s
        while c < e && c < stripW do
          occ(c) = true
          c += 1
        end while
        laneSegments(placedIdx) += item
      }

      // Paint lane 0 onto the main strip row
      laneSegments.headOption.foreach { primarySegs =>
        primarySegs.foreach { case (seg, s, e) =>
          paintSegment(chars, attrs, seg, s, e)
        }
      }

      val stripFansi = renderStripCells(chars, attrs)
      val nameText   =
        padRight(
          truncatePath(displayPathByPath(path), labelW, palette.ellipsis),
          labelW
        )
      val metaText = metadata match
        case Some(FileMetadata(_, Some(lines))) =>
          padLeft(s"(${lines}L)", metaW)
        case Some(FileMetadata(tokens, None)) =>
          padLeft(s"(${formatCompactTokens(tokens)})", metaW)
        case None => " " * metaW

      val rows = ArrayBuffer.empty[fansi.Str]
      rows += palette.plain(s"  $nameText ") ++
        palette.border(palette.vBar) ++ stripFansi ++ palette.border(
          palette.vBar
        ) ++
        palette.dim(s" $metaText")

      // Paint any overflow lanes directly underneath, aligned to the same
      // column borders so colliding/converged pills hang right beneath lane 0.
      val priorSegs = ArrayBuffer.empty[StripSegment]
      laneSegments.headOption.foreach(_.foreach(priorSegs += _._1))

      (1 until laneSegments.size).foreach { laneIdx =>
        val laneItems = laneSegments(laneIdx)
        val oChars    = Array.fill(stripW)(' ')
        val oAttrs    = Array.fill[fansi.Attrs](stripW)(fansi.Attrs.Empty)
        laneItems.foreach { case (seg, s, e) =>
          paintSegment(oChars, oAttrs, seg, s, e)
        }
        val isTokenConvergence = laneItems.exists { case (seg, _, _) =>
          priorSegs.exists(other =>
            seg.startOffset < other.onePastEndOffset &&
              other.startOffset < seg.onePastEndOffset
          )
        }
        val rawHint =
          if isTokenConvergence then s"colliding ${palette.convergeHook}"
          else s"stacked ${palette.convergeHook}"
        val hintText =
          if rawHint.length <= labelW then padLeft(rawHint, labelW)
          else padLeft(palette.convergeHook, labelW)
        rows += palette.dim(s"  $hintText ") ++
          palette.border(palette.vBar) ++
          renderStripCells(oChars, oAttrs) ++
          palette.border(palette.vBar) ++
          fansi.Str(" " * (1 + metaW))
        laneItems.foreach(priorSegs += _._1)
      }

      rows.toIndexedSeq
    end renderFileStripRows

    // BASE section
    out += palette.bold("BASE")
    basePaths.foreach { path =>
      val segs = summary.selectedGroups
        .filter(_.source.path == path)
        .map(g =>
          StripSegment(
            g.id,
            g.source.startFraction,
            g.source.endFraction,
            g.source.startOffset,
            g.source.onePastEndOffset
          )
        )
      val stat = stationaryMap
        .getOrElse(path, IndexedSeq.empty)
        .map(_.base)
      val minor =
        summary.omittedGroups.filter(_.source.path == path).map(_.source)
      out ++= renderFileStripRows(
        path,
        segs,
        stat,
        minor,
        summary.fileInfoBySide.base.get(path)
      ).map(truncateFansi(_, width, palette.ellipsis))
    }

    // OURS (left) section
    if leftPaths.nonEmpty then
      out += fansi.Str("")
      out += palette.ours(s"${options.oursLabel.toUpperCase} (left)")
      leftPaths.foreach { path =>
        val segs = summary.selectedGroups.flatMap(g =>
          g.targets.collect {
            case MoveTarget.Ours(span) if span.path == path =>
              StripSegment(
                g.id,
                span.startFraction,
                span.endFraction,
                span.startOffset,
                span.onePastEndOffset
              )
            case MoveTarget.Coincident(left, _) if left.path == path =>
              StripSegment(
                g.id,
                left.startFraction,
                left.endFraction,
                left.startOffset,
                left.onePastEndOffset
              )
          }
        )
        val stat = stationaryMap
          .getOrElse(path, IndexedSeq.empty)
          .flatMap(_.left)
        val minor =
          summary.omittedGroups.flatMap(_.targets.collect {
            case MoveTarget.Ours(span) if span.path == path          => span
            case MoveTarget.Coincident(left, _) if left.path == path => left
          })
        out ++= renderFileStripRows(
          path,
          segs,
          stat,
          minor,
          summary.fileInfoBySide.left.get(path),
          summary.oppositeSideMovedOnLeftByPath.getOrElse(
            path,
            IndexedSeq.empty
          )
        ).map(truncateFansi(_, width, palette.ellipsis))
      }
    end if

    // THEIRS (right) section
    if rightPaths.nonEmpty then
      out += fansi.Str("")
      out += palette.theirs(s"${options.theirsLabel.toUpperCase} (right)")
      rightPaths.foreach { path =>
        val segs = summary.selectedGroups.flatMap(g =>
          g.targets.collect {
            case MoveTarget.Theirs(span) if span.path == path =>
              StripSegment(
                g.id,
                span.startFraction,
                span.endFraction,
                span.startOffset,
                span.onePastEndOffset
              )
            case MoveTarget.Coincident(_, right) if right.path == path =>
              StripSegment(
                g.id,
                right.startFraction,
                right.endFraction,
                right.startOffset,
                right.onePastEndOffset
              )
          }
        )
        val stat = stationaryMap
          .getOrElse(path, IndexedSeq.empty)
          .flatMap(_.right)
        val minor =
          summary.omittedGroups.flatMap(_.targets.collect {
            case MoveTarget.Theirs(span) if span.path == path          => span
            case MoveTarget.Coincident(_, right) if right.path == path => right
          })
        out ++= renderFileStripRows(
          path,
          segs,
          stat,
          minor,
          summary.fileInfoBySide.right.get(path),
          summary.oppositeSideMovedOnRightByPath.getOrElse(
            path,
            IndexedSeq.empty
          )
        ).map(truncateFansi(_, width, palette.ellipsis))
      }
    end if

    // Group chip legend
    out += fansi.Str("")
    val idWidth =
      summary.selectedGroups
        .map(g => chipLabelFor(g.id).length + 2)
        .maxOption
        .getOrElse(3)
    summary.selectedGroups.foreach { group =>
      val chipLabel = chipLabelFor(group.id)
      val chipStr   =
        palette.stripPill(group.id, s"[$chipLabel]") ++
          fansi.Str(" " * ((idWidth - chipLabel.length - 2) max 0))
      val kindDesc = group.kind match
        case MoveKind.Ours             => options.oursLabel
        case MoveKind.Theirs           => options.theirsLabel
        case MoveKind.Coincident       => "both"
        case MoveKind.Divergent        => "divergent"
        case MoveKind.Ambiguous(true)  => "ambig+div"
        case MoveKind.Ambiguous(false) => "ambiguous"
      val matchPart =
        if group.matchCount > 1 then s", ${group.matchCount} matches" else ""
      val intraPart  = if group.isIntraFile then ", intra" else ""
      val metaPrefix =
        s" ${formatNumber(group.movedTokens)} ${plural(group.movedTokens, "token")} ($kindDesc$matchPart$intraPart) ${palette.bullet} "
      val srcLoc      = formatLoc(group.source, palette)
      val targetPairs = group.targets.map {
        case MoveTarget.Ours(s) =>
          (
            if s.path == group.source.path then "(same)"
            else displayPathByPath(s.path),
            formatLoc(s, palette)
          )
        case MoveTarget.Theirs(s) =>
          (
            if s.path == group.source.path then "(same)"
            else displayPathByPath(s.path),
            formatLoc(s, palette)
          )
        case MoveTarget.Coincident(l, _) =>
          (
            if l.path == group.source.path then "(same)"
            else displayPathByPath(l.path),
            formatLoc(l, palette)
          )
      }
      // Compute path budget so line ranges at the end are preserved rather than
      // clipped
      val fixedOverhead =
        2 + idWidth + metaPrefix.length + 1 + srcLoc.length + 3 +
          targetPairs.map(_._2.length + 1).sum +
          targetPairs.collect { case ("(same)", _) => 6 }.sum +
          ((targetPairs.size - 1) max 0) * 3
      val pathSlots     = 1 + targetPairs.count(_._1 != "(same)")
      val perPathBudget =
        (((width - fixedOverhead) / (pathSlots max 1)) max 12)
      val srcDesc =
        s"${truncatePath(displayPathByPath(group.source.path), perPathBudget, palette.ellipsis)}:$srcLoc"
      val targetDesc = targetPairs
        .map { case (p, loc) =>
          val shortP =
            if p == "(same)" then p
            else truncatePath(p, perPathBudget, palette.ellipsis)
          s"$shortP:$loc"
        }
        .mkString(" + ")

      val line =
        fansi.Str("  ") ++ chipStr ++ palette.plain(
          s"$metaPrefix$srcDesc ${palette.arrowRightShort} $targetDesc"
        )
      out += truncateFansi(line, width, palette.ellipsis)
    }

    out.toIndexedSeq
  end renderStrips

  // =========================================================================
  // STYLE 5: BOXES (File-Order Rectangular Boxes + Coloured Routed Arrows)
  // =========================================================================

  private def renderBoxes[Path](
      summary: CodeMotionSummary[Path],
      displayPathByPath: Map[Path, String],
      width: Int,
      options: DiagramRenderOptions,
      palette: Palette
  ): IndexedSeq[fansi.Str] =
    val out = ArrayBuffer.empty[fansi.Str]

    enum BoxLinkKey:
      case StationaryKey(regionIdx: Int)
      case MoveKey(groupId: Int)
    end BoxLinkKey

    case class BoxItem(
        linkKey: BoxLinkKey,
        startOffset: Int,
        endOffset: Int,
        filePath: Path,
        text: String,
        attrs: fansi.Attrs,
        isStationary: Boolean,
        arrowLabel: String,
        portalTag: String,
        convergentParentKey: Option[BoxLinkKey] = None,
        convergentMetaSuffix: Option[String] = None
    )

    def markConvergentSideItems(
        items: IndexedSeq[BoxItem]
    ): IndexedSeq[BoxItem] =
      val firstKeyByDest =
        scala.collection.mutable.HashMap.empty[(Path, Int, Int), BoxLinkKey]
      items.map { item =>
        if item.isStationary then item
        else
          val dest = (item.filePath, item.startOffset, item.endOffset)
          firstKeyByDest.get(dest) match
            case Some(parentKey) =>
              val metaSuffix = item.text.indexOf(' ') match
                case idx if idx >= 0 => item.text.substring(idx)
                case _               => ""
              item.copy(
                text = s" ${palette.convergeHook} same destination$metaSuffix",
                convergentParentKey = Some(parentKey),
                convergentMetaSuffix = Some(metaSuffix)
              )
            case None =>
              firstKeyByDest(dest) = item.linkKey
              item
          end match
      }
    end markConvergentSideItems

    case class GutterWire(
        srcRow: Int,
        dstRow: Int,
        isStationary: Boolean,
        attrs: fansi.Attrs,
        label: String,
        portalTag: String
    )

    enum ScheduledCell:
      case Empty
      case Item(item: BoxItem)
      case SubFileDivider(fileLabel: String, attrs: fansi.Attrs)
    end ScheduledCell

    case class ScheduledRow(
        left: ScheduledCell,
        base: ScheduledCell,
        right: ScheduledCell
    )

    val dimAttr: fansi.Attrs =
      if palette.useColor then fansi.Color.DarkGray else fansi.Attrs.Empty
    val oursBorderAttr: fansi.Attrs =
      if palette.useColor then fansi.Color.Cyan else fansi.Attrs.Empty
    val baseBorderAttr: fansi.Attrs =
      if palette.useColor then fansi.Color.DarkGray else fansi.Attrs.Empty
    val theirsBorderAttr: fansi.Attrs =
      if palette.useColor then fansi.Color.Magenta else fansi.Attrs.Empty

    def styleWith(attrs: fansi.Attrs, text: String): fansi.Str =
      if palette.useColor then attrs(text) else fansi.Str(text)

    def renderBoxTop(
        prefix: String,
        pathText: String,
        boxW: Int,
        borderAttr: fansi.Attrs,
        titleAttr: fansi.Attrs
    ): fansi.Str =
      val innerW  = (boxW - 2) max 1
      val maxT    = (innerW - 3) max 1
      val clipped =
        if pathText.isEmpty then fitPlain(prefix, maxT, palette.ellipsis)
        else
          val pBudget = (maxT - prefix.length) max 4
          fitPlain(
            prefix + truncatePath(pathText, pBudget, palette.ellipsis),
            maxT,
            palette.ellipsis
          )
      val tailDashes = (innerW - clipped.length - 3) max 0
      if innerW >= clipped.length + 3 then
        styleWith(borderAttr, s"${palette.boxTL}${palette.hRule} ") ++
          styleWith(titleAttr, clipped) ++
          styleWith(
            borderAttr,
            s" ${palette.hRule * tailDashes}${palette.boxTR}"
          )
      else
        styleWith(
          borderAttr,
          s"${palette.boxTL}${palette.hRule * innerW}${palette.boxTR}"
        )
      end if
    end renderBoxTop

    def renderBoxBottom(boxW: Int, borderAttr: fansi.Attrs): fansi.Str =
      val innerW = (boxW - 2) max 0
      styleWith(
        borderAttr,
        s"${palette.boxBL}${palette.hRule * innerW}${palette.boxBR}"
      )
    end renderBoxBottom

    def renderBoxCell(
        cell: ScheduledCell,
        boxW: Int,
        borderAttr: fansi.Attrs
    ): fansi.Str =
      val innerW = (boxW - 2) max 1
      cell match
        case ScheduledCell.Empty =>
          styleWith(borderAttr, palette.vBar) ++
            fansi.Str(" " * innerW) ++
            styleWith(borderAttr, palette.vBar)
        case ScheduledCell.Item(item) =>
          val contentW    = (innerW - 2) max 1
          val displayText = item.convergentMetaSuffix match
            case Some(metaSuffix) =>
              val full =
                s" ${palette.convergeHook} same destination$metaSuffix"
              val med = s" ${palette.convergeHook} same dest$metaSuffix"
              val min = s" ${palette.convergeHook} same$metaSuffix"
              if full.length <= contentW then full
              else if med.length <= contentW then med
              else min
              end if
            case None => item.text
          val clipped = padRight(
            fitPlain(displayText, contentW, palette.ellipsis),
            contentW
          )
          val padded =
            if innerW >= contentW + 2 then s" $clipped "
            else padRight(clipped, innerW)
          styleWith(borderAttr, palette.vBar) ++
            styleWith(item.attrs, padded) ++
            styleWith(borderAttr, palette.vBar)
        case ScheduledCell.SubFileDivider(fileLabel, labelAttr) =>
          val maxT     = (innerW - 3) max 1
          val colonIdx = fileLabel.indexOf(": ")
          val clipped  =
            if colonIdx >= 0 then
              val pfx     = fileLabel.substring(0, colonIdx + 2)
              val pth     = fileLabel.substring(colonIdx + 2)
              val pBudget = (maxT - pfx.length) max 4
              fitPlain(
                pfx + truncatePath(pth, pBudget, palette.ellipsis),
                maxT,
                palette.ellipsis
              )
            else fitPlain(fileLabel, maxT, palette.ellipsis)
          val tail = (innerW - clipped.length - 3) max 0
          if innerW >= clipped.length + 3 then
            styleWith(borderAttr, s"${palette.branchMid}${palette.hRule} ") ++
              styleWith(labelAttr, clipped) ++
              styleWith(
                borderAttr,
                s" ${palette.hRule * tail}${palette.boxRightTee}"
              )
          else
            styleWith(
              borderAttr,
              s"${palette.branchMid}${palette.hRule * innerW}${palette.boxRightTee}"
            )
          end if
      end match
    end renderBoxCell

    def rasterizeGutter(
        numRows: Int,
        gutterW: Int,
        wires: IndexedSeq[GutterWire],
        pointingLeft: Boolean
    ): IndexedSeq[fansi.Str] =
      val chars = Array.fill(numRows, gutterW)(' ')
      val attrs = Array.fill[fansi.Attrs](numRows, gutterW)(fansi.Attrs.Empty)

      val hCh     = palette.hRule.charAt(0)
      val vCh     = palette.vBar.charAt(0)
      val crossCh = palette.boxCross.charAt(0)
      val dotCh   = palette.dotRule.charAt(0)
      val headCh  =
        if pointingLeft then palette.arrowLeft.charAt(0)
        else palette.arrowRight.charAt(0)

      val (straightWires, routedWires) =
        wires.partition(w => w.srcRow == w.dstRow)

      // Assign lanes to routed wires via greedy interval packing (shortest
      // spans first)
      val usableCols: IndexedSeq[Int] =
        if gutterW >= 6 then
          val spaced = (2 to (gutterW - 3) by 2).toIndexedSeq
          val fill   = (3 to (gutterW - 3) by 2).toIndexedSeq
          spaced ++ fill
        else if gutterW >= 4 then (1 to (gutterW - 2)).toIndexedSeq
        else IndexedSeq.empty

      val sortedRouted =
        routedWires.sortBy(w =>
          ((w.srcRow - w.dstRow).abs, w.srcRow min w.dstRow)
        )
      val laneIntervals =
        Array.fill(usableCols.size)(ArrayBuffer.empty[(Int, Int)])
      val assignedLane = ArrayBuffer.empty[(GutterWire, Option[Int])]

      sortedRouted.foreach { wire =>
        val rMin                = wire.srcRow min wire.dstRow
        val rMax                = wire.srcRow max wire.dstRow
        var chosen: Option[Int] = None
        var lIdx                = 0
        while lIdx < usableCols.size && chosen.isEmpty do
          val overlaps = laneIntervals(lIdx).exists { case (a, b) =>
            a <= rMax && b >= rMin
          }
          if !overlaps then
            laneIntervals(lIdx) += (rMin -> rMax)
            chosen = Some(usableCols(lIdx))
          end if
          lIdx += 1
        end while
        assignedLane += (wire -> chosen)
      }

      def putHoriz(r: Int, c: Int, attr: fansi.Attrs, glyph: Char): Unit =
        if r >= 0 && r < numRows && c >= 0 && c < gutterW then
          val cur = chars(r)(c)
          chars(r)(c) =
            if cur == vCh || cur == crossCh then crossCh
            else if glyph == hCh &&
              (cur == palette.boxTL.charAt(0) || cur == palette.boxTR.charAt(0))
            then palette.branchTee.charAt(0)
            else if glyph == hCh &&
              (cur == palette.boxBL.charAt(0) || cur == palette.boxBR.charAt(0))
            then palette.boxBottomTee.charAt(0)
            else glyph
          attrs(r)(c) = attr
        end if
      end putHoriz

      def putVert(r: Int, c: Int, attr: fansi.Attrs): Unit =
        if r >= 0 && r < numRows && c >= 0 && c < gutterW then
          val cur = chars(r)(c)
          chars(r)(c) =
            if cur == hCh || cur == crossCh then crossCh else vCh
          attrs(r)(c) = attr
        end if
      end putVert

      def putExact(r: Int, c: Int, attr: fansi.Attrs, glyph: Char): Unit =
        if r >= 0 && r < numRows && c >= 0 && c < gutterW then
          chars(r)(c) = glyph
          attrs(r)(c) = attr
        end if
      end putExact

      // Pass 1: Straight stationary wires (lowest priority, dim dots)
      straightWires.filter(_.isStationary).foreach { w =>
        var c = 0
        while c < gutterW do
          putExact(w.srcRow, c, w.attrs, dotCh)
          c += 1
        end while
      }

      // Pass 2: Routed stationary wires (if any got staggered)
      assignedLane.foreach {
        case (w, Some(laneCol)) if w.isStationary =>
          val srcEdge   = if pointingLeft then gutterW - 1 else 0
          val dstEdge   = if pointingLeft then 0 else gutterW - 1
          val goingDown = w.dstRow > w.srcRow
          val srcCorner = (pointingLeft, goingDown) match
            case (true, true)   => palette.boxTL.charAt(0)
            case (true, false)  => palette.boxBL.charAt(0)
            case (false, true)  => palette.boxTR.charAt(0)
            case (false, false) => palette.boxBR.charAt(0)
          val dstCorner = (pointingLeft, goingDown) match
            case (true, true)   => palette.boxBR.charAt(0)
            case (true, false)  => palette.boxTR.charAt(0)
            case (false, true)  => palette.boxBL.charAt(0)
            case (false, false) => palette.boxTL.charAt(0)

          val sStep = if laneCol <= srcEdge then -1 else 1
          var c     = srcEdge
          while c != laneCol do
            putHoriz(w.srcRow, c, w.attrs, dotCh)
            c += sStep
          end while
          putExact(w.srcRow, laneCol, w.attrs, srcCorner)

          val rMin = w.srcRow min w.dstRow
          val rMax = w.srcRow max w.dstRow
          var r    = rMin + 1
          while r < rMax do
            putVert(r, laneCol, w.attrs)
            r += 1
          end while

          putExact(w.dstRow, laneCol, w.attrs, dstCorner)
          val dStep = if dstEdge >= laneCol then 1 else -1
          c = laneCol + dStep
          while c != dstEdge + dStep do
            putHoriz(w.dstRow, c, w.attrs, dotCh)
            c += dStep
          end while
        case _ =>
      }

      // Pass 3: Straight moved wires (pure horizontal tracks so any crossing
      // vertical wire turns cleanly into `┼` without garbling text; token
      // counts already appear inside the boxes).
      straightWires.filterNot(_.isStationary).foreach { w =>
        val rendered =
          if pointingLeft then
            s"${palette.arrowLeft}${palette.hRule * (gutterW - 1)}"
          else s"${palette.hRule * (gutterW - 1)}${palette.arrowRight}"
        var c = 0
        while c < gutterW && c < rendered.length do
          putExact(w.srcRow, c, w.attrs, rendered.charAt(c))
          c += 1
        end while
      }

      // Pass 4: Routed moved wires (coloured orthogonal tracks)
      assignedLane.foreach {
        case (w, Some(laneCol)) if !w.isStationary =>
          val srcEdge   = if pointingLeft then gutterW - 1 else 0
          val dstEdge   = if pointingLeft then 0 else gutterW - 1
          val goingDown = w.dstRow > w.srcRow

          val srcCorner = (pointingLeft, goingDown) match
            case (true, true)   => palette.boxTL.charAt(0)
            case (true, false)  => palette.boxBL.charAt(0)
            case (false, true)  => palette.boxTR.charAt(0)
            case (false, false) => palette.boxBR.charAt(0)
          val dstCorner = (pointingLeft, goingDown) match
            case (true, true)   => palette.boxBR.charAt(0)
            case (true, false)  => palette.boxTR.charAt(0)
            case (false, true)  => palette.boxBL.charAt(0)
            case (false, false) => palette.boxTL.charAt(0)

          // Horizontal from BASE border to laneCol
          val sStep = if laneCol <= srcEdge then -1 else 1
          var c     = srcEdge
          while c != laneCol do
            putHoriz(w.srcRow, c, w.attrs, hCh)
            c += sStep
          end while
          val existingAtSrc   = chars(w.srcRow)(laneCol)
          val mergedSrcCorner =
            if existingAtSrc == hCh then
              if goingDown then palette.branchTee.charAt(0)
              else palette.boxBottomTee.charAt(0)
            else srcCorner
          putExact(w.srcRow, laneCol, w.attrs, mergedSrcCorner)

          // Vertical along laneCol
          val rMin = w.srcRow min w.dstRow
          val rMax = w.srcRow max w.dstRow
          var r    = rMin + 1
          while r < rMax do
            putVert(r, laneCol, w.attrs)
            r += 1
          end while

          // Corner + horizontal from laneCol to destination arrowhead
          putExact(w.dstRow, laneCol, w.attrs, dstCorner)
          val dStep = if dstEdge >= laneCol then 1 else -1
          c = laneCol + dStep
          while c != dstEdge do
            putHoriz(w.dstRow, c, w.attrs, hCh)
            c += dStep
          end while
          putExact(w.dstRow, dstEdge, w.attrs, headCh)
        case _ =>
      }

      // Pass 5: Portal fallback for any routed wires that overflowed lanes
      assignedLane.foreach {
        case (w, None) if !w.isStationary =>
          val tag = fitPlain(w.portalTag, (gutterW - 2) max 1, "")
          if pointingLeft then
            // Destination stub at left edge: ◄─[X]
            val dstStub =
              fitPlain(s"${palette.arrowLeft}${palette.hRule}$tag", gutterW, "")
            var c = 0
            while c < dstStub.length do
              putExact(w.dstRow, c, w.attrs, dstStub.charAt(c))
              c += 1
            end while
            // Source stub at right edge: [X]─
            val srcStub = fitPlain(s"$tag${palette.hRule}", gutterW, "")
            val startC  = (gutterW - srcStub.length) max 0
            c = 0
            while c < srcStub.length do
              putExact(w.srcRow, startC + c, w.attrs, srcStub.charAt(c))
              c += 1
            end while
          else
            // Source stub at left edge: ─[X]
            val srcStub = fitPlain(s"${palette.hRule}$tag", gutterW, "")
            var c       = 0
            while c < srcStub.length do
              putExact(w.srcRow, c, w.attrs, srcStub.charAt(c))
              c += 1
            end while
            // Destination stub at right edge: [X]─►
            val dstStub = fitPlain(
              s"$tag${palette.hRule}${palette.arrowRight}",
              gutterW,
              ""
            )
            val startC = (gutterW - dstStub.length) max 0
            c = 0
            while c < dstStub.length do
              putExact(w.dstRow, startC + c, w.attrs, dstStub.charAt(c))
              c += 1
            end while
          end if
        case _ =>
      }

      // Convert each row of the gutter grid into a fansi.Str
      (0 until numRows).map { r =>
        val parts = ArrayBuffer.empty[fansi.Str]
        var c     = 0
        while c < gutterW do
          val curAttr = attrs(r)(c)
          val sb      = new StringBuilder
          while c < gutterW && attrs(r)(c) == curAttr do
            sb.append(chars(r)(c))
            c += 1
          end while
          parts += styleWith(curAttr, sb.toString)
        end while
        parts.foldLeft(fansi.Str(""))(_ ++ _)
      }.toIndexedSeq
    end rasterizeGutter

    def scheduleAndRenderPanel(
        leftTitle: (String, String),
        baseTitle: (String, String),
        rightTitle: (String, String),
        leftItems: IndexedSeq[BoxItem],
        baseItems: IndexedSeq[BoxItem],
        rightItems: IndexedSeq[BoxItem],
        showLeft: Boolean,
        showRight: Boolean,
        addSubFileDividers: Boolean
    ): IndexedSeq[fansi.Str] =
      // Compute box and gutter widths cleanly to fit `width`
      val (leftBoxW, leftGutterW, baseBoxW, rightGutterW, rightBoxW) =
        (showLeft, showRight) match
          case (true, true) =>
            val gw =
              if width >= 145 then 15
              else if width >= 115 then 12
              else if width >= 92 then 9
              else 7
            val budget = (width - 2 * gw) max 30
            val bW     = budget / 3
            val lW     = (budget - bW) / 2
            val rW     = budget - bW - lW
            (lW, gw, bW, gw, rW)
          case (true, false) =>
            val gw =
              if width >= 120 then 16
              else if width >= 90 then 12
              else 8
            val budget = (width - gw) max 24
            val lW     = budget / 2
            val bW     = budget - lW
            (lW, gw, bW, 0, 0)
          case (false, true) =>
            val gw =
              if width >= 120 then 16
              else if width >= 90 then 12
              else 8
            val budget = (width - gw) max 24
            val bW     = budget / 2
            val rW     = budget - bW
            (0, 0, bW, gw, rW)
          case (false, false) =>
            (0, 0, width, 0, 0)

      val basePosByKey: Map[BoxLinkKey, Int] =
        baseItems.zipWithIndex.map { case (item, idx) =>
          item.linkKey -> idx
        }.toMap
      val leftKeys: Set[BoxLinkKey]  = leftItems.map(_.linkKey).toSet
      val rightKeys: Set[BoxLinkKey] = rightItems.map(_.linkKey).toSet

      val emittedBase  = scala.collection.mutable.Set.empty[BoxLinkKey]
      val emittedLeft  = scala.collection.mutable.Set.empty[BoxLinkKey]
      val emittedRight = scala.collection.mutable.Set.empty[BoxLinkKey]

      val scheduled = ArrayBuffer.empty[ScheduledRow]
      var lIdx      = 0
      var bIdx      = 0
      var rIdx      = 0

      var prevLeftFile: Option[Path]  = None
      var prevRightFile: Option[Path] = None

      def maybeInsertDivider(
          nextLeft: Option[BoxItem],
          nextRight: Option[BoxItem]
      ): Unit =
        if addSubFileDividers then
          val leftChanged = nextLeft.exists(item =>
            prevLeftFile.isDefined && !prevLeftFile.contains(item.filePath)
          )
          val rightChanged = nextRight.exists(item =>
            prevRightFile.isDefined && !prevRightFile.contains(item.filePath)
          )
          if leftChanged || rightChanged then
            val lCell =
              if leftChanged then
                ScheduledCell.SubFileDivider(
                  s"${options.oursLabel.toUpperCase}: ${displayPathByPath(nextLeft.get.filePath)}",
                  oursBorderAttr
                )
              else ScheduledCell.Empty
            val rCell =
              if rightChanged then
                ScheduledCell.SubFileDivider(
                  s"${options.theirsLabel.toUpperCase}: ${displayPathByPath(nextRight.get.filePath)}",
                  theirsBorderAttr
                )
              else ScheduledCell.Empty
            scheduled += ScheduledRow(lCell, ScheduledCell.Empty, rCell)
          end if
          nextLeft.foreach(i => prevLeftFile = Some(i.filePath))
          nextRight.foreach(i => prevRightFile = Some(i.filePath))
        end if
      end maybeInsertDivider

      var lastLeftAnchor: Option[BoxLinkKey]  = None
      var lastRightAnchor: Option[BoxLinkKey] = None

      def emitRow(
          lOpt: Option[BoxItem],
          bOpt: Option[BoxItem],
          rOpt: Option[BoxItem]
      ): Unit =
        maybeInsertDivider(lOpt, rOpt)
        scheduled += ScheduledRow(
          left = lOpt.fold[ScheduledCell](ScheduledCell.Empty)(
            ScheduledCell.Item.apply
          ),
          base = bOpt.fold[ScheduledCell](ScheduledCell.Empty)(
            ScheduledCell.Item.apply
          ),
          right = rOpt.fold[ScheduledCell](ScheduledCell.Empty)(
            ScheduledCell.Item.apply
          )
        )
        lOpt.foreach { i =>
          emittedLeft += i.linkKey
          lIdx += 1
        }
        bOpt.foreach { i =>
          emittedBase += i.linkKey
          bIdx += 1
        }
        rOpt.foreach { i =>
          emittedRight += i.linkKey
          rIdx += 1
        }
        lastLeftAnchor =
          lOpt.map(i => i.convergentParentKey.getOrElse(i.linkKey))
        lastRightAnchor =
          rOpt.map(i => i.convergentParentKey.getOrElse(i.linkKey))
      end emitRow

      while lIdx < leftItems.size || bIdx < baseItems.size || rIdx < rightItems.size
      do
        val lHead = leftItems.lift(lIdx)
        val bHead = baseItems.lift(bIdx)
        val rHead = rightItems.lift(rIdx)

        // 0. Keep colour-coded convergent continuations glued directly beneath
        // their anchor destination row.
        if lHead.exists(l =>
            l.convergentParentKey.isDefined &&
              l.convergentParentKey == lastLeftAnchor
          )
        then
          val bMatch = bHead.filter(_.linkKey == lHead.get.linkKey)
          val rMatch = bMatch.flatMap(b => rHead.filter(_.linkKey == b.linkKey))
          emitRow(lHead, bMatch, rMatch)
        else if rHead.exists(r =>
            r.convergentParentKey.isDefined &&
              r.convergentParentKey == lastRightAnchor
          )
        then
          val bMatch = bHead.filter(_.linkKey == rHead.get.linkKey)
          emitRow(None, bMatch, rHead)
        // 1. Outbound-only base item (no targets in this panel)
        else if bHead.exists(b =>
            !leftKeys.contains(b.linkKey) && !rightKeys.contains(b.linkKey)
          )
        then emitRow(None, bHead, None)
        // 2. Left item whose base partner was already emitted
        else if lHead.exists(l => emittedBase.contains(l.linkKey)) then
          emitRow(lHead, None, None)
        // 3. Right item whose base partner was already emitted
        else if rHead.exists(r => emittedBase.contains(r.linkKey)) then
          emitRow(None, None, rHead)
        // 4. Base item whose expected targets were already emitted
        else if bHead.exists { b =>
            val lDone =
              !leftKeys.contains(b.linkKey) || emittedLeft.contains(b.linkKey)
            val rDone =
              !rightKeys.contains(b.linkKey) || emittedRight.contains(b.linkKey)
            lDone && rDone
          }
        then emitRow(None, bHead, None)
        // 5. All three match
        else if bHead.isDefined &&
          lHead.exists(_.linkKey == bHead.get.linkKey) &&
          rHead.exists(_.linkKey == bHead.get.linkKey)
        then emitRow(lHead, bHead, rHead)
        // 5b. Before emitting a partial 2-column match on a stationary base
        // item, let any upward-jumping move sitting ahead of that stationary
        // partner on the third side emit first so the stationary spine stays
        // straight across all three columns.
        else if bHead.exists(b =>
            b.isStationary && leftKeys.contains(b.linkKey)
          ) && lHead.exists(l =>
            !l.isStationary &&
              basePosByKey.getOrElse(l.linkKey, Int.MaxValue) > bIdx
          )
        then emitRow(lHead, None, None)
        else if bHead.exists(b =>
            b.isStationary && rightKeys.contains(b.linkKey)
          ) && rHead.exists(r =>
            !r.isStationary &&
              basePosByKey.getOrElse(r.linkKey, Int.MaxValue) > bIdx
          )
        then emitRow(None, None, rHead)
        // 6. Left and Base match
        else if bHead.isDefined && lHead.exists(_.linkKey == bHead.get.linkKey)
        then emitRow(lHead, bHead, None)
        // 7. Base and Right match
        else if bHead.isDefined && rHead.exists(_.linkKey == bHead.get.linkKey)
        then emitRow(None, bHead, rHead)
        // 8. Reordered / swapped items: keep stationary landmarks aligned
        // straight across whenever possible — advance moved items before
        // bending stationary spines!
        else if bHead.exists(b =>
            !b.isStationary &&
              (lHead.forall(_.isStationary) && rHead.forall(_.isStationary))
          )
        then emitRow(None, bHead, None)
        else if lHead.exists(l =>
            !l.isStationary &&
              basePosByKey.getOrElse(l.linkKey, Int.MaxValue) > bIdx
          )
        then emitRow(lHead, None, None)
        else if rHead.exists(r =>
            !r.isStationary &&
              basePosByKey.getOrElse(r.linkKey, Int.MaxValue) > bIdx
          )
        then emitRow(None, None, rHead)
        else if bHead.exists(!_.isStationary) then emitRow(None, bHead, None)
        else if lHead.exists(l =>
            basePosByKey.getOrElse(l.linkKey, Int.MaxValue) > bIdx
          )
        then emitRow(lHead, None, None)
        else if rHead.exists(r =>
            basePosByKey.getOrElse(r.linkKey, Int.MaxValue) > bIdx
          )
        then emitRow(None, None, rHead)
        else if bHead.isDefined then emitRow(None, bHead, None)
        else if lHead.isDefined then emitRow(lHead, None, None)
        else emitRow(None, None, rHead)
        end if
      end while

      val rows                               = scheduled.toIndexedSeq
      val baseRowByKey: Map[BoxLinkKey, Int] =
        rows.zipWithIndex.collect {
          case (ScheduledRow(_, ScheduledCell.Item(item), _), rIdx) =>
            item.linkKey -> rIdx
        }.toMap

      val leftWires: IndexedSeq[GutterWire] =
        rows.zipWithIndex.collect {
          case (ScheduledRow(ScheduledCell.Item(lItem), _, _), dstRow)
              if baseRowByKey.contains(lItem.linkKey) =>
            GutterWire(
              srcRow = baseRowByKey(lItem.linkKey),
              dstRow = dstRow,
              isStationary = lItem.isStationary,
              attrs = lItem.attrs,
              label = lItem.arrowLabel,
              portalTag = lItem.portalTag
            )
        }

      val rightWires: IndexedSeq[GutterWire] =
        rows.zipWithIndex.collect {
          case (ScheduledRow(_, _, ScheduledCell.Item(rItem)), dstRow)
              if baseRowByKey.contains(rItem.linkKey) =>
            GutterWire(
              srcRow = baseRowByKey(rItem.linkKey),
              dstRow = dstRow,
              isStationary = rItem.isStationary,
              attrs = rItem.attrs,
              label = rItem.arrowLabel,
              portalTag = rItem.portalTag
            )
        }

      val leftGutterRows =
        if showLeft then
          rasterizeGutter(
            rows.size,
            leftGutterW,
            leftWires,
            pointingLeft = true
          )
        else IndexedSeq.empty

      val rightGutterRows =
        if showRight then
          rasterizeGutter(
            rows.size,
            rightGutterW,
            rightWires,
            pointingLeft = false
          )
        else IndexedSeq.empty

      val panelOut = ArrayBuffer.empty[fansi.Str]

      // Top border line
      val topParts = ArrayBuffer.empty[fansi.Str]
      if showLeft then
        topParts += renderBoxTop(
          leftTitle._1,
          leftTitle._2,
          leftBoxW,
          oursBorderAttr,
          oursBorderAttr
        )
        topParts += fansi.Str(" " * leftGutterW)
      end if
      topParts += renderBoxTop(
        baseTitle._1,
        baseTitle._2,
        baseBoxW,
        baseBorderAttr,
        if palette.useColor then fansi.Bold.On else fansi.Attrs.Empty
      )
      if showRight then
        topParts += fansi.Str(" " * rightGutterW)
        topParts += renderBoxTop(
          rightTitle._1,
          rightTitle._2,
          rightBoxW,
          theirsBorderAttr,
          theirsBorderAttr
        )
      end if
      panelOut += truncateFansi(
        topParts.foldLeft(fansi.Str(""))(_ ++ _),
        width,
        palette.ellipsis
      )

      // Body rows
      rows.zipWithIndex.foreach { case (row, rIdx) =>
        val lineParts = ArrayBuffer.empty[fansi.Str]
        if showLeft then
          lineParts += renderBoxCell(row.left, leftBoxW, oursBorderAttr)
          lineParts += leftGutterRows(rIdx)
        end if
        lineParts += renderBoxCell(row.base, baseBoxW, baseBorderAttr)
        if showRight then
          lineParts += rightGutterRows(rIdx)
          lineParts += renderBoxCell(row.right, rightBoxW, theirsBorderAttr)
        end if
        panelOut += truncateFansi(
          lineParts.foldLeft(fansi.Str(""))(_ ++ _),
          width,
          palette.ellipsis
        )
      }

      // Bottom border line
      val botParts = ArrayBuffer.empty[fansi.Str]
      if showLeft then
        botParts += renderBoxBottom(leftBoxW, oursBorderAttr)
        botParts += fansi.Str(" " * leftGutterW)
      end if
      botParts += renderBoxBottom(baseBoxW, baseBorderAttr)
      if showRight then
        botParts += fansi.Str(" " * rightGutterW)
        botParts += renderBoxBottom(rightBoxW, theirsBorderAttr)
      end if
      panelOut += truncateFansi(
        botParts.foldLeft(fansi.Str(""))(_ ++ _),
        width,
        palette.ellipsis
      )

      panelOut.toIndexedSeq
    end scheduleAndRenderPanel

    def formatMoveItemText(
        span: CodeSpan[Path],
        group: MovedGroup[Path],
        extraSuffix: String = ""
    ): String =
      val chip    = chipLabelFor(group.id)
      val loc     = formatLoc(span, palette)
      val tokPart =
        if group.matchCount > 1 then
          s"${formatCompactTokens(group.movedTokens)}(${group.matchCount}m)"
        else formatCompactTokens(group.movedTokens)
      s"$loc [$chip] $tokPart$extraSuffix"
    end formatMoveItemText

    def compactArrowLabel(group: MovedGroup[Path]): String =
      if group.matchCount > 1 then
        s"${formatCompactTokens(group.movedTokens)}(${group.matchCount}m)"
      else formatCompactTokens(group.movedTokens)

    // -----------------------------------------------------------------------
    // PART 1: Primary section — files with intra-file moves or splits
    // -----------------------------------------------------------------------
    val orderedBasePaths = summary.selectedGroups.map(_.source.path).distinct
    val groupsByBasePath = summary.selectedGroups.groupBy(_.source.path)

    val primaryPaths: IndexedSeq[Path] = orderedBasePaths.filter { path =>
      val gs       = groupsByBasePath.getOrElse(path, IndexedSeq.empty)
      val hasIntra = gs.exists(g =>
        g.targets.exists {
          case MoveTarget.Ours(s)          => s.path == path
          case MoveTarget.Theirs(s)        => s.path == path
          case MoveTarget.Coincident(l, r) => l.path == path || r.path == path
        }
      )
      val staysOnMovingSide =
        summary.stationaryRegionsByPath
          .getOrElse(path, IndexedSeq.empty)
          .exists { reg =>
            val movesLeft =
              gs.exists(_.targets.exists(_.isInstanceOf[MoveTarget.Ours[Path]]))
            val movesRight = gs.exists(
              _.targets.exists(_.isInstanceOf[MoveTarget.Theirs[Path]])
            )
            (movesLeft && reg.left.isDefined) || (movesRight && reg.right.isDefined)
          }
      hasIntra || staysOnMovingSide
    }

    val interFileGroupsByBasePath
        : IndexedSeq[(Path, IndexedSeq[MovedGroup[Path]])] =
      orderedBasePaths.flatMap { path =>
        val inter = groupsByBasePath
          .getOrElse(path, IndexedSeq.empty)
          .filter(g =>
            g.targets.exists {
              case MoveTarget.Ours(s)          => s.path != path
              case MoveTarget.Theirs(s)        => s.path != path
              case MoveTarget.Coincident(l, r) =>
                l.path != path || r.path != path
            }
          )
        Option.when(inter.nonEmpty)(path -> inter)
      }

    var emittedAnySection = false

    if primaryPaths.nonEmpty then
      if interFileGroupsByBasePath.nonEmpty then
        out += palette.bold("Intra-file & Split Files")
      end if

      primaryPaths.zipWithIndex.foreach { case (path, pIdx) =>
        if pIdx > 0 then out += fansi.Str("")
        val gs         = groupsByBasePath.getOrElse(path, IndexedSeq.empty)
        val stationary =
          summary.stationaryRegionsByPath.getOrElse(path, IndexedSeq.empty)

        val baseBuf  = ArrayBuffer.empty[BoxItem]
        val leftBuf  = ArrayBuffer.empty[BoxItem]
        val rightBuf = ArrayBuffer.empty[BoxItem]

        stationary.zipWithIndex.foreach { case (reg, rIdx) =>
          val key = BoxLinkKey.StationaryKey(rIdx)
          baseBuf += BoxItem(
            linkKey = key,
            startOffset = reg.base.startOffset,
            endOffset = reg.base.onePastEndOffset,
            filePath = path,
            text = s"${formatLoc(reg.base, palette)} stays",
            attrs = dimAttr,
            isStationary = true,
            arrowLabel = "",
            portalTag = ""
          )
          reg.left.foreach { ls =>
            leftBuf += BoxItem(
              linkKey = key,
              startOffset = ls.startOffset,
              endOffset = ls.onePastEndOffset,
              filePath = path,
              text = s"${formatLoc(ls, palette)} stays",
              attrs = dimAttr,
              isStationary = true,
              arrowLabel = "",
              portalTag = ""
            )
          }
          reg.right.foreach { rs =>
            rightBuf += BoxItem(
              linkKey = key,
              startOffset = rs.startOffset,
              endOffset = rs.onePastEndOffset,
              filePath = path,
              text = s"${formatLoc(rs, palette)} stays",
              attrs = dimAttr,
              isStationary = true,
              arrowLabel = "",
              portalTag = ""
            )
          }
        }

        gs.foreach { group =>
          val key       = BoxLinkKey.MoveKey(group.id)
          val colorAttr = palette.chipColor(group.id)
          val chipTag   = s"[${chipLabelFor(group.id)}]"
          val aLabel    = compactArrowLabel(group)

          val outboundPaths = group.targetPaths.filter(_ != path)
          val outboundHint  =
            if outboundPaths.nonEmpty then
              val destShort =
                truncatePath(
                  displayPathByPath(outboundPaths.head),
                  14,
                  palette.ellipsis
                )
              s" ${palette.arrowRightShort} $destShort"
            else ""

          baseBuf += BoxItem(
            linkKey = key,
            startOffset = group.source.startOffset,
            endOffset = group.source.onePastEndOffset,
            filePath = path,
            text = formatMoveItemText(group.source, group, outboundHint),
            attrs = colorAttr,
            isStationary = false,
            arrowLabel = aLabel,
            portalTag = chipTag
          )

          group.targets.foreach {
            case MoveTarget.Ours(span) if span.path == path =>
              leftBuf += BoxItem(
                linkKey = key,
                startOffset = span.startOffset,
                endOffset = span.onePastEndOffset,
                filePath = path,
                text = formatMoveItemText(span, group),
                attrs = colorAttr,
                isStationary = false,
                arrowLabel = aLabel,
                portalTag = chipTag
              )
            case MoveTarget.Theirs(span) if span.path == path =>
              rightBuf += BoxItem(
                linkKey = key,
                startOffset = span.startOffset,
                endOffset = span.onePastEndOffset,
                filePath = path,
                text = formatMoveItemText(span, group),
                attrs = colorAttr,
                isStationary = false,
                arrowLabel = aLabel,
                portalTag = chipTag
              )
            case MoveTarget.Coincident(l, r) =>
              if l.path == path then
                leftBuf += BoxItem(
                  linkKey = key,
                  startOffset = l.startOffset,
                  endOffset = l.onePastEndOffset,
                  filePath = path,
                  text = formatMoveItemText(l, group),
                  attrs = colorAttr,
                  isStationary = false,
                  arrowLabel = aLabel,
                  portalTag = chipTag
                )
              end if
              if r.path == path then
                rightBuf += BoxItem(
                  linkKey = key,
                  startOffset = r.startOffset,
                  endOffset = r.onePastEndOffset,
                  filePath = path,
                  text = formatMoveItemText(r, group),
                  attrs = colorAttr,
                  isStationary = false,
                  arrowLabel = aLabel,
                  portalTag = chipTag
                )
              end if
            case _ =>
          }
        }

        val sortedBase = baseBuf.sortBy(_.startOffset).toIndexedSeq
        val sortedLeft =
          markConvergentSideItems(leftBuf.sortBy(_.startOffset).toIndexedSeq)
        val sortedRight =
          markConvergentSideItems(rightBuf.sortBy(_.startOffset).toIndexedSeq)

        val shortName = displayPathByPath(path)
        out ++= scheduleAndRenderPanel(
          leftTitle = (s"${options.oursLabel.toUpperCase}: ", shortName),
          baseTitle = ("BASE: ", shortName),
          rightTitle = (s"${options.theirsLabel.toUpperCase}: ", shortName),
          leftItems = sortedLeft,
          baseItems = sortedBase,
          rightItems = sortedRight,
          showLeft = sortedLeft.nonEmpty,
          showRight = sortedRight.nonEmpty,
          addSubFileDividers = false
        )
        emittedAnySection = true
      }
    end if

    // -----------------------------------------------------------------------
    // PART 2: Inter-file addenda — source files moving chunks to other files
    // -----------------------------------------------------------------------
    if interFileGroupsByBasePath.nonEmpty then
      if emittedAnySection then
        out += fansi.Str("")
        out += palette.bold("Inter-file Moves (Addenda)")
      end if

      interFileGroupsByBasePath.zipWithIndex.foreach {
        case ((basePath, interGroups), cIdx) =>
          if cIdx > 0 then out += fansi.Str("")

          val baseBuf  = ArrayBuffer.empty[BoxItem]
          val leftBuf  = ArrayBuffer.empty[(Path, BoxItem)]
          val rightBuf = ArrayBuffer.empty[(Path, BoxItem)]

          interGroups.sortBy(_.source.startOffset).foreach { group =>
            val key       = BoxLinkKey.MoveKey(group.id)
            val colorAttr = palette.chipColor(group.id)
            val chipTag   = s"[${chipLabelFor(group.id)}]"
            val aLabel    = compactArrowLabel(group)

            baseBuf += BoxItem(
              linkKey = key,
              startOffset = group.source.startOffset,
              endOffset = group.source.onePastEndOffset,
              filePath = basePath,
              text = formatMoveItemText(group.source, group),
              attrs = colorAttr,
              isStationary = false,
              arrowLabel = aLabel,
              portalTag = chipTag
            )

            group.targets.foreach {
              case MoveTarget.Ours(span) if span.path != basePath =>
                leftBuf += (span.path -> BoxItem(
                  linkKey = key,
                  startOffset = span.startOffset,
                  endOffset = span.onePastEndOffset,
                  filePath = span.path,
                  text = formatMoveItemText(span, group),
                  attrs = colorAttr,
                  isStationary = false,
                  arrowLabel = aLabel,
                  portalTag = chipTag
                ))
              case MoveTarget.Theirs(span) if span.path != basePath =>
                rightBuf += (span.path -> BoxItem(
                  linkKey = key,
                  startOffset = span.startOffset,
                  endOffset = span.onePastEndOffset,
                  filePath = span.path,
                  text = formatMoveItemText(span, group),
                  attrs = colorAttr,
                  isStationary = false,
                  arrowLabel = aLabel,
                  portalTag = chipTag
                ))
              case MoveTarget.Coincident(l, r) =>
                if l.path != basePath then
                  leftBuf += (l.path -> BoxItem(
                    linkKey = key,
                    startOffset = l.startOffset,
                    endOffset = l.onePastEndOffset,
                    filePath = l.path,
                    text = formatMoveItemText(l, group),
                    attrs = colorAttr,
                    isStationary = false,
                    arrowLabel = aLabel,
                    portalTag = chipTag
                  ))
                end if
                if r.path != basePath then
                  rightBuf += (r.path -> BoxItem(
                    linkKey = key,
                    startOffset = r.startOffset,
                    endOffset = r.onePastEndOffset,
                    filePath = r.path,
                    text = formatMoveItemText(r, group),
                    attrs = colorAttr,
                    isStationary = false,
                    arrowLabel = aLabel,
                    portalTag = chipTag
                  ))
                end if
              case _ =>
            }
          }

          def orderSideItems(
              entries: ArrayBuffer[(Path, BoxItem)]
          ): IndexedSeq[BoxItem] =
            val destOrder = entries.map(_._1).distinct
            destOrder.flatMap { dp =>
              entries.filter(_._1 == dp).map(_._2).sortBy(_.startOffset)
            }.toIndexedSeq
          end orderSideItems

          val sortedLeft  = markConvergentSideItems(orderSideItems(leftBuf))
          val sortedRight = markConvergentSideItems(orderSideItems(rightBuf))
          val sortedBase  = baseBuf.toIndexedSeq

          val leftTitle = sortedLeft.headOption
            .map(i =>
              (
                s"${options.oursLabel.toUpperCase}: ",
                displayPathByPath(i.filePath)
              )
            )
            .getOrElse((options.oursLabel.toUpperCase, ""))
          val rightTitle = sortedRight.headOption
            .map(i =>
              (
                s"${options.theirsLabel.toUpperCase}: ",
                displayPathByPath(i.filePath)
              )
            )
            .getOrElse((options.theirsLabel.toUpperCase, ""))

          out ++= scheduleAndRenderPanel(
            leftTitle = leftTitle,
            baseTitle = ("BASE: ", displayPathByPath(basePath)),
            rightTitle = rightTitle,
            leftItems = sortedLeft,
            baseItems = sortedBase,
            rightItems = sortedRight,
            showLeft = sortedLeft.nonEmpty,
            showRight = sortedRight.nonEmpty,
            addSubFileDividers = true
          )
      }
    end if

    out.toIndexedSeq
  end renderBoxes

  // =========================================================================
  // Shared Helpers
  // =========================================================================

  private def renderMiniBar[Path](
      highlight: CodeSpan[Path],
      barWidth: Int,
      fillStyle: String => fansi.Str,
      isStationaryHighlight: Boolean,
      palette: Palette
  ): fansi.Str =
    // Highlight at half-cell resolution (2 sub-cells per character cell) on a
    // clean track so adjacent moved and stationary spans stay disjoint and
    // march left-to-right.
    val subWidth = barWidth * 2
    val (hs, he) =
      fracToCellRange(
        highlight.startFraction,
        highlight.endFraction,
        subWidth
      )

    val (fullGlyph, leftGlyph, rightGlyph) =
      if isStationaryHighlight then
        (
          palette.barStationaryFull,
          palette.barStationaryLeftHalf,
          palette.barStationaryRightHalf
        )
      else (palette.barFilled, palette.barLeftHalf, palette.barRightHalf)

    val parts = ArrayBuffer.empty[fansi.Str]
    parts += palette.border("[")

    var cell = 0
    while cell < barWidth do
      val leftHit  = (cell * 2) >= hs && (cell * 2) < he
      val rightHit = (cell * 2 + 1) >= hs && (cell * 2 + 1) < he

      if leftHit || rightHit then
        val glyph =
          if leftHit && rightHit then fullGlyph
          else if leftHit then leftGlyph
          else rightGlyph
        parts += fillStyle(glyph)
      else parts += palette.dim(palette.barEmpty)
      end if
      cell += 1
    end while

    parts += palette.border("]")
    parts.foldLeft(fansi.Str(""))(_ ++ _)
  end renderMiniBar

  private def fracToCellRange(
      startFrac: Double,
      endFrac: Double,
      width: Int
  ): (Int, Int) =
    val spanUnits = (endFrac - startFrac) * width
    if spanUnits < 1.0 then
      val mid = (((startFrac + endFrac) * 0.5) * width).floor.toInt
        .max(0)
        .min(width - 1)
      (mid, mid + 1)
    else
      val rawStart = (startFrac * width).round.toInt.max(0).min(width - 1)
      val rawEnd   = (endFrac * width).round.toInt.max(rawStart + 1).min(width)
      (rawStart, rawEnd)
    end if
  end fracToCellRange

  private val chipAlphabet: String =
    "123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"

  private def chipLabelFor(groupId: Int): String =
    if groupId >= 1 && groupId <= chipAlphabet.length then
      chipAlphabet.charAt(groupId - 1).toString
    else groupId.toString

  private def buildMoveBadge[Path](
      group: MovedGroup[Path],
      options: DiagramRenderOptions,
      compact: Boolean
  ): String =
    val kindWord = group.kind match
      case MoveKind.Ours             => options.oursLabel
      case MoveKind.Theirs           => options.theirsLabel
      case MoveKind.Coincident       => "both"
      case MoveKind.Divergent        => "divergent"
      case MoveKind.Ambiguous(true)  => "ambig+div"
      case MoveKind.Ambiguous(false) => "ambiguous"
    val tokStr = formatCompactTokens(group.movedTokens)
    if compact then
      if group.matchCount > 1 then s"$kindWord $tokStr (${group.matchCount}m)"
      else s"$kindWord $tokStr"
    else
      val extras = ArrayBuffer.empty[String]
      extras += tokStr
      if group.matchCount > 1 then extras += s"${group.matchCount}m"
      if group.isIntraFile then extras += "intra"
      s"$kindWord ${extras.mkString(" ")}"
    end if
  end buildMoveBadge

  private def formatRightArrow(
      label: String,
      width: Int,
      rule: String,
      arrowHead: String
  ): String =
    val maxLabel = (width - 4) max 1
    val clipped  = fitPlain(label, maxLabel, "")
    val dashes   = (width - clipped.length - 3) max 0
    val leftD    = (dashes / 2) max 1
    val rightD   = (width - 1 - leftD - clipped.length - 2) max 0
    val raw      =
      if width >= clipped.length + 5 then
        s"${rule * leftD} $clipped ${rule * rightD}$arrowHead"
      else
        val rem = (width - 1 - clipped.length) max 0
        s"${rule * (rem / 2)}$clipped${rule * (rem - rem / 2)}$arrowHead"
    padRight(raw, width)
  end formatRightArrow

  private def formatStem(label: String, width: Int, rule: String): String =
    val maxLabel = (width - 3) max 1
    val clipped  = fitPlain(label, maxLabel, "")
    val dashes   = (width - clipped.length - 2) max 0
    val leftD    = dashes / 2
    val rightD   = dashes - leftD
    val raw      =
      if width >= clipped.length + 4 then
        s"${rule * leftD} $clipped ${rule * rightD}"
      else
        val rem = (width - clipped.length) max 0
        s"${rule * (rem / 2)}$clipped${rule * (rem - rem / 2)}"
    padRight(raw, width)
  end formatStem

  private def formatLoc[Path](span: CodeSpan[Path], palette: Palette): String =
    span.lineRange match
      case Some((startLine, endLine)) =>
        if startLine == endLine then s"L$startLine"
        else s"L$startLine${palette.enDash}$endLine"
      case None =>
        s"@${span.startOffset}${palette.enDash}${span.onePastEndOffset}"

  private def formatFileMeta(
      meta: Option[FileMetadata],
      palette: Palette
  ): String =
    meta match
      case Some(FileMetadata(_, Some(lines))) =>
        s" ${palette.bullet} ${formatNumber(lines)} ${plural(lines, "line")}"
      case Some(FileMetadata(tokens, None)) =>
        s" ${palette.bullet} ${formatNumber(tokens)} ${plural(tokens, "token")}"
      case None => ""

  private def factorCommonPathPrefix[Path](
      paths: IndexedSeq[Path],
      formatPath: Path => String
  ): (Option[String], Map[Path, String]) =
    val rawByPath = paths.map(p => p -> formatPath(p).replace('\\', '/')).toMap
    if paths.isEmpty then (None, Map.empty)
    else
      val dirSegmentsByPath = rawByPath.view.mapValues { str =>
        val parts = str.split('/').toIndexedSeq
        if parts.size > 1 then parts.init else IndexedSeq.empty
      }.toMap

      val allDirLists = dirSegmentsByPath.values.toIndexedSeq
      val minDirs     = allDirLists.map(_.size).min
      var sharedCount = 0
      while sharedCount < minDirs && allDirLists.forall(
          _(sharedCount) == allDirLists.head(sharedCount)
        )
      do sharedCount += 1
      end while

      if sharedCount > 0 then
        val prefix   = allDirLists.head.take(sharedCount).mkString("/") + "/"
        val stripped = rawByPath.view.mapValues(_.stripPrefix(prefix)).toMap
        (Some(prefix), stripped)
      else (None, rawByPath)
      end if
    end if
  end factorCommonPathPrefix

  private[core] def truncatePath(
      path: String,
      maxWidth: Int,
      ellipsis: String
  ): String =
    if maxWidth <= 0 then ""
    else if path.length <= maxWidth then path
    else if maxWidth <= ellipsis.length then path.take(maxWidth)
    else
      val slashIdx = path.lastIndexOf('/')
      if slashIdx >= 0 then
        val fileName     = path.substring(slashIdx + 1)
        val withEllipsis = s"$ellipsis/$fileName"
        if withEllipsis.length <= maxWidth then
          // Keep as much trailing directory context as fits
          val extraBudget = maxWidth - withEllipsis.length
          val dirPart     = path.substring(0, slashIdx)
          val keptDir     = dirPart.takeRight(extraBudget)
          val neatSlash   = keptDir.indexOf('/')
          val suffixDir   =
            if neatSlash >= 0 && neatSlash < keptDir.length - 1 then
              keptDir.substring(neatSlash)
            else ""
          s"$ellipsis$suffixDir/$fileName"
        else fitMiddle(fileName, maxWidth, ellipsis)
        end if
      else fitMiddle(path, maxWidth, ellipsis)
      end if
  end truncatePath

  private def fitMiddle(
      text: String,
      maxWidth: Int,
      ellipsis: String
  ): String =
    if text.length <= maxWidth then text
    else if maxWidth <= ellipsis.length then text.take(maxWidth)
    else
      val rem   = maxWidth - ellipsis.length
      val left  = (rem + 1) / 2
      val right = rem - left
      s"${text.take(left)}$ellipsis${text.takeRight(right)}"

  private def fitPlain(
      text: String,
      maxWidth: Int,
      ellipsis: String
  ): String =
    if maxWidth <= 0 then ""
    else if text.length <= maxWidth then text
    else if maxWidth <= ellipsis.length then text.take(maxWidth)
    else s"${text.take(maxWidth - ellipsis.length)}$ellipsis"

  private def truncateFansi(
      str: fansi.Str,
      maxWidth: Int,
      ellipsis: String
  ): fansi.Str =
    if maxWidth <= 0 then fansi.Str("")
    else if str.length <= maxWidth then str
    else if maxWidth <= ellipsis.length then str.substring(0, maxWidth)
    else str.substring(0, maxWidth - ellipsis.length) ++ fansi.Str(ellipsis)

  private def padRight(text: String, width: Int): String =
    if text.length >= width then text.take(width)
    else text + (" " * (width - text.length))

  private def padLeft(text: String, width: Int): String =
    if text.length >= width then text.take(width)
    else (" " * (width - text.length)) + text

  private def centerPlain(
      text: String,
      width: Int,
      ellipsis: String
  ): String =
    val clipped = fitPlain(text, width, ellipsis)
    val pad     = (width - clipped.length) max 0
    val left    = pad / 2
    val right   = pad - left
    (" " * left) + clipped + (" " * right)
  end centerPlain

  private def formatNumber(n: Int): String =
    f"$n%,d"

  private def formatCompactTokens(n: Int): String =
    if n >= 10000 then s"${n / 1000}kt"
    else if n >= 1000 then f"${n / 1000.0}%.1fkt"
    else s"${n}t"

  private def plural(n: Int, singular: String): String =
    if n == 1 then singular else s"${singular}s"
end CodeMotionDiagram
