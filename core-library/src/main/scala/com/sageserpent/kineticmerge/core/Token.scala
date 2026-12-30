package com.sageserpent.kineticmerge.core

import cats.Eq
import cats.kernel.Order
import com.google.common.hash.PrimitiveSink
import com.sageserpent.kineticmerge.core.Resolution.{Sided, SidedMergeResult}
import com.sageserpent.kineticmerge.core.Token.*

import scala.annotation.tailrec
import scala.util.parsing.combinator.JavaTokenParsers

object Token extends JavaTokenParsers:
  // Multi-segment dotted numbers: semantic versions (`1.13.0`), IPv4
  // addresses (`192.168.0.1`), Dewey decimals (`005.13.3`), etc.
  private val dottedNumber: Parser[String] =
    """\d+(?:\.\d+){2,}""".r
  // NOTE: unlike `JavaTokenParsers.floatingPointNumber` and `decimalNumber`,
  // require digits after a decimal point (no trailing-dot `1.`) and forbid an
  // immediately following word character on exponent/suffix floats so method
  // calls on numeric literals such as `1.toString` or `1.doubleValue` tokenize
  // as `"1"`, `"."`, `"toString"` rather than `"1."`, `"toString"`.
  private val strictFloatingPointNumber: Parser[String] =
    """-?(?:(?:\d+\.\d+|\.\d+)(?:[eE][+-]?\d+)?[fFdD]?|\d+(?:[eE][+-]?\d+[fFdD]?|[fFdD]))(?!\w)""".r
  private val strictDecimalNumber: Parser[String] =
    """-?(?:\d+\.\d+|\.\d+)""".r
  // Contiguous operator-style punctuation (`//`, `/*`, `*/`, `+=`, `::`, `:+`,
  // `:::`, `=>`, `<-`, `!=`, etc.) forms a single token, while structural
  // delimiters (`(`, `)`, `[`, `]`, `{`, `}`, `,`, `;`, `.`) and quotes /
  // backticks remain individual tokens via `miscellaneous`.
  private val operatorRun: Parser[String] =
    """[!#%&*+\-/:<=>?@\\^|~]+""".r
  // Match Java's `\h` (horizontal whitespace) and `\v` (vertical whitespace /
  // single-character `\R`) definitions directly as zero-allocation `Char`
  // predicates (all characters in both sets are BMP) so `Token` constructor
  // invariants stay in lockstep with the tokenizer regexes without allocating
  // a `Matcher` per token.
  private[core] def isHorizontalWhitespaceChar(c: Char): Boolean = c match
    case ' ' | '\t' | '\u00A0' | '\u1680' | '\u180E' | '\u202F' | '\u205F' |
        '\u3000' =>
      true
    case _ => c >= '\u2000' && c <= '\u200A'

  private[core] def isVerticalWhitespaceChar(c: Char): Boolean = c match
    case '\n' | '\u000B' | '\f' | '\r' | '\u0085' | '\u2028' | '\u2029' =>
      true
    case _ => false

  private def isHorizontalWhitespace(text: String): Boolean =
    text.nonEmpty && {
      var i = 0
      while i < text.length && isHorizontalWhitespaceChar(text.charAt(i)) do
        i += 1
      end while
      i == text.length
    }

  private def isWhitespace(text: String): Boolean =
    text.nonEmpty && {
      var i = 0
      while i < text.length &&
        (isHorizontalWhitespaceChar(text.charAt(i)) ||
          isVerticalWhitespaceChar(text.charAt(i)))
      do i += 1
      end while
      i == text.length
    }

  // Exclude horizontal and vertical whitespace (`\h`, `\v`) so fallback
  // matching never steals `\u000B` (VT) or `\f` (FF) from `linebreakRun`
  // (`\R+`). ASCII control separators (`U+001C`–`U+001F`) are neither `\h`
  // nor `\v` and intentionally tokenize as `Significant`.
  private val miscellaneous: Parser[String] =
    """[^\h\v]""".r
  // `JavaTokenParsers.ident` uses `\p{javaJavaIdentifierPart}` which includes
  // ignorable control characters `U+0085` (NEL) and `U+180E` (MVS); exclude
  // whitespace from continuation characters so identifiers never absorb them
  // across line or whitespace boundaries.
  private val identifier: Parser[String] =
    """\p{javaJavaIdentifierStart}[\p{javaJavaIdentifierPart}&&[^\h\v]]*""".r
  private val horizontalRun: Parser[String] =
    """\h+""".r
  private val horizontalWhitespaceRun: Parser[Whitespace] =
    horizontalRun ^^ Whitespace.apply
  private val tokenWithPossibleFollowingWhitespace: Parser[Token] =
    ((identifier | dottedNumber | strictFloatingPointNumber | strictDecimalNumber | wholeNumber | stringLiteral | operatorRun | miscellaneous) ^^ Significant.apply) ~ opt(
      horizontalWhitespaceRun
    ) ^^ {
      case coreToken ~ Some(whitespace) =>
        coreToken.condenseWithFollowingWhitespace(whitespace)
      case coreToken ~ None =>
        coreToken
    }
  private val leadingIndentation: Parser[LeadingIndentation] =
    horizontalRun ^^ LeadingIndentation.apply
  private val line: Parser[List[Token]] =
    opt(leadingIndentation) ~ rep(
      tokenWithPossibleFollowingWhitespace
    ) ^^ {
      case Some(leadingIndentation) ~ tokens =>
        tokens match
          case Nil                           => List(leadingIndentation)
          case firstToken :: remainingTokens =>
            WithLeadingIndentation(
              leadingIndentation,
              firstToken
            ) :: remainingTokens
      case None ~ tokens =>
        tokens
    }
  // NOTE: don't handle linebreaks as *individual* tokens, because the idea is
  // to condense a run of linebreaks with the last token in the preceding
  // line. Otherwise, we'll end up with the first linebreak being condensed
  // and then a run of individual linebreaks, and this causes trivial sections
  // to be generated that can in turn play havoc with merging; this is exposed
  // by `MainTest.cleanMergeOfAFileAddedInBothBranches`.
  private val linebreakRun: Parser[Whitespace] =
    """\R+""".r ^^ (content => Whitespace(content))
  private enum CommentState:
    case Code
    case LineComment(marker: String)
    case BlockComment
  end CommentState

  @tailrec
  private def trailingWhitespaceTextOf(token: Token): String =
    token match
      case Whitespace(blanks)                            => blanks
      case WithTrailingWhitespace(_, Whitespace(blanks)) => blanks
      case WithLeadingIndentation(_, coreToken)          =>
        trailingWhitespaceTextOf(coreToken)
      case WithLeadingCommentContinuation(_, coreToken) =>
        trailingWhitespaceTextOf(coreToken)
      case Significant(_) | LeadingIndentation(_) => ""

  private def endsWithSingleLinebreak(lineTokens: Vector[Token]): Boolean =
    lineTokens.lastOption.exists { last =>
      val ws    = trailingWhitespaceTextOf(last)
      var count = 0
      var i     = 0
      while i < ws.length do
        val c = ws.charAt(i)
        if c == '\r' then
          count += 1
          if i + 1 < ws.length && ws.charAt(i + 1) == '\n' then i += 1
        else if isVerticalWhitespaceChar(c) then count += 1
        end if
        i += 1
      end while
      count == 1
    }
  end endsWithSingleLinebreak

  // Extract a leading `(optionalIndent, marker, trailingHorizontalWhitespace)`
  // when a line begins with a comment continuation marker (`//`, `///`, or `*`)
  // followed by further content on the same line.
  private def leadingCommentMarker(
      firstToken: Token
  ): Option[(Option[LeadingIndentation], String, String)] =
    firstToken match
      case WithLeadingIndentation(
            indent,
            WithTrailingWhitespace(Significant(marker), Whitespace(ws))
          ) =>
        Some((Some(indent), marker, ws))
      case WithLeadingIndentation(indent, Significant(marker)) =>
        Some((Some(indent), marker, ""))
      case WithTrailingWhitespace(Significant(marker), Whitespace(ws)) =>
        Some((None, marker, ws))
      case Significant(marker) =>
        Some((None, marker, ""))
      case _ =>
        None
  end leadingCommentMarker

  // Absorb continuation prefixes (`//`, `///`, and `*` inside `/* ... */`)
  // onto the following token as `WithLeadingCommentContinuation` so comments
  // that are re-wrapped across different line boundaries still produce an
  // identical significant token stream while preserving exact original text.
  private def foldCommentContinuations(
      lines: List[Vector[Token]]
  ): Vector[Token] =
    val builder = Vector.newBuilder[Token]
    var state   = CommentState.Code

    lines.foreach { lineTokens =>
      val (emittedLine, absorbedLineComment) =
        if lineTokens.size >= 2 then
          (state, leadingCommentMarker(lineTokens.head)) match
            case (
                  CommentState.LineComment(expectedMarker),
                  Some((optIndent, marker, ws))
                ) if marker == expectedMarker =>
              val continuation =
                WithLeadingCommentContinuation(marker ++ ws, lineTokens(1))
              val wrapped = optIndent.fold[Token](continuation)(indent =>
                WithLeadingIndentation(indent, continuation)
              )
              (wrapped +: lineTokens.drop(2)) -> Some(expectedMarker)
            case (
                  CommentState.BlockComment,
                  Some((optIndent, "*", ws))
                ) =>
              val continuation =
                WithLeadingCommentContinuation("*" ++ ws, lineTokens(1))
              val wrapped = optIndent.fold[Token](continuation)(indent =>
                WithLeadingIndentation(indent, continuation)
              )
              (wrapped +: lineTokens.drop(2)) -> None
            case _ =>
              lineTokens -> None
        else lineTokens -> None

      builder ++= emittedLine

      state =
        absorbedLineComment match
          case Some(marker) =>
            if endsWithSingleLinebreak(lineTokens) then
              CommentState.LineComment(marker)
            else CommentState.Code
          case None =>
            var nextState: CommentState =
              if state == CommentState.BlockComment then
                CommentState.BlockComment
              else CommentState.Code
            var i    = 0
            var stop = false
            while i < lineTokens.size && !stop do
              val content = significantContentOrNull(lineTokens(i))
              if content != null then
                nextState match
                  case CommentState.BlockComment =>
                    if content.endsWith("*/") then nextState = CommentState.Code
                  case CommentState.Code =>
                    if content == "//" || content == "///" then
                      nextState = CommentState.LineComment(content)
                      stop = true
                    else if content.startsWith("/*") &&
                      !(content.length >= 4 && content.endsWith("*/"))
                    then nextState = CommentState.BlockComment
                    end if
                  case CommentState.LineComment(_) =>
                    stop = true
              end if
              i += 1
            end while

            nextState match
              case CommentState.LineComment(_)
                  if !endsWithSingleLinebreak(lineTokens) ||
                    lineTokens.size < 2 =>
                // Reset on blank lines, EOF, or bare `//` paragraph dividers.
                CommentState.Code
              case other => other
            end match
        end match
    }

    builder.result()
  end foldCommentContinuations

  private val tokens: Parser[Vector[Token]] = phrase(
    rep(line ~ linebreakRun ^^ { case line ~ linebreakRun =>
      if line.isEmpty then Vector(linebreakRun)
      else
        // This is only here because we're forced to work with `List`, and
        // traversing the same list twice for the init list and the last token
        // just feels wrong.
        @tailrec
        def condenseLastTokenWithLinebreak(
            tokens: List[Token],
            allButLastToken: Vector[Token]
        ): Vector[Token] =
          // This is guarded by virtue of the enclosing if-statement.
          (tokens: @unchecked) match
            case lastToken :: Nil =>
              allButLastToken :+ lastToken.condenseWithFollowingWhitespace(
                linebreakRun
              )
            case head :: tail =>
              condenseLastTokenWithLinebreak(
                tail,
                allButLastToken.appended(head)
              )
          end match
        end condenseLastTokenWithLinebreak

        condenseLastTokenWithLinebreak(line, allButLastToken = Vector.empty)
    }) ~ opt(line) ^^ {
      case leadingLines ~ Some(finalLineWithoutLinebreak)
          if finalLineWithoutLinebreak.nonEmpty =>
        foldCommentContinuations(
          leadingLines :+ finalLineWithoutLinebreak.toVector
        )
      case leadingLines ~ _ =>
        foldCommentContinuations(leadingLines)
    }
  )

  override def skipWhitespace: Boolean = false

  def tokens(input: String): ParseResult[Vector[Token]] =
    parse(tokens, input)

  @tailrec
  private def significantContentOrNull(token: Token): String | Null =
    token match
      case Significant(content)                 => content
      case WithTrailingWhitespace(coreToken, _) => coreToken.content
      case WithLeadingIndentation(_, coreToken) =>
        significantContentOrNull(coreToken)
      case WithLeadingCommentContinuation(_, coreToken) =>
        significantContentOrNull(coreToken)
      // NOTE: treat leading indentation as being equal to whitespace, even if
      // the tokens aren't condensed.
      case LeadingIndentation(_) | Whitespace(_) => null

  def equality(lhs: Token, rhs: Token): Boolean =
    (lhs eq rhs) || significantContentOrNull(lhs) == significantContentOrNull(
      rhs
    )

  def comparison(lhs: Token, rhs: Token): Int =
    if lhs eq rhs then 0
    else
      val lhsContent = significantContentOrNull(lhs)
      val rhsContent = significantContentOrNull(rhs)
      if lhsContent == null then if rhsContent == null then 0 else -1
      else if rhsContent == null then 1
      else lhsContent.compareTo(rhsContent)
      end if
  end comparison

  @tailrec
  def funnel(token: Token, primitiveSink: PrimitiveSink): Unit =
    token match
      case LeadingIndentation(_) =>
      case Whitespace(_)         =>
      case Significant(content)  => primitiveSink.putUnencodedChars(content)
      case WithTrailingWhitespace(coreToken, _) =>
        funnel(coreToken, primitiveSink)
      case WithLeadingIndentation(_, coreToken) =>
        funnel(coreToken, primitiveSink)
      case WithLeadingCommentContinuation(_, coreToken) =>
        funnel(coreToken, primitiveSink)
    end match
  end funnel

  private enum LeadingWrapper:
    case Indentation(leadingIndentation: LeadingIndentation)
    case CommentContinuation(continuationPrefix: String)

    def wrap(token: Token): Token = this match
      case Indentation(leading)        => WithLeadingIndentation(leading, token)
      case CommentContinuation(prefix) =>
        WithLeadingCommentContinuation(prefix, token)
  end LeadingWrapper

  private case class TokenDecomposition(
      leadingWrappers: Seq[LeadingWrapper],
      core: Significant,
      trailingWhitespace: Option[Whitespace]
  ):
    def recompose: Token =
      val withTrailing: Token =
        trailingWhitespace.fold[Token](core)(ws =>
          WithTrailingWhitespace(core, ws)
        )
      leadingWrappers.foldRight(withTrailing)((wrapper, acc) =>
        wrapper.wrap(acc)
      )
    end recompose
  end TokenDecomposition

  private def decompose(token: Token): Option[TokenDecomposition] =
    @tailrec
    def loop(
        current: Token,
        reversedLeading: List[LeadingWrapper]
    ): Option[TokenDecomposition] =
      current match
        case significant: Significant =>
          Some(
            TokenDecomposition(
              leadingWrappers = reversedLeading.reverse,
              core = significant,
              trailingWhitespace = None
            )
          )
        case WithTrailingWhitespace(coreToken, whitespace) =>
          Some(
            TokenDecomposition(
              leadingWrappers = reversedLeading.reverse,
              core = coreToken,
              trailingWhitespace = Some(whitespace)
            )
          )
        case WithLeadingIndentation(leading, inner) =>
          loop(inner, LeadingWrapper.Indentation(leading) :: reversedLeading)
        case WithLeadingCommentContinuation(prefix, inner) =>
          loop(
            inner,
            LeadingWrapper.CommentContinuation(prefix) :: reversedLeading
          )
        case LeadingIndentation(_) | Whitespace(_) =>
          None
    end loop

    loop(token, reversedLeading = Nil)
  end decompose

  private[core] type BoundaryTriple = (Option[Token], Token, Token)

  // NOTE: all `==` / `!=` comparisons in the boundary helpers below
  // intentionally use Scala's exact structural equality (whitespace-sensitive),
  // rather than `Token.equality` / `Eq[Token]` (which ignores whitespace),
  // because we are detecting and preserving whitespace differences across
  // `Eq`-equivalent tokens at conflict boundaries.
  private[core] def trailingBoundaryFor(
      element: Sided[Token]
  ): Option[BoundaryTriple] =
    element.multiSided match
      case MultiSided.Unique(_)               => None
      case MultiSided.Coincident(left, right) =>
        val trailingBase = element.trailingBase
        (decompose(left), decompose(right)) match
          case (Some(l), Some(r)) =>
            Option.when(l.trailingWhitespace != r.trailingWhitespace) {
              val resolvedLeading   = l.leadingWrappers
              val harvestedTrailing =
                trailingBase.flatMap(decompose).flatMap(_.trailingWhitespace)
              (
                Some(
                  l.copy(
                    leadingWrappers = resolvedLeading,
                    trailingWhitespace = harvestedTrailing
                  ).recompose
                ),
                left,
                r.copy(leadingWrappers = resolvedLeading).recompose
              )
            }
          case _ =>
            Option.when(left != right)(
              (trailingBase.filter(decompose(_).isEmpty), left, right)
            )
        end match
      case MultiSided.Preserved(base, left, right) =>
        (decompose(base), decompose(left), decompose(right)) match
          case (Some(b), Some(l), Some(r)) =>
            Option.when(
              b.trailingWhitespace != l.trailingWhitespace ||
                b.trailingWhitespace != r.trailingWhitespace
            ) {
              val resolvedLeading =
                if b.leadingWrappers == l.leadingWrappers &&
                  b.leadingWrappers != r.leadingWrappers
                then r.leadingWrappers
                else l.leadingWrappers
              (
                Some(b.copy(leadingWrappers = resolvedLeading).recompose),
                l.copy(leadingWrappers = resolvedLeading).recompose,
                r.copy(leadingWrappers = resolvedLeading).recompose
              )
            }
          case _ =>
            Option.when(base != left || base != right)(
              (Some(base), left, right)
            )
  end trailingBoundaryFor

  private[core] def leadingBoundaryFor(
      element: Sided[Token]
  ): Option[BoundaryTriple] =
    element.multiSided match
      case MultiSided.Unique(_)               => None
      case MultiSided.Coincident(left, right) =>
        val leadingBase = element.leadingBase
        (decompose(left), decompose(right)) match
          case (Some(l), Some(r)) =>
            Option.when(l.leadingWrappers != r.leadingWrappers) {
              val resolvedTrailing = l.trailingWhitespace
              val harvestedLeading =
                leadingBase
                  .flatMap(decompose)
                  .map(_.leadingWrappers)
                  .getOrElse(Nil)
              (
                Some(
                  l.copy(
                    leadingWrappers = harvestedLeading,
                    trailingWhitespace = resolvedTrailing
                  ).recompose
                ),
                left,
                r.copy(trailingWhitespace = resolvedTrailing).recompose
              )
            }
          case _ =>
            Option.when(left != right)(
              (leadingBase.filter(decompose(_).isEmpty), left, right)
            )
        end match
      case MultiSided.Preserved(base, left, right) =>
        (decompose(base), decompose(left), decompose(right)) match
          case (Some(b), Some(l), Some(r)) =>
            Option.when(
              b.leadingWrappers != l.leadingWrappers ||
                b.leadingWrappers != r.leadingWrappers
            ) {
              val resolvedTrailing =
                if b.trailingWhitespace == l.trailingWhitespace &&
                  b.trailingWhitespace != r.trailingWhitespace
                then r.trailingWhitespace
                else l.trailingWhitespace
              (
                Some(b.copy(trailingWhitespace = resolvedTrailing).recompose),
                l.copy(trailingWhitespace = resolvedTrailing).recompose,
                r.copy(trailingWhitespace = resolvedTrailing).recompose
              )
            }
          case _ =>
            Option.when(base != left || base != right)(
              (Some(base), left, right)
            )
  end leadingBoundaryFor

  private[core] def bothBoundariesFor(
      element: Sided[Token]
  ): BoundaryTriple =
    element.multiSided match
      case MultiSided.Unique(unique) =>
        (Some(unique), unique, unique)
      case MultiSided.Coincident(left, right) =>
        val leadingBase  = element.leadingBase
        val trailingBase = element.trailingBase
        (decompose(left), decompose(right)) match
          case (Some(l), Some(_)) =>
            val harvestedLeading =
              leadingBase
                .flatMap(decompose)
                .map(_.leadingWrappers)
                .getOrElse(Nil)
            val harvestedTrailing =
              trailingBase.flatMap(decompose).flatMap(_.trailingWhitespace)
            val baseToken = l
              .copy(
                leadingWrappers = harvestedLeading,
                trailingWhitespace = harvestedTrailing
              )
              .recompose
            (Some(baseToken), left, right)
          case _ =>
            (
              trailingBase.orElse(leadingBase).filter(decompose(_).isEmpty),
              left,
              right
            )
        end match
      case MultiSided.Preserved(base, left, right) =>
        (Some(base), left, right)
  end bothBoundariesFor

  given resolution: Resolution[Token] with
    override def resolveElement(sided: Sided[Token]): Token =
      Resolution.defaultResolveElement(sided)

    override def resolve(
        mergeResult: SidedMergeResult[Token]
    )(using Order[Token]): MergeResult[Token] =
      case class SplitResolved(
          toPrecedingConflict: Option[BoundaryTriple],
          middleResolved: IndexedSeq[Token],
          toFollowingConflict: Option[BoundaryTriple]
      )

      def splitResolvedSegment(
          elements: Seq[Sided[Token]],
          precededByConflict: Boolean,
          followedByConflict: Boolean
      ): SplitResolved =
        val indexed = elements.toIndexedSeq
        if indexed.size == 1 then
          val singleElement = indexed.head
          val leadingPush   =
            if precededByConflict then leadingBoundaryFor(singleElement)
            else None
          val trailingPush =
            if followedByConflict then trailingBoundaryFor(singleElement)
            else None

          (leadingPush, trailingPush) match
            case (Some(_), Some(_)) =>
              SplitResolved(
                toPrecedingConflict = Some(bothBoundariesFor(singleElement)),
                middleResolved = IndexedSeq.empty,
                toFollowingConflict = None
              )
            case (Some(_), None) =>
              SplitResolved(
                toPrecedingConflict = leadingPush,
                middleResolved = IndexedSeq.empty,
                toFollowingConflict = None
              )
            case (None, Some(_)) =>
              SplitResolved(
                toPrecedingConflict = None,
                middleResolved = IndexedSeq.empty,
                toFollowingConflict = trailingPush
              )
            case (None, None) =>
              SplitResolved(
                toPrecedingConflict = None,
                middleResolved = IndexedSeq(resolveElement(singleElement)),
                toFollowingConflict = None
              )
          end match
        else
          val leadingPush =
            if precededByConflict then leadingBoundaryFor(indexed.head)
            else None
          val trailingPush =
            if followedByConflict then trailingBoundaryFor(indexed.last)
            else None

          val start = if leadingPush.isDefined then 1 else 0
          val end   =
            if trailingPush.isDefined then indexed.size - 1 else indexed.size
          val middle = indexed.slice(start, end).map(resolveElement)

          SplitResolved(
            toPrecedingConflict = leadingPush,
            middleResolved = middle,
            toFollowingConflict = trailingPush
          )
        end if
      end splitResolvedSegment

      def resolveMergeResult(
          current: SidedMergeResult[Token]
      ): MergeResult[Token] =
        if !current.isConflicted then current.map(resolveElement)
        else
          enum ResolvedSegment:
            case Split(split: SplitResolved)
            case Conflict(
                base: MergeResult[Token],
                left: MergeResult[Token],
                right: MergeResult[Token]
            )
            case Convergence(alternatives: Seq[MergeResult[Token]])
          end ResolvedSegment

          val segments = current.segments.toIndexedSeq
          val splitByIndex: IndexedSeq[ResolvedSegment] =
            segments.zipWithIndex.map {
              case (MergeResult.Segment.Resolved(elements), idx) =>
                val precededByConflict = idx > 0 && (segments(idx - 1) match
                  case MergeResult.Segment.Conflicted(_, _, _) => true
                  case _                                       => false)
                val followedByConflict =
                  idx + 1 < segments.size && (segments(idx + 1) match
                    case MergeResult.Segment.Conflicted(_, _, _) => true
                    case _                                       => false)
                ResolvedSegment.Split(
                  splitResolvedSegment(
                    elements,
                    precededByConflict = precededByConflict,
                    followedByConflict = followedByConflict
                  )
                )
              case (MergeResult.Segment.Conflicted(base, left, right), _) =>
                ResolvedSegment.Conflict(
                  resolveMergeResult(base),
                  resolveMergeResult(left),
                  resolveMergeResult(right)
                )
              case (MergeResult.Segment.Convergence(alternatives), _) =>
                ResolvedSegment.Convergence(
                  alternatives.toSeq.map(resolveMergeResult)
                )
            }

          splitByIndex.zipWithIndex.foldLeft(MergeResult.empty[Token]) {
            case (acc, (ResolvedSegment.Split(split), _)) =>
              acc.addResolved(split.middleResolved)
            case (
                  acc,
                  (
                    ResolvedSegment.Conflict(
                      resolvedBase,
                      resolvedLeft,
                      resolvedRight
                    ),
                    idx
                  )
                ) =>
              val prefixOpt =
                if idx > 0 then
                  splitByIndex(idx - 1) match
                    case ResolvedSegment.Split(split) =>
                      split.toFollowingConflict
                    case _ => None
                else None
              val suffixOpt =
                if idx + 1 < splitByIndex.size then
                  splitByIndex(idx + 1) match
                    case ResolvedSegment.Split(split) =>
                      split.toPrecedingConflict
                    case _ => None
                else None

              val withPrefixBase = prefixOpt.fold(resolvedBase) {
                case (Some(bPrefix), _, _) =>
                  MergeResult.of(bPrefix) ++ resolvedBase
                case (None, _, _) =>
                  resolvedBase
              }
              val withPrefixLeft = prefixOpt.fold(resolvedLeft) {
                case (_, lPrefix, _) =>
                  MergeResult.of(lPrefix) ++ resolvedLeft
              }
              val withPrefixRight = prefixOpt.fold(resolvedRight) {
                case (_, _, rPrefix) =>
                  MergeResult.of(rPrefix) ++ resolvedRight
              }

              val finalBase = suffixOpt.fold(withPrefixBase) {
                case (Some(bSuffix), _, _) =>
                  withPrefixBase ++ MergeResult.of(bSuffix)
                case (None, _, _) =>
                  withPrefixBase
              }
              val finalLeft = suffixOpt.fold(withPrefixLeft) {
                case (_, lSuffix, _) =>
                  withPrefixLeft ++ MergeResult.of(lSuffix)
              }
              val finalRight = suffixOpt.fold(withPrefixRight) {
                case (_, _, rSuffix) =>
                  withPrefixRight ++ MergeResult.of(rSuffix)
              }

              acc.addConflicted(finalBase, finalLeft, finalRight)
            case (
                  acc,
                  (ResolvedSegment.Convergence(resolvedAlternatives), _)
                ) =>
              acc.addConvergence(resolvedAlternatives)
          }
        end if
      end resolveMergeResult

      resolveMergeResult(mergeResult)
    end resolve
  end resolution

  given convergenceFormat: ConvergenceFormat[Token] with
    private def endsWithLinebreak(token: Token): Boolean =
      val ws = trailingWhitespaceTextOf(token)
      ws.nonEmpty && (ws.last == '\n' || ws.last == '\r')
    end endsWithLinebreak

    override def lineBreakIfNeededAfter(precedingElement: Token): Seq[Token] =
      if endsWithLinebreak(precedingElement) then Vector.empty
      else Vector(Whitespace("\n"))

    override def candidateHeader(
        candidateNumber: Int,
        totalCandidates: Int,
        isEmptyAlternative: Boolean
    ): Seq[Token] =
      val deletionNote =
        if isEmptyAlternative then " (deletion)" else ""
      val header =
        if candidateNumber == 1 then
          s"{{{{{{{ convergence (candidate $candidateNumber of $totalCandidates)$deletionNote\n"
        else
          s"~~~~~~~ candidate $candidateNumber of $totalCandidates$deletionNote\n"
      tokens(header).get
    end candidateHeader

    override val convergenceFooter: Seq[Token] =
      tokens("}}}}}}} convergence\n").get
  end convergenceFormat

end Token

enum Token:
  this match
    case LeadingIndentation(indentation) =>
      require(isHorizontalWhitespace(indentation))
    case Whitespace(blanks) =>
      require(isWhitespace(blanks))
    case Significant(content) =>
      require(content.nonEmpty && !isWhitespace(content))
    case WithLeadingCommentContinuation(continuationPrefix, _) =>
      require(continuationPrefix.nonEmpty)
    case _ =>
  end match

  def text: String = this match
    case LeadingIndentation(indentation)               => indentation
    case Whitespace(blanks)                            => blanks
    case Significant(content)                          => content
    case WithTrailingWhitespace(coreToken, whitespace) =>
      coreToken.text ++ whitespace.text
    case WithLeadingIndentation(leadingIndentation, coreToken) =>
      leadingIndentation.text ++ coreToken.text
    case WithLeadingCommentContinuation(continuationPrefix, coreToken) =>
      continuationPrefix ++ coreToken.text

  def condenseWithFollowingWhitespace(whitespace: Whitespace): Token =
    this match
      case Whitespace(blanks) =>
        Whitespace(blanks ++ whitespace.blanks)
      case significant: Significant =>
        WithTrailingWhitespace(significant, whitespace)
      case WithTrailingWhitespace(
            coreToken,
            Whitespace(blanks)
          ) =>
        WithTrailingWhitespace(
          coreToken,
          Whitespace(blanks ++ whitespace.blanks)
        )
      case leadingIndentation: LeadingIndentation =>
        WithLeadingIndentation(leadingIndentation, whitespace)
      case WithLeadingIndentation(leadingIndentation, coreToken) =>
        WithLeadingIndentation(
          leadingIndentation,
          coreToken.condenseWithFollowingWhitespace(whitespace)
        )
      case WithLeadingCommentContinuation(continuationPrefix, coreToken) =>
        WithLeadingCommentContinuation(
          continuationPrefix,
          coreToken.condenseWithFollowingWhitespace(whitespace)
        )

  case Significant(content: String)

  case Whitespace(blanks: String)

  case LeadingIndentation(indentation: String)

  case WithTrailingWhitespace(coreToken: Significant, whitespace: Whitespace)

  case WithLeadingIndentation(
      leadingIndentation: LeadingIndentation,
      coreToken: Token
  )

  case WithLeadingCommentContinuation(
      continuationPrefix: String,
      coreToken: Token
  )
end Token
