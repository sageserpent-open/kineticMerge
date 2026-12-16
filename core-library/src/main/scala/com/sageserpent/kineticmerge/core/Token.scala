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
  private val miscellaneous: Parser[String] =
    """.""".r
  private val horizontalWhitespaceRun: Parser[Whitespace] =
    """\h+""".r ^^ (content => Whitespace(content))
  private val tokenWithPossibleFollowingWhitespace: Parser[Token] =
    ((ident | dottedNumber | strictFloatingPointNumber | strictDecimalNumber | wholeNumber | stringLiteral | operatorRun | miscellaneous) ^^ Significant.apply) ~ opt(
      horizontalWhitespaceRun
    ) ^^ {
      case coreToken ~ Some(whitespace) =>
        coreToken.condenseWithFollowingWhitespace(whitespace)
      case coreToken ~ None =>
        coreToken
    }
  private val leadingIndentation: Parser[LeadingIndentation] =
    """\h+""".r ^^ (content => LeadingIndentation(content))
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
  private val tokens: Parser[List[Token]] = phrase(
    (rep(line ~ linebreakRun ^^ { case line ~ linebreakRun =>
      if line.isEmpty then List(linebreakRun)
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
    }) ^^ (_.flatten)) ~ opt(line) ^^ {
      case contentFromLeadingLines ~ Some(finalLineWithoutLinebreak) =>
        contentFromLeadingLines ++ finalLineWithoutLinebreak
      case completeContent ~ None => completeContent
    }
  )

  override def skipWhitespace: Boolean = false

  def tokens(input: String): ParseResult[Vector[Token]] =
    parse(tokens, input).map(_.toVector)

  @tailrec
  private def significantContentOrNull(token: Token): String | Null =
    token match
      case Significant(content)                 => content
      case WithTrailingWhitespace(coreToken, _) => coreToken.content
      case WithLeadingIndentation(_, coreToken) =>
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
    end match
  end funnel

  private case class TokenDecomposition(
      leadingIndentations: Seq[LeadingIndentation],
      core: Significant,
      trailingWhitespace: Option[Whitespace]
  ):
    def recompose: Token =
      val withTrailing: Token =
        trailingWhitespace.fold[Token](core)(ws =>
          WithTrailingWhitespace(core, ws)
        )
      leadingIndentations.foldRight(withTrailing)(WithLeadingIndentation.apply)
    end recompose
  end TokenDecomposition

  private def decompose(token: Token): Option[TokenDecomposition] =
    @tailrec
    def loop(
        current: Token,
        reversedLeading: List[LeadingIndentation]
    ): Option[TokenDecomposition] =
      current match
        case significant: Significant =>
          Some(
            TokenDecomposition(
              leadingIndentations = reversedLeading.reverse,
              core = significant,
              trailingWhitespace = None
            )
          )
        case WithTrailingWhitespace(coreToken, whitespace) =>
          Some(
            TokenDecomposition(
              leadingIndentations = reversedLeading.reverse,
              core = coreToken,
              trailingWhitespace = Some(whitespace)
            )
          )
        case WithLeadingIndentation(leading, inner) =>
          loop(inner, leading :: reversedLeading)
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
              val resolvedLeading   = l.leadingIndentations
              val harvestedTrailing =
                trailingBase.flatMap(decompose).flatMap(_.trailingWhitespace)
              (
                Some(
                  l.copy(
                    leadingIndentations = resolvedLeading,
                    trailingWhitespace = harvestedTrailing
                  ).recompose
                ),
                left,
                r.copy(leadingIndentations = resolvedLeading).recompose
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
                if b.leadingIndentations == l.leadingIndentations &&
                  b.leadingIndentations != r.leadingIndentations
                then r.leadingIndentations
                else l.leadingIndentations
              (
                Some(b.copy(leadingIndentations = resolvedLeading).recompose),
                l.copy(leadingIndentations = resolvedLeading).recompose,
                r.copy(leadingIndentations = resolvedLeading).recompose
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
            Option.when(l.leadingIndentations != r.leadingIndentations) {
              val resolvedTrailing = l.trailingWhitespace
              val harvestedLeading =
                leadingBase
                  .flatMap(decompose)
                  .map(_.leadingIndentations)
                  .getOrElse(Nil)
              (
                Some(
                  l.copy(
                    leadingIndentations = harvestedLeading,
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
              b.leadingIndentations != l.leadingIndentations ||
                b.leadingIndentations != r.leadingIndentations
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
                .map(_.leadingIndentations)
                .getOrElse(Nil)
            val harvestedTrailing =
              trailingBase.flatMap(decompose).flatMap(_.trailingWhitespace)
            val baseToken = l
              .copy(
                leadingIndentations = harvestedLeading,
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
    )(using Eq[Token]): MergeResult[Token] =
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
          val segments = current.segments.toIndexedSeq
          val splitByIndex: IndexedSeq[Either[
            SplitResolved,
            (MergeResult[Token], MergeResult[Token], MergeResult[Token])
          ]] = segments.zipWithIndex.map {
            case (MergeResult.Segment.Resolved(elements), idx) =>
              Left(
                splitResolvedSegment(
                  elements,
                  // `MergeResult` enforces strict alternation between
                  // `Resolved` and `Conflicted` segments, so any `Resolved`
                  // segment not at the start/end is immediately adjacent to a
                  // `Conflicted` segment on that side.
                  precededByConflict = idx > 0,
                  followedByConflict = idx + 1 < segments.size
                )
              )
            case (MergeResult.Segment.Conflicted(base, left, right), _) =>
              Right(
                (
                  resolveMergeResult(base),
                  resolveMergeResult(left),
                  resolveMergeResult(right)
                )
              )
          }

          splitByIndex.zipWithIndex.foldLeft(MergeResult.empty[Token]) {
            case (acc, (Left(split), _)) =>
              acc.addResolved(split.middleResolved)
            case (
                  acc,
                  (Right((resolvedBase, resolvedLeft, resolvedRight)), idx)
                ) =>
              val prefixOpt =
                if idx > 0 then
                  splitByIndex(idx - 1).left.toOption
                    .flatMap(_.toFollowingConflict)
                else None
              val suffixOpt =
                if idx + 1 < splitByIndex.size then
                  splitByIndex(idx + 1).left.toOption
                    .flatMap(_.toPrecedingConflict)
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
          }
        end if
      end resolveMergeResult

      resolveMergeResult(mergeResult)
    end resolve
  end resolution

end Token

enum Token:
  this match
    case LeadingIndentation(indentation) => require(indentation.isBlank)
    case Whitespace(blanks)              => require(blanks.isBlank)
    case Significant(content)            => require(!content.isBlank)
    case _                               =>
  end match

  def text: String = this match
    case LeadingIndentation(indentation)               => indentation
    case Whitespace(blanks)                            => blanks
    case Significant(content)                          => content
    case WithTrailingWhitespace(coreToken, whitespace) =>
      coreToken.text ++ whitespace.text
    case WithLeadingIndentation(leadingIndentation, coreToken) =>
      leadingIndentation.text ++ coreToken.text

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

  case Significant(content: String)

  case Whitespace(blanks: String)

  case LeadingIndentation(indentation: String)

  case WithTrailingWhitespace(coreToken: Significant, whitespace: Whitespace)

  case WithLeadingIndentation(
      leadingIndentation: LeadingIndentation,
      coreToken: Token
  )
end Token
