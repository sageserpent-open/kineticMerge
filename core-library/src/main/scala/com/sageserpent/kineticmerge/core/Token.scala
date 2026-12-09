package com.sageserpent.kineticmerge.core

import cats.kernel.Order
import com.google.common.hash.PrimitiveSink
import com.sageserpent.kineticmerge.core.Token.*

import scala.annotation.tailrec
import scala.util.parsing.combinator.JavaTokenParsers

object Token extends JavaTokenParsers:
  private val miscellaneous: Parser[String] =
    """.""".r
  private val horizontalWhitespaceRun: Parser[Whitespace] =
    """\h+""".r ^^ (content => Whitespace(content))
  private val tokenWithPossibleFollowingWhitespace: Parser[Token] =
    ((ident | wholeNumber | decimalNumber | floatingPointNumber | stringLiteral | miscellaneous) ^^ Significant.apply) ~ opt(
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

  private def commonPrefix(lhs: String, rhs: String): String =
    val maxLength = lhs.length min rhs.length
    var index     = 0
    while index < maxLength && lhs.charAt(index) == rhs.charAt(index) do
      index += 1
    end while
    lhs.substring(0, index)
  end commonPrefix

  private def commonTrailingWhitespace(
      lhs: Option[Whitespace],
      rhs: Option[Whitespace]
  ): Option[Whitespace] =
    val prefix = commonPrefix(
      lhs.fold("")(_.blanks),
      rhs.fold("")(_.blanks)
    )
    Option.when(prefix.nonEmpty)(Whitespace(prefix))
  end commonTrailingWhitespace

  private def commonLeadingIndentations(
      lhs: Seq[LeadingIndentation],
      rhs: Seq[LeadingIndentation]
  ): Seq[LeadingIndentation] =
    @tailrec
    def loop(
        leftRemaining: List[LeadingIndentation],
        rightRemaining: List[LeadingIndentation],
        reversedAcc: List[LeadingIndentation]
    ): List[LeadingIndentation] =
      (leftRemaining, rightRemaining) match
        case (leftHead :: leftTail, rightHead :: rightTail) =>
          if leftHead == rightHead then
            loop(leftTail, rightTail, leftHead :: reversedAcc)
          else
            val prefix =
              commonPrefix(leftHead.indentation, rightHead.indentation)
            val finalAcc =
              if prefix.nonEmpty then
                val commonIndent: LeadingIndentation =
                  LeadingIndentation(prefix)
                commonIndent :: reversedAcc
              else reversedAcc
            finalAcc.reverse
        case _ =>
          reversedAcc.reverse
    end loop

    loop(lhs.toList, rhs.toList, reversedAcc = Nil)
  end commonLeadingIndentations

  private def commonStandaloneWhitespace(
      left: Token,
      right: Token
  ): Option[Token] =
    val prefix = commonPrefix(left.text, right.text)
    Option.when(prefix.nonEmpty)(
      (left, right) match
        case (LeadingIndentation(_), LeadingIndentation(_)) =>
          LeadingIndentation(prefix)
        case _ =>
          Whitespace(prefix)
    )
  end commonStandaloneWhitespace

  // NOTE: all `==` / `!=` comparisons in `boundarySupport` intentionally use
  // Scala's exact structural equality (whitespace-sensitive), rather than
  // `Token.equality` / `Eq[Token]` (which ignores whitespace), because we are
  // detecting and preserving whitespace differences across `Eq`-equivalent
  // tokens at conflict boundaries.
  private[core] val boundarySupport: Resolution.BoundarySupport[Token] =
    new Resolution.BoundarySupport[Token]:
      override def trailingBoundaryFor(
          element: MultiSided[Token]
      ): Option[Resolution.BoundaryTriple[Token]] =
        element match
          case MultiSided.Unique(_)               => None
          case MultiSided.Coincident(left, right) =>
            (decompose(left), decompose(right)) match
              case (Some(l), Some(r)) =>
                Option.when(l.trailingWhitespace != r.trailingWhitespace) {
                  val commonTrailing = commonTrailingWhitespace(
                    l.trailingWhitespace,
                    r.trailingWhitespace
                  )
                  val resolvedLeading = l.leadingIndentations
                  (
                    Seq(
                      l.copy(
                        leadingIndentations = resolvedLeading,
                        trailingWhitespace = commonTrailing
                      ).recompose
                    ),
                    Seq(left),
                    Seq(r.copy(leadingIndentations = resolvedLeading).recompose)
                  )
                }
              case _ =>
                Option.when(left != right)(
                  (
                    commonStandaloneWhitespace(left, right).toSeq,
                    Seq(left),
                    Seq(right)
                  )
                )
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
                    Seq(
                      b.copy(leadingIndentations = resolvedLeading).recompose
                    ),
                    Seq(
                      l.copy(leadingIndentations = resolvedLeading).recompose
                    ),
                    Seq(
                      r.copy(leadingIndentations = resolvedLeading).recompose
                    )
                  )
                }
              case _ =>
                Option.when(base != left || base != right)(
                  (Seq(base), Seq(left), Seq(right))
                )

      override def leadingBoundaryFor(
          element: MultiSided[Token]
      ): Option[Resolution.BoundaryTriple[Token]] =
        element match
          case MultiSided.Unique(_)               => None
          case MultiSided.Coincident(left, right) =>
            (decompose(left), decompose(right)) match
              case (Some(l), Some(r)) =>
                Option.when(l.leadingIndentations != r.leadingIndentations) {
                  val commonLeading = commonLeadingIndentations(
                    l.leadingIndentations,
                    r.leadingIndentations
                  )
                  val resolvedTrailing = l.trailingWhitespace
                  (
                    Seq(
                      l.copy(
                        leadingIndentations = commonLeading,
                        trailingWhitespace = resolvedTrailing
                      ).recompose
                    ),
                    Seq(left),
                    Seq(r.copy(trailingWhitespace = resolvedTrailing).recompose)
                  )
                }
              case _ =>
                Option.when(left != right)(
                  (
                    commonStandaloneWhitespace(left, right).toSeq,
                    Seq(left),
                    Seq(right)
                  )
                )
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
                    Seq(
                      b.copy(trailingWhitespace = resolvedTrailing).recompose
                    ),
                    Seq(
                      l.copy(trailingWhitespace = resolvedTrailing).recompose
                    ),
                    Seq(
                      r.copy(trailingWhitespace = resolvedTrailing).recompose
                    )
                  )
                }
              case _ =>
                Option.when(base != left || base != right)(
                  (Seq(base), Seq(left), Seq(right))
                )

      override def bothBoundariesFor(
          element: MultiSided[Token]
      ): Resolution.BoundaryTriple[Token] =
        element match
          case MultiSided.Unique(unique) =>
            (Seq(unique), Seq(unique), Seq(unique))
          case MultiSided.Coincident(left, right) =>
            (decompose(left), decompose(right)) match
              case (Some(l), Some(r)) =>
                val baseToken = l
                  .copy(
                    leadingIndentations = commonLeadingIndentations(
                      l.leadingIndentations,
                      r.leadingIndentations
                    ),
                    trailingWhitespace = commonTrailingWhitespace(
                      l.trailingWhitespace,
                      r.trailingWhitespace
                    )
                  )
                  .recompose
                (Seq(baseToken), Seq(left), Seq(right))
              case _ =>
                (
                  commonStandaloneWhitespace(left, right).toSeq,
                  Seq(left),
                  Seq(right)
                )
          case MultiSided.Preserved(base, left, right) =>
            (Seq(base), Seq(left), Seq(right))

  given resolution: Resolution[Token] =
    Resolution.fromBoundarySupport(boundarySupport)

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
