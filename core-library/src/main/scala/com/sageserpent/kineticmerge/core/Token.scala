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
      case LeadingIndentation(_) | Whitespace(_) => null

  def equality(lhs: Token, rhs: Token): Boolean =
    if lhs eq rhs then true
    else
      val lhsContent = significantContentOrNull(lhs)
      val rhsContent = significantContentOrNull(rhs)
      if lhsContent == null then rhsContent == null
      else rhsContent != null && lhsContent == rhsContent
      end if

  def comparison(lhs: Token, rhs: Token): Int =
    if lhs eq rhs then 0
    else
      val lhsContent = significantContentOrNull(lhs)
      val rhsContent = significantContentOrNull(rhs)
      if lhsContent == null then
        // NOTE: treat leading indentation as being equal to whitespace, even if
        // the tokens aren't condensed.
        if rhsContent == null then 0 else -1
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
