package com.sageserpent.kineticmerge.core

import cats.Eq
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.Token.{
  LeadingIndentation,
  Significant,
  Whitespace,
  WithLeadingIndentation,
  WithTrailingWhitespace,
  tokens
}
import com.sageserpent.kineticmerge.core.TokenTest.{
  checkTokenization,
  scalaStuff,
  stringLiteral
}
import org.apache.commons.text.StringEscapeUtils
import org.junit.jupiter.api.Test
import pprintCustomised.pprintln

object TokenTest:
  private val scalaStuff =
    """
      |package com.sageserpent.kineticmerge.core
      |
      |import org.junit.jupiter.api.Assertions.fail
      |
      |import scala.annotation.tailrec
      |
      |extension [Element](sequence: Seq[Element])
      |  /* Replacement for ```should contain inOrderElementsOf```; as I'm not sure if
      |   * that actually detects subsequences correctly in the presence of duplicates. */
      |  def isSubsequenceOf(
      |      anotherSequence: Seq[? >: Element]
      |  ): Unit =
      |    isSubsequenceOf(anotherSequence, negated = false)
      |
      |  def isNotSubsequenceOf(
      |      anotherSequence: Seq[? >: Element]
      |  ): Unit =
      |    isSubsequenceOf(anotherSequence, negated = true)
      |
      |  private def isSubsequenceOf[ElementSupertype >: Element](
      |      anotherSequence: Seq[ElementSupertype],
      |      negated: Boolean
      |  ): Unit =
      |    @tailrec
      |    def verify(
      |        sequenceRemainder: Seq[Element],
      |        anotherSequenceRemainder: Seq[ElementSupertype],
      |        matchingPrefix: Seq[Element]
      |    ): Unit =
      |      if sequenceRemainder.isEmpty then
      |        if negated then
      |          fail(
      |            s"Assertion failed because $sequence is a subsequence of $anotherSequence."
      |          )
      |      else if anotherSequenceRemainder.isEmpty then
      |        if !negated then
      |          if matchingPrefix.isEmpty then
      |            fail(
      |              s"Assertion failed because $sequence is not a subsequence of $anotherSequence - no prefix matches found, either."
      |            )
      |          else
      |            fail(
      |              s"Assertion failed because $sequence is not a subsequence of $anotherSequence, matched prefix $matchingPrefix but failed to find the remaining $sequenceRemainder."
      |            )
      |      else if sequenceRemainder.head == anotherSequenceRemainder.head then
      |        verify(
      |          sequenceRemainder.tail,
      |          anotherSequenceRemainder.tail,
      |          matchingPrefix :+ sequenceRemainder.head
      |        )
      |      else
      |        verify(
      |          sequenceRemainder,
      |          anotherSequenceRemainder.tail,
      |          matchingPrefix
      |        )
      |      end if
      |    end verify
      |
      |    verify(sequence, anotherSequence, sequence.empty)
      |  end isSubsequenceOf
      |end extension
      |""".stripMargin

  val stringLiteral =
    // NOTE: only the *body* of the string literal is escaped, so we have to
    // add the enclosing quotation.
    s"\"${StringEscapeUtils.escapeJava("This is a:\nstring\tliteral")}\""

  def checkTokenization(prose: String): Unit =
    val proseTokens = tokens(prose)
    pprintln(proseTokens)
    assert(proseTokens.get.map(_.text).mkString == prose)
  end checkTokenization
end TokenTest

class TokenTest extends ProseExamples:
  @Test
  def tokenizationCoversTheText(): Unit =
    checkTokenization(wordsworth)
    checkTokenization(jobsworth)
    checkTokenization(emsworth)
    checkTokenization(scalaStuff)
  end tokenizationCoversTheText

  @Test
  def aStringLiteralIsTreatedAsASingleToken(): Unit =
    val prose = s"Not a string literal...$stringLiteral, but again, this isn't."

    checkTokenization(prose)

    assert(tokens(prose).get.contains(Significant(stringLiteral)))
  end aStringLiteralIsTreatedAsASingleToken

  @Test
  def aStringLiteralHasSignificantLiteralWhitespace(): Unit =
    val stringLiteralWithMangledWhitespace = stringLiteral.flatMap {
      case space @ ' ' =>
        s"$space$space" // Double the literal whitespace as a person would type it in.
      case character => s"$character"
    }

    val prose =
      s"Not a string literal...$stringLiteralWithMangledWhitespace, but again, this isn't."

    assume(
      tokens(prose).get.contains(
        Significant(stringLiteralWithMangledWhitespace)
      )
    )

    assert(!tokens(prose).get.contains(Significant(stringLiteral)))
  end aStringLiteralHasSignificantLiteralWhitespace

  @Test
  def boundarySupportDistinguishesLeadingAndTrailingDifferences(): Unit =
    given Eq[Token] = Token.equality
    val bs          = Token.boundarySupport

    val bare       = Significant("in")
    val withSpace  = WithTrailingWhitespace(Significant("in"), Whitespace(" "))
    val withSpaces = WithTrailingWhitespace(Significant("in"), Whitespace("  "))
    val withNewline =
      WithTrailingWhitespace(Significant("in"), Whitespace("\n"))
    val indentTwo =
      WithLeadingIndentation(LeadingIndentation("  "), Significant("in"))
    val indentTwoWithSpace = WithLeadingIndentation(
      LeadingIndentation("  "),
      WithTrailingWhitespace(Significant("in"), Whitespace(" "))
    )
    val indentFour =
      WithLeadingIndentation(LeadingIndentation("    "), Significant("in"))
    val indentFourWithSpace = WithLeadingIndentation(
      LeadingIndentation("    "),
      WithTrailingWhitespace(Significant("in"), Whitespace(" "))
    )

    // Trailing differences trigger `trailingBoundaryFor` but not
    // `leadingBoundaryFor`.
    assert(
      bs.trailingBoundaryFor(MultiSided.Coincident(bare, withSpace))
        .contains((Seq(bare), Seq(bare), Seq(withSpace)))
    )
    assert(
      bs.trailingBoundaryFor(MultiSided.Coincident(withSpace, bare))
        .contains((Seq(bare), Seq(withSpace), Seq(bare)))
    )
    assert(
      bs.trailingBoundaryFor(MultiSided.Coincident(withNewline, withSpace))
        .contains((Seq(bare), Seq(withNewline), Seq(withSpace)))
    )
    assert(
      bs.trailingBoundaryFor(MultiSided.Coincident(withSpace, withSpaces))
        .contains((Seq(withSpace), Seq(withSpace), Seq(withSpaces)))
    )
    assert(
      bs.leadingBoundaryFor(MultiSided.Coincident(bare, withSpace)).isEmpty
    )

    // Leading differences trigger `leadingBoundaryFor` but not
    // `trailingBoundaryFor`.
    assert(
      bs.trailingBoundaryFor(MultiSided.Coincident(bare, indentTwo)).isEmpty
    )
    assert(
      bs.leadingBoundaryFor(
        MultiSided.Coincident(indentFourWithSpace, indentTwo)
      ).contains(
        (
          Seq(indentTwoWithSpace),
          Seq(indentFourWithSpace),
          Seq(indentTwoWithSpace)
        )
      )
    )

    // Preserved trailing boundary resolves non-boundary leading indentation
    // cleanly.
    assert(
      bs.trailingBoundaryFor(
        MultiSided.Preserved(indentTwoWithSpace, indentFour, indentTwoWithSpace)
      ).contains(
        (Seq(indentFourWithSpace), Seq(indentFour), Seq(indentFourWithSpace))
      )
    )

    // Preserved leading boundary resolves non-boundary trailing whitespace
    // cleanly.
    assert(
      bs.leadingBoundaryFor(
        MultiSided.Preserved(indentTwoWithSpace, indentFour, indentTwoWithSpace)
      ).contains((Seq(indentTwo), Seq(indentFour), Seq(indentTwo)))
    )

    // Nested `WithLeadingIndentation` preserves structural breakdown without
    // concatenating.
    val nestedLeft = WithLeadingIndentation(
      LeadingIndentation("  "),
      WithLeadingIndentation(
        LeadingIndentation("    "),
        WithTrailingWhitespace(Significant("in"), Whitespace(" "))
      )
    )
    val nestedRight = WithLeadingIndentation(
      LeadingIndentation("  "),
      WithLeadingIndentation(
        LeadingIndentation("  "),
        Significant("in")
      )
    )
    val expectedNestedBase = WithLeadingIndentation(
      LeadingIndentation("  "),
      WithLeadingIndentation(
        LeadingIndentation("  "),
        WithTrailingWhitespace(Significant("in"), Whitespace(" "))
      )
    )
    val expectedNestedRightWithResolvedTrailing = WithLeadingIndentation(
      LeadingIndentation("  "),
      WithLeadingIndentation(
        LeadingIndentation("  "),
        WithTrailingWhitespace(Significant("in"), Whitespace(" "))
      )
    )
    assert(
      bs.leadingBoundaryFor(MultiSided.Coincident(nestedLeft, nestedRight))
        .contains(
          (
            Seq(expectedNestedBase),
            Seq(nestedLeft),
            Seq(expectedNestedRightWithResolvedTrailing)
          )
        )
    )

    // Standalone whitespace common prefix (non-empty vs empty).
    assert(
      bs.trailingBoundaryFor(
        MultiSided.Coincident(Whitespace("\n\n"), Whitespace("\n"))
      ).contains(
        (Seq(Whitespace("\n")), Seq(Whitespace("\n\n")), Seq(Whitespace("\n")))
      )
    )
    assert(
      bs.trailingBoundaryFor(
        MultiSided.Coincident(LeadingIndentation("  "), Whitespace("\n"))
      ).contains(
        (Seq.empty, Seq(LeadingIndentation("  ")), Seq(Whitespace("\n")))
      )
    )

    // Both boundaries on a single token preserve both sides and synthesize
    // common leading+trailing.
    assert(
      bs.bothBoundariesFor(
        MultiSided.Coincident(indentFourWithSpace, indentTwo)
      ) == (Seq(indentTwo), Seq(indentFourWithSpace), Seq(indentTwo))
    )
  end boundarySupportDistinguishesLeadingAndTrailingDifferences

end TokenTest
