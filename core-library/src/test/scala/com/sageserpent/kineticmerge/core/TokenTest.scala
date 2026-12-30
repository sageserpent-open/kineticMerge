package com.sageserpent.kineticmerge.core

import cats.Eq
import cats.data.Ior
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
import org.junit.jupiter.api.Assertions.assertThrows
import org.junit.jupiter.api.Test
import pprintCustomised.pprintln

import java.util.regex.Pattern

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
  def nonBreakingAndUnicodeHorizontalSpacesCanIndentOrFollowAToken(): Unit =
    val asciiReference = tokens(" one two").get

    for space <- List(
        "\u00A0",
        "\u180E",
        "\u2007",
        "\u202F",
        "\u1680",
        "\u2000",
        "\u200A",
        "\u205F",
        "\u3000"
      )
    do
      val text   = s"${space}one${space}two"
      val parsed = tokens(text).get
      assert(
        parsed == Vector(
          WithLeadingIndentation(
            LeadingIndentation(space),
            WithTrailingWhitespace(Significant("one"), Whitespace(space))
          ),
          Significant("two")
        )
      )
      assert(parsed.map(_.text).mkString == text)
      assert(parsed.corresponds(asciiReference)(Token.equality))
    end for

    val djangoProse  = "Django 1.6\u00A0release notes\n"
    val asciiProse   = "Django 1.6 release notes\n"
    val djangoTokens = tokens(djangoProse).get
    val asciiTokens  = tokens(asciiProse).get
    assert(djangoTokens.map(_.text).mkString == djangoProse)
    assert(djangoTokens.corresponds(asciiTokens)(Token.equality))
  end nonBreakingAndUnicodeHorizontalSpacesCanIndentOrFollowAToken

  @Test
  def verticalWhitespaceEndsTheLineBeforeIndentation(): Unit =
    for lineBreak <- List(
        "\u0085",
        "\u000B",
        "\f",
        "\u2028",
        "\u2029",
        "\r\n",
        "\n",
        "\r"
      )
    do
      val indented = s"one${lineBreak} two"
      assert(
        tokens(indented).get == Vector(
          WithTrailingWhitespace(Significant("one"), Whitespace(lineBreak)),
          WithLeadingIndentation(LeadingIndentation(" "), Significant("two"))
        )
      )

      // Ensure `identifier` never absorbs NEL (`U+0085`) or other vertical
      // breaks into the preceding identifier.
      val unindented = s"one${lineBreak}two"
      assert(
        tokens(unindented).get == Vector(
          WithTrailingWhitespace(Significant("one"), Whitespace(lineBreak)),
          Significant("two")
        )
      )
    end for

    // Comment continuation resets across non-CR/LF vertical breaks such as
    // form feed followed by newline.
    val separatedByFormFeed = "// first\f\n// second\n"
    val commentTokens       = tokens(separatedByFormFeed).get
    assert(commentTokens.map(_.text).mkString == separatedByFormFeed)
    assert(commentTokens.count(Token.equality(_, Significant("//"))) == 2)
  end verticalWhitespaceEndsTheLineBeforeIndentation

  @Test
  def asciiControlSeparatorsAreSignificantTokens(): Unit =
    for separator <- List("\u001C", "\u001D", "\u001E", "\u001F") do
      val text   = s"one${separator}two"
      val parsed = tokens(text).get
      assert(
        parsed == Vector(
          Significant("one"),
          Significant(separator),
          Significant("two")
        )
      )
      assert(parsed.map(_.text).mkString == text)
    end for
  end asciiControlSeparatorsAreSignificantTokens

  @Test
  def tokenConstructorInvariantsRejectInvalidInputs(): Unit =
    for invalid <- List("", "\n", " \n", "a") do
      assertThrows(
        classOf[IllegalArgumentException],
        () => LeadingIndentation(invalid)
      )
    end for

    for invalid <- List("", "\u001C", "a") do
      assertThrows(
        classOf[IllegalArgumentException],
        () => Whitespace(invalid)
      )
    end for

    for invalid <- List(
        "",
        " ",
        "\u00A0",
        "\u180E",
        "\u2007",
        "\u202F",
        "\u0085",
        "\u000B",
        "\f",
        " \n"
      )
    do
      assertThrows(
        classOf[IllegalArgumentException],
        () => Significant(invalid)
      )
    end for

    assert(LeadingIndentation("\u00A0").text == "\u00A0")
    assert(Whitespace("\u00A0\u0085").text == "\u00A0\u0085")
    assert(Significant("\u001C").text == "\u001C")
    assert(Significant("\" \"").text == "\" \"")
  end tokenConstructorInvariantsRejectInvalidInputs

  @Test
  def exhaustiveUnicodeBmpClassificationAndRoundTrip(): Unit =
    val hPattern = Pattern.compile("""\h""")
    val vPattern = Pattern.compile("""\v""")
    val rPattern = Pattern.compile("""\R""")

    for cp <- 0x0000 to 0xffff do
      val c = cp.toChar
      if !Character.isSurrogate(c) then
        val s = c.toString
        assert(
          Token.isHorizontalWhitespaceChar(c) == hPattern.matcher(s).matches()
        )
        assert(
          Token.isVerticalWhitespaceChar(c) == vPattern.matcher(s).matches()
        )
        assert(
          Token.isVerticalWhitespaceChar(c) == rPattern.matcher(s).matches()
        )

        val standalone = tokens(s)
        assert(standalone.successful)
        assert(standalone.get.map(_.text).mkString == s)

        val embeddedInput = s"a${s}b"
        val embedded      = tokens(embeddedInput)
        assert(embedded.successful)
        assert(embedded.get.map(_.text).mkString == embeddedInput)
      end if
    end for

    val emoji     = "\uD83D\uDE00"
    val mathBoldA = "\uD835\uDC00"
    assert(tokens(emoji).get == Vector(Significant(emoji)))
    for supplementary <- List(emoji, mathBoldA) do
      val standalone = tokens(supplementary)
      assert(standalone.successful)
      assert(standalone.get.map(_.text).mkString == supplementary)

      val embeddedInput = s"a${supplementary}b"
      val embedded      = tokens(embeddedInput)
      assert(embedded.successful)
      assert(embedded.get.map(_.text).mkString == embeddedInput)
    end for
  end exhaustiveUnicodeBmpClassificationAndRoundTrip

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
  def numericLiteralsAndDottedNumbersAreTokenizedCleanly(): Unit =
    assert(
      tokens("sbt.version=1.13.0\n").get == Vector(
        Significant("sbt"),
        Significant("."),
        Significant("version"),
        Significant("="),
        WithTrailingWhitespace(Significant("1.13.0"), Whitespace("\n"))
      )
    )

    assert(
      tokens("192.168.0.1:8080").get == Vector(
        Significant("192.168.0.1"),
        Significant(":"),
        Significant("8080")
      )
    )

    assert(
      tokens("005.13.3").get == Vector(
        Significant("005.13.3")
      )
    )

    assert(
      tokens("0.0 -3.14 .5 1.5e-3f 1e5 1f 1d 42 -42").get.map(_.text) == Vector(
        "0.0 ",
        "-3.14 ",
        ".5 ",
        "1.5e-3f ",
        "1e5 ",
        "1f ",
        "1d ",
        "42 ",
        "-42"
      )
    )

    // Method calls on numeric literals must not swallow the dot into the
    // number.
    assert(
      tokens("1.toString").get == Vector(
        Significant("1"),
        Significant("."),
        Significant("toString")
      )
    )
    assert(
      tokens("1.doubleValue").get == Vector(
        Significant("1"),
        Significant("."),
        Significant("doubleValue")
      )
    )
    assert(
      tokens("1.0.toString").get == Vector(
        Significant("1.0"),
        Significant("."),
        Significant("toString")
      )
    )
    assert(
      tokens("1.2.3.toString").get == Vector(
        Significant("1.2.3"),
        Significant("."),
        Significant("toString")
      )
    )

    // Unit suffixes after decimals keep the decimal intact and separate the
    // unit.
    assert(
      tokens("1.5em 2.5px").get == Vector(
        Significant("1.5"),
        WithTrailingWhitespace(Significant("em"), Whitespace(" ")),
        Significant("2.5"),
        Significant("px")
      )
    )
  end numericLiteralsAndDottedNumbersAreTokenizedCleanly

  @Test
  def operatorPunctuationRunsAreTokenizedAsSingleTokens(): Unit =
    assert(
      tokens("a += b :: c ::: d :+ e => f <- g != h").get.map(_.text) == Vector(
        "a ",
        "+= ",
        "b ",
        ":: ",
        "c ",
        "::: ",
        "d ",
        ":+ ",
        "e ",
        "=> ",
        "f ",
        "<- ",
        "g ",
        "!= ",
        "h"
      )
    )

    assert(
      tokens("// line /* block */ /** doc */").get.map(_.text) == Vector(
        "// ",
        "line ",
        "/* ",
        "block ",
        "*/ ",
        "/** ",
        "doc ",
        "*/"
      )
    )

    // Delimiters, brackets, dots, and quotes/backticks stay single tokens.
    assert(
      tokens("foo(a, b)).bar[Int]{`op`}").get.map(_.text) == Vector(
        "foo",
        "(",
        "a",
        ", ",
        "b",
        ")",
        ")",
        ".",
        "bar",
        "[",
        "Int",
        "]",
        "{",
        "`",
        "op",
        "`",
        "}"
      )
    )
  end operatorPunctuationRunsAreTokenizedAsSingleTokens

  @Test
  def wrappedLineAndBlockCommentContinuationsMatchAcrossRewraps(): Unit =
    val lineCommentOriginal =
      """  // If our content was modified to being empty, this is
        |  // taken to mean that all of our original content has been
        |  // migrated to one or more other files.
        |""".stripMargin

    val lineCommentRewrapped =
      """// If our content was modified to being empty, this is taken to
        |// mean that all of our original content has been migrated to
        |// one or more other files.
        |""".stripMargin

    checkTokenization(lineCommentOriginal)
    checkTokenization(lineCommentRewrapped)

    val originalTokens  = tokens(lineCommentOriginal).get
    val rewrappedTokens = tokens(lineCommentRewrapped).get
    assert(originalTokens.corresponds(rewrappedTokens)(Token.equality))

    val blockCommentOriginal =
      """  /* Replacement for should contain inOrderElementsOf; as I am
        |   * not sure if that detects subsequences correctly. */
        |""".stripMargin

    val blockCommentRewrapped =
      """  /* Replacement for should contain inOrderElementsOf;
        |   * as I am not sure if that detects
        |   * subsequences correctly. */
        |""".stripMargin

    checkTokenization(blockCommentOriginal)
    checkTokenization(blockCommentRewrapped)

    val blockOrigTokens   = tokens(blockCommentOriginal).get
    val blockRewrapTokens = tokens(blockCommentRewrapped).get
    assert(blockOrigTokens.corresponds(blockRewrapTokens)(Token.equality))

    // A blank line or bare `//` divider resets continuation state so the next
    // paragraph starts with a fresh `Significant("//")`.
    val twoParagraphs =
      """// Para one
        |
        |// Para two
        |""".stripMargin
    checkTokenization(twoParagraphs)
    val paraTokens = tokens(twoParagraphs).get
    assert(
      paraTokens.count(Token.equality(_, Significant("//"))) == 2
    )

    // `/*` inside a `//` line comment must NOT open a block comment and swallow
    // a leading `*` on the following code line.
    val slashStarInLineComment =
      """// mention /* literally
        |val x = a
        |  * b
        |""".stripMargin
    checkTokenization(slashStarInLineComment)
    val codeStarTokens = tokens(slashStarInLineComment).get
    assert(
      codeStarTokens.exists(Token.equality(_, Significant("*")))
    )
  end wrappedLineAndBlockCommentContinuationsMatchAcrossRewraps

  @Test
  def boundaryHelpersDistinguishLeadingAndTrailingDifferences(): Unit =
    given Eq[Token] = Token.equality
    import Resolution.Sided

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
      Token
        .trailingBoundaryFor(
          Sided.PassThrough(MultiSided.Coincident(bare, withSpace))
        )
        .contains((Some(bare), bare, withSpace))
    )
    assert(
      Token
        .trailingBoundaryFor(
          Sided.PassThrough(MultiSided.Coincident(withSpace, bare))
        )
        .contains((Some(bare), withSpace, bare))
    )
    assert(
      Token
        .trailingBoundaryFor(
          Sided.PassThrough(MultiSided.Coincident(withNewline, withSpace))
        )
        .contains((Some(bare), withNewline, withSpace))
    )
    assert(
      Token
        .trailingBoundaryFor(
          Sided.PassThrough(MultiSided.Coincident(withSpace, withSpaces))
        )
        .contains((Some(bare), withSpace, withSpaces))
    )
    // Harvesting trailing whitespace from a coincident edit's replaced base
    // token preserves the original base whitespace on the synthesized base arm.
    val replacedBaseWithSpace =
      WithTrailingWhitespace(Significant("old"), Whitespace(" "))
    assert(
      Token
        .trailingBoundaryFor(
          Sided.Augmented(
            MultiSided.Coincident(bare, withSpace),
            Ior.Right(replacedBaseWithSpace)
          )
        )
        .contains((Some(withSpace), bare, withSpace))
    )
    assert(
      Token
        .leadingBoundaryFor(
          Sided.PassThrough(MultiSided.Coincident(bare, withSpace))
        )
        .isEmpty
    )

    // Leading differences trigger `leadingBoundaryFor` but not
    // `trailingBoundaryFor`.
    assert(
      Token
        .trailingBoundaryFor(
          Sided.PassThrough(MultiSided.Coincident(bare, indentTwo))
        )
        .isEmpty
    )
    assert(
      Token
        .leadingBoundaryFor(
          Sided.PassThrough(
            MultiSided.Coincident(indentFourWithSpace, indentTwo)
          )
        )
        .contains(
          (
            Some(withSpace),
            indentFourWithSpace,
            indentTwoWithSpace
          )
        )
    )
    val replacedBaseWithIndent =
      WithLeadingIndentation(LeadingIndentation("  "), Significant("old"))
    assert(
      Token
        .leadingBoundaryFor(
          Sided.Augmented(
            MultiSided.Coincident(indentFourWithSpace, indentTwo),
            Ior.Left(replacedBaseWithIndent)
          )
        )
        .contains(
          (
            Some(indentTwoWithSpace),
            indentFourWithSpace,
            indentTwoWithSpace
          )
        )
    )

    // Preserved trailing boundary resolves non-boundary leading indentation
    // cleanly.
    assert(
      Token
        .trailingBoundaryFor(
          Sided.PassThrough(
            MultiSided.Preserved(
              indentTwoWithSpace,
              indentFour,
              indentTwoWithSpace
            )
          )
        )
        .contains((Some(indentFourWithSpace), indentFour, indentFourWithSpace))
    )

    // Preserved leading boundary resolves non-boundary trailing whitespace
    // cleanly.
    assert(
      Token
        .leadingBoundaryFor(
          Sided.PassThrough(
            MultiSided.Preserved(
              indentTwoWithSpace,
              indentFour,
              indentTwoWithSpace
            )
          )
        )
        .contains((Some(indentTwo), indentFour, indentTwo))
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
    val expectedNestedRightWithResolvedTrailing = WithLeadingIndentation(
      LeadingIndentation("  "),
      WithLeadingIndentation(
        LeadingIndentation("  "),
        WithTrailingWhitespace(Significant("in"), Whitespace(" "))
      )
    )
    assert(
      Token
        .leadingBoundaryFor(
          Sided.PassThrough(MultiSided.Coincident(nestedLeft, nestedRight))
        )
        .contains(
          (
            Some(withSpace),
            nestedLeft,
            expectedNestedRightWithResolvedTrailing
          )
        )
    )

    // Differing standalone whitespace omits the base contribution rather than
    // slicing whitespace strings.
    assert(
      Token
        .trailingBoundaryFor(
          Sided.PassThrough(
            MultiSided.Coincident(Whitespace("\n\n"), Whitespace("\n"))
          )
        )
        .contains((None, Whitespace("\n\n"), Whitespace("\n")))
    )
    assert(
      Token
        .trailingBoundaryFor(
          Sided.PassThrough(
            MultiSided.Coincident(LeadingIndentation("  "), Whitespace("\n"))
          )
        )
        .contains((None, LeadingIndentation("  "), Whitespace("\n")))
    )

    // Both boundaries on a single token preserve both sides and omit disputed
    // boundary whitespace on `base` when no provenance is present, or harvest
    // leading and trailing whitespace independently when present.
    assert(
      Token.bothBoundariesFor(
        Sided.PassThrough(MultiSided.Coincident(indentFourWithSpace, indentTwo))
      ) == (Some(bare), indentFourWithSpace, indentTwo)
    )
    assert(
      Token.bothBoundariesFor(
        Sided.Augmented(
          MultiSided.Coincident(indentFourWithSpace, indentTwo),
          Ior.Both(replacedBaseWithIndent, replacedBaseWithSpace)
        )
      ) == (Some(indentTwoWithSpace), indentFourWithSpace, indentTwo)
    )
  end boundaryHelpersDistinguishLeadingAndTrailingDifferences

end TokenTest
