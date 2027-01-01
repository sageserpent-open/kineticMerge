package com.sageserpent.kineticmerge.core

import cats.Eq
import cats.data.Ior
import com.sageserpent.americium.Trials
import com.sageserpent.americium.junit5.{DynamicTests, Syntax}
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
import org.junit.jupiter.api.{Test, TestFactory}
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

  @TestFactory
  def nonBreakingAndUnicodeHorizontalSpacesCanIndentOrFollowAToken()
      : DynamicTests =
    enum HorizontalSpace(val text: String):
      case Nbsp                    extends HorizontalSpace("\u00A0")
      case MongolianVowelSeparator extends HorizontalSpace("\u180E")
      case FigureSpace             extends HorizontalSpace("\u2007")
      case NarrowNbsp              extends HorizontalSpace("\u202F")
      case OghamSpace              extends HorizontalSpace("\u1680")
      case EnQuad                  extends HorizontalSpace("\u2000")
      case HairSpace               extends HorizontalSpace("\u200A")
      case MediumMathSpace         extends HorizontalSpace("\u205F")
      case IdeographicSpace        extends HorizontalSpace("\u3000")
    end HorizontalSpace

    val asciiReference = tokens(" one two").get

    Trials.api
      .choose(HorizontalSpace.values)
      .withLimit(HorizontalSpace.values.length)
      .dynamicTests { horizontalSpace =>
        val space  = horizontalSpace.text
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
      }
  end nonBreakingAndUnicodeHorizontalSpacesCanIndentOrFollowAToken

  @Test
  def djangoReleaseNotesNonBreakingSpaceMatchesAsciiSpace(): Unit =
    val djangoProse  = "Django 1.6\u00A0release notes\n"
    val asciiProse   = "Django 1.6 release notes\n"
    val djangoTokens = tokens(djangoProse).get
    val asciiTokens  = tokens(asciiProse).get
    assert(djangoTokens.map(_.text).mkString == djangoProse)
    assert(djangoTokens.corresponds(asciiTokens)(Token.equality))
  end djangoReleaseNotesNonBreakingSpaceMatchesAsciiSpace

  @TestFactory
  def verticalWhitespaceEndsTheLineBeforeIndentation(): DynamicTests =
    enum VerticalBreak(val text: String):
      case Nel                extends VerticalBreak("\u0085")
      case VerticalTab        extends VerticalBreak("\u000B")
      case FormFeed           extends VerticalBreak("\f")
      case LineSeparator      extends VerticalBreak("\u2028")
      case ParagraphSeparator extends VerticalBreak("\u2029")
      case CrLf               extends VerticalBreak("\r\n")
      case Lf                 extends VerticalBreak("\n")
      case Cr                 extends VerticalBreak("\r")
    end VerticalBreak

    Trials.api
      .choose(VerticalBreak.values)
      .withLimit(VerticalBreak.values.length)
      .dynamicTests { verticalBreak =>
        val lineBreak = verticalBreak.text
        val indented  = s"one${lineBreak} two"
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
      }
  end verticalWhitespaceEndsTheLineBeforeIndentation

  @Test
  def commentContinuationResetsAcrossVerticalBreaks(): Unit =
    val separatedByFormFeed = "// first\f\n// second\n"
    val commentTokens       = tokens(separatedByFormFeed).get
    assert(commentTokens.map(_.text).mkString == separatedByFormFeed)
    assert(commentTokens.count(Token.equality(_, Significant("//"))) == 2)
  end commentContinuationResetsAcrossVerticalBreaks

  @TestFactory
  def convergenceFormatRecognisesVerticalLinebreaks(): DynamicTests =
    enum VerticalBreak(val text: String):
      case Nel                extends VerticalBreak("\u0085")
      case VerticalTab        extends VerticalBreak("\u000B")
      case FormFeed           extends VerticalBreak("\f")
      case LineSeparator      extends VerticalBreak("\u2028")
      case ParagraphSeparator extends VerticalBreak("\u2029")
      case CrLf               extends VerticalBreak("\r\n")
      case Lf                 extends VerticalBreak("\n")
      case Cr                 extends VerticalBreak("\r")
    end VerticalBreak

    Trials.api
      .choose(VerticalBreak.values)
      .withLimit(VerticalBreak.values.length)
      .dynamicTests { verticalBreak =>
        val token = WithTrailingWhitespace(
          Significant("one"),
          Whitespace(verticalBreak.text)
        )
        assert(Token.convergenceFormat.lineBreakIfNeededAfter(token).isEmpty)
      }
  end convergenceFormatRecognisesVerticalLinebreaks

  @Test
  def convergenceFormatInsertsLinebreakAfterNonLinebreakTokens(): Unit =
    assert(
      Token.convergenceFormat.lineBreakIfNeededAfter(Significant("one")) ==
        Vector(Whitespace("\n"))
    )
    assert(
      Token.convergenceFormat.lineBreakIfNeededAfter(
        WithTrailingWhitespace(Significant("one"), Whitespace("\u00A0"))
      ) == Vector(Whitespace("\n"))
    )
    assert(
      Token.convergenceFormat.lineBreakIfNeededAfter(
        LeadingIndentation("\u00A0")
      ) == Vector(Whitespace("\n"))
    )
  end convergenceFormatInsertsLinebreakAfterNonLinebreakTokens

  @TestFactory
  def asciiControlSeparatorsAreSignificantTokens(): DynamicTests =
    enum ControlSeparator(val text: String):
      case FileSeparator   extends ControlSeparator("\u001C")
      case GroupSeparator  extends ControlSeparator("\u001D")
      case RecordSeparator extends ControlSeparator("\u001E")
      case UnitSeparator   extends ControlSeparator("\u001F")
    end ControlSeparator

    Trials.api
      .choose(ControlSeparator.values)
      .withLimit(ControlSeparator.values.length)
      .dynamicTests { separator =>
        val text   = s"one${separator.text}two"
        val parsed = tokens(text).get
        assert(
          parsed == Vector(
            Significant("one"),
            Significant(separator.text),
            Significant("two")
          )
        )
        assert(parsed.map(_.text).mkString == text)
      }
  end asciiControlSeparatorsAreSignificantTokens

  @TestFactory
  def leadingIndentationRejectsInvalidInputs(): DynamicTests =
    enum InvalidLeadingIndentation(val text: String):
      case Empty           extends InvalidLeadingIndentation("")
      case Newline         extends InvalidLeadingIndentation("\n")
      case SpaceAndNewline extends InvalidLeadingIndentation(" \n")
      case Letter          extends InvalidLeadingIndentation("a")
    end InvalidLeadingIndentation

    Trials.api
      .choose(InvalidLeadingIndentation.values)
      .withLimit(InvalidLeadingIndentation.values.length)
      .dynamicTests { invalid =>
        assertThrows(
          classOf[IllegalArgumentException],
          () => LeadingIndentation(invalid.text)
        )
      }
  end leadingIndentationRejectsInvalidInputs

  @TestFactory
  def whitespaceRejectsInvalidInputs(): DynamicTests =
    enum InvalidWhitespace(val text: String):
      case Empty         extends InvalidWhitespace("")
      case FileSeparator extends InvalidWhitespace("\u001C")
      case Letter        extends InvalidWhitespace("a")
    end InvalidWhitespace

    Trials.api
      .choose(InvalidWhitespace.values)
      .withLimit(InvalidWhitespace.values.length)
      .dynamicTests { invalid =>
        assertThrows(
          classOf[IllegalArgumentException],
          () => Whitespace(invalid.text)
        )
      }
  end whitespaceRejectsInvalidInputs

  @TestFactory
  def significantRejectsInvalidInputs(): DynamicTests =
    enum InvalidSignificant(val text: String):
      case Empty                   extends InvalidSignificant("")
      case Space                   extends InvalidSignificant(" ")
      case Nbsp                    extends InvalidSignificant("\u00A0")
      case MongolianVowelSeparator extends InvalidSignificant("\u180E")
      case FigureSpace             extends InvalidSignificant("\u2007")
      case NarrowNbsp              extends InvalidSignificant("\u202F")
      case Nel                     extends InvalidSignificant("\u0085")
      case VerticalTab             extends InvalidSignificant("\u000B")
      case FormFeed                extends InvalidSignificant("\f")
      case SpaceAndNewline         extends InvalidSignificant(" \n")
    end InvalidSignificant

    Trials.api
      .choose(InvalidSignificant.values)
      .withLimit(InvalidSignificant.values.length)
      .dynamicTests { invalid =>
        assertThrows(
          classOf[IllegalArgumentException],
          () => Significant(invalid.text)
        )
      }
  end significantRejectsInvalidInputs

  @Test
  def tokenConstructorsAcceptValidUnicodeEdgeCases(): Unit =
    assert(LeadingIndentation("\u00A0").text == "\u00A0")
    assert(Whitespace("\u00A0\u0085").text == "\u00A0\u0085")
    assert(Significant("\u001C").text == "\u001C")
    assert(Significant("\" \"").text == "\" \"")
  end tokenConstructorsAcceptValidUnicodeEdgeCases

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
  end exhaustiveUnicodeBmpClassificationAndRoundTrip

  @TestFactory
  def supplementaryUnicodeCodePointsRoundTripCleanly(): DynamicTests =
    val hPattern = Pattern.compile("""\h""")
    val vPattern = Pattern.compile("""\v""")
    val rPattern = Pattern.compile("""\R""")

    Trials.api
      .alternate(
        Trials.api.choose(0x1f600, 0x1d400),
        Trials.api.integers(0x10000, 0x10ffff)
      )
      .withLimit(100)
      .dynamicTests { codePoint =>
        val supplementary = String(Character.toChars(codePoint))
        assert(!hPattern.matcher(supplementary).matches())
        assert(!vPattern.matcher(supplementary).matches())
        assert(!rPattern.matcher(supplementary).matches())

        val standalone = tokens(supplementary)
        assert(standalone.successful)
        assert(standalone.get == Vector(Significant(supplementary)))
        assert(standalone.get.map(_.text).mkString == supplementary)

        val embeddedInput = s"a${supplementary}b"
        val embedded      = tokens(embeddedInput)
        assert(embedded.successful)
        assert(embedded.get.map(_.text).mkString == embeddedInput)
      }
  end supplementaryUnicodeCodePointsRoundTripCleanly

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
