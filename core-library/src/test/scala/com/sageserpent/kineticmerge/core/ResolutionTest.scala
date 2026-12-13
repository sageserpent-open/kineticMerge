package com.sageserpent.kineticmerge.core

import cats.Eq
import com.sageserpent.kineticmerge.core.CoreMergeAlgebra.MultiSidedMergeResult
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.Token.{
  LeadingIndentation,
  Significant,
  Whitespace,
  WithLeadingIndentation,
  WithTrailingWhitespace,
  tokens
}
import org.junit.jupiter.api.Test
import pprint.Tree

class ResolutionTest:
  private given Eq[Token] = Token.equality

  private def sectionOf[Element](
      elements: IndexedSeq[Element]
  ): Section[Element] =
    new Section[Element]:
      override def startOffset: Int             = 0
      override def size: Int                    = elements.size
      override def content: IndexedSeq[Element] = elements
      override def render: Tree = Tree.Literal(elements.toString)

  private given sectionEq[Element: Eq]: Eq[Section[Element]] =
    (lhs, rhs) => lhs.content.corresponds(rhs.content)(Eq[Element].eqv)

  @Test
  def tokenResolutionResolvesIndividualElements(): Unit =
    val resolution = summon[Resolution[Token]]

    val baseToken =
      WithLeadingIndentation(LeadingIndentation("  "), Significant("foo"))
    val leftToken =
      WithLeadingIndentation(LeadingIndentation("    "), Significant("foo"))
    val rightToken =
      WithLeadingIndentation(LeadingIndentation("      "), Significant("foo"))

    assume(baseToken != leftToken)
    assume(baseToken != rightToken)
    assume(leftToken != rightToken)

    assert(resolution.resolveElement(MultiSided.Unique(leftToken)) == leftToken)
    assert(
      resolution.resolveElement(
        MultiSided.Coincident(leftToken, rightToken)
      ) == leftToken
    )
    assert(
      resolution.resolveElement(
        MultiSided.Preserved(baseToken, baseToken, rightToken)
      ) == rightToken
    )
    assert(
      resolution.resolveElement(
        MultiSided.Preserved(baseToken, leftToken, baseToken)
      ) == leftToken
    )
    assert(
      resolution.resolveElement(
        MultiSided.Preserved(baseToken, leftToken, rightToken)
      ) == leftToken
    )
  end tokenResolutionResolvesIndividualElements

  @Test
  def expandSectionFlattensMultiSidedSectionsIntoElements(): Unit =
    val baseSection  = sectionOf(tokens("foo bar\n").get)
    val leftSection  = sectionOf(tokens("foo\nbar\n").get)
    val rightSection = sectionOf(tokens("foo bar ").get)

    assert(
      Resolution.expandSection(MultiSided.Unique(leftSection)) ==
        leftSection.content.map(MultiSided.Unique.apply)
    )
    val expectedCoincident =
      (leftSection.content `lazyZip` rightSection.content)
        .map(MultiSided.Coincident.apply)
    val expectedPreserved =
      (baseSection.content `lazyZip` leftSection.content `lazyZip` rightSection.content)
        .map(MultiSided.Preserved.apply)

    assert(
      Resolution.expandSection(
        MultiSided.Coincident(leftSection, rightSection)
      ) == expectedCoincident
    )
    assert(
      Resolution.expandSection(
        MultiSided.Preserved(baseSection, leftSection, rightSection)
      ) == expectedPreserved
    )

    // Resolving the expanded section merges independent whitespace edits on
    // distinct tokens rather than tie-breaking the whole section to the left.
    val leftEditedToken  = leftSection.content(0)
    val rightEditedToken = rightSection.content(1)
    assume(leftEditedToken != baseSection.content(0))
    assume(rightEditedToken != baseSection.content(1))

    val resolution = summon[Resolution[Token]]
    val expanded   = MergeResult
      .of[MultiSided[Section[Token]]](
        MultiSided.Preserved(baseSection, leftSection, rightSection)
      )
      .innerFlatMap(Resolution.expandSection)

    val FullyMerged(resolvedTokens) = resolution.resolve(expanded): @unchecked
    assert(resolvedTokens == Seq(leftEditedToken, rightEditedToken))
  end expandSectionFlattensMultiSidedSectionsIntoElements

  @Test
  def tokenResolutionPreservesBoundaryWhitespaceAcrossNestedConflicts(): Unit =
    val resolution = summon[Resolution[Token]]

    val inNoSpace   = Significant("in")
    val inWithSpace = WithTrailingWhitespace(Significant("in"), Whitespace(" "))
    val comma       = WithTrailingWhitespace(Significant(","), Whitespace(" "))
    val lame        = Significant("lame")
    val lane        = Significant("lane")

    val innerMergeResult: MultiSidedMergeResult[Token] =
      MergeResult
        .of[MultiSided[Token]](MultiSided.Coincident(inNoSpace, inWithSpace))
        .addConflicted(
          MergeResult.empty[MultiSided[Token]],
          MergeResult.of[MultiSided[Token]](
            MultiSided.Unique(comma),
            MultiSided.Unique(lame)
          ),
          MergeResult.of[MultiSided[Token]](MultiSided.Unique(lane))
        )

    val outerBase  = Significant("outerBase")
    val outerRight = Significant("outerRight")

    val outerMergeResult: MultiSidedMergeResult[Token] =
      MergeResult.fromConflict(
        base = MergeResult.of[MultiSided[Token]](MultiSided.Unique(outerBase)),
        left = innerMergeResult,
        right = MergeResult.of[MultiSided[Token]](MultiSided.Unique(outerRight))
      )

    val resolved = resolution.resolve(outerMergeResult)

    val Seq(
      MergeResult.Segment.Conflicted(resolvedBase, resolvedLeft, resolvedRight)
    ) = resolved.segments: @unchecked

    assert(resolvedBase == MergeResult.of[Token](outerBase))
    assert(resolvedRight == MergeResult.of[Token](outerRight))

    val MergedWithConflicts(innerBase, innerLeft, innerRight) =
      resolvedLeft: @unchecked

    assert(innerBase == Seq(inNoSpace))
    assert(innerLeft == Seq(inNoSpace, comma, lame))
    assert(innerRight == Seq(inWithSpace, lane))
  end tokenResolutionPreservesBoundaryWhitespaceAcrossNestedConflicts

  @Test
  def defaultResolutionHandlesGenericElements(): Unit =
    val resolution = summon[Resolution[Int]]

    val mergeResult: MultiSidedMergeResult[Int] =
      MergeResult.of(
        MultiSided.Preserved(1, 1, 1),
        MultiSided.Preserved(2, 2, 2)
      )

    val FullyMerged(elements) = resolution.resolve(mergeResult): @unchecked

    assert(elements == Seq(1, 2))
  end defaultResolutionHandlesGenericElements

end ResolutionTest
