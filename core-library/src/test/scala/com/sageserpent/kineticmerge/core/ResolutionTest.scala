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
  def tokenResolutionResolvesIndividualSections(): Unit =
    val resolution = summon[Resolution[Token]]

    val baseSection  = sectionOf(tokens("  foo bar\n").get)
    val leftSection  = sectionOf(tokens("    foo bar\n").get)
    val rightSection = sectionOf(tokens("      foo bar\n").get)

    assert(
      resolution.resolveSection(MultiSided.Unique(leftSection)) ==
        leftSection.content
    )
    assert(
      resolution.resolveSection(
        MultiSided.Coincident(leftSection, rightSection)
      ) == leftSection.content
    )
    assert(
      resolution.resolveSection(
        MultiSided.Preserved(baseSection, baseSection, rightSection)
      ) == rightSection.content
    )
    assert(
      resolution.resolveSection(
        MultiSided.Preserved(baseSection, leftSection, baseSection)
      ) == leftSection.content
    )
    assert(
      resolution.resolveSection(
        MultiSided.Preserved(baseSection, leftSection, rightSection)
      ) == leftSection.content
    )
  end tokenResolutionResolvesIndividualSections

  @Test
  def tokenResolutionPreservesBoundaryWhitespaceAcrossNestedConflicts(): Unit =
    val resolution = summon[Resolution[Token]]

    val inNoSpace   = sectionOf(IndexedSeq(Significant("in")))
    val inWithSpace = sectionOf(
      IndexedSeq(WithTrailingWhitespace(Significant("in"), Whitespace(" ")))
    )
    val commaLame = sectionOf(
      IndexedSeq(
        WithTrailingWhitespace(Significant(","), Whitespace(" ")),
        Significant("lame")
      )
    )
    val lane = sectionOf(IndexedSeq(Significant("lane")))

    val innerMergeResult: MultiSidedMergeResult[Section[Token]] =
      MergeResult
        .of[MultiSided[Section[Token]]](
          MultiSided.Coincident(inNoSpace, inWithSpace)
        )
        .addConflicted(
          MergeResult.empty[MultiSided[Section[Token]]],
          MergeResult.of[MultiSided[Section[Token]]](
            MultiSided.Unique(commaLame)
          ),
          MergeResult.of[MultiSided[Section[Token]]](MultiSided.Unique(lane))
        )

    val outerBase  = sectionOf(IndexedSeq(Significant("outerBase")))
    val outerRight = sectionOf(IndexedSeq(Significant("outerRight")))

    val outerMergeResult: MultiSidedMergeResult[Section[Token]] =
      MergeResult.fromConflict(
        base = MergeResult.of[MultiSided[Section[Token]]](
          MultiSided.Unique(outerBase)
        ),
        left = innerMergeResult,
        right = MergeResult.of[MultiSided[Section[Token]]](
          MultiSided.Unique(outerRight)
        )
      )

    val resolved = resolution.resolve(outerMergeResult)

    val Seq(
      MergeResult.Segment.Conflicted(resolvedBase, resolvedLeft, resolvedRight)
    ) = resolved.segments: @unchecked

    assert(resolvedBase == MergeResult.of[Token](Significant("outerBase")))
    assert(resolvedRight == MergeResult.of[Token](Significant("outerRight")))

    val MergedWithConflicts(innerBase, innerLeft, innerRight) =
      resolvedLeft: @unchecked

    assert(innerBase == Seq(Significant("in")))
    assert(
      innerLeft == Seq(
        Significant("in"),
        WithTrailingWhitespace(Significant(","), Whitespace(" ")),
        Significant("lame")
      )
    )
    assert(
      innerRight == Seq(
        WithTrailingWhitespace(Significant("in"), Whitespace(" ")),
        Significant("lane")
      )
    )
  end tokenResolutionPreservesBoundaryWhitespaceAcrossNestedConflicts

  @Test
  def defaultResolutionHandlesGenericElements(): Unit =
    val resolution = summon[Resolution[Int]]

    val baseSection  = sectionOf(IndexedSeq(1, 2))
    val leftSection  = sectionOf(IndexedSeq(1, 2))
    val rightSection = sectionOf(IndexedSeq(1, 2))

    val mergeResult: MultiSidedMergeResult[Section[Int]] =
      MergeResult.of(
        MultiSided.Preserved(baseSection, leftSection, rightSection)
      )

    val FullyMerged(elements) = resolution.resolve(mergeResult): @unchecked

    assert(elements == Seq(1, 2))
  end defaultResolutionHandlesGenericElements

end ResolutionTest
