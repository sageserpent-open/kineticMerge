package com.sageserpent.kineticmerge.core

import cats.{Eq, Order}
import cats.data.Ior
import com.sageserpent.kineticmerge.core.ExpectyFlavouredAssert.assert
import com.sageserpent.kineticmerge.core.Resolution.{
  CoincidentBaseProvenance,
  Sided,
  SidedMergeResult
}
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
  private given Order[Token] = Token.comparison

  private def sectionOf[Element](
      elements: IndexedSeq[Element]
  ): Section[Element] =
    new Section[Element]:
      override def startOffset: Int             = 0
      override def size: Int                    = elements.size
      override def content: IndexedSeq[Element] = elements
      override def render: Tree = Tree.Literal(elements.toString)

  private given sectionOrder[Element: Order]: Order[Section[Element]] =
    Order.by[Section[Element], Seq[Element]](_.content)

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

    assert(
      resolution.resolveElement(
        Sided.PassThrough(MultiSided.Unique(leftToken))
      ) == leftToken
    )
    assert(
      resolution.resolveElement(
        Sided.PassThrough(MultiSided.Coincident(leftToken, rightToken))
      ) == leftToken
    )
    assert(
      resolution.resolveElement(
        Sided.PassThrough(
          MultiSided.Preserved(baseToken, baseToken, rightToken)
        )
      ) == rightToken
    )
    assert(
      resolution.resolveElement(
        Sided.PassThrough(
          MultiSided.Preserved(baseToken, leftToken, baseToken)
        )
      ) == leftToken
    )
    assert(
      resolution.resolveElement(
        Sided.PassThrough(
          MultiSided.Preserved(baseToken, leftToken, rightToken)
        )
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
        leftSection.content.map(element =>
          Sided.PassThrough(MultiSided.Unique(element))
        )
    )
    val expectedCoincident =
      (leftSection.content `lazyZip` rightSection.content)
        .map((l, r) => Sided.PassThrough(MultiSided.Coincident(l, r)))
    val expectedPreserved =
      (baseSection.content `lazyZip` leftSection.content `lazyZip` rightSection.content)
        .map((b, l, r) => Sided.PassThrough(MultiSided.Preserved(b, l, r)))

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

    // Outer coincident-edit tokens carry their respective leading/trailing base
    // edge tokens via `Sided.Augmented`, while interior tokens stay
    // `Sided.PassThrough`.
    val multiLeft  = sectionOf(tokens("a b c").get)
    val multiRight = sectionOf(tokens("a b c ").get)
    val leadBase   =
      WithLeadingIndentation(LeadingIndentation("  "), Significant("oldHead"))
    val trailBase =
      WithTrailingWhitespace(Significant("oldTail"), Whitespace(" "))
    val editedBaseSection = sectionOf(IndexedSeq(leadBase, trailBase))
    val multiCoincident   = MultiSided.Coincident(multiLeft, multiRight)
    val provenance        = CoincidentBaseProvenance(
      leadingBaseByCoincident = Map(multiCoincident -> editedBaseSection),
      trailingBaseByCoincident = Map(multiCoincident -> editedBaseSection)
    )
    val expandedWithProvenance = Resolution.expandSection(
      multiCoincident,
      provenance
    )
    assert(
      expandedWithProvenance == IndexedSeq(
        Sided.Augmented(
          MultiSided.Coincident(multiLeft.content(0), multiRight.content(0)),
          Ior.Left(leadBase)
        ),
        Sided.PassThrough(
          MultiSided.Coincident(multiLeft.content(1), multiRight.content(1))
        ),
        Sided.Augmented(
          MultiSided.Coincident(multiLeft.content(2), multiRight.content(2)),
          Ior.Right(trailBase)
        )
      )
    )

    // A single-token coincident edit carries both edges via `Ior.Both`.
    val singleLeft       = sectionOf(tokens("x").get)
    val singleRight      = sectionOf(tokens("x ").get)
    val singleCoincident = MultiSided.Coincident(singleLeft, singleRight)
    val singleProvenance = CoincidentBaseProvenance(
      leadingBaseByCoincident = Map(singleCoincident -> editedBaseSection),
      trailingBaseByCoincident = Map(singleCoincident -> editedBaseSection)
    )
    assert(
      Resolution.expandSection(
        singleCoincident,
        singleProvenance
      ) == IndexedSeq(
        Sided.Augmented(
          MultiSided.Coincident(singleLeft.content(0), singleRight.content(0)),
          Ior.Both(leadBase, trailBase)
        )
      )
    )

    // `CoincidentBaseProvenance.mergeAlgebra` records the first and last
    // coincident edit items against the edited base item without unpacking
    // section contents.
    val secondLeft        = sectionOf(tokens("y").get)
    val secondRight       = sectionOf(tokens("y ").get)
    val provenanceAlgebra =
      CoincidentBaseProvenance.mergeAlgebra[Section[Token]]
    val recorded = provenanceAlgebra.coincidentEdit(
      provenanceAlgebra.empty,
      editedBaseSection,
      IndexedSeq(multiLeft -> multiRight, secondLeft -> secondRight)
    )
    assert(
      recorded == CoincidentBaseProvenance(
        leadingBaseByCoincident = Map(multiCoincident -> editedBaseSection),
        trailingBaseByCoincident = Map(
          MultiSided.Coincident(secondLeft, secondRight) -> editedBaseSection
        )
      )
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
      .innerFlatMap(Resolution.expandSection(_))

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

    val innerMergeResult: SidedMergeResult[Token] =
      MergeResult
        .of[Sided[Token]](
          Sided.PassThrough(MultiSided.Coincident(inNoSpace, inWithSpace))
        )
        .addConflicted(
          MergeResult.empty[Sided[Token]],
          MergeResult.of[Sided[Token]](
            Sided.PassThrough(MultiSided.Unique(comma)),
            Sided.PassThrough(MultiSided.Unique(lame))
          ),
          MergeResult.of[Sided[Token]](
            Sided.PassThrough(MultiSided.Unique(lane))
          )
        )

    val outerBase  = Significant("outerBase")
    val outerRight = Significant("outerRight")

    val outerMergeResult: SidedMergeResult[Token] =
      MergeResult.fromConflict(
        base = MergeResult.of[Sided[Token]](
          Sided.PassThrough(MultiSided.Unique(outerBase))
        ),
        left = innerMergeResult,
        right = MergeResult.of[Sided[Token]](
          Sided.PassThrough(MultiSided.Unique(outerRight))
        )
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

    val mergeResult: SidedMergeResult[Int] =
      MergeResult.of(
        Sided.PassThrough(MultiSided.Preserved(1, 1, 1)),
        Sided.PassThrough(MultiSided.Preserved(2, 2, 2))
      )

    val FullyMerged(elements) = resolution.resolve(mergeResult): @unchecked

    assert(elements == Seq(1, 2))
  end defaultResolutionHandlesGenericElements

  @Test
  def tokenResolutionHandlesConvergenceBoundariesAndNestedConflicts(): Unit =
    val resolution = summon[Resolution[Token]]

    val inNoSpace   = Significant("in")
    val inWithSpace = WithTrailingWhitespace(Significant("in"), Whitespace(" "))
    val comma       = WithTrailingWhitespace(Significant(","), Whitespace(" "))
    val lame        = Significant("lame")
    val lane        = Significant("lane")
    val altOnly     = Significant("alternative")

    // A Resolved token with differing trailing whitespace sitting immediately
    // before a Convergence (NOT a Conflicted) must NOT be stripped/dropped, and
    // a Conflicted nested inside a Convergence alternative must still preserve
    // its own boundary whitespace.
    val innerConflict: SidedMergeResult[Token] =
      MergeResult
        .of[Sided[Token]](
          Sided.PassThrough(MultiSided.Coincident(inNoSpace, inWithSpace))
        )
        .addConflicted(
          MergeResult.empty[Sided[Token]],
          MergeResult.of[Sided[Token]](
            Sided.PassThrough(MultiSided.Unique(comma)),
            Sided.PassThrough(MultiSided.Unique(lame))
          ),
          MergeResult.of[Sided[Token]](
            Sided.PassThrough(MultiSided.Unique(lane))
          )
        )

    val withConvergence: SidedMergeResult[Token] =
      MergeResult
        .of[Sided[Token]](
          Sided.PassThrough(MultiSided.Coincident(inNoSpace, inWithSpace))
        )
        .addConvergence(
          Seq(
            innerConflict,
            MergeResult.of[Sided[Token]](
              Sided.PassThrough(MultiSided.Unique(altOnly))
            )
          )
        )

    val resolved = resolution.resolve(withConvergence)

    val Seq(
      MergeResult.Segment.Resolved(prefixTokens),
      MergeResult.Segment.Convergence(alternatives)
    ) = resolved.segments: @unchecked

    // The prefix token next to the Convergence survived (resolved via default
    // element resolution rather than dropped).
    assert(prefixTokens == Vector(inNoSpace))
    assert(alternatives.size == 2)
    assert(alternatives.contains(MergeResult.of[Token](altOnly)))

    val resolvedInnerConflict = alternatives.find(_.isConflicted).get

    // Inside the Convergence's conflicted alternative, conflict boundary
    // whitespace was still preserved!
    val MergedWithConflicts(innerBase, innerLeft, innerRight) =
      resolvedInnerConflict: @unchecked
    assert(innerBase == Seq(inNoSpace))
    assert(innerLeft == Seq(inNoSpace, comma, lame))
    assert(innerRight == Seq(inWithSpace, lane))
  end tokenResolutionHandlesConvergenceBoundariesAndNestedConflicts

  @Test
  def tokenResolutionHandlesConflictDirectlyAdjacentToConvergence(): Unit =
    val resolution = summon[Resolution[Token]]

    val alt1     = Significant("alt1")
    val alt2     = Significant("alt2")
    val baseTok  = Significant("baseTok")
    val leftTok  = Significant("leftTok")
    val rightTok = Significant("rightTok")

    def unique(token: Token): SidedMergeResult[Token] =
      MergeResult.of[Sided[Token]](
        Sided.PassThrough(MultiSided.Unique(token))
      )

    val convergence: SidedMergeResult[Token] =
      MergeResult.fromConvergence(Seq(unique(alt1), unique(alt2)))
    val conflict: SidedMergeResult[Token] =
      MergeResult.fromConflict(
        base = unique(baseTok),
        left = unique(leftTok),
        right = unique(rightTok)
      )

    val expectedConvergence =
      MergeResult.fromConvergence(
        Seq(MergeResult.of[Token](alt1), MergeResult.of[Token](alt2))
      )
    val expectedConflict =
      MergeResult.fromConflict(
        base = MergeResult.of[Token](baseTok),
        left = MergeResult.of[Token](leftTok),
        right = MergeResult.of[Token](rightTok)
      )

    // 1. Convergence immediately preceding a Conflicted segment.
    val convBeforeConflict = resolution.resolve(convergence ++ conflict)
    assert(convBeforeConflict == (expectedConvergence ++ expectedConflict))

    // 2. Convergence immediately following a Conflicted segment.
    val convAfterConflict = resolution.resolve(conflict ++ convergence)
    assert(convAfterConflict == (expectedConflict ++ expectedConvergence))

    // 3. Convergence immediately flanking a Conflicted segment on both sides.
    val convFlankingConflict =
      resolution.resolve(convergence ++ conflict ++ convergence)
    assert(
      convFlankingConflict ==
        (expectedConvergence ++ expectedConflict ++ expectedConvergence)
    )
  end tokenResolutionHandlesConflictDirectlyAdjacentToConvergence

end ResolutionTest
