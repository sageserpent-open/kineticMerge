package com.sageserpent.kineticmerge.core

/** Describes how `Eq`-equivalent elements may still differ in whitespace (or
  * other non-significant formatting) on their leading (left-facing) and
  * trailing (right-facing) boundaries, so that conflict-boundary resolution in
  * [[SectionedCodeExtension]] can preserve per-side boundary whitespace without
  * freezing the core library's `Element` type parameter to [[Token]].
  */
trait BoundaryWhitespace[Element]:
  def hasTrailingDifference(lhs: Element, rhs: Element): Boolean

  def hasLeadingDifference(lhs: Element, rhs: Element): Boolean

  /** Recombines `resolved` with `donor`'s trailing (right-facing) whitespace.
    */
  def withTrailingFrom(resolved: Element, donor: Element): Element

  /** Recombines `resolved` with `donor`'s leading (left-facing) whitespace. */
  def withLeadingFrom(resolved: Element, donor: Element): Element

  /** Synthesizes the `base` element for a [[MultiSided.Coincident]] absorbed
    * across a trailing conflict boundary (`Resolved | Conflicted`), retaining
    * the common trailing whitespace prefix of `left` and `right`. Returns
    * `None` only for standalone whitespace tokens whose common prefix is empty.
    */
  def coincidentBaseWithCommonTrailing(
      resolved: Element,
      left: Element,
      right: Element
  ): Option[Element]

  /** Synthesizes the `base` element for a [[MultiSided.Coincident]] absorbed
    * across a leading conflict boundary (`Conflicted | Resolved`), retaining
    * the common leading whitespace prefix of `left` and `right`. Returns `None`
    * only for standalone whitespace tokens whose common prefix is empty.
    */
  def coincidentBaseWithCommonLeading(
      resolved: Element,
      left: Element,
      right: Element
  ): Option[Element]
end BoundaryWhitespace

trait LowPriorityBoundaryWhitespace:
  given defaultBoundaryWhitespace[Element]: BoundaryWhitespace[Element] with
    override def hasTrailingDifference(lhs: Element, rhs: Element): Boolean =
      lhs != rhs

    override def hasLeadingDifference(lhs: Element, rhs: Element): Boolean =
      false

    override def withTrailingFrom(
        resolved: Element,
        donor: Element
    ): Element = donor

    override def withLeadingFrom(
        resolved: Element,
        donor: Element
    ): Element = donor

    override def coincidentBaseWithCommonTrailing(
        resolved: Element,
        left: Element,
        right: Element
    ): Option[Element] = Some(resolved)

    override def coincidentBaseWithCommonLeading(
        resolved: Element,
        left: Element,
        right: Element
    ): Option[Element] = Some(resolved)
  end defaultBoundaryWhitespace
end LowPriorityBoundaryWhitespace

object BoundaryWhitespace extends LowPriorityBoundaryWhitespace
