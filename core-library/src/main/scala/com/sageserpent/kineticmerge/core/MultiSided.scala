package com.sageserpent.kineticmerge.core

import cats.{Eq, Order}

sealed trait LowPriorityMultiSided:
  given multiSidedEquality[Item](using
      itemEquality: Eq[Item]
  ): Eq[MultiSided[Item]] with
    override def eqv(x: MultiSided[Item], y: MultiSided[Item]): Boolean =
      (x, y) match
        case (MultiSided.Unique(uniqueX), MultiSided.Unique(uniqueY)) =>
          itemEquality.eqv(uniqueX, uniqueY)
        case (
              MultiSided.Coincident(leftX, rightX),
              MultiSided.Coincident(leftY, rightY)
            ) =>
          Eq[(Item, Item)].eqv(
            (leftX, rightX),
            (leftY, rightY)
          )
        case (
              MultiSided.Preserved(baseX, leftX, rightX),
              MultiSided.Preserved(baseY, leftY, rightY)
            ) =>
          Eq[(Item, Item, Item)].eqv(
            (baseX, leftX, rightX),
            (baseY, leftY, rightY)
          )
        case _ => false
      end match
    end eqv
  end multiSidedEquality
end LowPriorityMultiSided

object MultiSided extends LowPriorityMultiSided:
  private def representative[Item](multiSided: MultiSided[Item]): Item =
    multiSided match
      case MultiSided.Unique(element)       => element
      case MultiSided.Coincident(left, _)   => left
      case MultiSided.Preserved(base, _, _) => base

  private def constructorTag[Item](multiSided: MultiSided[Item]): Int =
    multiSided match
      case _: MultiSided.Unique[Item]     => 0
      case _: MultiSided.Coincident[Item] => 1
      case _: MultiSided.Preserved[Item]  => 2

  private def compareByContentThenTag[Item](
      x: MultiSided[Item],
      y: MultiSided[Item]
  )(compareItems: (Item, Item) => Int): Int =
    // Compare representative content first so content-equivalent elements with
    // differing `MultiSided` wrappers sit adjacent in sorted order, preserving
    // order across cross-constructor fusion (`deduplicateWhenPossible`).
    val contentComparison = compareItems(representative(x), representative(y))
    if contentComparison != 0 then contentComparison
    else Integer.compare(constructorTag(x), constructorTag(y))
    end if
  end compareByContentThenTag

  given multiSidedOrder[Item](using
      itemOrder: Order[Item]
  ): Order[MultiSided[Item]] with
    override def compare(x: MultiSided[Item], y: MultiSided[Item]): Int =
      compareByContentThenTag(x, y)(itemOrder.compare)
  end multiSidedOrder

  given multiSidedOrdering[Item](using
      itemOrdering: Ordering[Item]
  ): Ordering[MultiSided[Item]] with
    override def compare(x: MultiSided[Item], y: MultiSided[Item]): Int =
      compareByContentThenTag(x, y)(itemOrdering.compare)
  end multiSidedOrdering
end MultiSided

enum MultiSided[Element: Eq]:
  this match
    case Unique(element)                       => ()
    case Coincident(leftElement, rightElement) =>
      require(Eq[Element].eqv(leftElement, rightElement))
    case Preserved(baseElement, leftElement, rightElement) =>
      // As equivalence is transitive, there's no need to check the left
      // element against the right element...
      Eq[Element].eqv(baseElement, leftElement)
      Eq[Element].eqv(baseElement, rightElement)
  end match

  case Unique(element: Element)(using equality: Eq[Element])
  case Coincident(leftElement: Element, rightElement: Element)(using
      equality: Eq[Element]
  )
  case Preserved(
      baseElement: Element,
      leftElement: Element,
      rightElement: Element
  )(using equality: Eq[Element])

  def map[Transformed: Eq](
      transform: Element => Transformed
  ): MultiSided[Transformed] = this match
    case Unique(element) =>
      Unique(transform(element))
    case Coincident(leftElement, rightElement) =>
      Coincident(transform(leftElement), transform(rightElement))
    case Preserved(baseElement, leftElement, rightElement) =>
      Preserved(
        transform(baseElement),
        transform(leftElement),
        transform(rightElement)
      )
end MultiSided
