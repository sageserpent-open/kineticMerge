package com.sageserpent.kineticmerge.core

import cats.Eq

/** Resolves [[Resolution.Sided]] elements produced by expanding sections from
  * the merge pipeline into concrete [[Element]] values and [[MergeResult]]s.
  *
  * Implementations control how exact (non-`Eq`) differences between matched
  * sides are reconciled—both across resolved runs and across conflict
  * boundaries—without constraining the core merge pipeline to a specific
  * `Element` type.
  */
trait Resolution[Element]:
  /** Resolves a single [[Resolution.Sided]] element into a concrete element. */
  def resolveElement(sided: Resolution.Sided[Element]): Element

  /** Resolves a full [[Resolution.SidedMergeResult]] of elements into a
    * [[MergeResult]] of elements.
    */
  def resolve(
      mergeResult: Resolution.SidedMergeResult[Element]
  )(using Eq[Element]): MergeResult[Element]
end Resolution

sealed trait LowPriorityResolution:
  protected[core] def defaultResolveElement[Element](
      sided: Resolution.Sided[Element]
  ): Element =
    sided match
      case Resolution.Sided.Unique(element)                  => element
      case Resolution.Sided.Coincident(leftElement, _, _, _) =>
        // Break the symmetry - choose the left.
        leftElement
      case Resolution.Sided.Preserved(
            baseElement,
            leftElement,
            rightElement
          ) =>
        // Look at the element and use *exact* comparison.
        val lhsIsCompletelyUnchanged = baseElement == leftElement
        val rhsIsCompletelyUnchanged = baseElement == rightElement

        (lhsIsCompletelyUnchanged, rhsIsCompletelyUnchanged) match
          case (false, true) => leftElement
          case (true, false) => rightElement
          case _             =>
            // Break the symmetry - choose the left.
            leftElement
        end match
  end defaultResolveElement

  given defaultResolution[Element]: Resolution[Element] with
    override def resolveElement(sided: Resolution.Sided[Element]): Element =
      defaultResolveElement(sided)

    override def resolve(
        mergeResult: Resolution.SidedMergeResult[Element]
    )(using Eq[Element]): MergeResult[Element] =
      mergeResult.map(resolveElement)
  end defaultResolution
end LowPriorityResolution

object Resolution extends LowPriorityResolution:
  type SidedMergeResult[Element] = MergeResult[Sided[Element]]

  /** Element-level analogue of [[MultiSided]] consumed by [[Resolution]],
    * enriching [[Sided.Coincident]] edge tokens with optional leading/trailing
    * base elements harvested from a coincident edit's replaced base section.
    */
  enum Sided[Element: Eq]:
    this match
      case Unique(_)                                   => ()
      case Coincident(leftElement, rightElement, _, _) =>
        require(Eq[Element].eqv(leftElement, rightElement))
      case Preserved(baseElement, leftElement, rightElement) =>
        require(
          Eq[Element].eqv(baseElement, leftElement) &&
            Eq[Element].eqv(baseElement, rightElement)
        )
    end match

    case Unique(element: Element)(using equality: Eq[Element])
    case Coincident(
        leftElement: Element,
        rightElement: Element,
        leadingBase: Option[Element] = None,
        trailingBase: Option[Element] = None
    )(using equality: Eq[Element])
    case Preserved(
        baseElement: Element,
        leftElement: Element,
        rightElement: Element
    )(using equality: Eq[Element])
  end Sided

  object Sided:
    given sidedEquality[Item](using
        itemEquality: Eq[Item]
    ): Eq[Sided[Item]] with
      override def eqv(x: Sided[Item], y: Sided[Item]): Boolean =
        (x, y) match
          case (Sided.Unique(uniqueX), Sided.Unique(uniqueY)) =>
            itemEquality.eqv(uniqueX, uniqueY)
          case (
                Sided.Coincident(leftX, rightX, _, _),
                Sided.Coincident(leftY, rightY, _, _)
              ) =>
            Eq[(Item, Item)].eqv((leftX, rightX), (leftY, rightY))
          case (
                Sided.Preserved(baseX, leftX, rightX),
                Sided.Preserved(baseY, leftY, rightY)
              ) =>
            Eq[(Item, Item, Item)].eqv(
              (baseX, leftX, rightX),
              (baseY, leftY, rightY)
            )
          case _ => false
        end match
      end eqv
    end sidedEquality
  end Sided

  /** Outer-edge base elements replaced by coincident edits, keyed by the
    * `(leftSection, rightSection)` pair of the first and last sections of each
    * coincident edit.
    */
  final case class CoincidentBaseProvenance[Element](
      leadingBaseByCoincident: Map[
        (Section[Element], Section[Element]),
        Element
      ],
      trailingBaseByCoincident: Map[
        (Section[Element], Section[Element]),
        Element
      ]
  ):
    def isEmpty: Boolean =
      leadingBaseByCoincident.isEmpty && trailingBaseByCoincident.isEmpty

    def combine(
        other: CoincidentBaseProvenance[Element]
    ): CoincidentBaseProvenance[Element] =
      if other.isEmpty then this
      else if this.isEmpty then other
      else
        def mergeMaps(
            lhs: Map[(Section[Element], Section[Element]), Element],
            rhs: Map[(Section[Element], Section[Element]), Element]
        ): Map[(Section[Element], Section[Element]), Element] =
          rhs.foldLeft(lhs) { case (acc, (key, value)) =>
            acc.get(key) match
              case Some(existing) if existing != value => acc - key
              case _ => acc.updated(key, value)
          }

        CoincidentBaseProvenance(
          leadingBaseByCoincident =
            mergeMaps(leadingBaseByCoincident, other.leadingBaseByCoincident),
          trailingBaseByCoincident =
            mergeMaps(trailingBaseByCoincident, other.trailingBaseByCoincident)
        )
    end combine
  end CoincidentBaseProvenance

  object CoincidentBaseProvenance:
    def empty[Element]: CoincidentBaseProvenance[Element] =
      CoincidentBaseProvenance(Map.empty, Map.empty)
  end CoincidentBaseProvenance

  /** Expands a [[MultiSided]] of [[Section]]s into a flat sequence of
    * element-level [[Sided]] values, stripping section boundaries while
    * attaching optional leading/trailing base provenance to outer coincident
    * edit tokens.
    */
  def expandSection[Element: Eq](
      multiSided: MultiSided[Section[Element]],
      provenance: CoincidentBaseProvenance[Element] =
        CoincidentBaseProvenance.empty[Element]
  ): IndexedSeq[Sided[Element]] =
    multiSided match
      case MultiSided.Unique(section) =>
        section.content.map(Sided.Unique.apply)
      case MultiSided.Coincident(leftSection, rightSection) =>
        require(leftSection.size == rightSection.size)
        val sectionPair  = leftSection -> rightSection
        val leadingBase  = provenance.leadingBaseByCoincident.get(sectionPair)
        val trailingBase = provenance.trailingBaseByCoincident.get(sectionPair)
        if leadingBase.isEmpty && trailingBase.isEmpty then
          (leftSection.content `lazyZip` rightSection.content)
            .map(Sided.Coincident(_, _))
        else
          val size      = leftSection.size
          val lastIndex = size - 1
          (leftSection.content `lazyZip` rightSection.content `lazyZip` (0 until size))
            .map { (leftElement, rightElement, index) =>
              Sided.Coincident(
                leftElement,
                rightElement,
                leadingBase = if index == 0 then leadingBase else None,
                trailingBase = if index == lastIndex then trailingBase else None
              )
            }
        end if
      case MultiSided.Preserved(baseSection, leftSection, rightSection) =>
        require(
          baseSection.size == leftSection.size &&
            baseSection.size == rightSection.size
        )
        (baseSection.content `lazyZip` leftSection.content `lazyZip` rightSection.content)
          .map(Sided.Preserved.apply)
  end expandSection
end Resolution
