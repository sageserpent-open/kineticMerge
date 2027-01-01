package com.sageserpent.kineticmerge.core

import cats.{Eq, Order}
import cats.data.Ior
import com.sageserpent.kineticmerge.core.merge.MergeAlgebra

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
  )(using Order[Element]): MergeResult[Element]
end Resolution

sealed trait LowPriorityResolution:
  protected[core] def defaultResolveElement[Element](
      sided: Resolution.Sided[Element]
  ): Element =
    sided.multiSided match
      case MultiSided.Unique(element)            => element
      case MultiSided.Coincident(leftElement, _) =>
        // Break the symmetry - choose the left.
        leftElement
      case MultiSided.Preserved(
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
    )(using Order[Element]): MergeResult[Element] =
      mergeResult.map(resolveElement)
  end defaultResolution
end LowPriorityResolution

object Resolution extends LowPriorityResolution:
  type SidedMergeResult[Element] = MergeResult[Sided[Element]]

  /** Element-level wrapper around [[MultiSided]] consumed by [[Resolution]]:
    * [[Sided.PassThrough]] carries an unmodified [[MultiSided]] element, while
    * [[Sided.Augmented]] enriches an outer [[MultiSided.Coincident]] edit
    * element with at least one leading/trailing base element (`Ior.Left` for
    * leading, `Ior.Right` for trailing, `Ior.Both` for both) harvested from the
    * replaced base section.
    */
  enum Sided[Element]:
    def multiSided: MultiSided[Element]

    def leadingBase: Option[Element] = this match
      case PassThrough(_)          => None
      case Augmented(_, baseEdges) => baseEdges.left

    def trailingBase: Option[Element] = this match
      case PassThrough(_)          => None
      case Augmented(_, baseEdges) => baseEdges.right

    case PassThrough(multiSided: MultiSided[Element])
    case Augmented(
        multiSided: MultiSided.Coincident[Element],
        baseEdges: Ior[Element, Element]
    )
  end Sided

  sealed trait LowPrioritySided:
    given sidedEquality[Item: Eq]: Eq[Sided[Item]] =
      Eq.by(_.multiSided)
  end LowPrioritySided

  object Sided extends LowPrioritySided:
    given sidedOrder[Item: Order]: Order[Sided[Item]] =
      Order.by(_.multiSided)
  end Sided

  /** Outer-edge base items replaced by coincident edits, keyed by the
    * [[MultiSided.Coincident]] of the first and last items of each coincident
    * edit.
    */
  final case class CoincidentBaseProvenance[Item](
      leadingBaseByCoincident: Map[MultiSided.Coincident[Item], Item],
      trailingBaseByCoincident: Map[MultiSided.Coincident[Item], Item]
  ):
    def isEmpty: Boolean =
      leadingBaseByCoincident.isEmpty && trailingBaseByCoincident.isEmpty

    def combine(
        other: CoincidentBaseProvenance[Item]
    ): CoincidentBaseProvenance[Item] =
      if other.isEmpty then this
      else if this.isEmpty then other
      else
        def mergeMaps(
            lhs: Map[MultiSided.Coincident[Item], Item],
            rhs: Map[MultiSided.Coincident[Item], Item]
        ): Map[MultiSided.Coincident[Item], Item] =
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
    def empty[Item]: CoincidentBaseProvenance[Item] =
      CoincidentBaseProvenance(Map.empty, Map.empty)

    def mergeAlgebra[Item: Eq]: MergeAlgebra[CoincidentBaseProvenance, Item] =
      new MergeAlgebra.NoOp[CoincidentBaseProvenance, Item]:
        override def empty: CoincidentBaseProvenance[Item] =
          CoincidentBaseProvenance.empty

        override def coincidentEdit(
            result: CoincidentBaseProvenance[Item],
            editedElement: Item,
            editElements: IndexedSeq[(Item, Item)]
        ): CoincidentBaseProvenance[Item] =
          val nextLeading =
            editElements.headOption match
              case Some((leftEditElement, rightEditElement)) =>
                result.leadingBaseByCoincident.updated(
                  MultiSided.Coincident(leftEditElement, rightEditElement),
                  editedElement
                )
              case None => result.leadingBaseByCoincident
          val nextTrailing =
            editElements.lastOption match
              case Some((leftEditElement, rightEditElement)) =>
                result.trailingBaseByCoincident.updated(
                  MultiSided.Coincident(leftEditElement, rightEditElement),
                  editedElement
                )
              case None => result.trailingBaseByCoincident
          CoincidentBaseProvenance(nextLeading, nextTrailing)
        end coincidentEdit
  end CoincidentBaseProvenance

  /** Expands a [[MultiSided]] of [[Section]]s into a flat sequence of
    * element-level [[Sided]] values, stripping section boundaries while
    * attaching optional leading/trailing base provenance to outer coincident
    * edit tokens.
    */
  def expandSection[Element: Eq](
      multiSided: MultiSided[Section[Element]],
      provenance: CoincidentBaseProvenance[Section[Element]] =
        CoincidentBaseProvenance.empty[Section[Element]]
  ): IndexedSeq[Sided[Element]] =
    multiSided match
      case MultiSided.Unique(section) =>
        section.content.map(element =>
          Sided.PassThrough(MultiSided.Unique(element))
        )
      case key @ MultiSided.Coincident(leftSection, rightSection) =>
        require(leftSection.size == rightSection.size)
        val leadingBase =
          provenance.leadingBaseByCoincident
            .get(key)
            .flatMap(_.content.headOption)
        val trailingBase =
          provenance.trailingBaseByCoincident
            .get(key)
            .flatMap(_.content.lastOption)
        if leadingBase.isEmpty && trailingBase.isEmpty then
          (leftSection.content `lazyZip` rightSection.content)
            .map((leftElement, rightElement) =>
              Sided.PassThrough(
                MultiSided.Coincident(leftElement, rightElement)
              )
            )
        else
          val size      = leftSection.size
          val lastIndex = size - 1
          (leftSection.content `lazyZip` rightSection.content `lazyZip` (0 until size))
            .map { (leftElement, rightElement, index) =>
              val coincident = MultiSided.Coincident(leftElement, rightElement)
              Ior
                .fromOptions(
                  if index == 0 then leadingBase else None,
                  if index == lastIndex then trailingBase else None
                )
                .fold[Sided[Element]](Sided.PassThrough(coincident))(
                  Sided.Augmented(coincident, _)
                )
            }
        end if
      case MultiSided.Preserved(baseSection, leftSection, rightSection) =>
        require(
          baseSection.size == leftSection.size &&
            baseSection.size == rightSection.size
        )
        (baseSection.content `lazyZip` leftSection.content `lazyZip` rightSection.content)
          .map((baseElement, leftElement, rightElement) =>
            Sided.PassThrough(
              MultiSided.Preserved(baseElement, leftElement, rightElement)
            )
          )
  end expandSection
end Resolution
