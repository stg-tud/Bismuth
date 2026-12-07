package rdts.time

import rdts.base.{Decompose, Lattice, ReplicaId, Uid}

import scala.annotation.targetName

/** Essentially a more efficient version of a [[Set[Dot] ]].
  * It typically tracks all dots known within some scope.
  *
  * This datastructure is used both for implementation of RDTs,
  * as well as for ensuring causality during replication.
  */
case class Dots(internal: Map[Uid, ArrayRanges]) {

  def isEmpty: Boolean = internal.forall((_, r) => r.isEmpty)

  def nonEmpty: Boolean = !isEmpty

  /** Retrieves the first Dot that is included in this set of dots.
    *
    *  @return the first included Dot.
    *  @throws NoSuchElementException if this collection is empty.
    */
  def head: Dot =
    internal.find(!_._2.isEmpty)
      .map((uid, times) => Dot(uid, times.head))
      .get

  def rangeAt(replicaId: Uid): ArrayRanges = internal.getOrElse(replicaId, ArrayRanges.empty)

  def clockOf(replicaId: Uid): Option[Dot] = max(replicaId)

  def causalPrefix: Dots = Dots(internal.view.mapValues(_.causalPrefix).toMap)

  def clock: VectorClock = VectorClock(internal.view.mapValues(_.next.fold(0L)(_ - 1)).toMap)

  def add(dot: Dot): Dots = add(dot.place, dot.time)

  def add(replicaId: Uid, time: Time): Dots =
    Dots(internal.updated(
      replicaId,
      rangeAt(replicaId).add(time)
    ))

  def nextTime(replicaId: Uid): Time = rangeAt(replicaId).next.getOrElse(0)

  def nextDot(replicaId: Uid): Dot = Dot(replicaId, nextTime(replicaId))

  def nextDot(using replicaId: ReplicaId): Dot = Dot(replicaId.uid, nextTime(replicaId.uid))

  def advanced(replicaId: Uid): Dots = {
    val next = this.nextDot(replicaId)
    this.add(next)
  }

  def diff(other: Dots): Dots = subtract(other)

  def subtract(other: Dots): Dots =
    Dots(
      internal.map { case left @ (id, leftRanges) =>
        other.internal.get(id) match {
          case Some(rightRanges) => id -> (leftRanges `subtract` rightRanges)
          case None              => left
        }
      }.filterNot(_._2.isEmpty)
    )

  def intersect(other: Dots): Dots =
    Dots {
      internal.flatMap { case (id, ranges) =>
        other.internal.get(id) match {
          case Some(otherRanges) =>
            val intersection = ranges `intersect` otherRanges
            if intersection.isEmpty then None
            else Some(id -> intersection)
          case None => None
        }
      }
    }

  def disjunct(other: Dots): Boolean =
      val keys = internal.keySet intersect other.internal.keySet
      keys.forall { k =>
        rangeAt(k) `disjunct` other.rangeAt(k)
      }

  def union(other: Dots): Dots = Dots.lattice.merge(this, other)

  def contains(d: Dot): Boolean = internal.get(d.place).exists(_.contains(d.time))

  def contains(other: Dots): Boolean = other <= this

  def iterator: Iterator[Dot] = internal.iterator.flatMap((k, v) => v.iterator.map(t => Dot(k, t)))

  def toSet: Set[Dot] =
    internal.flatMap((key, tree) => tree.iterator.map(time => Dot(key, time))).toSet

  def size: Long = internal.valuesIterator.map(_.size).sum

  def max(replicaID: Uid): Option[Dot] =
    internal.get(replicaID).flatMap(_.next.map(c => Dot(replicaID, c - 1)))

  @targetName("lessThanEquals")
  def <=(other: Dots): Boolean = internal.forall {
    case (id, leftRange) => leftRange <= other.rangeAt(id)
  }

  def peers: Set[Uid] = internal.keySet
}

object Dots {
  def single(replicaId: Uid, time: Long): Dots = empty.add(replicaId, time)

  val empty: Dots = Dots(Map.empty)

  def single(dot: Dot): Dots = empty.add(dot.place, dot.time)

  given lattice: Lattice[Dots] = Lattice.derived

  given decomposable: Decompose[Dots] = Decompose.derived

  def from(dots: Iterable[Dot]): Dots = Dots(dots.groupBy(_.place).view.mapValues {
    times => ArrayRanges.from(times.view.map(_.time))
  }.toMap)

  given partialOrder: PartialOrdering[Dots] with {
    override def tryCompare(x: Dots, y: Dots): Option[Int] =
        var leftLTE  = true
        var rightLTE = true
        (x.internal.keySet concat y.internal.keySet).forall { k =>
          ArrayRanges.partialOrder.tryCompare(x.rangeAt(k), y.rangeAt(k)) match
              case None =>
                leftLTE = false
                rightLTE = false
              case Some(-1) =>
                rightLTE = false
              case Some(1) =>
                leftLTE = false
              case Some(0) =>
              case Some(_) => throw IllegalStateException("does not happen")
          end match
          leftLTE || rightLTE
        }
        ArrayRanges.leftRightToOrder(leftLTE, rightLTE)

    override def lteq(x: Dots, y: Dots): Boolean = x <= y
  }

  given totalOrder(using uidOrd: Ordering[Uid]): Ordering[Dots] with {
    def compare(x: Dots, y: Dots): Int = {
      val bySize = java.lang.Long.compare(x.size, y.size)
      if bySize != 0 then return bySize
      val keys = (x.internal.keySet ++ y.internal.keySet).toArray.sorted(using uidOrd)
      var i = 0
      while i < keys.length do {
        val c = ArrayRanges.compareCanonical(x.rangeAt(keys(i)), y.rangeAt(keys(i)))
        if c != 0 then return c
        i += 1
      }
      0
    }
  }
}
