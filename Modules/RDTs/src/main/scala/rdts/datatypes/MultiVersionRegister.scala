package rdts.datatypes

import rdts.base.*
import rdts.time.{Dot, Dots}

/** An MultiVersionRegister (Multi-Value Register) is a Delta CRDT modeling a register.
  *
  * In the absence of concurrent writes, the MultiVersionRegister is either empty or holds one value.
  * When multiple values are written concurrently, reading the MultiVersionRegister returns a set holding all these values.
  */
case class MultiVersionRegister[A](repr: Map[Dot, A], removed: Dots) {

  def read: Set[A] = compact.repr.values.toSet

  def compact: MultiVersionRegister[A] = MultiVersionRegister(repr.filter((d, _) => !removed.contains(d)), removed)

  def write(v: A)(using replicaId: ReplicaId): MultiVersionRegister[A] = {

    val containedDots = Dots.from(repr.keys)
    val nextDot       = removed.union(containedDots).nextDot(replicaId.uid)

    MultiVersionRegister(
      Map.empty.updated(nextDot, v),
      containedDots
    )
  }

  def writeConcurrent(v: A)(using replicaId: ReplicaId): MultiVersionRegister[A] = {

    val nextDot = removed.union(Dots.from(repr.keys)).nextDot(replicaId.uid)

    MultiVersionRegister(
      Map.empty.updated(nextDot, v),
      removed
    )
  }

  def clear(): MultiVersionRegister[A] =
    MultiVersionRegister(
      Map.empty,
      Dots.from(repr.keySet)
    )

  def observed: Dots = repr.foldLeft(removed)((dots, entry) => dots.add(entry._1))
}

object MultiVersionRegister {

  def of[A](a: A)(using ReplicaId): MultiVersionRegister[A] = empty.write(a)

  given bottomInstance[A]: Bottom[MultiVersionRegister[A]] = Bottom.derived
  def empty[A]: MultiVersionRegister[A]                    = Bottom.empty

  given decomposeInstance[A]: Decompose[MultiVersionRegister[A]] = {
    given Decompose[A] = Decompose.atomic
    Decompose.derived
  }

  given lattice[A]: Lattice[MultiVersionRegister[A]] =
      given Lattice[A] = Lattice.assertEquals
      val decorated    = Lattice.derived[MultiVersionRegister[A]]
      DecoratedLattice.filter(decorated) { (base, other) =>
        base.copy(repr = base.repr.filter((k, _) => !other.removed.contains(k)))
      }

  /** The buffered delta is redundant if it happened before the delta
    * -> the key/dot of the write operation in the buffered delta is removed by the delta
    */
  given redundancy[A]: Redundancy[MultiVersionRegister[A]] = (delta, bufferedDelta) =>
    delta.removed.contains(bufferedDelta.observed)

}
