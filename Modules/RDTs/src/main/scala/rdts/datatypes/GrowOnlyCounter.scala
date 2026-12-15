package rdts.datatypes

import rdts.base.*

case class GrowOnlyCounter(inner: Map[Uid, Int] = Map.empty) {
  lazy val value: Int = inner.valuesIterator.sum

  def inc()(using ReplicaId): GrowOnlyCounter                       = add(1)
  def add(amount: Int)(using replicaId: ReplicaId): GrowOnlyCounter =
      require(amount >= 0, "may not decrease counter")
      // `Map.empty.updated` instead of `Map(k -> v)`, which goes through varargs and a builder
      GrowOnlyCounter(Map.empty.updated(replicaId.uid, inner.getOrElse(replicaId.uid, 0) + amount))
}

/** A GCounter is a Delta CRDT modeling an increment-only counter. */
object GrowOnlyCounter {
  val zero: GrowOnlyCounter = GrowOnlyCounter(Map.empty)

  given bottom: Bottom[GrowOnlyCounter] = Bottom.provide(zero)

  given lattice: Lattice[GrowOnlyCounter] =
      given Lattice[Int] = math.max
      Lattice.derived

  given decompose: Decompose[GrowOnlyCounter] =
      given Decompose[Int] = Decompose.atomic
      Decompose.derived
}
