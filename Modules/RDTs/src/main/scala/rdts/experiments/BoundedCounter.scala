package rdts.experiments

import rdts.base.{Lattice, ReplicaId, Uid}
import rdts.datatypes.{GrowOnlyCounter, PosNegCounter}
import rdts.experiments.BoundedCounter.neutral
import rdts.base.Bottom

case class BoundedCounter(reservations: PosNegCounter, allocations: GrowOnlyCounter, participants: Set[Uid]) {

  type Delta = BoundedCounter

  def current: BoundedCounter = this

  def addParticipants(part: Set[Uid]): Delta = neutral.copy(participants = part)

  def allocated(id: Uid): Int                   = allocations.inner.getOrElse(id, 0)
  def reserved(using replicaId: ReplicaId): Int = reserved(replicaId.uid)
  def reserved(id: Uid): Int                    =
    current.reservations.pos.inner.getOrElse(id, 0) - current.reservations.neg.inner.getOrElse(id, 0)
  def available(id: Uid): Int                    = reserved(id) - allocated(id)
  def available(using replicaId: ReplicaId): Int = available(replicaId.uid)

  def allocate(value: Int)(using replicaId: ReplicaId): Delta =
    if value < 0 || available(replicaId.uid) < value then neutral
    else neutral.copy(allocations = current.allocations.add(value))

  def transfer(amount: Int, target: Uid)(using replicaId: ReplicaId): Delta =
    if amount > available(replicaId.uid) then neutral
    else
        neutral.copy(reservations =
          current.reservations.add(amount)(using target.convert) `merge` current.reservations.add(-amount)
        )

  def rebalance(using replicaId: ReplicaId): Delta = {
    val availableByReplica = current.participants.iterator.map(id => available(id) -> id).toList
    val most               = availableByReplica.max
    val least              = availableByReplica.min
    if most._2 != replicaId.uid then neutral
    else
        val diff: Int = (most._1 - least._1) / 2
        current.transfer(diff, least._2)
  }

  def invariantOk: Unit =
      assert(current.reservations.value == 0, s"incorrect reservations: ${current.reservations.value}")
      assert(
        current.allocations.value <= current.reservations.neg.inner(Uid.predefined("initial-allocation")),
        s"allocation sum ${current.allocations.value} larger than initial reservations ${current.reservations.neg.inner(Uid.predefined("initial-allocation"))}"
      )
}

object BoundedCounter {
  def init(value: Int, replicaID: Uid): BoundedCounter =
      val countervalue = PosNegCounter.zero.add(-value)(using Uid.predefined("initial-allocation").convert)
      val initial      = PosNegCounter.zero.add(value)(using replicaID.convert)
      BoundedCounter(countervalue `merge` initial, GrowOnlyCounter.zero, Set(replicaID))

  private val neutral: BoundedCounter = BoundedCounter(PosNegCounter.zero, GrowOnlyCounter.zero, Set.empty)
  given bottom: Bottom[BoundedCounter] = Bottom.derived

  given lattice: Lattice[BoundedCounter] = Lattice.derived

}
