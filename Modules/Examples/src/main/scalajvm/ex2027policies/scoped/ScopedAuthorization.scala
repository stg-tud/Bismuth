package ex2027policies.scoped

import channels.broadcast.authz.*

import channels.JsoniterCodecsJvm.ardtEventCodec
import channels.broadcast.authz.ArdtEvent.Payload.{Capability, DeltaCommitment}
import channels.crypto.Commitment.RevealedValue
import channels.crypto.{Hash, PrivateIdentity, PublicIdentity, Signature}
import com.github.plokhotnyuk.jsoniter_scala.core.{JsonValueCodec, readFromArray, writeToArray}
import rdts.base.{Bottom, Lattice}
import rdts.filters.PermissionTree

object ScopedAuthorization {

  def materialize[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
      eventGraph: ArdtEventGraph[Value],
      deltas: Map[Int, (Delta, Array[Byte])],
      policy: ScopedDeltaPolicy[Value, Delta]
  ): Value =
    eventGraph.events.toSeq.sortBy(_._2._2).foldLeft(Bottom[Value].empty) {
      case (state, (eventHash, (event @ ArdtEvent(_: DeltaCommitment, _, _, _, _), index))) =>
        deltas.get(index)
          .map(_._1)
          .filter(delta => mayWriteAssumingCommitmentHolds(eventGraph, eventHash, event, delta, policy))
          .fold(state)(delta => state.merge(policy.stateFromDelta(delta)))
      case (state, _) => state
    }

  /** Checks whether `reader` can read an already stored delta for this event. */
  private[scoped] def mayRead[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
      reader: PublicIdentity,
      eventHash: Hash,
      eventGraph: ArdtEventGraph[Value],
      deltas: Map[Int, (Delta, Array[Byte])],
      policy: ScopedDeltaPolicy[Value, Delta]
  ): Boolean =
    eventGraph.events.get(eventHash) match
        case Some((ArdtEvent(_: DeltaCommitment, _, _, _, _), index)) =>
          deltas.get(index).exists((delta, _) =>
            mayReadAssumingCommitmentHolds(reader, eventHash, delta, eventGraph, policy)
          )
        case _ => false

  /** Checks the commitment before decoding and checking a revealed delta. */
  private[scoped] def mayRead[Value: {Lattice, Bottom}, Delta: {JsonValueCodec}](
      reader: PublicIdentity,
      eventHash: Hash,
      value: RevealedValue,
      eventGraph: ArdtEventGraph[Value],
      policy: ScopedDeltaPolicy[Value, Delta]
  ): Boolean =
    eventGraph.events.get(eventHash) match
        case Some((ArdtEvent(DeltaCommitment(commitment), author, _, _, _), _)) =>
          if value.commitment(author.id) != commitment then false
          else mayReadAssumingCommitmentHolds(reader, eventHash, readFromArray[Delta](value.value), eventGraph, policy)
        case _ => false

  /** Assumes the delta value matches the signed commitment. */
  private[scoped] def mayReadAssumingCommitmentHolds[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
      reader: PublicIdentity,
      eventHash: Hash,
      delta: Delta,
      eventGraph: ArdtEventGraph[Value],
      policy: ScopedDeltaPolicy[Value, Delta]
  ): Boolean =
    if !eventGraph.events.contains(eventHash) || !policy.isWellScoped(delta) then false
    else {
      val required = policy.permissionScope(delta)
      eventGraph.capabilities(reader).exists { case (capabilityHash, capability) =>
        required <= capability.read &&
        eventGraph.revocations(capabilityHash).forall(revocation => !eventGraph.causallyBefore(revocation, eventHash))
      }
    }

  /** Checks the commitment before decoding and checking a revealed delta's authorizing capability. */
  private[scoped] def mayWrite[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
      eventGraph: ArdtEventGraph[Value],
      eventHash: Hash,
      value: RevealedValue,
      policy: ScopedDeltaPolicy[Value, Delta]
  ): Boolean =
    eventGraph.events.get(eventHash) match
        case Some((event @ ArdtEvent(DeltaCommitment(commitment), author, _, _, _), _)) =>
          if value.commitment(author.id) != commitment then false
          else
              mayWriteAssumingCommitmentHolds(
                eventGraph,
                eventHash,
                event,
                readFromArray[Delta](value.value),
                policy
              )
        case _ => false

  /** Assumes the delta value matches the signed commitment. */
  private[scoped] def mayWriteAssumingCommitmentHolds[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
      eventGraph: ArdtEventGraph[Value],
      eventHash: Hash,
      event: ArdtEvent,
      delta: Delta,
      policy: ScopedDeltaPolicy[Value, Delta]
  ): Boolean =
    if !policy.isWellScoped(delta) || !eventGraph.events.contains(eventHash) then false
    else
        val required = policy.permissionScope(delta)
        eventGraph.events.get(event.authorization).exists {
          case (ArdtEvent(Capability(holder, _, write), _, _, _, _), _) =>
            holder == event.author && required <= write &&
            eventGraph.revocations(event.authorization).forall(revocation =>
              eventGraph.causallyBefore(eventHash, revocation)
            )
          case _ => false
        }

  /** Creates signed root capability event, with unrestricted read/write scope. */
  def createGenesis(rootIdentity: PrivateIdentity): ArdtEvent = {
    val genesisEvent = ArdtEvent(
      Capability(rootIdentity.getPublic, PermissionTree.allow, PermissionTree.allow),
      rootIdentity.getPublic,
      Set.empty,
      Signature.allZeroSignature,
      Hash.allZeroHash
    )
    val encoded   = writeToArray(genesisEvent)
    val signature = Signature.compute(encoded, rootIdentity.identityKey.getPrivate)
    genesisEvent.copy(signature = signature)
  }
}
