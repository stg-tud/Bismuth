package ex2027policies.scoped

import channels.broadcast.authz.*

import channels.JsoniterCodecsJvm.ardtEventCodec
import channels.broadcast.Routing.{Effect, Step, Timer}
import channels.broadcast.authz.ArdtEvent.Payload.{Capability, DeltaCommitment, Revocation}
import channels.connection.Peer
import channels.crypto.Commitment.RevealedValue
import channels.crypto.{Commitment, Hash, PrivateIdentity, PublicIdentity, Signature}
import com.github.plokhotnyuk.jsoniter_scala.core.{JsonValueCodec, readFromArray, writeToArray}
import rdts.base.{Bottom, Lattice, Uid}
import rdts.filters.PermissionTree

import scala.annotation.tailrec
import scala.util.Try

object ScopedAuthzReplica {

  /** Creates a replica that learns the signed genesis event from its peers. */
  def initial[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
      self: PublicIdentity,
      genesis: Hash,
      policy: ScopedDeltaPolicy[Value, Delta]
  ): ScopedAuthzReplica[Value, Delta] =
    ScopedAuthzReplica(
      self,
      policy,
      ArdtEventGraph[Value](genesis),
      deltas = Map.empty, // TODO
      state = Bottom[Value].empty,
      waitingEvents = Map.empty,
      waitingDeltas = Map.empty,
      missing = Set.empty,
      knowledgeable = Vector.empty,
      peers = Set.empty,
      repairScheduled = false,
      // TODO
      snapshot = None,
    )

  def identityOf(peer: Peer): Option[PublicIdentity] = peer match
      case Peer.Authenticated(uid) => Some(PublicIdentity(Uid.unwrap(uid)))
      case Peer.Claimed(_)         => None

  // TODO
  final case class Snapshot[Value](version: Int, state: Value)

  final private case class ScopedEventOutcome(
      added: Option[Hash] = None,
      missing: Set[Hash] = Set.empty,
      changed: Boolean = false
  )

  final private[scoped] case class ScopedChanges[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
      replica: ScopedAuthzReplica[Value, Delta],
      changed: Boolean = false
  ) {
    def withReplica(next: ScopedAuthzReplica[Value, Delta], changedNow: Boolean): ScopedChanges[Value, Delta] =
      ScopedChanges(next, changed || changedNow)
    def result: Step[ScopedAuthzReplica[Value, Delta], AuthzMessage, Value] =
      Step(replica, if changed then List(Effect.Deliver(replica.state)) else Nil)
  }
}

/** Immutable capability graph, accepted scoped deltas, and anti-entropy state. */
final case class ScopedAuthzReplica[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
    self: PublicIdentity,
    policy: ScopedDeltaPolicy[Value, Delta],
    // records who made each event and which earlier events it follows
    eventGraph: ArdtEventGraph[Value],
    // TODO: actual edits replica has accepted, stored by their event number, along with proof that each edit matches its signed commitment. The replica uses these edits to build the current state.
    deltas: Map[Int, (Delta, Array[Byte])],
    // final look after accepted edits
    state: Value,
    // signed history entries that arrived before some earlier entries they depend on; they wait here until those earlier entries arrive
    waitingEvents: Map[Hash, Array[Byte]],
    // edit that arrived before the matching history entry; they wait here until replica learns the event that committed to that edit
    waitingDeltas: Map[Hash, RevealedValue],
    // fingerprints of earlier history entries replica knows about but hasn’t received yet
    missing: Set[Hash],
    // peers that may have some of the missing history
    knowledgeable: Vector[Peer],
    // other replicas currently connected to this one
    peers: Set[Peer],
    // reminder that a repair attempt is already scheduled => prevents the replica from scheduling the same repair timer over and over.
    repairScheduled: Boolean,
    // Saved state at an event-index boundary, used to speed up rebuilding after revocations.
    snapshot: Option[ScopedAuthzReplica.Snapshot[Value]],
) {
  import ScopedAuthzReplica.*

  type Result = Step[ScopedAuthzReplica[Value, Delta], AuthzMessage, Value]

  def heads: Set[Hash] = eventGraph.heads

  def delta(eventHash: Hash): Option[Delta] =
    eventGraph.events.get(eventHash).flatMap { case (_, index) => deltas.get(index).map(_._1) }

  def activeCapabilities: Map[PublicIdentity, Set[(Hash, Capability)]] = eventGraph.activeCapabilities

  def activeCapabilitiesOf(identity: PublicIdentity): Set[(Hash, Capability)] =
    eventGraph.activeCapabilitiesOf(identity)

  def containsEvent(eventHash: Hash): Boolean = eventGraph.events.contains(eventHash)

  def deltasWithoutValue: Set[Hash] = eventGraph.events.iterator.collect {
    case (hash, (ArdtEvent(DeltaCommitment(_), _, _, _, _), index))
        if !deltas.contains(index) && !waitingDeltas.contains(hash) => hash
  }.toSet

  def deltaValue(eventHash: Hash): Option[RevealedValue] =
    eventGraph.events.get(eventHash).flatMap((_, index) => deltas.get(index)).map { case (delta, witness) =>
      RevealedValue(writeToArray(delta), witness)
    }

  def createSnapshot: ScopedAuthzReplica[Value, Delta] =
    copy(snapshot = Some(ScopedAuthzReplica.Snapshot(eventGraph.nextEventIndex - 1, state)))

  // ------------------------------------------------------------------------------------------------
  // TODO: direct input, e.g., for trusted events, replay, and tests
  // ------------------------------------------------------------------------------------------------

  // ------------------------------------------------------------------------------------------------
  // network
  // ------------------------------------------------------------------------------------------------

  def addPeer(peer: Peer): Result = identityOf(peer) match
      case None           => Step(this, Nil)
      case Some(identity) =>
        val next    = copy(peers = peers + peer)
        val effects =
          if heads.isEmpty then List(Effect.Send(List(peer), AuthzMessage.Bootstrap))
          else eventsWithDeltas(heads, peer, identity) ++ requestDeltas(List(peer))
        Step(next, effects)

  def removePeer(peer: Peer): Result =
    Step(copy(peers = peers - peer, knowledgeable = knowledgeable.filterNot(_ == peer)), Nil)

  def handleMessage(from: Peer, message: AuthzMessage): Result = identityOf(from) match
      case None           => Step(this, Nil)
      case Some(identity) =>
        message match
            case AuthzMessage.Events(events) =>
              val capabilitiesBefore     = eventGraph.capabilities(self).map(_._1)
              val (received, missingNow) = events.foldLeft((ScopedChanges(this), Set.empty[Hash])) {
                case ((changes, absent), encoded) =>
                  val (next, outcome) = changes.replica.receiveEncodedEvent(encoded)
                  (changes.withReplica(next, outcome.changed), absent ++ outcome.missing)
              }
              val base        = received.replica
              val withMissing =
                if missingNow.isEmpty then base
                else
                    base.copy(
                      missing = base.missing ++ missingNow.filterNot(base.eventGraph.events.contains),
                      knowledgeable =
                        if base.knowledgeable.contains(from) then base.knowledgeable else base.knowledgeable :+ from
                    )
              val step = withMissing.retryWaiting(received.copy(replica = withMissing)).result.scheduleRepairIfNeeded
              if step.state.eventGraph.capabilities(self).forall((hash, _) => capabilitiesBefore.contains(hash)) then
                  step
              else step.copy(events = step.events ++ step.state.requestDeltas(step.state.peers.toList))

            case AuthzMessage.Deltas(values) =>
              values.foldLeft(ScopedChanges(this)) { (changes, value) =>
                val (next, changed) = changes.replica.receiveNetworkDelta(value.event, value.value)
                changes.withReplica(next, changed)
              }.result

            case AuthzMessage.Request(hashes) =>
              Step(this, eventsWithDeltas(hashes.filter(eventGraph.events.contains), from, identity))

            case AuthzMessage.RequestDeltas(hashes) =>
              Step(this, deltasFor(hashes.filter(eventGraph.events.contains).toList, from))

            case AuthzMessage.Bootstrap =>
              Step(this, eventsWithDeltas(eventGraph.events.keySet, from, identity))

  def timerFired(timer: Timer): Result = timer match
      case Timer.Repair =>
        val ready = copy(repairScheduled = false, knowledgeable = knowledgeable.filter(peers.contains))
        ready.knowledgeable match
            case ask +: others if ready.missing.nonEmpty =>
              Step(
                ready.copy(knowledgeable = others :+ ask),
                List(Effect.Send(List(ask), AuthzMessage.Request(ready.missing)))
              ).scheduleRepairIfNeeded
            case _ => Step(ready, Nil)

  // ------------------------------------------------------------------------------------------------
  // local operations
  // ------------------------------------------------------------------------------------------------

  /** Writes a scoped delta using any active capability that grants its scope. */
  def write(identity: PrivateIdentity, delta: Delta): Result = {
    require(policy.isWellScoped(delta), s"Delta does not match its scope: $delta")
    val required = policy.permissionScope(delta)
    eventGraph.activeCapabilitiesOf(identity.getPublic).find((_, capability) => required <= capability.write) match
        case Some((capability, _)) => write(identity, delta, capability)
        case None                  => throw IllegalArgumentException(s"Insufficient scoped permissions: $required")
  }

  def write(identity: PrivateIdentity, delta: Delta, capabilityHash: Hash): Result = {
    require(policy.isWellScoped(delta), s"Delta does not match its scope: $delta")
    val required = policy.permissionScope(delta)
    require(eventGraph.revocations(capabilityHash).isEmpty, "The capability has been revoked")
    require(
      eventGraph.events.get(capabilityHash).exists {
        case (ArdtEvent(Capability(holder, _, write), _, _, _, _), _) =>
          holder == identity.getPublic && required <= write
        case _ => false
      },
      "The capability does not grant write access to this scope"
    )

    val revealed = Commitment.commit(identity.getPublic.id, writeToArray(delta))
    val encoded  = writeToArray(createSignedEvent(
      identity,
      DeltaCommitment(revealed.commitment(identity.getPublic.id)),
      capabilityHash,
      heads
    ))
    val (withEvent, outcome) = receiveEventChecked(encoded)
    require(outcome.added.nonEmpty, s"Local event was not accepted: $outcome")
    val eventHash = outcome.added.get
    val next      = withEvent.storeDelta(eventHash, delta, revealed.witness)
    Step(
      next,
      next.disseminate(List(encoded)) ++ next.peers.toList.flatMap(peer => next.deltasFor(List(eventHash), peer)) :+
      Effect.Deliver(next.state)
    )
  }

  def delegate(
      identity: PrivateIdentity,
      usedCapability: Hash,
      delegatee: PublicIdentity,
      read: PermissionTree,
      write: PermissionTree
  ): Result = {
    require(write <= read)
    eventGraph.events.get(usedCapability) match
        case Some((ArdtEvent(Capability(holder, readLimit, writeLimit), _, _, _, _), _)) =>
          require(holder == identity.getPublic)
          require(read <= readLimit && write <= writeLimit)
          require(eventGraph.revocations(usedCapability).isEmpty)
          localEvent(identity, Capability(delegatee, read, write), usedCapability)
        case _ => throw IllegalArgumentException("Referenced capability event is not a capability")
  }

  def revoke(identity: PrivateIdentity, revokedCapability: Hash): Result = {
    @tailrec
    def authorizationFor(authEvent: Hash): Option[Hash] =
      if authEvent == Hash.allZeroHash then None
      else
          eventGraph.events(authEvent)._1 match
              case ArdtEvent(Capability(holder, _, _), _, _, _, _) if holder == identity.getPublic => Some(authEvent)
              case ArdtEvent(_, _, _, _, parent) => authorizationFor(parent)

    authorizationFor(revokedCapability) match
        case Some(authorization) => localEvent(identity, Revocation(revokedCapability), authorization)
        case None                =>
          throw IllegalStateException("No capability in authorization chain found to perform revocation")
  }

  def receiveLocally(event: ArdtEvent): Result = {
    val (next, outcome) = receiveEventChecked(writeToArray(event))
    require(outcome.missing.isEmpty, s"missing predecessors: ${outcome.missing}")
    Step(next, if outcome.changed then List(Effect.Deliver(next.state)) else Nil)
  }

  // ------------------------------------------------------------------------------------------------
  // helpers
  // ------------------------------------------------------------------------------------------------

  private def localEvent(identity: PrivateIdentity, payload: ArdtEvent.Payload, authorization: Hash): Result = {
    val encoded         = writeToArray(createSignedEvent(identity, payload, authorization, heads))
    val (next, outcome) = receiveEventChecked(encoded)
    require(outcome.added.nonEmpty, s"local event was not accepted: $outcome")
    Step(next, next.disseminate(List(encoded)) ++ Option.when(outcome.changed)(Effect.Deliver(next.state)))
  }

  private def createSignedEvent(
      identity: PrivateIdentity,
      payload: ArdtEvent.Payload,
      capability: Hash,
      parents: Set[Hash]
  ): ArdtEvent = {
    val unsigned = ArdtEvent(payload, identity.getPublic, parents, Signature.allZeroSignature, capability)
    unsigned.copy(signature = Signature.compute(writeToArray(unsigned), identity.identityKey.getPrivate))
  }

  private def disseminate(events: List[Array[Byte]]): List[Effect[AuthzMessage, Nothing]] =
    if peers.isEmpty || events.isEmpty then Nil
    else List(Effect.Send(peers.toList, AuthzMessage.Events(events)))

  private def eventsWithDeltas(
      hashes: Set[Hash],
      peer: Peer,
      identity: PublicIdentity
  ): List[Effect[AuthzMessage, Nothing]] = {
    val ordered = hashes.toList.sortBy(eventGraph.events(_)._2)
    if ordered.isEmpty then Nil
    else
        Effect.Send(List(peer), AuthzMessage.Events(ordered.map(h => writeToArray(eventGraph.events(h)._1))))
        :: deltasFor(ordered, peer)
  }

  private def requestDeltas(peers: List[Peer]): List[Effect[AuthzMessage, Nothing]] = {
    val wanted = deltasWithoutValue
    if wanted.isEmpty || peers.isEmpty then Nil else List(Effect.Send(peers, AuthzMessage.RequestDeltas(wanted)))
  }

  private def deltasFor(hashes: List[Hash], peer: Peer): List[Effect[AuthzMessage, Nothing]] =
    identityOf(peer).toList.flatMap { reader =>
      val readable = hashes.flatMap { hash =>
        eventGraph.events.get(hash).flatMap { case (event, index) =>
          deltas.get(index).collect {
            case (delta, witness)
                if ScopedAuthorization.mayReadAssumingCommitmentHolds(
                  reader,
                  hash,
                  delta,
                  eventGraph,
                  policy
                ) =>
              AuthzMessage.DeltaValue(hash, RevealedValue(writeToArray(delta), witness))
          }
        }
      }
      Option.when(readable.nonEmpty)(Effect.Send(List(peer), AuthzMessage.Deltas(readable)))
    }

  private def receiveEncodedEvent(encoded: Array[Byte]): (ScopedAuthzReplica[Value, Delta], ScopedEventOutcome) =
    Try(receiveEventChecked(encoded)).getOrElse((this, ScopedEventOutcome()))

  private def receiveEventChecked(encoded: Array[Byte]): (ScopedAuthzReplica[Value, Delta], ScopedEventOutcome) =
    eventGraph.receive(encoded) match
        case Left(missingPredecessors) =>
          val hash = Hash.compute(encoded)
          (
            copy(waitingEvents = waitingEvents.updated(hash, encoded)),
            ScopedEventOutcome(missing = missingPredecessors)
          )
        case Right(graph) if graph eq eventGraph => (this, ScopedEventOutcome())
        case Right(graph)                        =>
          val hash     = Hash.compute(encoded)
          val accepted = copy(eventGraph = graph, missing = missing - hash, waitingEvents = waitingEvents - hash)
          val (afterRevocation, invalidated) = graph.events(hash)._1.payload match
              case Revocation(_) if graph.heads.size > 1 => accepted.invalidateDeltas(hash)
              case _                                     => (accepted, false)
          val (afterDelta, applied) = afterRevocation.waitingDeltas.get(hash) match
              case Some(value) =>
                afterRevocation.copy(waitingDeltas =
                  afterRevocation.waitingDeltas - hash
                ).receiveNetworkDelta(hash, value)
              case None => (afterRevocation, false)
          (afterDelta, ScopedEventOutcome(added = Some(hash), changed = invalidated || applied))

  @tailrec
  private def retryWaiting(changes: ScopedChanges[Value, Delta]): ScopedChanges[Value, Delta] = {
    val (next, anyAdded) = changes.replica.waitingEvents.values.foldLeft((changes, false)) {
      case ((acc, anyAdded), encoded) =>
        val (replica, outcome) = acc.replica.receiveEncodedEvent(encoded)
        (acc.withReplica(replica, outcome.changed), anyAdded || outcome.added.nonEmpty)
    }
    if anyAdded then next.replica.retryWaiting(next) else next
  }

  private def invalidateDeltas(revocation: Hash): (ScopedAuthzReplica[Value, Delta], Boolean) = {
    val invalidated = eventGraph.deltasInvalidatedBy(revocation).filter(deltas.contains).toSet
    if invalidated.isEmpty then (this, false)
    else {
      val keptSnapshot = snapshot.filterNot(s => invalidated.exists(_ <= s.version))
      val next         = copy(deltas = deltas -- invalidated, snapshot = keptSnapshot)
      (next.copy(state = next.rematerialized), true)
    }
  }

  /** Rebuilds from a valid snapshot and applies accepted deltas after its event-index boundary. */
  private def rematerialized: Value = snapshot match
      case None        => ScopedAuthorization.materialize(eventGraph, deltas, policy)
      case Some(saved) =>
        val toVisit = scala.collection.mutable.Queue.from(eventGraph.heads)
        val visited = scala.collection.mutable.Set.from(eventGraph.heads)
        var result  = saved.state
        while toVisit.nonEmpty do {
          val (event, index) = eventGraph.events(toVisit.dequeue())
          if index > saved.version then {
            deltas.get(index).foreach { case (delta, _) => result = result.merge(policy.stateFromDelta(delta)) }
            val parents = event.parents.diff(visited)
            toVisit.enqueueAll(parents)
            visited.addAll(parents)
          }
        }
        result

  private def receiveNetworkDelta(eventHash: Hash, value: RevealedValue): (ScopedAuthzReplica[Value, Delta], Boolean) =
    if !eventGraph.events.contains(eventHash) then
        (copy(waitingDeltas = waitingDeltas.updated(eventHash, value)), false)
    else Try(receiveDeltaChecked(eventHash, value)).getOrElse((this, false))

  private def receiveDeltaChecked(
      eventHash: Hash,
      value: RevealedValue
  ): (ScopedAuthzReplica[Value, Delta], Boolean) = {
    val (event, index) = eventGraph.events(eventHash)
    if deltas.contains(index) then (this, false)
    else {
      val commitment = value.commitment(event.author.id)
      require(
        event.payload == DeltaCommitment(commitment),
        "commitment does not hold"
      )
      val delta = readFromArray[Delta](value.value)
      require(
        ScopedAuthorization.mayReadAssumingCommitmentHolds(self, eventHash, delta, eventGraph, policy),
        "may not read"
      )
      require(
        ScopedAuthorization.mayWriteAssumingCommitmentHolds(eventGraph, eventHash, event, delta, policy),
        "may not write"
      )
      (storeDelta(eventHash, delta, value.witness), true)
    }
  }

  private def storeDelta(eventHash: Hash, delta: Delta, witness: Array[Byte]): ScopedAuthzReplica[Value, Delta] = {
    val index = eventGraph.events(eventHash)._2
    copy(
      deltas = deltas.updated(index, delta -> witness),
      state = state.merge(policy.stateFromDelta(delta)),
      snapshot = snapshot.map { saved =>
        if index <= saved.version then
            saved.copy(state = saved.state.merge(policy.stateFromDelta(delta)))
        else saved
      }
    )
  }

  extension (step: Result)
      private def scheduleRepairIfNeeded: Result =
          val replica = step.state
          if replica.repairScheduled || replica.missing.isEmpty then step
          else Step(replica.copy(repairScheduled = true), step.events :+ Effect.StartTimer(Timer.Repair))
}
