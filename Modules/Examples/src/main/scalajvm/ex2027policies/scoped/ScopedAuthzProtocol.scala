package ex2027policies.scoped

import channels.authz.{AuthzEvent, AuthzEventGraph}
import channels.crypto.Ed25519.given

import channels.MessagingIO
import channels.routing.Routing
import channels.routing.Routing.Timer
import channels.connection.{Peer, PeerConnectInfo}
import channels.crypto.{Hash, PrivateIdentity, PublicIdentity}
import channels.overlay.FullMeshOverlay
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import rdts.base.{Bottom, Lattice, ReplicaId, Uid}
import rdts.filters.PermissionTree

// Delta = update, Value = whole (travel plan/calendar/...)
final class ScopedAuthzProtocol[Value: {Lattice, Bottom}, Delta: JsonValueCodec](val identity: PrivateIdentity)
    extends Routing {
  type State = ScopedAuthzReplica[Value, Delta]
  type Msg   = ScopedAuthzMessage
  type Out   = Value

  def addPeer(state: State, peer: Peer): state.Result                              = state.addPeer(peer)
  def removePeer(state: State, peer: Peer): state.Result                           = state.removePeer(peer)
  def handleMessage(state: State, from: Peer, message: ScopedAuthzMessage): state.Result = state.handleMessage(from, message)
  def timerFired(state: State, timer: Timer): state.Result                         = state.timerFired(timer)
}

object ScopedAuthzProtocol {

  def messagingIO[Value: {Lattice, Bottom}, Delta: JsonValueCodec](
      identity: PrivateIdentity,
      genesis: Hash,
      policy: ScopedDeltaPolicy[Value, Delta],
      onStateChange: Value => Unit,
      config: MessagingIO.Config = MessagingIO.Config(),
  ): MessagingIO[ScopedAuthzProtocol[Value, Delta]] = {
    val uid       = Uid(identity.getPublic.id)
    val withOwnId = config.copy(overlay =
      config.overlay.orElse(Some(FullMeshOverlay(PeerConnectInfo(Peer.Authenticated(uid), Set.empty))))
    )
    new MessagingIO[ScopedAuthzProtocol[Value, Delta]](using
      ScopedAuthzProtocol[Value, Delta](identity),
      ScopedAuthzMessage.codec
    )(
      ReplicaId.predefined(identity.getPublic.id),
      ScopedAuthzReplica.initial[Value, Delta](identity.getPublic, genesis, policy),
      onStateChange,
      withOwnId,
    )
  }

  extension [Value: {Lattice, Bottom}, Delta: JsonValueCodec](io: MessagingIO[ScopedAuthzProtocol[Value, Delta]]) {
    private def localIdentity: PrivateIdentity = io.protocol.identity

    def replica: ScopedAuthzReplica[Value, Delta]    = io.state
    def receiveLocally(event: AuthzEvent): Unit       = io.update(_.receiveLocally(event))
    def mutate(delta: Delta): Unit                   = io.update(_.write(localIdentity, delta))
    def mutate(delta: Delta, capability: Hash): Unit = io.update(_.write(localIdentity, delta, capability))

    def delegate(usedCapability: Hash, delegatee: PublicIdentity, read: PermissionTree, write: PermissionTree): Unit =
      io.update(_.delegate(localIdentity, usedCapability, delegatee, read, write))

    def revoke(revokedCapability: Hash): Unit = io.update(_.revoke(localIdentity, revokedCapability))
  }
}
