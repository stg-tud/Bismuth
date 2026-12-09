package ex2027policies.openTravelPlanner

import channels.MessagingIO
import channels.authz.AuthzEvent
import ex2027policies.scoped.{ScopedAuthzProtocol, ScopedAuthorization}
import ex2027policies.scoped.ScopedAuthzProtocol.*
import channels.connection.{Abort, ConnectionDescriptor, NioTCP, NioTcpConnectionDetailsResolver}
import channels.connection.tls.Tls
import channels.crypto.jvm.Ed25519Util
import channels.crypto.{Ed25519PrivateIdentity, Hash, IdentityFactory, PrivateIdentity, PublicIdentity}
import channels.Timers
import rdts.filters.PermissionTree

import java.net.{InetAddress, InetSocketAddress}

/** Scoped, capability-based sync for the terminal travel planner. */
final class ScopedSync(
    private val localIdentity: PrivateIdentity,
    genesis: Hash,
    genesisEvent: Option[AuthzEvent],
    onStateChange: TravelPlan => Unit
) extends TravelPlanSync[TravelPlan] {
  private type Delta = ScopedPlanDelta[TravelPlan]

  private val abort = Abort()
  private val timer = new java.util.Timer(true)
  private val nio   = NioTCP()
  private val tls   = Tls(localIdentity)

  private val io: MessagingIO[ScopedAuthzProtocol[TravelPlan, Delta]] =
    ScopedAuthzProtocol.messagingIO[TravelPlan, Delta](
      localIdentity,
      genesis,
      TravelPlanScopedAuthz.policy,
      onStateChange,
      MessagingIO.Config(
        resolver = NioTcpConnectionDetailsResolver(nio, Some(tls)),
        globalAbort = abort,
        timers = Timers.OnJavaTimer(timer)
      )
    )

  genesisEvent.foreach(io.receiveLocally)

  private val selector = Thread(() => nio.loopSelection(abort))
  selector.setDaemon(true)
  selector.start()
  io.addServerConnection(
    tls.listen(nio.listen(nio.defaultServerSocketChannel(new InetSocketAddress(0))))
  )

  override def connect(encodedInvitation: String): Unit = {
    val invitation = SyncInvitation.decode(encodedInvitation)
    require(invitation.genesis == genesis, "Invitation belongs to a different travel plan")
    require(
      PublicIdentity.fromRawPublicKeyBytes(Ed25519Util.publicKeyToRawPublicKeyBytes(invitation.identityKey.getPublic)) == localIdentity.getPublic,
      "Invitation identity does not match this replica"
    )
    val parts = invitation.joinAddress.split(":")
    require(parts.length == 2, "Invalid invitation address")
    io.addClientConnection(
      tls.connect(nio.connect(nio.defaultSocketChannel(InetSocketAddress(parts(0), parts(1).toInt))))
    )
  }

  override def createInvitation(read: PermissionTree, write: PermissionTree): String = {
    val address = ownJoinAddress
    val (invitee, invitation) = SyncInvitation.createInvite(genesis, localIdentity.getPublic, address)
    grantPermissions(invitee, read, write)
    invitation.encode
  }

  override def connectionInvitationFor(invitee: Ed25519PrivateIdentity): String =
    SyncInvitation(genesis, invitee.identityKey, localIdentity.getPublic, ownJoinAddress).encode

  private def ownJoinAddress: String = {
    val port = io.selfConnectionDescriptors.collectFirst {
      case ConnectionDescriptor.TcpTls(_, port) => port
    }.getOrElse(throw new IllegalStateException("The planner is not listening yet"))
    s"${InetAddress.getLocalHost.getHostAddress}:$port"
  }

  override def availablePermissions: Map[PublicIdentity, (read: PermissionTree, write: PermissionTree)] =
    io.replica.activeCapabilities.map { case (identity, capabilities) =>
      identity -> capabilities.foldLeft((PermissionTree.empty, PermissionTree.empty)) {
        case ((readAcc, writeAcc), (_, capability)) =>
          (readAcc.merge(capability.read), writeAcc.merge(capability.write))
      }
    }

  override def grantPermissions(delegatee: PublicIdentity, read: PermissionTree, write: PermissionTree): Unit = {
    require(write <= read, "Write permissions must also be included in read permissions")
    val capabilities = io.replica.activeCapabilitiesOf(localIdentity.getPublic)
    val availableRead = capabilities.foldLeft(PermissionTree.empty) { case (acc, (_, capability)) =>
      acc.merge(capability.read)
    }
    val availableWrite = capabilities.foldLeft(PermissionTree.empty) { case (acc, (_, capability)) =>
      acc.merge(capability.write)
    }
    require(read <= availableRead, "Requested read permissions exceed the permissions you hold")
    require(write <= availableWrite, "Requested write permissions exceed the permissions you hold")

    val grants = capabilities.toSeq.map { case (capabilityHash, capability) =>
      val childWrite = write.intersect(capability.write)
      val childRead  = read.intersect(capability.read).merge(childWrite)
      (capabilityHash, childRead, childWrite)
    }.filterNot { case (_, childRead, childWrite) =>
      childRead == PermissionTree.empty && childWrite == PermissionTree.empty
    }

    val grantedRead = grants.foldLeft(PermissionTree.empty) { case (acc, (_, childRead, _)) => acc.merge(childRead) }
    val grantedWrite = grants.foldLeft(PermissionTree.empty) { case (acc, (_, _, childWrite)) =>
      acc.merge(childWrite)
    }
    require(read <= grantedRead && write <= grantedWrite, "Requested permissions cannot be delegated")
    grants.foreach { case (capabilityHash, childRead, childWrite) =>
      io.delegate(capabilityHash, delegatee, childRead, childWrite)
    }
  }

  override def currentState: TravelPlan = io.replica.state

  override def mutateState(delta: ScopedPlanDelta[TravelPlan]): Unit = io.mutate(delta)

  override def stop(): Unit = {
    abort.abort()
    timer.cancel()
  }
}

object ScopedSync {
  def createAsRoot(onStateChange: TravelPlan => Unit): (Ed25519PrivateIdentity, ScopedSync) = {
    val identity = IdentityFactory.createNewIdentity
    val genesis  = ScopedAuthorization.createGenesis(identity)
    identity -> ScopedSync(identity, genesis.hash, Some(genesis), onStateChange)
  }

  def createByJoining(encodedInvitation: String, onStateChange: TravelPlan => Unit): (Ed25519PrivateIdentity, ScopedSync) = {
    val invitation = SyncInvitation.decode(encodedInvitation)
    val identity   = IdentityFactory.fromIdentityKey(invitation.identityKey)
    val sync       = ScopedSync(identity, invitation.genesis, None, onStateChange)
    sync.connect(encodedInvitation)
    identity -> sync
  }
}
