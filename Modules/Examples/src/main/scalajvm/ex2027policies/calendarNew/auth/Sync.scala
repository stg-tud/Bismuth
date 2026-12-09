package ex2027policies.calendarNew.auth

import ex2027policies.scoped.ScopedAuthzProtocol
import channels.{MessagingIO, Timers}
import channels.connection.{Abort, NioTCP, NioTcpConnectionDetailsResolver}
import channels.connection.tls.Tls
import channels.crypto.{Hash, PrivateIdentity}
import ex2027policies.calendarNew.auth.SyncInvitation
import rdts.base.{Bottom, Lattice}
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec

trait Sync[State] {
  def connect(invitation: String): Unit
  def createInvitation: String
  def currentState: State
  def mutateState(mutator: State => State): Unit
//  available permissions & grantPermissions
  def start(): Unit
  def stop(): Unit
}

// change to class when implementing methods
trait SyncImpl[State: {Bottom, Lattice, JsonValueCodec}](
    private val localIdentity: PrivateIdentity,
    genesis: Hash,
    onStateChange: State => Unit,
) extends Sync[State] {

  /* values needed for Messaging IO */
  private val nio   = NioTCP()
  private val tls   = Tls(localIdentity)
  private val abort = Abort()
  private val timer = java.util.Timer(true)
  /* messaging and replicaiton layer */
//  private val io: MessagingIO[ScopedAuthzProtocol[State]] = ScopedAuthzProtocol.messagingIO[State](
//    localIdentity,
//    genesis,
//    onStateChange,
//    MessagingIO.Config(
//      resolver = NioTcpConnectionDetailsResolver(nio, Some(tls)),
//      globalAbort = abort,
//      timers = Timers.OnJavaTimer(timer),
//    )
//  )

  override def connect(invitation: String): Unit = {
    val address = SyncInvitation.decode(invitation)

  }
}
