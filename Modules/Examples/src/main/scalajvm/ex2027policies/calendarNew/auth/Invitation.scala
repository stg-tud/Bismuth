package ex2027policies.calendarNew.auth

import channels.crypto.PublicIdentity

import java.security.KeyPair

trait Invitation {
  val inviter: PublicIdentity
  val joinAddress: String
  val identityKey: KeyPair

  def encode: String
}

/** An invitation is only a network address. Anyone who receives it can join and edit the plan. */
case class SyncInvitation(host: String, port: Int) {
  def encode: String = s"$host|$port"
}

object SyncInvitation {
  def decode(value: String): SyncInvitation = {
    val parts = value.trim.split("\\|", 2)
    require(parts.length == 2, "Expected an invitation in host|port format")
    val port = parts(1).toInt
    require(port > 0 && port <= 65535, "Invitation contains an invalid port")
    SyncInvitation(parts(0), port)
  }
}
