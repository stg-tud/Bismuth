package ex2027policies.openTravelPlanner

import channels.crypto.jvm.Ed25519Util
import channels.crypto.{Hash, PublicIdentity}
import com.github.plokhotnyuk.jsoniter_scala.core.{readFromArray, writeToArray}

import java.security.KeyPair
import java.util.Base64

/** Invitation carrying the plan genesis, replica identity, and inviter's address. */
case class SyncInvitation(
    genesis: Hash,
    identityKey: KeyPair,
    inviter: PublicIdentity,
    joinAddress: String
) {
  def encode: String = {
    val base64Encoder = Base64.getEncoder
    val encodedRootOp = base64Encoder.encodeToString(writeToArray(genesis))
    val key           = base64Encoder.encodeToString(Ed25519Util.privateKeyToRawPrivateKeyBytes(identityKey.getPrivate))
    "%s|%s|%s|%s".format(encodedRootOp, key, inviter.id, joinAddress)
  }
}

object SyncInvitation {
  private val base64Decoder = Base64.getDecoder
  private val base64Encoder = Base64.getEncoder

  def createInvite(
      genesis: Hash,
      inviter: PublicIdentity,
      joinAddress: String
  ): (PublicIdentity, SyncInvitation) = {
    val createdPrincipalId = Ed25519Util.generateNewKeyPair
    val publicIdentity     =
      PublicIdentity(Ed25519Util.publicKeyToPublicKeyBytesBase64Encoded(createdPrincipalId.getPublic))
    (publicIdentity, SyncInvitation(genesis, createdPrincipalId, inviter, joinAddress))
  }

  def decode(inviteString: String): SyncInvitation = {
    val parts = inviteString.split('|')
    require(parts.length == 4)
    SyncInvitation(
      readFromArray(base64Decoder.decode(parts(0))),
      Ed25519Util.rawPrivateKeyBytesToKeyPair(base64Decoder.decode(parts(1))),
      PublicIdentity(parts(2)),
      parts(3)
    )
  }
}
