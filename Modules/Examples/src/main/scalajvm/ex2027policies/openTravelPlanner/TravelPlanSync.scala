package ex2027policies.openTravelPlanner

import channels.crypto.{Ed25519PrivateIdentity, PublicIdentity}
import rdts.filters.PermissionTree

trait TravelPlanSync[State] {
  def connect(invitation: String): Unit
  def createInvitation(read: PermissionTree, write: PermissionTree): String
  def connectionInvitationFor(invitee: Ed25519PrivateIdentity): String
  def currentState: State
  def mutateState(delta: ScopedPlanDelta[State]): Unit
  def availablePermissions: Map[PublicIdentity, (read: PermissionTree, write: PermissionTree)]
  def grantPermissions(delegatee: PublicIdentity, read: PermissionTree, write: PermissionTree): Unit
  def stop(): Unit
}
