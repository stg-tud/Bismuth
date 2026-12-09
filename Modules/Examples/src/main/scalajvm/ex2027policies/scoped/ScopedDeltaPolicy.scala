package ex2027policies.scoped

import channels.broadcast.authz.*

import rdts.filters.PermissionTree

/** Application rules for checking that a typed delta matches the scope it claims. */
trait ScopedDeltaPolicy[State, Delta] {
  def permissionScope(delta: Delta): PermissionTree
  def stateFromDelta(delta: Delta): State
  def isWellScoped(delta: Delta): Boolean
}
