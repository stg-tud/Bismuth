package ex2027policies.openTravelPlanner

import ex2027policies.scoped.ScopedDeltaPolicy
import PlanScope.*
import TravelPlan.{*, given}
import rdts.datatypes.LastWriterWins
import rdts.filters.PermissionTree

object TravelPlanScopedAuthz {
  given policy: ScopedDeltaPolicy[TravelPlan, ScopedPlanDelta[TravelPlan]] with {
    def permissionScope(scoped: ScopedPlanDelta[TravelPlan]): PermissionTree = scoped.scope match {
      case Snapshot                     => PermissionTree.empty
      case Title                        => PermissionTree.fromPath("title")
      case BucketListEntry(id)          => PermissionTree.fromPath(s"bucketList.inner.$id")
      case BucketListRemoval            => PermissionTree.fromPath("bucketList.removed")
      case Expense(id)                  => PermissionTree.fromPath(s"expenses.inner.$id")
      case ExpenseRemoval               => PermissionTree.fromPath("expenses.removed")
      case ExpenseValueField(id, field) =>
        val suffix = field match {
          case ExpenseField.Description => "description"
          case ExpenseField.Amount      => "amount"
          case ExpenseField.Comment     => "comment"
        }
        PermissionTree.fromPath(s"expenses.inner.$id.value.$suffix")
    }

    def stateFromDelta(scoped: ScopedPlanDelta[TravelPlan]): TravelPlan = scoped.delta

    def isWellScoped(scoped: ScopedPlanDelta[TravelPlan]): Boolean = {
      val delta = scoped.delta
      val empty = TravelPlan.empty
      scoped.scope match {
        case Snapshot => false
        case Title    =>
          delta.bucketList == empty.bucketList && delta.expenses == empty.expenses
        case BucketListEntry(id) =>
          delta.title == empty.title && delta.expenses == empty.expenses &&
          delta.bucketList.removed.isEmpty && delta.bucketList.keySet.subsetOf(Set(id))
        case BucketListRemoval =>
          delta.title == empty.title && delta.bucketList.inner.isEmpty &&
          delta.bucketList.removed.nonEmpty && delta.expenses == empty.expenses
        case Expense(id) =>
          delta.title == empty.title && delta.bucketList == empty.bucketList &&
          delta.expenses.removed.isEmpty && delta.expenses.keySet.subsetOf(Set(id))
        case ExpenseRemoval =>
          delta.title == empty.title && delta.bucketList == empty.bucketList &&
          delta.expenses.inner.isEmpty && delta.expenses.removed.nonEmpty
        case ExpenseValueField(id, field) =>
          delta.title == empty.title && delta.bucketList == empty.bucketList &&
          delta.expenses.removed.isEmpty && delta.expenses.keySet.subsetOf(Set(id)) &&
          delta.expenses.inner.values.forall { entry =>
            val expense = entry.value
            field match {
              case ExpenseField.Description =>
                expense.amount == LastWriterWins.empty[Option[String]] &&
                expense.comment == LastWriterWins.empty[Option[String]]
              case ExpenseField.Amount =>
                expense.description == LastWriterWins.empty[Option[String]] &&
                expense.comment == LastWriterWins.empty[Option[String]]
              case ExpenseField.Comment =>
                expense.description == LastWriterWins.empty[Option[String]] &&
                expense.amount == LastWriterWins.empty[Option[String]]
            }
          }
      }
    }
  }
}
