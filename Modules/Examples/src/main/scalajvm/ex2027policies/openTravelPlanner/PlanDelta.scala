package ex2027policies.openTravelPlanner

import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker

/** Describes the part of a travel plan represented by a delta. */
enum PlanScope {
  case Snapshot
  case Title
  case BucketListEntry(id: String)
  case BucketListRemoval
  case Expense(id: String)
  case ExpenseRemoval
  case ExpenseValueField(id: String, field: ExpenseField)
}

object PlanScope {
  given jsonCodec: JsonValueCodec[PlanScope] = JsonCodecMaker.make
}

enum ExpenseField {
  case Description, Amount, Comment
}

object ExpenseField {
  given jsonCodec: JsonValueCodec[ExpenseField] = JsonCodecMaker.make
}

/** A CRDT delta together with the scope it describes. */
case class ScopedPlanDelta[State](scope: PlanScope, delta: State)

object ScopedPlanDelta {
  given jsonCodec[State: JsonValueCodec]: JsonValueCodec[ScopedPlanDelta[State]] = JsonCodecMaker.make
}
