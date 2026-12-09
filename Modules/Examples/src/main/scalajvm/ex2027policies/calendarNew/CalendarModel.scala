package ex2027policies.calendarNew
// TODO: maybe ommit whole class

import ex2027policies.calendarNew.Calendar.given
import channels.crypto.{PrivateIdentity, PublicIdentity}
import rdts.base.{ReplicaId, Uid}
import ex2026accessControl.authz.travelplanner.Sync

import scalafx.beans.property.StringProperty
import scalafx.collections.ObservableBuffer
import java.time.LocalDateTime
import java.util.concurrent.atomic.AtomicReference
import scalafx.application.Platform

trait CalendarModelFactory {
  def createInit: CalendarModel
  def createJoin(invite: String): CalendarModel
}

@scala.annotation.nowarn("msg=initialized|initialization")
class CalendarModel(
    private val localIdentity: PrivateIdentity,
    syncProvider: (stateChanged: Calendar => Unit) => Sync[Calendar]
) {
  val publicId: PublicIdentity = localIdentity.getPublic

  private given localUid: ReplicaId = ReplicaId(Uid(publicId.id))

  val sync: Sync[Calendar] = syncProvider(stateChanged)
  def state: Calendar      = sync.currentState

  val name: StringProperty                        = StringProperty(state.name.read)
  val appointmentIdList: ObservableBuffer[String] = ObservableBuffer.from(state.appointments.inner.keySet)
  private var appointmentIdSet: Set[String]       = appointmentIdList.toSet
  val appointmentListProperties
      : AtomicReference[Map[String, (StringProperty, StringProperty, StringProperty, StringProperty)]] =
    AtomicReference(state.appointments.inner.map { (id, orMapEntry) =>
      val appointment = orMapEntry.value
      id -> (
        StringProperty(appointment.title.read.getOrElse("New Appointment")),
        StringProperty(appointment.start.read.getOrElse("09:00")),
        StringProperty(appointment.end.read.getOrElse("10:00")),
        StringProperty(appointment.notes.read.getOrElse(""))
      )
    })

  private def stateChanged(delta: Calendar): Unit = Platform.runLater {
    val newCal = state

    /* Name */
    if !delta.name.isEmpty then name.value = newCal.name.read

    /* Appointments */
    val appointmentEntriesInDelta = delta.appointments.inner
    if appointmentEntriesInDelta.nonEmpty then {
      val newIds = appointmentEntriesInDelta.keySet.diff(appointmentIdSet)
      val props  = appointmentListProperties.updateAndGet(oldProps =>
        oldProps ++ newIds.map(id =>
          id -> (
            StringProperty("New Appointment"),
            StringProperty("09:00"),
            StringProperty("10:00"),
            StringProperty("")
          )
        )
      )
      appointmentEntriesInDelta.foreach { (id, _) =>
        val (title, start, end, notes) = props(id)
        // TODO: Would fail on removal of entries
        val curAp = newCal.appointments.get(id).get
        title.value = curAp.title.read.getOrElse("New Appointment")
        start.value = curAp.start.read.getOrElse("09:00")
        end.value = curAp.end.read.getOrElse("10:00")
        notes.value = curAp.notes.read.getOrElse("")
      }
      appointmentIdList.addAll(newIds)
      appointmentIdSet = appointmentIdSet ++ newIds
    }
  }
}
