package ex2027policies.calendar.model

import channels.crypto.{PrivateIdentity, PublicIdentity}
import ex2027policies.calendar.Calendar
import ex2027policies.calendar.Calendar.given
import ex2027policies.calendar.replica.Replica
import rdts.base.{ReplicaId, Uid}
import scalafx.application.Platform
import scalafx.beans.property.StringProperty
import scalafx.collections.ObservableBuffer

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext.global

class CalendarModel(
    private val localIdentity: PrivateIdentity,
    replicaProvider: (stateChanged: Calendar => Unit) => Replica[Calendar]
) {
  val publicId: PublicIdentity = localIdentity.getPublic

  private given localUid: ReplicaId = ReplicaId(Uid(publicId.id))

  def state: Calendar = replica.buffer.result.state

  val replica: Replica[Calendar] = replicaProvider(stateChanged)

  def changeName(newName: String): Unit =
    mutateRdt(_.setName(newName))

  def addAppointment(
                title: String,
                date: String,
                notes: String,
              ): Unit = mutateRdt(_.addAppointment(title, date, notes))

  def setAppointmentTitle(appointmentId: String, title: String): Unit =
    mutateRdt(_.setAppointmentTitle(appointmentId, title))

  def setAppointmentNotes(appointmentId: String, notes: String): Unit =
    mutateRdt(_.setAppointmentNotes(appointmentId, notes))

  def setAppointmentDate(appointmentId: String, date: String): Unit =
    mutateRdt(_.setAppointmentDate(appointmentId, date))

  private def mutateRdt(mutator: Calendar => Calendar): Unit = {
    global.execute { () =>
      replica.buffer.mod(mutator)
    }
  }

  val name: StringProperty = StringProperty(state.name.read)
  val appointmentIdList: ObservableBuffer[String] = ObservableBuffer.from(state.appointments.inner.keySet)
  private var appointmentIdSet: Set[String] = appointmentIdList.toSet
  val appointmentListProperties: AtomicReference[Map[String, (StringProperty, StringProperty, StringProperty)]] =
    AtomicReference(state.appointments.inner.map { (id, orMapEntry) =>
      val appointment = orMapEntry.value
      id -> (
        StringProperty(appointment.title.read),
        StringProperty(appointment.date.read),
        StringProperty(appointment.notes.read)
      )
    })

  private def stateChanged(delta: Calendar): Unit = Platform.runLater {
  }
}
