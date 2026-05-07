package ex2026calendar.model

import crypto.PublicIdentity
import crypto.channels.PrivateIdentity
import ex2026calendar.Calendar
import Calendar.given
import rdts.base.{LocalUid, Uid}
import scalafx.application.Platform
import scalafx.beans.property.StringProperty
import scalafx.collections.ObservableBuffer
import ex2026calendar.replica.Replica

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.ExecutionContext.global

class CalendarModel(
    private val localIdentity: PrivateIdentity,
    replicaProvider: (stateChanged: Calendar => Unit) => Replica[Calendar]
) {
  val publicId: PublicIdentity = localIdentity.getPublic

  private given localUid: LocalUid = LocalUid(Uid(publicId.id))

  def state: Calendar = replica.buffer.result.state

  val replica: Replica[Calendar] = replicaProvider(stateChanged)

  def changeName(newName: String): Unit =
    mutateRdt(_.setName(newName))

  def addEvent(
                title: String,
                start: String, // TODO: change to Instant
                end: String, // TODO: change to Instant
                location: String,
              ): Unit = mutateRdt(_.addEvent(title, start, end, location))

  def setEventTitle(eventId: String, title: String): Unit =
    mutateRdt(_.setEventTitle(eventId, title))

  def setEventLocation(eventId: String, location: String): Unit =
    mutateRdt(_.setEventLocation(eventId, location))

  def setEventNotes(eventId: String, notes: String): Unit =
    mutateRdt(_.setEventNotes(eventId, notes))

  private def mutateRdt(mutator: Calendar => Calendar): Unit = {
    global.execute { () =>
      replica.buffer.mod(mutator)
    }
  }

  val name: StringProperty = StringProperty(state.name.read)
  val eventIdList: ObservableBuffer[String] = ObservableBuffer.from(state.events.inner.keySet)
  private var eventIdSet: Set[String] = eventIdList.toSet
  val eventListProperties: AtomicReference[Map[String, (StringProperty, StringProperty, StringProperty, StringProperty, StringProperty)]] =
    AtomicReference(state.events.inner.map { (id, orMapEntry) =>
      val event = orMapEntry.value
      id -> (
        StringProperty(event.title.read.getOrElse("")),
        StringProperty(event.start.read.getOrElse("08:00")),
        StringProperty(event.end.read.getOrElse("09:00")),
        StringProperty(event.location.read.getOrElse("")),
        StringProperty(event.notes.read.getOrElse(""))
      )
    })

  private def stateChanged(delta: Calendar): Unit = Platform.runLater {
  }
}
