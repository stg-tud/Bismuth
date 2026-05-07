package ex2026calendar.model

import crypto.PublicIdentity
import crypto.channels.PrivateIdentity
import lofi_acl.calendar.Calendar
import Calendar.given
import lofi_acl.sync.monotonic.Acl
import lofi_acl.sync.{Invitation, Replica}
import rdts.base.{LocalUid, Uid}
import rdts.filters.PermissionTree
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

  private given localUid: LocalUid = LocalUid(Uid(publicId.id))

  def state: Calendar = replica.currentState

  def currentAcl: Acl = replica.currentAcl

  // TODO: confused
  // why state using replica above is declared and how does it change if we declare it after
  val replica: Replica[Calendar] = replicaProvider(stateChanged) //TODO: def stateChanged
  replica.start()
  Runtime.getRuntime.addShutdownHook(new Thread(() => replica.stop()))

  def grantPermission(
      affectedUser: PublicIdentity,
      readPermissions: PermissionTree,
      writePermissions: PermissionTree
  ): Unit = replica.grantPermissions(affectedUser, readPermissions, writePermissions)

  def createInvitation: Invitation =
    replica.createInvitation

  def addConnection(remoteUser: PublicIdentity, address: String): Unit =
    replica.connect(remoteUser, address)

  def changeName(newName: String): Unit =
    mutateRdt(_.setName(newName))

  def addEvent(
    title: String,
    start: String, //TODO: change to Instant
    end: String, //TODO: change to Instant
    location: String,
  ): Unit = mutateRdt(_.addEvent(title, start, end, location))

  def setEventTitle(eventId: String, title: String): Unit =
    mutateRdt(_.setEventTitle(eventId, title))

  // TODO: missing start & add

  def setEventLocation(eventId: String, location: String): Unit =
    mutateRdt(_.setEventLocation(eventId, location))

  def setEventNotes(eventId: String, notes: String): Unit =
    mutateRdt(_.setEventNotes(eventId, notes))

  private def mutateRdt(mutator: Calendar => Calendar): Unit = {
    global.execute { () =>
      replica.mutateState(mutator)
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
    val newCalendar = state
    // Name
    if !delta.name.isEmpty then
      name.value = newCalendar.name.read

    // Events
    val eventEntriesInDelta = delta.events.inner
    if eventEntriesInDelta.nonEmpty then
      val newIds = eventEntriesInDelta.keySet.diff(eventIdSet)
      val props = eventListProperties.updateAndGet(oldProps =>
        oldProps ++ newIds.map(id =>
          id -> (StringProperty(""), StringProperty("08:00"), StringProperty("09:00"), StringProperty(""), StringProperty(""))
        )
      )
      eventEntriesInDelta.foreach { (id, _) =>
        val (title, start, end, location, notes) = props(id)
        // from christian: TODO: Would fail on removal of entries
        val currValue = newCalendar.events.get(id).get
        title.value = currValue.title.read.getOrElse("")
        start.value = currValue.start.read.getOrElse("08:00")
        end.value = currValue.end.read.getOrElse("09:00")
        location.value = currValue.location.read.getOrElse("")
        notes.value = currValue.notes.read.getOrElse("")
      }
      eventIdList.addAll(newIds)
      eventIdSet = eventIdSet ++ newIds
  }
}
