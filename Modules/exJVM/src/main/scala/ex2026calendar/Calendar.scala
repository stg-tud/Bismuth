package ex2026calendar

import Calendar.{*, given}
import rdts.base.{Bottom, Lattice, LocalUid}
import rdts.datatypes.{LastWriterWins, ObserveRemoveMap}
import rdts.syntax.deltalens.deltaModify
//import ex2026calendar.annotations.{ReadAccess, WriteAccess}

import java.util.Base64
import scala.util.Random

case class VersionVector ()

enum AccessPolicy:
  case ReadAccess, WriteAccess

case class AuthorizedDelta(delta: Calendar.Delta, policy: AccessPolicy)

case class Event(
                          title: LastWriterWins[String],
                          start: LastWriterWins[String],
                          end: LastWriterWins[String],
                          notes: LastWriterWins[String]
                        ) derives Lattice, Bottom

object Event {
  val empty: Event = Bottom[Event].empty
}

case class Calendar(
                     name: LastWriterWins[String],
                     events: ObserveRemoveMap[String, Event],
                     //acl: ObserveRemoveMap[localUid, Role] -> all of it maybe also ressources...
                   ) derives Lattice, Bottom {

  //define case class policy or sth
  // where delta might be a type element
  // if u use class itd be easier so you dont have to use tuple everytime
  //  def setName(newName: String): (name: Delta, sthelse: String) =
  //    (this.deltaModify(_.name).using(_.write(newName)), "None")
  def setName(newName: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.name).using(_.write(newName))

  def setName(newName: String): AuthorizedDelta =
    AuthorizedDelta(this.deltaModify(_.name).using(_.write(newName)), AccessPolicy.WriteAccess)

  def addEvent(title: String, start: String, end: String, notes: String)(using localUid: LocalUid): Delta ={
    val key = randomIdentifier
    this.deltaModify(_.events).using( ormap =>
      val event = Event(LastWriterWins.now(title),
        LastWriterWins.now(start),
        LastWriterWins.now(end),
        LastWriterWins.now(notes))
      ormap.transform(key) {
        case None => Some(event)
        case _ => ???
      }
    )
  }

  def setEventTitle(eventId: UniqueId, title: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.title).using(_.write(title)))
        case None => ???
      }
    }

  def setEventStart(eventId: UniqueId, start: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.start).using(_.write(start)))
        case None => ???
      }
    }

  def setEventEnd(eventId: UniqueId, end: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.end).using(_.write(end)))
        case None => ???
      }
    }

  def setEventNotes(eventId: UniqueId, notes: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.notes).using(_.write(notes)))
        case None => ???
      }
    }

  def removeEvent(eventId: UniqueId)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.remove(eventId)
    }
}

object Calendar {
  val empty: Calendar = Bottom[Calendar].empty

  private val random = Random()
  private val b64enc = Base64.getEncoder
  private def randomIdentifier: String = b64enc.encodeToString(random.nextBytes(6))

  type Name = String
  given Bottom[Name] = Bottom.provide("")
  type UniqueId = String

  type Delta = Calendar
}
