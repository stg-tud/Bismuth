package ex2026calendar

import com.github.plokhotnyuk.jsoniter_scala.core.{JsonReader, JsonValueCodec, JsonWriter}
import com.github.plokhotnyuk.jsoniter_scala.macros.{CodecMakerConfig, JsonCodecMaker}
import com.softwaremill.quicklens.deltaModify
import ex2026calendar.Calendar.{*, given}
//import ex2026lofi_acl.permission_pane.SelectorFactory
import rdts.base.{Bottom, Decompose, Lattice, LocalUid, Uid}
import rdts.datatypes.{LastWriterWins, ObserveRemoveMap}
import rdts.filters.Filter

import java.time.Instant
import java.util.Base64
import scala.util.Random

import ex2025protocols.Replica as BaseReplica

case class Calendar(
   name: LastWriterWins[Name],
   events: ObserveRemoveMap[UniqueId, Event], // key = event id
//   acl: ObserveRemoveMap[id, Role] import crypto. ???
) derives Lattice, Bottom, Filter, Decompose {
  //TODO: lattice merges things, bottom creates empty objects, 
  // filter remove things we dont want replicated (maybe need to be replace) - do not use it, 
  // decompose takes delta and decomposes to smaller parts -maybe do not need

  def setName(newName: String): Delta =
    this.deltaModify(_.name).using(_.write(newName))

  def addEvent(
      title: String,
      start: String, //TODO: change to Instant
      end: String, //TODO: change to Instant
      location: String,
  )(using localUid: LocalUid): Delta = {
    val key = randomIdentifier
    this.deltaModify(_.events).using { ormap =>
      val event =
        Event(
          LastWriterWins.now(Some(title)),
          LastWriterWins.now(Some(start)),
          LastWriterWins.now(Some(end)),
          LastWriterWins.now(Some(location)), //TODO: maybe empty
          LastWriterWins.empty)
      ormap.transform(key) {
        case None => Some(event)
        case _ => ???
      }
    }
  }

  def removeEvent(key: UniqueId): Delta = {
    this.deltaModify(_.events).using( { ormap =>
      ormap.remove(key)
    })
  }

  def setEventTitle(eventId: UniqueId, title: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.title).using(_.write(Some(title))))
        case None => ???
      }
    }

  // TODO: change to Instant
  def setEventStart(eventId: UniqueId, start: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.title).using(_.write(Some(start))))
        case None => ???
      }
    }

  // TODO: change to Instant
  def setEventEnd(eventId: UniqueId, end: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.title).using(_.write(Some(end))))
        case None => ???
      }
    }

  def setEventLocation(eventId: UniqueId, location: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.title).using(_.write(Some(location))))
        case None => ???
      }
    }

  def setEventNotes(eventId: UniqueId, notes: String)(using localUid: LocalUid): Delta =
    this.deltaModify(_.events).using { ormap =>
      ormap.transform(eventId) {
        case Some(prior: Event) =>
          Some(prior.deltaModify(_.title).using(_.write(Some(notes))))
        case None => ???
      }
    }
}

case class Event(
  title: LastWriterWins[Option[String]], //optional ?
  start: LastWriterWins[Option[String]], //TODO: change to Instant
  end: LastWriterWins[Option[String]], //TODO: change to Instant
  location: LastWriterWins[Option[String]],
  notes: LastWriterWins[Option[String]]
) derives Lattice, Bottom, Filter, Decompose

object Calendar {
  private val base64Encoder            = Base64.getEncoder
  private val random                   = Random
  private def randomIdentifier: String =
    base64Encoder.encodeToString(random.nextBytes(6))

  type Name = String
  given Bottom[Name] = Bottom.provide("")
  given titleFilter: Filter[LastWriterWins[Name]] = Filter.terminalLwwFilter
  given lwwOptionStringFilter: Filter[LastWriterWins[Option[String]]] = Filter.terminalLwwFilter
  type UniqueId = String
  val empty: Calendar = Bottom[Calendar].empty

//  // TODO: ???
//  given CalendarFactory: SelectorFactory[Calendar] = {
//    import SelectorFactory.given
//    given SelectorFactory[Option[String]] = SelectorFactory.OptionSelectorFactory
//
//    given SelectorFactory[LastWriterWins[Option[String]]] = SelectorFactory.LwwSelectorFactory
//
//    given SelectorFactory[Event] = SelectorFactory.derived
//
//    SelectorFactory.derived
//  }

  type Delta = Calendar

//  // TODO: ???
  given jsonCodec: JsonValueCodec[Calendar] =
//    given JsonValueCodec[String] = JsonCodecMaker.make
//    given Bottom[String] = Bottom.provide("")
//    given JsonValueCodec[Option[String]] = JsonCodecMaker.make
//    given Bottom[Option[String]] = Bottom.provide(None)
//    import replication.JsoniterCodecs.given
    JsonCodecMaker.make[Calendar](CodecMakerConfig.withMapAsArray(true))
}

object Event {
  val empty: Event = Bottom[Event].empty
}
