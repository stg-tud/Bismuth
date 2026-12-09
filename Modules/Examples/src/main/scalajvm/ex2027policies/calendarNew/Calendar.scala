package ex2027policies.calendarNew

import rdts.base.{Bottom, Decompose, Lattice, ReplicaId}
import rdts.datatypes.LastWriterWins
import ex2021encfxtodo.crdt.ObserveRemoveMap
import ex2026filtering.Filter
import rdts.filters.Permission
import rdts.syntax.deltalens.*
import ex2027policies.calendarNew.Calendar.{*, given}
import ex2027policies.calendarNew.Appointment.{*, given}
import com.github.plokhotnyuk.jsoniter_scala.core.{JsonReader, JsonValueCodec, JsonWriter}
import com.github.plokhotnyuk.jsoniter_scala.macros.{CodecMakerConfig, JsonCodecMaker}

import java.util.Base64
import scala.util.Random
import java.time.LocalDateTime

/** Calendar */
case class Calendar(
    name: LastWriterWins[Name],
    appointments: ObserveRemoveMap[UniqueId, Appointment],
    // TODO: add members and policies
//    members: ObserveRemoveMap[UniqueId, String], // member -> role
) derives Lattice, Bottom {

  def setName(newName: String)(using localUid: ReplicaId): Delta =
    this.deltaModify(_.name).using(_.write(newName))

  /* Appointment */
  def addAppointment(
      title: String,
      start: String,
      end: String,
      notes: String,
  )(using localUid: ReplicaId): Delta = {
    val key = randomIdentifier
    this.deltaModify(_.appointments).using { ormap =>
      val appointment = Appointment(
        LastWriterWins.now(Some(title)),
        LastWriterWins.now(Some(start)),
        LastWriterWins.now(Some(end)),
        LastWriterWins.now(Some(notes))
      )
      ormap.transform(key) {
        case None => Some(appointment)
        case _    => ???
      }
    }
  }

  def removeAppointment(key: UniqueId)(using localUid: ReplicaId): Delta =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.remove(key)
    }

  def setAppointmentTitle(appointmentId: Calendar.UniqueId, title: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.transform(appointmentId) {
        case Some(prior: Appointment) =>
          Some(prior.deltaModify(_.title).using(_.write(Some(title))))
        case None => ???
      }
    }

  def setAppointmentStart(appointmentId: Calendar.UniqueId, start: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.transform(appointmentId) {
        case Some(prior: Appointment) =>
          Some(prior.deltaModify(_.start).using(_.write(Some(start))))
        case None => ???
      }
    }

  def setAppointmentEnd(appointmentId: Calendar.UniqueId, end: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.transform(appointmentId) {
        case Some(prior: Appointment) =>
          Some(prior.deltaModify(_.end).using(_.write(Some(end))))
        case None => ???
      }
    }

  def setAppointmentNotes(appointmentId: Calendar.UniqueId, notes: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.transform(appointmentId) {
        case Some(prior: Appointment) =>
          Some(prior.deltaModify(_.notes).using(_.write(Some(notes))))
        case None => ???
      }
    }
}

// TODO: add filter ?
object Calendar {
  private val base64Encoder            = Base64.getEncoder
  private val random                   = Random
  private def randomIdentifier: String =
    base64Encoder.encodeToString(random.nextBytes(6))

  val empty: Calendar = Bottom[Calendar].empty

  type Name = String
  given Bottom[Name] = Bottom.provide("")
  type UniqueId = String

  type Delta = Calendar

  // TODO: Selector Factory ???

  /*
    turn a Calendar into JSON when saving or sending it;
    turn that JSON back into a Calendar when loading or receiving it.
   */
  given jsonCodec: JsonValueCodec[Calendar] = {
    given JsonValueCodec[String]         = JsonCodecMaker.make
    given Bottom[String]                 = Bottom.provide("")
    given JsonValueCodec[Option[String]] = JsonCodecMaker.make
    given Bottom[Option[String]]         = Bottom.provide(None)
    import channels.JsoniterCodecs.given
    JsonCodecMaker.make[Calendar](CodecMakerConfig.withMapAsArray(true))
  }
}

/** Appointment */
case class Appointment(
    title: LastWriterWins[Option[String]],
    start: LastWriterWins[Option[String]],
    end: LastWriterWins[Option[String]],
    notes: LastWriterWins[Option[String]],
) derives Lattice, Bottom

object Appointment {
  val empty: Appointment = Bottom[Appointment].empty
}

// TODO: later
/** Role */
enum Role:
    case Owner, Editor, Viewer, Guest

object Role:
    given Bottom[Role]  = Bottom.provide(Role.Owner)
    given Lattice[Role] = (left, right) => if left.ordinal >= right.ordinal then left else right

object Policy:
    val permissionByRole: Map[Role, Set[Permission]] = Map(
      Role.Owner  -> Set(),
      Role.Editor -> Set(),
      Role.Viewer -> Set(),
      Role.Guest  -> Set(),
    )
