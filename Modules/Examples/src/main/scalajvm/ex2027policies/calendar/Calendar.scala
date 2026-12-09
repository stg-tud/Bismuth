package ex2027policies.calendar

import ex2027policies.calendar.Calendar.randomIdentifier
import rdts.base.{Bottom, Lattice, ReplicaId}
import rdts.datatypes.LastWriterWins
import ex2021encfxtodo.crdt.ObserveRemoveMap
import rdts.syntax.deltalens.deltaModify
//import ex2027policies.calendar.annotations.{ReadAccess, WriteAccess}

import java.util.Base64
import scala.util.Random

case class VersionVector()

case class Appointment(
//    id: LastWriterWins[String],
    title: LastWriterWins[String],
    date: LastWriterWins[String],
    notes: LastWriterWins[String],
//    rsvp: ObserveRemoveMap[String, String]
) derives Lattice, Bottom

object Appointment {
  val empty: Appointment = Bottom[Appointment].empty
}

case class Calendar(
    name: LastWriterWins[String],
    appointments: ObserveRemoveMap[String, Appointment],
    members: ObserveRemoveMap[String, User],
    policies: ObserveRemoveMap[Role, Policy],
) derives Lattice, Bottom {

  // define case class policy or sth
  // where delta might be a type element
  // if u use class itd be easier so you dont have to use tuple everytime
  //  def setName(newName: String): (name: Delta, sthelse: String) =
  //    (this.deltaModify(_.name).using(_.write(newName)), "None")
  def setName(newName: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.name).using(_.write(newName))

//  def setName(newName: String): AuthorizedDelta =
//    AuthorizedDelta(this.deltaModify(_.name).using(_.write(newName)), AccessPolicy.WriteAccess)

  def addAppointment(title: String, date: String, notes: String)(using localUid: ReplicaId): Calendar = {
    val key = Calendar.randomIdentifier
    this.deltaModify(_.appointments).using(ormap =>
        val appointment = Appointment(
//          LastWriterWins.now(key),
          LastWriterWins.now(title),
          LastWriterWins.now(date),
          LastWriterWins.now(notes)
        )
        ormap.transform(key) {
          case None => Some(appointment)
          case _    => ???
        }
    )
  }

  def setAppointmentTitle(appointmentId: Calendar.UniqueId, title: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.transform(appointmentId) {
        case Some(prior: Appointment) =>
          Some(prior.deltaModify(_.title).using(_.write(title)))
        case None => ???
      }
    }

  def setAppointmentDate(appointmentId: Calendar.UniqueId, date: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.transform(appointmentId) {
        case Some(prior: Appointment) =>
          Some(prior.deltaModify(_.date).using(_.write(date)))
        case None => ???
      }
    }

  def setAppointmentNotes(appointmentId: Calendar.UniqueId, notes: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.transform(appointmentId) {
        case Some(prior: Appointment) =>
          Some(prior.deltaModify(_.notes).using(_.write(notes)))
        case None => ???
      }
    }

  def removeAppointment(appointmentId: Calendar.UniqueId)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.appointments).using { ormap =>
      ormap.remove(appointmentId)
    }

  def addMember(user: User)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.members).using(_.transform(user.id)(_ => Some(user)))

  def setMemberRole(userId: String, role: Role)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.members).using(_.transform(userId) {
      case Some(user) => Some(user.copy(role = role))
      case None       => None
    })

  def removeMember(userId: String)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.members).using(_.remove(userId))

  def setPolicy(policy: Policy)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.policies).using(_.transform(policy.role)(_ => Some(policy)))

  def removePolicy(role: Role)(using localUid: ReplicaId): Calendar =
    this.deltaModify(_.policies).using(_.remove(role))
}

object Calendar {
  val empty: Calendar = Bottom[Calendar].empty

  private val random                   = Random()
  private val b64enc                   = Base64.getEncoder
  private def randomIdentifier: String = b64enc.encodeToString(random.nextBytes(6))

  type Name     = String
  type UniqueId = String

}
