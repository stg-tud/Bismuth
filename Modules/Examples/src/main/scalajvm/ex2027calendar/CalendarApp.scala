package ex2027calendar

import ex2027calendar.replica.Replica
import rdts.base.ReplicaId

import channels.crypto.PrivateIdentity
import channels.crypto.IdentityFactory

import scala.io.StdIn

object CalendarApp {

  private var users = List.empty[User]

  final class User private (val name: String, private val identity: PrivateIdentity) {
    require(identity != null, "A user must have a crypto identity")
    def publicIdentity: String = identity.getPublic.id
    val replica                = new Replica[Calendar](Calendar.empty, identity)
    def calendar: Calendar     = replica.buffer.result.state

    def show(): Unit = {
      println(s"$name (public identity: $publicIdentity…)")
      val appointments = calendar.appointments.inner
            case (id, entry) =>
              val appointment = entry.value
              println(s"   [$id] ${appointment.title.read}, ${appointment.date.read}; ${appointment.notes.read}")
          }
    }
  }

  private object User {
    def create(name: String): User = new User(name, IdentityFactory.createNewIdentity)
  }

  def main(args: Array[String]): Unit = {
    println("CALENDAR APP")


    var running = true
      printMenu()
      Option(StdIn.readLine("> ")).map(_.trim.toLowerCase) match {
        case Some("1")                          => showUsers()
        case Some("4")                          => setCalName(selectUser())
        case Some("5")                          => addAppointment(selectUser())
        case Some("6")                          => updateAppointment(selectUser())
        case Some("7")                          => removeAppointment(selectUser())
        case Some("8")                          =>
        case Some("9")                          =>
        case Some("q" | "quit" | "exit") | None => running = false
        case _                                  => println("Error: Invalid action.")
      }
    }
    println("Goodbye.")
  }

  private def printMenu(): Unit = {
    println("Choose an action:")
    println("1 Show replicas")
    println("4 Set calendar name")
    println("5 Add appointment")
    println("6 Update appointment")
    println("7 Remove appointment")
    println("q Quit")
  }

  // TODO: Calendar names change concurrently
  private def doSync(): Unit = {
        users(i).replica.receive(users(j).replica)
        users(j).replica.receive(users(i).replica)
      }
    println(s"Synced ${users.size} users.")
  }

  private def createUser(): Unit = {
    val name = Option(StdIn.readLine("Name: ")).getOrElse("").trim
    else {
      val user = User.create(name)
      users = users :+ user
      println(s"Created '$name' with crypto identity ${user.publicIdentity}…")
    }
  }

    else users.foreach(_.show())

  private def selectUser(): Option[User] = {
    val requestedName = Option(StdIn.readLine("> ")).map(_.trim.toLowerCase)
    val selectedUser  = requestedName.flatMap(name => users.find(_.name.equalsIgnoreCase(name)))
    selectedUser
  }

    user.foreach { selectedUser =>
      val newName = Option(StdIn.readLine("New calendar name: ")).getOrElse("").trim
      else {
        selectedUser.replica.mod(_.setName(newName))
        println(s"Info: ${selectedUser.name} set calendar name to '$newName'.")
      }
    }

    user.foreach { selectedUser =>
      val title = Option(StdIn.readLine("Title: ")).getOrElse("").trim
      val date  = Option(StdIn.readLine("Date: ")).getOrElse("").trim
      val notes = Option(StdIn.readLine("Notes: ")).getOrElse("").trim
      selectedUser.replica.mod(_.addAppointment(title, date, notes))
      println(s"Info: ${selectedUser.name} added appointment '$title'.")
    }

  private def selectAppointmentId(user: Option[User]): Option[String] =
    user.flatMap { selectedUser =>
      val ids = selectedUser.calendar.appointments.inner.keys.toList

        println(s"No appointments on ${selectedUser.name}. Add one first.")
        None
      } else {
        ids.zipWithIndex.foreach { case (id, index) =>
          println(s"[$index] $id")
        }
        val index = Option(StdIn.readLine("Select appointment index: ")).getOrElse("")
          .trim.toIntOption.getOrElse(-1)
        ids.lift(index).orElse {
          println("Error: Invalid index.")
          None
        }
      }
    }

    user.foreach { selectedUser =>
      selectAppointmentId(Some(selectedUser)).foreach { appointmentId =>
        println("Which field? (title/date/notes)")
        val field    = Option(StdIn.readLine("> ")).getOrElse("").trim.toLowerCase
        val newValue = Option(StdIn.readLine("New value: ")).getOrElse("").trim
        field match {
          case "title" => selectedUser.replica.mod(_.setAppointmentTitle(appointmentId, newValue))
          case "date"  => selectedUser.replica.mod(_.setAppointmentDate(appointmentId, newValue))
          case "notes" => selectedUser.replica.mod(_.setAppointmentNotes(appointmentId, newValue))
          case _       => println(s"Error: Unknown field '$field'."); 
        }
        println(s"Info: ${selectedUser.name} updated $field of appointment $appointmentId to '$newValue'.")
      }
    }

    user.foreach { selectedUser =>
      selectAppointmentId(Some(selectedUser)).foreach { appointmentId =>
        selectedUser.replica.mod(_.removeAppointment(appointmentId))
        println(s"Info: ${selectedUser.name} removed appointment $appointmentId.")
      }
    }

}
