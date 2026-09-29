package ex2026calendar

import crypto.channels.{IdentityFactory, PrivateIdentity}
import ex2026calendar.replica.Replica

import scala.io.StdIn

object MyCalendarApp {

  private var users = List.empty[User]

  final class User private (val name: String, private val identity: PrivateIdentity) {
    require(identity != null, "A user must have a crypto identity")
    def publicIdentity: String = identity.getPublic.id
    val replica = new Replica[Calendar](Calendar.empty, identity)
    def calendar: Calendar = replica.buffer.result.state

    def show(): Unit = {
      println(s"$name (public identity: ${publicIdentity}…)")
      println(s" Calendar: ${if (calendar.name.read.isEmpty) "<unnamed>" else calendar.name.read}")
      val events = calendar.events.inner
      if (events.isEmpty) println("  Events: <none>")
      else events.foreach {
        case (id, entry) =>
          val event = entry.value
          println(s"   [$id] ${event.title.read}, ${event.start.read}–${event.end.read}; ${event.notes.read}")
      }
    }
  }

  private object User {
    def create(name: String): User = new User(name, IdentityFactory.createNewIdentity)
  }

  def main(args: Array[String]): Unit = {
    println("CALENDAR APP")

    val alice = User.create("Alice")
    users = users :+ alice
    val bob = User.create("Bob")
    users = users :+ bob

    var running = true
    while (running) {
      printMenu()
      Option(StdIn.readLine("> ")).map(_.trim.toLowerCase) match {
        case Some("0") => doSync()
        case Some("1") => showUsers()
        case Some("2") => createUser()
        case Some("3") =>
        case Some("4") => setCalName(selectUser())
        case Some("5") => addEvent(selectUser())
        case Some("6") => updateEvent(selectUser())
        case Some("7") => removeEvent(selectUser())
        case Some("8") =>
        case Some("9") =>
        case Some("q" | "quit" | "exit") | None => running = false
        case _ => println("Error: Invalid action.")
      }
    }
    println("Goodbye.")
  }

  private def printMenu(): Unit = {
    println("Choose an action:")
    println("0 Sync replicas")
    println("1 Show users")
    println("2 Create user")
    println("4 Set calendar name")
    println("5 Add event")
    println("6 Update event")
    println("7 Remove event")
    println("q Quit")
  }

  // TODO: Calendar names change concurrently
  private def doSync(): Unit = {
    for {i <- users.indices; j <- (i + 1) until users.size} {
      users(i).replica.receive(users(j).replica)
      users(j).replica.receive(users(i).replica)
    }
    println(s"Synced ${users.size} users.")
  }

  private def createUser(): Unit = {
    val name = Option(StdIn.readLine("Name: ")).getOrElse("").trim
    if (name.isEmpty) println("Cancelled (empty name).")
    else if (users.exists(_.name.equalsIgnoreCase(name))) println(s"A user named '$name' already exists.")
    else {
      val user = User.create(name)
      users = users :+ user
      println(s"Created '$name' with crypto identity ${user.publicIdentity}…")
    }
  }

  private def showUsers(): Unit = {
    if (users.isEmpty) println("No users have been created.")
    else users.foreach(_.show())
  }

  private def selectUser(): Option[User] = {
    println(s"Which user? ${users.map(_.name.toLowerCase).mkString(", ")}")
    val requestedName = Option(StdIn.readLine("> ")).map(_.trim.toLowerCase)
    val selectedUser = requestedName.flatMap(name => users.find(_.name.equalsIgnoreCase(name)))
    if (selectedUser.isEmpty) println("Error: No such user.")
    selectedUser
  }

  private def setCalName(user: Option[User]): Unit = {
    user.foreach { selectedUser =>
      val newName = Option(StdIn.readLine("New calendar name: ")).getOrElse("").trim
      if (newName.isEmpty) println("Cancelled (empty name).")
      else {
        selectedUser.replica.mod(_.setName(newName))
        println(s"Info: ${selectedUser.name} set calendar name to '$newName'.")
      }
    }
  }

  private def addEvent(user: Option[User]): Unit = {
    user.foreach { selectedUser =>
      val title = Option(StdIn.readLine("Title: ")).getOrElse("").trim
      val start = Option(StdIn.readLine("Start: ")).getOrElse("").trim
      val end = Option(StdIn.readLine("End:   ")).getOrElse("").trim
      val notes = Option(StdIn.readLine("Notes: ")).getOrElse("").trim
      selectedUser.replica.mod(_.addEvent(title, start, end, notes))
      println(s"Info: ${selectedUser.name} added event '$title'.")
    }
  }

  private def selectEventId(user: Option[User]): Option[String] =
    user.flatMap { selectedUser =>
      val ids = selectedUser.calendar.events.inner.keys.toList

      if (ids.isEmpty) {
        println(s"No events on ${selectedUser.name}. Add one first.")
        None
      } else {
        ids.zipWithIndex.foreach { case (id, index) =>
          println(s"[$index] $id")
        }
        val index = Option(StdIn.readLine("Select event index: ")).getOrElse("")
          .trim.toIntOption.getOrElse(-1)
        ids.lift(index).orElse {
          println("Error: Invalid index.")
          None
        }
      }
    }

  private def updateEvent(user: Option[User]): Unit = {
    user.foreach { selectedUser =>
      selectEventId(Some(selectedUser)).foreach { eventId =>
        println("Which field? (title/start/end/notes)")
        val field = Option(StdIn.readLine("> ")).getOrElse("").trim.toLowerCase
        val newValue = Option(StdIn.readLine("New value: ")).getOrElse("").trim
        field match {
          case "title" => selectedUser.replica.mod(_.setEventTitle(eventId, newValue))
          case "start" => selectedUser.replica.mod(_.setEventStart(eventId, newValue))
          case "end"   => selectedUser.replica.mod(_.setEventEnd(eventId, newValue))
          case "notes" => selectedUser.replica.mod(_.setEventNotes(eventId, newValue))
          case _ => println(s"Error: Unknown field '$field'."); return
        }
        println(s"Info: ${selectedUser.name} updated $field of event $eventId to '$newValue'.")
      }
    }
  }

  private def removeEvent(user: Option[User]): Unit = {
    user.foreach { selectedUser =>
      selectEventId(Some(selectedUser)).foreach { eventId =>
        selectedUser.replica.mod(_.removeEvent(eventId))
        println(s"Info: ${selectedUser.name} removed event $eventId.")
      }
    }
  }

}
