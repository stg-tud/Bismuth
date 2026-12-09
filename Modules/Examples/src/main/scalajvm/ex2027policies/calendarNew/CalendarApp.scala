package ex2027policies.calendarNew

import channels.crypto.{IdentityFactory, PrivateIdentity, PublicIdentity}
import channels.broadcast.authz.Authorization
import ex2026accessControl.authz.travelplanner.{Sync, SyncImpl}
import rdts.base.{ReplicaId, Uid}

import scala.io.StdIn

object CalendarApp {

  /** (name, identity) */
  private type User = (String, PrivateIdentity, Sync[Calendar])

  private var users      = List.empty[User]
  private var actingUser = None

  def main(args: Array[String]): Unit = {
    println("CALENDAR APP")

    // TODO: create first user and first replica
    val owen: (String, PrivateIdentity) = ("Owen", IdentityFactory.createNewIdentity)
    val genesisEvent                    = Authorization.createGenesis(owen(1))

    var running    = true
    var activeName = owen._1
    printMenu()
    while running do
        if actingUser.isEmpty then {}
        else
            Option(StdIn.readLine(s"$activeName> ")).map(_.trim.toLowerCase()) match {
              case Some("show")             => println("Not yet implemented!!")
              case Some("edit-name")        => println("Not yet implemented!!")
              case Some("add-appointment")  => println("Not yet implemented!!")
              case Some("edit-appointment") => println("Not yet implemented!!")
              case Some("invite")           => invite()
              case Some("switch")           => switchUser(): Unit
              case Some("users")            => println("Not yet implemented!!")
              // TODO: permissions OR roles ???
              case Some("permissions") => println("Not yet implemented!!")
              case Some("delegate")    => println("Not yet implemented!!")
              case Some("help")        => printMenu()
              case Some("q")           => running = false
              case _                   => println("Error: Invalid action. Text help for menu commands.")
            }
    println("Goodbye!")
  }

  private def printMenu(): Unit =
    println(
      """Commands:
        |  show               Show the latest calendar
        |  edit-name          Change calendar name
        |  add-appointment    Add an calendar appointment
        |  edit-appointment   Edit an appointment by ID
        |  invite             Create a named invitation for another terminal user
        |  switch             Act as another user already joined in this terminal
        |  users              List joined users
        |  permissions        List known replicas and permissions
        |  delegate           Delegate permissions
        |  help               Show commands menu
        |  q                  Stop the app""".stripMargin
    )

  private def switchUser(): Option[User] = {
    println("1) Create new replica  2) Join by invitation  3) Switch user")
    readLine("Choose 1, 2, or 3: ") match {
//      // TODO: creating calendar
//      case "1" => Some(newReplica(readLine("Name: ")))
//      // TODO: joining by invite link
//      case "2" => join(readLine("Name: "), readLine("Invite: "))
      // TODO: selecting already existing user
      case "3" => selectUser()
      case _   =>
        println("No change made.")
        None
    }
  }

  private def selectUser(): Option[User] = {
    println(s"Select user: ${users.map(_._1.toLowerCase).mkString(", ")}")
    val requestedName = Option(StdIn.readLine("> ")).map(_.trim.toLowerCase)
    val selectedUser  = requestedName.flatMap(name => users.find(_._1.equalsIgnoreCase(name)))
    if selectedUser.isEmpty then println("Error: No such user.")
    selectedUser
  }

  private def newReplica(name: String): Unit = {
    // TODO: genesis event
    val identity     = IdentityFactory.createNewIdentity
    val genesisEvent = Authorization.createGenesis(identity)
    val sync         = None

    val user: (String, PrivateIdentity) = (name, identity)
//    users = users :+ user
  }

  private def join(name: String, invite: String): Unit = {}

  private def invite(): Unit = {}

  private def readLine(prompt: String): String = {
    print(prompt)
    Option(StdIn.readLine()).getOrElse("").trim
  }

  private object CalFactory {
    def create: CalendarModel = {
      val identity     = IdentityFactory.createNewIdentity
      val genesisEvent = Authorization.createGenesis(identity)
      val syncProvider =
        (onStateChange: Calendar => Unit) => (??? : Sync[Calendar])
      // TODO: error because Filter is needed
      //        new SyncImpl[Calendar](identity, genesisEvent.hash, Some(genesisEvent), onStateChange)

      CalendarModel(identity, syncProvider)
    }
  }
}
