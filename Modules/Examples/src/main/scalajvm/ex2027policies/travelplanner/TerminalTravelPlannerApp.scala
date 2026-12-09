package ex2027policies.travelplanner

import ex2026accessControl.authz.travelplanner.*

import channels.authz.AuthzEvent
import channels.crypto.jvm.Ed25519Util
import channels.crypto.{IdentityFactory, PrivateIdentity, PublicIdentity}
import rdts.base.{ReplicaId, Uid}
import rdts.filters.{KeyAsString, PermissionTree}
import rdts.time.Dot

import scala.collection.mutable
import scala.io.StdIn
import scala.util.Try

/** Terminal interface for creating, joining, and editing a shared travel plan. */
object TerminalTravelPlannerApp {
  private type User = (PrivateIdentity, Sync[TravelPlan])

  def main(args: Array[String]): Unit = {
    println("Travel Planner App")
    openPlan().foreach { case (name, user) => runCommands(name, user) }
  }

  private def openPlan(): Option[(String, User)] = {
    println("1 Create a new travel plan")
    println("2 Join with an invitation")
    readLine("Choose 1 or 2: ") match {
      case "1" =>
        val name = readLine("Your name: ")
        val user = TpmFactory.createAsRootOfTrust()
        changeTitle(user, "Portugal Trip")
        addBucketListEntry(user, "Porto")
        addBucketListEntry(user, "Lisbon")
        addBucketListEntry(user, "Faro")
        addExpense(user, "Ice Cream", "3.14 €")
        Some(name -> user)
      case "2" =>
        val name   = readLine("Your name: ")
        val invite = readLine("Invitation: ")
        try Some(name -> TpmFactory.createByJoining(invite))
        catch {
          case e: Exception =>
            println(s"Could not join: ${e.getMessage}")
            None
        }
      case _ =>
        println("Please choose 1 or 2.")
        None
    }
  }

  private def runCommands(firstName: String, firstUser: User): Unit = {
    val users              = mutable.LinkedHashMap(firstName -> firstUser)
    val pendingInvitations = mutable.Map.empty[String, String]
    var activeName         = firstName
    var running            = true
    println(s"Signed in as $activeName (replica ${publicId(firstUser).id.take(10)})")
    printHelp()
    while running do {
      print(s"$activeName> ")
      val input = StdIn.readLine()
      if input == null then running = false
      else {
        val parts    = input.trim.split("\\s+", 2)
        val command  = parts.headOption.getOrElse("").toLowerCase
        val argument = if parts.length > 1 then parts(1).trim else ""
        val user     = users(activeName)
        try
          command match {
            case "show" | "list"                  => showPlan(user)
            case "title" if argument.nonEmpty     => changeTitle(user, argument)
            case "add-entry" if argument.nonEmpty => addBucketListEntry(user, argument)
            case "edit-entry"                     => editEntry(user)
            case "remove-entry"                   => removeBucketListEntry(user, argument)
            case "add-expense"                    => addExpenseFromPrompt(user, argument)
            case "edit-expense"                   => editExpense(user)
            case "remove-expense"                 => removeExpense(user, argument)
            case "invite" if argument.nonEmpty    =>
              val (name, invitation) = createInvite(user, argument)
              pendingInvitations(name) = invitation
              println(s"Invitation for $name (run 'join $name' to join as that user):")
              println(invitation)
            case "invite"                    => println("Usage: invite <user-name>")
            case "join" if argument.nonEmpty =>
              val joinParts  = argument.split("\\s+", 2)
              val name       = joinParts(0)
              val invitation = if joinParts.length > 1 then Some(joinParts(1)) else pendingInvitations.get(name)
              invitation match {
                case Some(code) if !users.contains(name) =>
                  val joinedUser = TpmFactory.createByJoining(code)
                  users(name) = joinedUser
                  pendingInvitations.remove(name)
                  activeName = name
                  println(s"$name joined the travel plan.")
                case Some(_) => println(s"A user named $name is already active in this terminal.")
                case None    => println(s"No invitation for $name. Use 'join <name> <invitation>' to enter one.")
              }
            case "switch" if argument.nonEmpty && users.contains(argument) =>
              activeName = argument
              println(s"Now acting as $activeName.")
            case "switch" if argument.nonEmpty => println(s"No joined user named $argument.")
            case "users"                       =>
              users.foreach { case (name, _) =>
                println(s"$name${if name == activeName then " (active)" else ""}")
              }
            case "permissions"   => showPermissions(user)
            case "delegate"      => delegatePermissions(user)
            case "help"          => printHelp()
            case "quit" | "exit" => running = false
            case ""              => ()
            case _               => println("Unknown or incomplete command. Type 'help' for commands.")
          }
        catch {
          case e: Exception => println(s"Command failed: ${e.getMessage}")
        }
      }
    }
    users.values.foreach(_._2.stop())
    println("Goodbye.")
  }

  private def showPlan(user: User): Unit = {
    val state = user._2.currentState
    println(s"\n${state.title.read}")
    println("Bucket list:")
    state.bucketList.elements.toSeq.map((id, entry) => idToString(id) -> entry).sortBy(_._1).foreach { case (id, entry) =>
      println(s"  $id  ${entry.read}")
    }
    println("Expenses:")
    state.expenses.elements.toSeq.map((id, expense) => idToString(id) -> expense).sortBy(_._1).foreach { case (id, expense) =>
      val description = expense.description.read.getOrElse("")
      val amount      = expense.amount.read.getOrElse("")
      val comment     = expense.comment.read.getOrElse("")
      println(s"  $id  $description | $amount${if comment.nonEmpty then s" | $comment" else ""}")
    }
    println()
  }

  private def idToString(id: Dot): String           = KeyAsString[Dot].encode(id)
  private def idFromString(id: String): Option[Dot] = Try(KeyAsString[Dot].decode(id)).toOption

  private def editEntry(user: User): Unit = {
    val input = readLine("Entry ID: ")
    idFromString(input).filter(user._2.currentState.bucketList.contains) match {
      case Some(id) => mutate(user)(_.setBucketListEntryText(id, readLine("New text: ")))
      case None     => println(s"No bucket-list entry with ID $input.")
    }
  }

  private def removeBucketListEntry(user: User, suppliedId: String): Unit = {
    val id = if suppliedId.nonEmpty then suppliedId else readLine("Entry ID to remove: ")
    idFromString(id).filter(user._2.currentState.bucketList.contains) match
        case Some(dot) => mutate(user)(_.removeBucketListEntry(dot))
        case None      => println(s"No bucket-list entry with ID $id.")
  }

  private def addExpenseFromPrompt(user: User, firstPart: String): Unit = {
    val description = if firstPart.nonEmpty then firstPart else readLine("Description: ")
    addExpense(user, description, readLine("Amount (for example 12.50 €): "))
  }

  private def editExpense(user: User): Unit = {
    val input = readLine("Expense ID: ")
    val id    = idFromString(input).filter(user._2.currentState.expenses.contains) match {
      case Some(id) => id
      case None     =>
        println(s"No expense with ID $input.")
        return
    }
    println("1) Change description  2) Change amount  3) Change comment")
    readLine("Choose 1, 2, or 3: ") match {
      case "1" => mutate(user)(_.setExpenseDescription(id, readLine("New description: ")))
      case "2" => mutate(user)(_.setExpenseAmount(id, readLine("New amount: ")))
      case "3" => mutate(user)(_.setExpenseComment(id, readLine("New comment: ")))
      case _   => println("No change made.")
    }
  }

  private def removeExpense(user: User, suppliedId: String): Unit = {
    val id = if suppliedId.nonEmpty then suppliedId else readLine("Expense ID to remove: ")
    idFromString(id).filter(user._2.currentState.expenses.contains) match
        case Some(dot) => mutate(user)(_.removeExpense(dot))
        case None      => println(s"No expense with ID $id.")
  }

  private def createInvite(user: User, name: String): (String, String) = {
    val (read, write) = user._2.availablePermissions.getOrElse(
      publicId(user),
      (PermissionTree.empty, PermissionTree.empty)
    )
    val selectedRead  = selectPermissions("read", read)
    val selectedWrite = selectPermissions("write", write)
    val invitation    = user._2.createInvitation
    val invitee       = PublicIdentity.fromRawPublicKeyBytes(Ed25519Util.publicKeyToRawPublicKeyBytes(invitation.identityKey.getPublic))
    user._2.grantPermissions(invitee, selectedRead, selectedWrite)
    name -> invitation.encode
  }

  private def selectPermissions(kind: String, available: PermissionTree): PermissionTree = {
    val sections = Seq("title", "bucketList", "expenses")
      .map(path => path -> PermissionTree.fromPath(path))
      .filter((_, permission) => permission <= available)
    if sections.isEmpty then {
      println(s"No $kind permissions can be delegated.")
      return PermissionTree.empty
    }

    println(s"Select $kind permissions for the invitee (comma-separated numbers, or blank for none):")
    sections.zipWithIndex.foreach { case ((path, _), index) => println(s"  ${index + 1}) $path") }
    val selected = readLine("Selection: ")
    if selected.isEmpty then PermissionTree.empty
    else {
      val supplied = selected.split(",").map(_.trim)
      val indices = supplied.flatMap { value =>
        value.toIntOption.filter(index => index >= 1 && index <= sections.size)
          .orElse(sections.indexWhere(_._1.equalsIgnoreCase(value)) match {
            case -1    => None
            case index => Some(index + 1)
          })
      }.toSet
      val valid    = indices.filter(index => index >= 1 && index <= sections.size)
      if indices.size < supplied.length then println("Ignoring invalid permission selections.")
      valid.foldLeft(PermissionTree.empty) { (permissions, index) =>
        permissions.merge(sections(index - 1)._2)
      }
    }
  }

  private def showPermissions(user: User): Unit = {
    val permissions = user._2.availablePermissions
    if permissions.isEmpty then println("No permission records are available.")
    else
        permissions.toSeq.sortBy(_._1.id).zipWithIndex.foreach { case ((identity, (read, write)), index) =>
          println(s"${index + 1}) ${identity.id}  read=$read  write=$write")
        }
  }

  private def delegatePermissions(user: User): Unit = {
    val sync       = user._2
    val recipients = sync.availablePermissions.keys.filterNot(_ == publicId(user)).toSeq.sortBy(_.id)
    if recipients.isEmpty then println("There are no other replicas to delegate permissions to.")
    else {
      recipients.zipWithIndex.foreach { case (identity, index) =>
        println(s"${index + 1}) ${identity.id}")
      }
      val selected = readLine("Recipient number: ").toIntOption
      selected.filter(n => n >= 1 && n <= recipients.size) match {
        case Some(n) =>
          val recipient     = recipients(n - 1)
          val (read, write) = sync.availablePermissions(recipient)
          sync.grantPermissions(recipient, read, write)
          println("Delegated the permissions currently held by that replica.")
        case None => println("Invalid recipient number.")
      }
    }
  }

  private def changeTitle(user: User, value: String): Unit =
    mutate(user)(_.setTitle(value))

  private def addBucketListEntry(user: User, value: String): Unit =
    mutate(user)(_.addBucketListEntry(value))

  private def addExpense(user: User, description: String, amount: String): Unit =
    mutate(user)(_.addExpense(description, amount))

  private def mutate(user: User)(change: ReplicaId ?=> TravelPlan => TravelPlan): Unit = {
    given ReplicaId = ReplicaId(Uid(user._1.getPublic.id))
    user._2.mutateState(change)
  }

  private def publicId(user: User): PublicIdentity = user._1.getPublic

  private def printHelp(): Unit =
    println("""Commands:
              |  show / list                  Show the latest travel plan
              |  title <text>                 Change the title
              |  add-entry <text>             Add a bucket-list entry
              |  edit-entry                   Edit an entry by ID
              |  remove-entry [id]            Remove a bucket-list entry
              |  add-expense [description]    Add an expense
              |  edit-expense                 Edit an expense by ID
              |  remove-expense [id]          Remove an expense
              |  invite <name>                Create a named invitation
              |  join <name> [invitation]     Join as a named user
              |  switch <name>                Act as another joined user
              |  users                        List joined users
              |  permissions                  List known replicas and permissions
              |  delegate                     Re-delegate a replica's current permissions
              |  help                         Show these commands
              |  quit / exit                  Stop the app""".stripMargin)

  private def readLine(prompt: String): String = {
    print(prompt)
    Option(StdIn.readLine()).getOrElse("").trim
  }

  private object TpmFactory {
    def createAsRootOfTrust(): User = {
      val identity     = IdentityFactory.createNewIdentity
      val genesisEvent = AuthzEvent.createGenesis(identity)
      val sync         = new SyncImpl[TravelPlan](identity, genesisEvent.hash, Some(genesisEvent), _ => ())
      sync.start()
      identity -> sync
    }

    def createByJoining(invite: String): User = {
      val invitation = SyncInvitation.decode(invite)
      val identity   = IdentityFactory.fromIdentityKey(invitation.identityKey)
      val sync       = new SyncImpl[TravelPlan](identity, invitation.genesis, onStateChange = _ => ())
      sync.start()
      sync.connect(invitation.inviter, invitation.joinAddress)
      identity -> sync
    }
  }
}
