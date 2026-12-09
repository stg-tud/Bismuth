package ex2027policies.openTravelPlanner

import channels.crypto.PrivateIdentity
import ex2027policies.openTravelPlanner.{ScopedSync, TravelPlanSync}
import rdts.base.{ReplicaId, Uid}
import rdts.filters.PermissionTree

import scala.collection.mutable
import scala.io.StdIn

/** Terminal interface for creating, joining, and editing a capability-protected shared travel plan. */
object TerminalTravelPlannerApp {
  private type User = (PrivateIdentity, TravelPlanSync[TravelPlan])

  def main(args: Array[String]): Unit = {
    println("Scoped Travel Planner")
    openPlan().foreach { case (name, user) => runCommands(name, user) }
  }

  private def openPlan(): Option[(String, User)] = {
    println("1 Create a new travel plan")
    println("2 Join with an invitation")
    readLine("Choose 1 or 2: ") match {
      case "1" =>
        val name = readLine("Your name: ")
        val user = ScopedFactory.createAsRoot()
        changeTitle(user, "Portugal Trip")
        addBucketListEntry(user, "Porto")
        addBucketListEntry(user, "Lisbon")
        addBucketListEntry(user, "Faro")
        addExpense(user, "Ice Cream", "3.14 €")
        Some(name -> user)
      case "2" =>
        val name   = readLine("Your name: ")
        val invite = readLine("Invitation: ")
        try Some(name -> ScopedFactory.createByJoining(invite))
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
    println(s"Scoped travel plan started as $activeName. Invitations grant the permissions you select.")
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
              val invitation = createInvite(user)
              pendingInvitations(argument) = invitation
              println(s"Invitation for $argument:")
              println(invitation)
            case "invite" =>
              val invitation = createInvite(user)
              println("Scoped invitation:")
              println(invitation)
            case "join" if argument.nonEmpty =>
              val joinParts  = argument.split("\\s+", 2)
              val name       = joinParts(0)
              val invitation = if joinParts.length > 1 then Some(joinParts(1)) else pendingInvitations.get(name)
              invitation match {
                case Some(code) if !users.contains(name) =>
                  users(name) = ScopedFactory.createByJoining(code)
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
            case "permissions"         => showPermissions(user)
            case "delegate"            => delegatePermissions(user)
            case "sync"                => syncReplicas(argument, users)
            case "help"                => printHelp()
            case "q" | "quit" | "exit" => running = false
            case ""                    => ()
            case _                     => println("Unknown or incomplete command. Type 'help' for commands.")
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
    state.bucketList.inner.toSeq.sortBy(_._1).foreach { case (id, entry) =>
      println(s"  $id  ${entry.value.read}")
    }
    println("Expenses:")
    state.expenses.inner.toSeq.sortBy(_._1).foreach { case (id, entry) =>
      val expense     = entry.value
      val description = expense.description.read.getOrElse("")
      val amount      = expense.amount.read.getOrElse("")
      val comment     = expense.comment.read.getOrElse("")
      println(s"  $id  $description | $amount${if comment.nonEmpty then s" | $comment" else ""}")
    }
    println()
  }

  private def editEntry(user: User): Unit = {
    val id   = readLine("Entry ID: ")
    val text = readLine("New text: ")
    mutate(user, PlanScope.BucketListEntry(id))(_.setBucketListEntryText(id, text))
  }

  private def removeBucketListEntry(user: User, suppliedId: String): Unit = {
    val id = if suppliedId.nonEmpty then suppliedId else readLine("Entry ID to remove: ")
    if user._2.currentState.bucketList.inner.contains(id) then
        mutate(user, PlanScope.BucketListRemoval)(_.removeBucketListEntry(id))
    else println(s"No bucket-list entry with ID $id.")
  }

  private def addExpenseFromPrompt(user: User, firstPart: String): Unit = {
    val description = if firstPart.nonEmpty then firstPart else readLine("Description: ")
    addExpense(user, description, readLine("Amount (for example 12.50 €): "))
  }

  private def editExpense(user: User): Unit = {
    val id = readLine("Expense ID: ")
    println("1) Change description  2) Change amount  3) Change comment")
    readLine("Choose 1, 2, or 3: ") match {
      case "1" =>
        mutate(user, PlanScope.ExpenseValueField(id, ExpenseField.Description))(
          _.setExpenseDescription(id, readLine("New description: "))
        )
      case "2" =>
        mutate(user, PlanScope.ExpenseValueField(id, ExpenseField.Amount))(
          _.setExpenseAmount(id, readLine("New amount: "))
        )
      case "3" =>
        mutate(user, PlanScope.ExpenseValueField(id, ExpenseField.Comment))(
          _.setExpenseComment(id, readLine("New comment: "))
        )
      case _ => println("No change made.")
    }
  }

  private def removeExpense(user: User, suppliedId: String): Unit = {
    val id = if suppliedId.nonEmpty then suppliedId else readLine("Expense ID to remove: ")
    if user._2.currentState.expenses.inner.contains(id) then
        mutate(user, PlanScope.ExpenseRemoval)(_.removeExpense(id))
    else println(s"No expense with ID $id.")
  }

  private def createInvite(user: User): String = {
    val (availableRead, availableWrite) = user._2.availablePermissions.getOrElse(
      user._1.getPublic,
      (PermissionTree.empty, PermissionTree.empty)
    )
    val selectedRead  = selectPermissions("read", availableRead, "the invitee")
    val selectedWrite = selectPermissions("write", availableWrite, "the invitee")
    // to ensure write <= read
    val effectiveRead = selectedRead.merge(selectedWrite)
    if effectiveRead != selectedRead then
        println("Write permission includes read permission for the same paths.")
    user._2.createInvitation(effectiveRead, selectedWrite)
  }

  private def selectPermissions(kind: String, available: PermissionTree, recipient: String): PermissionTree = {
    val choices = Seq("title", "bucketList", "expenses")
      .map(path => path -> PermissionTree.fromPath(path))
      .filter((_, permission) => permission <= available)
    if choices.isEmpty then {
      println(s"No $kind permissions can be delegated.")
      return PermissionTree.empty
    }

    println(s"Select $kind permissions for $recipient (comma-separated numbers, or blank for none):")
    choices.zipWithIndex.foreach { case ((path, _), index) => println(s"  ${index + 1}) $path") }
    val supplied = readLine("Selection: ")
    if supplied.isEmpty then PermissionTree.empty
    else {
      val values  = supplied.split(",").map(_.trim)
      val indices = values.flatMap { value =>
        value.toIntOption.filter(index => index >= 1 && index <= choices.size)
          .orElse(choices.indexWhere(_._1.equalsIgnoreCase(value)) match {
            case -1    => None
            case index => Some(index + 1)
          })
      }.toSet
      if indices.size < values.length then println("Ignoring invalid permission selections.")
      indices.toSeq.sorted.foldLeft(PermissionTree.empty) { (permissions, index) =>
        permissions.merge(choices(index - 1)._2)
      }
    }
  }

  private def showPermissions(user: User): Unit = {
    val permissions = user._2.availablePermissions
    if permissions.isEmpty then println("No permission records are available.")
    else
        permissions.toSeq.sortBy(_._1.id).foreach { case (identity, (read, write)) =>
          println(s"${identity.id}  read=${read.toPathStringSet.toSeq.sorted.mkString(", ")}  " +
            s"write=${write.toPathStringSet.toSeq.sorted.mkString(", ")}")
        }
  }

  private def delegatePermissions(user: User): Unit = {
    val sync       = user._2
    val recipients = sync.availablePermissions.keys.filterNot(_ == user._1.getPublic).toSeq.sortBy(_.id)
    if recipients.isEmpty then println("There are no other replicas to delegate permissions to.")
    else {
      recipients.zipWithIndex.foreach { case (identity, index) => println(s"${index + 1}) ${identity.id}") }
      readLine("Recipient number: ").toIntOption.filter(n => n >= 1 && n <= recipients.size) match {
        case Some(index) =>
          val recipient           = recipients(index - 1)
          val (ownRead, ownWrite) = sync.availablePermissions.getOrElse(
            user._1.getPublic,
            (PermissionTree.empty, PermissionTree.empty)
          )
          val (recipientRead, recipientWrite) = sync.availablePermissions(recipient)
          val readAvailable                   = recipientRead.intersect(ownRead)
          val writeAvailable                  = recipientWrite.intersect(ownWrite)
          val read                            = selectPermissions("read", readAvailable, "the selected replica")
          val write                           = selectPermissions("write", writeAvailable, "the selected replica")
          val effectiveRead                   = read.merge(write)
          if effectiveRead != read then println("Write permission includes read permission for the same paths.")
          sync.grantPermissions(recipient, effectiveRead, write)
          println("Delegated the selected permissions.")
        case None => println("Invalid recipient number.")
      }
    }
  }

  private def syncReplicas(argument: String, users: mutable.Map[String, User]): Unit = {
    // TODO: 
    val names = argument.split("\\s+").filter(_.nonEmpty)
    if names.length != 2 then {
      println("Usage: sync <source-user> <target-user>")
      return
    }
    val source = users.getOrElse(names(0), throw new IllegalArgumentException(s"No joined user named ${names(0)}"))
    val target = users.getOrElse(names(1), throw new IllegalArgumentException(s"No joined user named ${names(1)}"))
    require(names(0) != names(1), "Choose two different replicas")
    val invitation = source._2.connectionInvitationFor(target._1)
    target._2.connect(invitation)
    println(s"Connected ${names(1)} to ${names(0)}; their replicas will sync in both directions.")
  }

  private def changeTitle(user: User, value: String): Unit =
    mutate(user, PlanScope.Title)(_.setTitle(value))

  private def addBucketListEntry(user: User, value: String): Unit = {
    val id = TravelPlan.newUniqueId()
    mutate(user, PlanScope.BucketListEntry(id))(_.addBucketListEntry(id, value))
  }

  private def addExpense(user: User, description: String, amount: String): Unit = {
    val id = TravelPlan.newUniqueId()
    mutate(user, PlanScope.Expense(id))(_.addExpense(id, description, amount))
  }

  private def mutate(user: User, scope: PlanScope)(change: ReplicaId ?=> TravelPlan => TravelPlan): Unit = {
    val replicaId = ReplicaId(Uid(user._1.getPublic.id))
    val delta     = change(using replicaId)(user._2.currentState)
    user._2.mutateState(ScopedPlanDelta(scope, delta))
  }

  private def printHelp(): Unit =
    println("""Commands:
              |  show / list                  Show the shared travel plan
              |  title <text>                 Change the title
              |  add-entry <text>             Add a bucket-list entry
              |  edit-entry                   Edit an entry by ID
              |  remove-entry [id]            Remove a bucket-list entry
              |  add-expense [description]    Add an expense
              |  edit-expense                 Edit an expense by ID
              |  remove-expense [id]          Remove an expense
              |  invite [name]                Create an invitation with selected permissions
              |  join <name> [invitation]     Join as a named local user
              |  switch <name>                Act as another local replica
              |  users                        List local replicas
              |  permissions                  List known replicas and their permissions
              |  delegate                     Delegate selected permissions to a replica
              |  sync <source> <target>       Connect two joined replicas and sync them
              |  help                         Show these commands
              |  quit / exit                  Stop the app""".stripMargin)

  private def readLine(prompt: String): String = {
    print(prompt)
    Option(StdIn.readLine()).getOrElse("").trim
  }

  private object ScopedFactory {
    def createAsRoot(): User = {
      val (identity, sync) = ScopedSync.createAsRoot(_ => ())
      identity -> sync
    }

    def createByJoining(invitation: String): User = {
      val (identity, sync) = ScopedSync.createByJoining(invitation, _ => ())
      identity -> sync
    }
  }
}
