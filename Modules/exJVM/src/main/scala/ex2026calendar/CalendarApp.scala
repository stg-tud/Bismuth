package ex2026calendar

import crypto.channels.IdentityFactory
import crypto.channels.PrivateIdentity
import crypto.PublicIdentity
import rdts.base.{LocalUid, Uid}
import pprint.*

import scala.io.StdIn

object CalendarApp {

  class Replica(val name: String, val identity: PrivateIdentity) {
    val publicIdentity: PublicIdentity = identity.getPublic
    val uid: LocalUid = LocalUid(Uid(publicIdentity.id))
    var state: Calendar = Calendar.empty

    /** Apply a mutator and return the delta (the new full state) */
    def mutate(mutator: Calendar => Calendar): Calendar = {
      val delta = mutator(state)
      state = state.merge(delta)
      delta
    }

    /** Merge a delta received from another replica */
    def merge(delta: Calendar): Unit = {
      state = state.merge(delta)
    }

    /** Pretty-print the current calendar */
    def show(): Unit = {
      println(s"Replica: $name (uid=${uid.uid.toString.take(8)}…)")
      println(s" Name: ${if (state.name.read.isEmpty) "<unset>" else state.name.read}")
      val events = state.events.inner
      if (events.isEmpty) {
        println("  Events: <none>")
      } else {
        println(s"  Events (${events.size}):")
        events.foreach { case (id, entry) =>
          val e = entry.value
          println(s"  [$id]")
          println(s"    title: ${e.title.read}")
          println(s"    start: ${e.start.read}")
          println(s"    end:   ${e.end.read}")
          println(s"    notes: ${e.notes.read}")
        }
      }
      println()
    }
  }

  def main(args: Array[String]): Unit = {
    print("Calendar App\n")

    // Create both users and their public identities before entering the menu loop.
    val alice = new Replica("Alice", IdentityFactory.createNewIdentity)
    val bob   = new Replica("Bob", IdentityFactory.createNewIdentity)

    // Alice creates the calendar before the user chooses an operation.
    given LocalUid = alice.uid
    alice.mutate(_.setName("Alice's Calendar"))
    println("Alice created a calendar. Choose an action to explore what the app can do.")

    var running = true
    while (running) {
      printMenu()
      StdIn.readLine("> ").trim match {
        case "1"  => doSetName(alice, bob)
        case "2"  => doAddEvent(alice, bob)
        case "3"  => doSetEventField(alice, bob)
        case "4"  => doSync(alice, bob)
        case "5"  => showBoth(alice, bob)
        case "6"  => doConcurrentTest(alice, bob)
        case "7"  => doReset(alice, bob)
        case "8"  => newIdentity()
        case "q" | "quit" | "exit" => running = false
        case other => println(s"Error: Unknown option: '$other'")
      }
    }
    println("Goodbye.")
  }

  private def printMenu(): Unit = {
    println("\nChoose an action:")
    println("1  Set calendar name (on Alice, then optionally sync)")
    println("2  Add an event (on Alice, then optionally sync)")
    println("3  Update an event field (title/start/end/notes)")
    println("4  Sync: copy Alice's state to Bob and vice versa (bidirectional merge)")
    println("5  Show both replicas")
    println("6  Run concurrent test (both add different events, then sync)")
    println("7  Reset both replicas to empty") //TODO ???
    println("8  Print new identity") //TODO ???
    println("q  Quit")
  }

  private def doSetName(alice: Replica, bob: Replica): Unit = {
    val newName = StdIn.readLine("New calendar name: ").trim
    if (newName.isEmpty) { println("Cancelled (empty name)."); return }
    given LocalUid = alice.uid
    val delta = alice.mutate(_.setName(newName))
    println(s"Info: Alice set name to '$newName'.")
    maybeSync(alice, bob, delta)
  }

  private def doAddEvent(alice: Replica, bob: Replica): Unit = {
    val title = StdIn.readLine("Title: ").trim
    val start = StdIn.readLine("Start: ").trim
    val end   = StdIn.readLine("End:   ").trim
    val notes = StdIn.readLine("Notes: ").trim
    given LocalUid = alice.uid
    val delta = alice.mutate(_.addEvent(title, start, end, notes))
    println(s"Info: Alice added event '$title'.")
    maybeSync(alice, bob, delta)
  }

  private def doSetEventField(alice: Replica, bob: Replica): Unit = {
    val events = alice.state.events.inner
    if (events.isEmpty) { println("No events on Alice – add one first."); return }
    println("Events on Alice:")
    events.keys.zipWithIndex.foreach { case (id, i) => println(s"  [$i] $id") }

    val idx = StdIn.readLine("Select event index: ").trim.toIntOption.getOrElse(-1)
    if (idx < 0 || idx >= events.size) {
      println("Error: Invalid index.")
      return
    }
    val eventId = events.keys.toList(idx)

    println("Which field? (title/start/end/notes)")
    val field = StdIn.readLine("> ").trim.toLowerCase
    val newValue = StdIn.readLine("New value: ").trim

    given LocalUid = alice.uid
    val delta = field match {
      case "title" => alice.mutate(_.setEventTitle(eventId, newValue))
      case "start" => alice.mutate(_.setEventStart(eventId, newValue))
      case "end"   => alice.mutate(_.setEventEnd(eventId, newValue))
      case "notes" => alice.mutate(_.setEventNotes(eventId, newValue))
      case _       => println(s"Error: Unknown field '$field'."); return
    }
    println(s"Info: Alice updated $field of event $eventId to '$newValue'.")
    maybeSync(alice, bob, delta)
  }

  private def doSync(alice: Replica, bob: Replica): Unit = {
    // Bidirectional merge: exchange full states
    val aliceDelta = alice.state
    val bobDelta   = bob.state
    alice.merge(bobDelta)
    bob.merge(aliceDelta)
    println("Info: Synced: Alice <-> Bob (full state exchange).")
  }

  private def showBoth(alice: Replica, bob: Replica): Unit = {
    alice.show()
    bob.show()
  }

  private def doConcurrentTest(alice: Replica, bob: Replica): Unit = {
    // Only aliceUid is in scope here
    val deltaA = {
      given LocalUid = alice.uid
      alice.mutate(_.addEvent("Alice's Event", "09:00", "10:00", "from Alice"))
    }
    // Only bobUid is in scope here
    val deltaB = {
      given LocalUid = bob.uid
      bob.mutate(_.addEvent("Bob's Event", "14:00", "15:00", "from Bob"))
    }

    println("Info: Both replicas added an event concurrently.")
    println("Before sync:")
    showBoth(alice, bob)

    alice.merge(deltaB)
    bob.merge(deltaA)
    println("After bidirectional sync:")
    showBoth(alice, bob)

    if (alice.state.events.inner.size == 2 && bob.state.events.inner.size == 2) {
      println("Info: Concurrent additions converged to the same set of events.")
    } else {
      println("Error: Divergence detected!")
    }
  }

  private def doReset(alice: Replica, bob: Replica): Unit = {
    alice.state = Calendar.empty
    bob.state   = Calendar.empty
    println("Info: Both replicas reset to empty.")
  }

  private def newIdentity(): Unit = {
    val identity = IdentityFactory.createNewIdentity
    println("Info: Fresh crypto identity:")
    pprintln(identity)
  }

  private def maybeSync(alice: Replica, bob: Replica, delta: Calendar): Unit = {
    val answer = StdIn.readLine("Sync this change to Bob? (y/n) ").trim.toLowerCase
    if (answer == "y" || answer == "yes") {
      bob.merge(delta)
      println("Info: Change synced to Bob.")
    }
  }
}
