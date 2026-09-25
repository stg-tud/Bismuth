package ex2026calendar

import ex2026calendar.Calendar
import munit.FunSuite
import rdts.base.{LocalUid, Uid}

import pprint.*

// TODO: generate automatically

class CommunicationTest extends FunSuite {
  //TODO: local uid ??
  given uid: LocalUid              = LocalUid(Uid.gen())
  private def freshUid(): LocalUid = LocalUid(Uid.gen())

  case class TestReplica(val uid: LocalUid, var state: Calendar = Calendar.empty) {
    def mutate(mutator: Calendar => Calendar): Calendar = {
      val delta = mutator(state)
      state = state.merge(delta)
      delta
    }

    def mergeDelta(delta: Calendar): Unit = {
      state = state.merge(delta)
    }
  }

  test("uid") {
    val uidA = freshUid()
    val uidB = freshUid()
    val replicaA = new TestReplica(uidA)
    val replicaB = new TestReplica(uidB)

    pprintln(replicaA)
    pprintln(uidA)

    assertNotEquals(uidA, uidB)
  }

  test("SetName") {
    val uidA = freshUid()
    val uidB = freshUid()
    val replicaA = new TestReplica(uidA)
    val replicaB = new TestReplica(uidB)

    val delta = replicaA.mutate(_.setName("University"))
    replicaB.mergeDelta(delta)

    assertEquals(replicaA.state.name.read, "University")
    assertEquals(replicaB.state.name.read, "University")
  }

  test("AddEvent") {
    val uidA = freshUid()
    val uidB = freshUid()
    val replicaA = new TestReplica(uidA, Calendar.empty.setName("University"))
    val replicaB = new TestReplica(uidB, Calendar.empty.setName("University"))

    assertEquals(replicaA.state.name.read, "University")
    assertEquals(replicaB.state.name.read, "University")

    val delta = replicaA.mutate(
      _.addEvent("Lecture", "9:00", "11:40", "Audimax")(using replicaA.uid)
    )
    replicaB.mergeDelta(delta)

    val eventsA = replicaA.state.events.inner
    val eventsB = replicaB.state.events.inner

    assertEquals(eventsA.size, 1)
    assertEquals(eventsB.size, 1)

    val eventId = eventsA.keys.head
    eventsB.get(eventId).foreach { eventB =>
      val eventA = eventsA(eventId).value
      val eventBVal = eventB.value
      assertEquals(eventA.title.read, eventBVal.title.read)
      assertEquals(eventA.start.read, eventBVal.start.read)
      assertEquals(eventA.end.read, eventBVal.end.read)
      assertEquals(eventA.notes.read, eventBVal.notes.read)
    }
    // in case A event id doesnt exist in B
    assert(eventsB.contains(eventId), "Event ID not found in replica B")
    pprintln(replicaA)
  }

  test("UpdateName") {
    val uidA = freshUid()
    val uidB = freshUid()
    val replicaA = new TestReplica(uidA, Calendar.empty.setName("OldName"))
    val replicaB = new TestReplica(uidB, Calendar.empty.setName("OldName"))

    assertEquals(replicaA.state.name.read, "OldName")
    assertEquals(replicaB.state.name.read, "OldName")

    val delta = replicaA.mutate(_.setName("NewName"))
    replicaB.mergeDelta(delta)

    assertEquals(replicaA.state.name.read, "NewName")
    assertEquals(replicaB.state.name.read, "NewName")

    // TODO: better way of testing? closer to what actually happens
//    var cal = Calendar.empty
//    cal = cal.merge(cal.setName("OldName"))
//    assertEquals(cal.name.read, "OldName")
//    cal = cal.merge(cal.setName("NewName"))
//    assertEquals(cal.name.read, "NewName")
//
//    val deltaA = cal.setName("A")
//    val deltaB = cal.setName("B")
//
//    assertEquals(cal.merge(deltaA).merge(deltaB).name.read, "B")
//    assertEquals(cal.merge(deltaB).merge(deltaA).name.read, "B")
  }

  test("UpdateEvent") {
    val uidA = freshUid()
    val uidB = freshUid()
    val replicaA = new TestReplica(uidA, Calendar.empty.setName("University"))
    val replicaB = new TestReplica(uidB, Calendar.empty.setName("University"))

  }
}
