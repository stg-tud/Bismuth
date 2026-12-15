package test.rdts.deltalens

import rdts.base.{Bottom, ReplicaId}
import rdts.datatypes.LastWriterWins
import rdts.syntax.deltalens.*

class PatchTest extends munit.FunSuite {

  given Bottom[Int]    = Bottom.provide(0)
  given Bottom[String] = Bottom.provide("")
  given Bottom[List[String]] = Bottom.provide(Nil)

  case class Address(street: String, zip: Int) derives Bottom
  case class Person(name: String, age: Int, address: Address, nick: Option[String]) derives Bottom
  case class Registry(people: Map[String, Person], tags: List[String]) derives Bottom

  // the first case is bottom, setting a field to it would be lost
  enum Status derives Bottom:
      case Busy(task: String, progress: Int)
      case Idle
  given Bottom[Status.Busy] = Bottom.derived
  case class Worker(name: String, status: Status) derives Bottom
  val worker: Worker = Worker("w", Status.Busy("build", 10))

  val alice: Person = Person("Alice", 30, Address("Main St", 12345), Some("Al"))
  val bob: Person   = Person("Bob", 25, Address("2nd St", 11111), None)
  val reg: Registry = Registry(Map("a" -> alice, "b" -> bob), List("x", "y", "z"))

  inline def roundtrip[S](s: S)(inline delta: S => S): S = s.patch(delta(s))

  test("bottom is identity") {
    assertEquals(alice.patch(Bottom.empty[Person]), alice)
    assertEquals(Bottom.empty[Person].patch(alice), alice)
  }

  test("top level field") {
    assertEquals(roundtrip(alice)(_.deltaModify(_.age).using(_ + 1)), alice.copy(age = 31))
  }

  test("nested field, without a Patch instance for the nested class") {
    assertEquals(
      roundtrip(alice)(_.deltaModify(_.address.zip).using(_ + 1)),
      alice.copy(address = alice.address.copy(zip = 12346))
    )
  }

  test("option") {
    assertEquals(roundtrip(alice)(_.deltaModify(_.nick.each).using(_ + "!")), alice.copy(nick = Some("Al!")))
  }

  test("map entry") {
    assertEquals(
      roundtrip(reg)(_.deltaModify(_.people.at("b").address.street).setTo("3rd St")),
      reg.copy(people = reg.people.updated("b", bob.copy(address = bob.address.copy(street = "3rd St"))))
    )
  }

  test("list index") {
    assertEquals(roundtrip(reg)(_.deltaModify(_.tags.at(1)).setTo("Y")), reg.copy(tags = List("x", "Y", "z")))
  }

  test("multiple paths") {
    assertEquals(
      roundtrip(alice)(_.deltaModifyAll(_.name, _.address.street).using(_.toUpperCase)),
      alice.copy(name = "ALICE", address = alice.address.copy(street = "MAIN ST"))
    )
  }

  test("setting to bottom is lost") {
    assertEquals(roundtrip(alice)(_.deltaModify(_.age).setTo(0)), alice)
  }

  test("sum: same case is patched field-wise") {
    assertEquals(
      roundtrip(worker)(_.deltaModify(_.status.when[Status.Busy].progress).using(_ + 1)),
      worker.copy(status = Status.Busy("build", 11))
    )
  }

  test("sum: enum case replaces") {
    assertEquals(roundtrip(worker)(_.deltaModify(_.status).setTo(Status.Idle)), worker.copy(status = Status.Idle))
    val idle = worker.copy(status = Status.Idle)
    assertEquals(roundtrip(idle)(_.deltaModify(_.status).setTo(Status.Busy("x", 1))), idle.copy(status = Status.Busy("x", 1)))
  }

  test("sum: untouched field keeps its case") {
    assertEquals(roundtrip(worker)(_.deltaModify(_.name).setTo("v")), worker.copy(name = "v"))
  }

  test("case classes with unpatchable fields (RDTs) are replaced as a whole") {
    given ReplicaId = ReplicaId.predefined("patch-test")
    case class Doc(title: LastWriterWins[String], body: String) derives Bottom
    val doc = Doc(LastWriterWins.now("a"), "body")
    val title = doc.title.write("b")
    assertEquals(roundtrip(doc)(_.deltaModify(_.title).setTo(title)), doc.copy(title = title))
  }
}
