package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyEachWhereTest extends munit.FunSuite {
  test("modify a single-nested optional case class field only if the condition returns true") {
    assertEquals(deltaModify(x4)(_.x5.eachWhere(_ => true).name).using(duplicate), x4dup)
    assertEquals(deltaModify(x4)(_.x5.eachWhere(_ => false).name).using(duplicate), x4none)
  }

  test("modify a single-nested optional case class field (pimped) only if the condition returns true") {
    assertEquals(x4.deltaModify(_.x5.eachWhere(_ => true).name).using(duplicate), x4dup)
    assertEquals(x4.deltaModify(_.x5.eachWhere(_ => false).name).using(duplicate), x4none)
  }

  test("modify be able to eachWhere a lambda") {
    val foo = true
    assertEquals(x4.deltaModify(_.x5.eachWhere(_ => foo).name).using(duplicate), x4dup)
    val bar = false
    assertEquals(x1.deltaModify(_.x2.x3.eachWhere(_ => bar).x4.x5.eachWhere(_ => bar).name).using(duplicate), x1none)
  }

  test("modify be able to eachWhere a lambda 1") {
    val one = "1"
    person
      .deltaModify(_.addresses.each.street.eachWhere(_.name.startsWith(one)).name)
      .using(_.toUpperCase)
  }

  test("allow referencing local variable") {
    val zmienna = "d"
    assertEquals(deltaModify(z1)(_.name.eachWhere(_.startsWith(zmienna))).using(duplicate), z1dup)
  }

  test("allow referencing local variable 1") {
    val lang2 = "hey"

    assertEquals(
      Seq(Foo("asdf"))
        .deltaModify(_.eachWhere(_.field != lang2).field)
        .setTo(lang2),
      Seq(Foo("hey"))
    )
  }

  test("produce None for an optional value that does not match the condition") {
    assertEquals(deltaModify(z1)(_.name.eachWhere(_ => false)).using(duplicate), Z1(None))
  }

  test("not modify an optional case class field if it is none regardless of the condition") {
    assertEquals(deltaModify(x4none)(_.x5.eachWhere(_ => true).name).using(duplicate), x4none)
    assertEquals(deltaModify(x4none)(_.x5.eachWhere(_ => false).name).using(duplicate), x4none)
  }

  test("modify only those list elements where the condition returns true") {
    assertEquals(
      deltaModify(y1)(_.y2.y3.eachWhere(_.y4.map(_.name) == Some("d2")).y4.each.name)
        .using(duplicate),
      // non-matching list elements are bottom
      Y1(Y2(List(Y3(None), Y3(Some(Y4("d2d2"))), Y3(None))))
    )
  }

  test("allow .each at then end only if the condition returns true") {
    assertEquals(deltaModify(z1)(_.name.eachWhere(_.startsWith("d"))).using(duplicate), z1dup)
    assertEquals(deltaModify(z1)(_.name.eachWhere(_.startsWith("e"))).using(duplicate), Z1(None))
  }
}
