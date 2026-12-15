package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyEachTest extends munit.FunSuite {
  test("modify a single-nested optional case class field") {
    assertEquals(deltaModify(x4)(_.x5.each.name).using(duplicate), x4dup)
  }

  test("modify a single-nested optional case class field (pimped)") {
    assertEquals(x4.deltaModify(_.x5.each.name).using(duplicate), x4dup)
  }

  test("modify multiple deeply-nested optional case class field") {
    assertEquals(deltaModify(x1)(_.x2.x3.each.x4.x5.each.name).using(duplicate), x1dup)
  }

  test("not modify an optional case class field if it is none") {
    assertEquals(deltaModify(x1none)(_.x2.x3.each.x4.x5.each.name).using(duplicate), x1none)
    assertEquals(deltaModify(x4none)(_.x5.each.name).using(duplicate), x4none)
  }

  test("modify both lists and options") {
    assertEquals(deltaModify(y1)(_.y2.y3.each.y4.each.name).using(duplicate), y1dup)
  }

  test("allow .each at the end") {
    assertEquals(deltaModify(z1)(_.name.each).using(duplicate), z1dup)
  }
}
