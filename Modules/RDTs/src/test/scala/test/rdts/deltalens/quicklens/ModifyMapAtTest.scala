package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyMapAtTest extends munit.FunSuite {

  test("modify a non-nested map with case class item") {
    assertEquals(deltaModify(m1)(_.at("K1").a5.name).using(duplicate), m1dup)
  }

  test("modify a non-nested map with atOrElse") {
    assertEquals(deltaModify(m1)(_.atOrElse("K1", A4(A5("d4"))).a5.name).using(duplicate), m1dup)
    assertEquals(deltaModify(m1)(_.atOrElse("K1", ???).a5.name).using(duplicate), m1dup)
    assertEquals(deltaModify(m1)(_.atOrElse("K4", A4(A5("d4"))).a5.name).using(duplicate), m1missingdup)
  }

  test("modify a non-nested sorted map with case class item") {
    assertEquals(deltaModify(ms1)(_.at("K1").a5.name).using(duplicate), m1dup)
  }

  test("modify a non-nested hash map with case class item") {
    assertEquals(deltaModify(mh1)(_.at("K1").a5.name).using(duplicate), m1dup)
  }

  test("modify a non-nested listed map with case class item") {
    assertEquals(deltaModify(ml1)(_.at("K1").a5.name).using(duplicate), m1dup)
  }

  test("modify a nested map using at") {
    assertEquals(deltaModify(m2)(_.m3.at("K1").a5.name).using(duplicate), m2dup)
  }

  test("modify a nested map using atOrElse") {
    assertEquals(deltaModify(m2)(_.m3.atOrElse("K4", A4(A5("d4"))).a5.name).using(duplicate), m2missingdup)
  }

  test("eachWhere on a map only keeps the matching entries") {
    assertEquals(
      deltaModify(m1)(_.eachWhere(_.a5.name != "d2").a5.name).using(duplicate),
      Map("K1" -> A4(A5("d1d1")), "K3" -> A4(A5("d3d3")))
    )
  }

  test("modify a non-nested map using each") {
    assertEquals(deltaModify(m1)(_.each.a5.name).using(duplicate), m1dupEach)
  }

  test("modify a non-nested sorted map using each") {
    assertEquals(deltaModify(ms1)(_.each.a5.name).using(duplicate), m1dupEach)
  }

  test("modify a non-nested hash map using each") {
    assertEquals(deltaModify(mh1)(_.each.a5.name).using(duplicate), m1dupEach)
  }

  test("modify a non-nested list map using each") {
    assertEquals(deltaModify(ml1)(_.each.a5.name).using(duplicate), m1dupEach)
  }

  test("throw an exception if there's no such element") {
    intercept[NoSuchElementException] {
      deltaModify(m1)(_.at("K0").a5.name).using(duplicate)
    }
  }

  test("modify a map using at with a derived class") {
    class C
    object D extends C
    val m        = Map[C, String](D -> "")
    val expected = Map(D -> "x")
    assert(deltaModify(m)(_.at(D)).setTo("x") == expected)
  }
}
