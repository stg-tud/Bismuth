package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import test.rdts.deltalens.quicklens.TestData.duplicate
import rdts.syntax.deltalens.*

/** This test data is in the same file as the test to ensure correct compilation order. See
  * https://issues.scala-lang.org/browse/SI-7046.
  */
object SealedTestData {
  case class G(p1: Option[P1]) derives Bottom
  sealed trait P1 derives Bottom {
    def x: String
    def f: Option[String]
  }
  case class C1(x: String, f: Option[String]) extends P1 derives Bottom
  case class C2(x: String, f: Option[String]) extends P1 derives Bottom

  val p1: P1    = C2("c2", None)
  val p1dup: P1 = C2("c2c2", None)

  val g1: G        = G(Some(C1("c1", Some("c2"))))
  // fields of C1 not on the path are bottom
  val g1dup: G     = G(Some(C1("c1c1", None)))
  val g1eachdup: G = G(Some(C1("", Some("c2c2"))))

  sealed trait P2 derives Bottom {
    def x: String
  }
  case class C3(x: String) extends P2 derives Bottom
  sealed trait P3          extends P2 derives Bottom
  case class C4(x: String) extends P3 derives Bottom

  val p2: P2    = C4("c4")
  val p2dup: P2 = C4("c4c4")

  // example from the README

  sealed trait Pet derives Bottom { def name: String }
  case class Fish(name: String) extends Pet derives Bottom
  sealed trait LeggedPet        extends Pet derives Bottom
  case class Cat(name: String)  extends LeggedPet derives Bottom
  case class Dog(name: String)  extends LeggedPet derives Bottom

  val pets: List[Pet]       = List[Pet](Fish("Finn"), Cat("Catia"), Dog("Douglas"))
  val juniorPets: List[Pet] =
    List[Pet](Fish("Finn, Jr."), Cat("Catia, Jr."), Dog("Douglas, Jr."))
}

class SealedTest extends munit.FunSuite {
  import SealedTestData.*

  test("modify a field in a sealed trait") {
    assertEquals(deltaModify(p1)(_.x).using(duplicate), p1dup)
  }

  test("modify a field in a sealed trait through a Functor") {
    assertEquals(deltaModify(g1)(_.p1.each.x).using(duplicate), g1dup)
  }

  test("modify a Functor field in a sealed trait") {
    assertEquals(deltaModify(g1)(_.p1.each.f.each).using(duplicate), g1eachdup)
  }

  test("modify a field in a hierarchy of sealed traits") {
    assertEquals(deltaModify(p2)(_.x).using(duplicate), p2dup)
  }

  test("modify a list of pets from the example") {
    assertEquals(deltaModify(pets)(_.each.name).using(_ + ", Jr."), juniorPets)
  }
}
