package test.rdts.deltalens.quicklens.scala3

import test.rdts.deltalens.quicklens.scala3.ModifyAndTypeTest.*
import test.rdts.deltalens.quicklens.given
import rdts.base.Bottom
import rdts.syntax.deltalens.*

object ModifyAndTypeTest {
  case class A(a: Int) extends B derives Bottom
  trait B {
    def a: Int
  }

  case class A1(a: Int) derives Bottom
  // anonymous intersections have no Mirror
  given Bottom[A1 & B] = Bottom.provide(new A1(0) with B)

  sealed trait T
  case class C(a: Int) extends T with B

  sealed trait T1
  case class C1(a: Int) extends T1
}

class ModifyAndTypeTest extends munit.FunSuite {
  test("modify an & type object") {
    val ab: A & B = A(0)

    val modified = ab.deltaModify(_.a).setTo(1)

    assertEquals(modified.a, 1)
  }

  test("modify an & type object 1") {
    val ab: B & A = A(0)

    val modified = ab.deltaModify(_.a).setTo(1)

    assertEquals(modified.a, 1)
  }

  test("modify an & type object 2") {
    val ab: B & A1 = new A1(0) with B

    val modified = ab.deltaModify(_.a).setTo(1)

    assertEquals(modified.a, 1)
  }

  test("modify an & type object 3") {
    val ab: A1 & B = new A1(0) with B

    val modified = ab.deltaModify(_.a).setTo(1)

    assertEquals(modified.a, 1)
  }

  // TODO this is an implemenation limitation for now, since anonymous classes crash on runtime
  // it should "modify an & type object with a sealed trait" in {
  //   val tb: T & B = C(0)

  //   val modified = tb.deltaModify(_.a).setTo(1)

  //   modified.a shouldBe 1
  // }

  // it should "modify an & type object with a sealed trait 1" in {
  //   val tb: B & T = C(0)

  //   val modified = tb.deltaModify(_.a).setTo(1)

  //   modified.a shouldBe 1
  // }

  // it should "modify an & type object with a sealed trait 2" in {
  //   val tb: B & T1 = new C1(0) with B

  //   val modified = tb.deltaModify(_.a).setTo(1)

  //   modified.a shouldBe 1
  // }

  // it should "modify an & type object with a sealed trait 3" in {
  //   val tb: T1 & B = new C1(0) with B

  //   val modified = tb.deltaModify(_.a).setTo(1)

  //   modified.a shouldBe 1
  // }
}
