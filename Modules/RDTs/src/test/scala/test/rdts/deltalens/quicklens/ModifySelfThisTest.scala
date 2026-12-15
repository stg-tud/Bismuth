package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import test.rdts.deltalens.quicklens.ModifySelfThisTest.*
import rdts.syntax.deltalens.*

object ModifySelfThisTest {

  case class State(x: Int) derives Bottom { self =>

    def mod: State = this.deltaModify(_.x).setTo(1)
  }

  trait A {
    def a: Unit
  }

  case class State1(x: Int) extends A derives Bottom { self: A =>

    def mod: State1 = this.deltaModify(_.x).setTo(1)

    def a: Unit = ()
  }
}

class ModifySelfThisTest extends munit.FunSuite {
  test("modify an object even in presence of self alias") {
    val s        = State(0)
    val modified = s.mod

    assertEquals(modified.x, 1)
  }

  test("modify an object even in presence of self type") {
    val s        = State(0)
    val modified = s.mod

    assertEquals(modified.x, 1)
  }
}
