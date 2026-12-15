package test.rdts.deltalens.quicklens
import rdts.base.Bottom
import test.rdts.deltalens.quicklens.ModifyAliasTest.*
import rdts.syntax.deltalens.*

object ModifyAliasTest {

  case class State(x: Int) derives Bottom

  type S = State

  sealed trait Expr derives Bottom {
    def i: Int
  }
  case class ListInt(i: Int) extends Expr derives Bottom

  type E = Expr
}

class ModifyAliasTest extends munit.FunSuite {
  test("modify an object declared using type alias") {
    val s: S     = State(0)
    val modified = s.deltaModify(_.x).setTo(1)

    assertEquals(modified.x, 1)
  }

  test("modify a sealed hierarchy declared using type alias") {
    val s: E     = ListInt(0)
    val modified = s.deltaModify(_.i).setTo(1)

    assertEquals(modified.i, 1)
  }
}
