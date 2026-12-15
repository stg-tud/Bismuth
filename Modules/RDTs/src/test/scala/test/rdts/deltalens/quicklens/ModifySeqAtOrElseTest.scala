package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

class ModifySeqAtOrElseTest extends munit.FunSuite {

  case class Item(name: String) derives Bottom

  test("modify an existing element using atOrElse") {
    val items = List(Item("a"), Item("b"))
    assertEquals(
      deltaModify(items)(_.atOrElse(1, Item("default")).name).using(_.toUpperCase),
      List(Item(""), Item("B"))
    )
  }

  test("place the modified default at a missing index") {
    val items = List(Item("a"), Item("b"))
    assertEquals(
      deltaModify(items)(_.atOrElse(5, Item("default")).name).using(_.toUpperCase),
      // positions before the index (including the gap after the current end) are bottom
      List(Item(""), Item(""), Item(""), Item(""), Item(""), Item("DEFAULT"))
    )
  }

  test("append the modified default on an empty sequence") {
    val items = List.empty[Item]
    assertEquals(
      deltaModify(items)(_.atOrElse(0, Item("default")).name).using(_.toUpperCase),
      List(Item("DEFAULT"))
    )
  }

  test("throw for a negative index") {
    val items = List(Item("a"), Item("b"))
    intercept[IndexOutOfBoundsException] {
      deltaModify(items)(_.atOrElse(-1, Item("default")).name).using(_.toUpperCase)
    }
  }
}
