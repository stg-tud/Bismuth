package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

import java.util.NoSuchElementException

class ModifyOptionAtTest extends munit.FunSuite {

  test("modify a Option with case class item") {
    assertEquals(deltaModify(Option(1))(_.at).using(_ + 1), Option(2))
  }

  test("modify a Option in a case class hierarchy") {
    case class Foo(a: Int) derives Bottom
    case class Bar(foo: Foo) derives Bottom
    case class BarOpt(maybeBar: Option[Bar]) derives Bottom
    case class BazOpt(barOpt: BarOpt) derives Bottom
    assertEquals(
      deltaModify(BazOpt(BarOpt(Some(Bar(Foo(4))))))(_.barOpt.maybeBar.at.foo.a).using(_ + 1),
      BazOpt(BarOpt(Some(Bar(Foo(5)))))
    )
  }

  test("crashes on missing key") {
    intercept[NoSuchElementException] {
      deltaModify(Option.empty[Int])(_.at).using(_ + 1)
    }
  }
}
