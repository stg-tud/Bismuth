package test.rdts.deltalens.quicklens
import rdts.base.Bottom
import rdts.syntax.deltalens.*

class ModifyOptionAtOrElseTest extends munit.FunSuite {

  test("modify a Some") {
    assertEquals(deltaModify(Option(1))(_.atOrElse(3)).using(_ + 1), Option(2))
  }

  test("modify a None with default") {
    assertEquals(deltaModify(None: Option[Int])(_.atOrElse(3)).using(_ + 1), Option(4))
  }

  test("modify a Option in a case class hierarchy") {
    case class Foo(a: Int) derives Bottom
    case class Bar(foo: Foo) derives Bottom
    case class BarOpt(maybeBar: Option[Bar]) derives Bottom
    case class BazOpt(barOpt: BarOpt) derives Bottom
    assertEquals(
      deltaModify(BazOpt(BarOpt(None)))(_.barOpt.maybeBar.atOrElse(Bar(Foo(5))).foo.a).using(_ + 1),
      BazOpt(BarOpt(Some(Bar(Foo(6)))))
    )
  }
}
