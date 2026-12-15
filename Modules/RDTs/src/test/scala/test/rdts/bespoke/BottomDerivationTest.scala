package test.rdts.bespoke

import rdts.base.Bottom

object BottomDerivationTest {
  given Bottom[Int]    = Bottom.provide(0)
  given Bottom[String] = Bottom.provide("")

  case object Single derives Bottom

  enum Color derives Bottom:
      case Red, Green

  sealed trait Shape derives Bottom
  case class Circle(r: Int, c: Color) extends Shape
  case class Square(s: Int)           extends Shape

  // explicit instances for generic classes whose bottom does not need a `Bottom[A]` (`derives` would require one)
  enum Tree[+A]:
      case Leaf(value: Option[A])
      case Node(left: Int, right: Int)
  object Tree { given [A]: Bottom[Tree[A]] = Bottom.derived }

  case class Inner[A](a: Option[A], n: Int)
  object Inner { given [A]: Bottom[Inner[A]] = Bottom.derived }
  // manual instances
  case class Custom(n: Int)
  object Custom { given Bottom[Custom] = Bottom.provide(Custom(42)) }
  case class GenericCustom[A](n: Int)
  object GenericCustom { given manual[A]: Bottom[GenericCustom[A]] = Bottom.provide(GenericCustom(7)) }
  case class WithManual[A](c: Custom, g: GenericCustom[A])
  object WithManual { given [A]: Bottom[WithManual[A]] = Bottom.derived }

  sealed trait ManualHead derives Bottom
  case class First(n: Int) extends ManualHead
  object First { given Bottom[First] = Bottom.provide(First(3)) }
  case class Second(n: Int) extends ManualHead

  // nested types without instance are derived inline
  case class Plain(n: Int)
  enum PlainEnum:
      case A(p: Plain)
      case B
  case class UsesPlain[A](p: Plain, q: Plain, e: PlainEnum, o: Option[A])
  object UsesPlain { given [A]: Bottom[UsesPlain[A]] = Bottom.derived }

  // an instance only visible in the companion of a nested generic class
  case class Hidden(n: Int)
  case class HasHidden[A](h: Hidden)
  object HasHidden {
    given Bottom[Hidden]            = Bottom.provide(Hidden(5))
    given [A]: Bottom[HasHidden[A]] = Bottom.derived
  }
  case class NestsHidden[A](x: HasHidden[A])
  object NestsHidden { given [A]: Bottom[NestsHidden[A]] = Bottom.derived }

  case class Outer[A](x: Inner[A], y: Inner[A], shape: Shape, tree: Tree[A])
  object Outer { given [A]: Bottom[Outer[A]] = Bottom.derived }
}

class BottomDerivationTest extends munit.FunSuite {
  import BottomDerivationTest.*

  test("singleton") {
    assertEquals(Bottom[Single.type].empty, Single)
    assert(Bottom[Single.type].isEmpty(Single))
  }

  test("enum of singletons: first case") {
    assertEquals(Bottom[Color].empty, Color.Red)
    assert(Bottom[Color].isEmpty(Color.Red))
    assert(!Bottom[Color].isEmpty(Color.Green))
  }

  test("sealed trait: first case, derived without an own instance") {
    assertEquals(Bottom[Shape].empty, Circle(0, Color.Red))
    assert(Bottom[Shape].isEmpty(Circle(0, Color.Red)))
    assert(!Bottom[Shape].isEmpty(Circle(1, Color.Red)))
    assert(!Bottom[Shape].isEmpty(Circle(0, Color.Green)))
    assert(!Bottom[Shape].isEmpty(Square(0)))
  }

  test("generic enum") {
    assertEquals(Bottom[Tree[String]].empty, Tree.Leaf(None))
    assert(Bottom[Tree[String]].isEmpty(Tree.Leaf(None)))
    assert(!Bottom[Tree[String]].isEmpty(Tree.Leaf(Some("x"))))
    assert(!Bottom[Tree[String]].isEmpty(Tree.Node(0, 0)))
  }

  test("nested generic product with sums") {
    val b = Bottom[Outer[String]]
    assertEquals(b.empty, Outer(Inner(None, 0), Inner(None, 0), Circle(0, Color.Red), Tree.Leaf(None)))
    assert(b.isEmpty(b.empty))
    assert(!b.isEmpty(b.empty.copy(y = Inner(Some("x"), 0))))
    assert(!b.isEmpty(b.empty.copy(shape = Square(0))))
    assert(!b.isEmpty(b.empty.copy(tree = Tree.Leaf(Some("x")))))
    // the same nested type shares its bottom value
    assert(b.empty.x eq b.empty.y)
  }

  test("manual field instances are used, also generic given defs") {
    assertEquals(Bottom[WithManual[String]].empty, WithManual(Custom(42), GenericCustom(7)))
    assert(!Bottom[WithManual[String]].isEmpty(WithManual(Custom(0), GenericCustom(7))))
  }

  test("manual instance of the first case of a sum is used") {
    assertEquals(Bottom[ManualHead].empty, First(3))
    assert(!Bottom[ManualHead].isEmpty(First(0)))
  }

  test("lexical instance overrides the derived instance of a nested class") {
    given Bottom[Inner[String]] = Bottom.provide(Inner(Some("local"), 1))
    val b = Bottom.derived[Outer[String]]
    assertEquals(b.empty.x, Inner(Some("local"), 1))
    assertEquals(b.empty.y, Inner(Some("local"), 1))
  }

  test("instances from the companion of a nested generic class") {
    assertEquals(Bottom[NestsHidden[String]].empty, NestsHidden(HasHidden(Hidden(5))))
  }

  test("nested types without instance are derived and shared") {
    val b = Bottom[UsesPlain[String]]
    assertEquals(b.empty, UsesPlain(Plain(0), Plain(0), PlainEnum.A(Plain(0)), None))
    assert(b.empty.p eq b.empty.q)
    assert(b.isEmpty(b.empty))
    assert(!b.isEmpty(b.empty.copy(q = Plain(1))))
    assert(!b.isEmpty(b.empty.copy(e = PlainEnum.B)))
  }

  test("recursive types need an instance") {
    assert(compileErrors("""
      case class Rec(next: Rec2)
      case class Rec2(r: Rec)
      Bottom.derived[Rec2]
    """).contains("recursive type"))
  }
}
