package test.rdts.deltalens.quicklens.scala3

import rdts.base.Bottom
import test.rdts.deltalens.quicklens.given
import rdts.syntax.deltalens.*

class ModifyAllOptimizedTest extends munit.FunSuite {
  import ModifyAllOptimizedTest.*

  override def beforeEach(context: BeforeEach): Unit = {
    Cons.copyCount = 0
    ConsOpt.copyCount = 0
    Opt.eachCount = 0
  }

  test("Have a correct number of copy calls with single focus") {
    val lst: Cons = Cons.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.head
      )
      .using(_ + 1)

    assertEquals(Cons.copyCount, 1)
  }

  test("optimize number of copy calls 1") {
    val lst: Cons = Cons.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.head,
        _.tail.each.head
      )
      .using(_ + 1)

    assertEquals(Cons.copyCount, 2)
  }

  test("optimize number of copy calls 2") {
    val lst: Cons = Cons.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.head,
        _.tail.each.head,
        _.tail.each.tail.each.head
      )
      .using(_ + 1)

    assertEquals(Cons.copyCount, 3)
  }

  test("optimize number of copy calls 3") {
    val lst: Cons = Cons.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.tail.each.tail.each.head,
        _.tail.each.tail.each.tail.each.head
      )
      .using(_ + 1)

    assertEquals(Cons.copyCount, 4)
  }

  test("optimize number of copy calls 4") {
    val lst: Cons = Cons.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.tail,
        _.tail.each.tail,
        _.tail,
        _.tail.each.tail
      )
      .using {
        case None                   => None
        case Some(Cons(head, tail)) => Some(Cons(head + 1, tail))
      }

    assertEquals(Cons.copyCount, 3)
  }

  test("optimize number of copy calls 5") {
    val lst: Cons = Cons.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.tail,
        _.tail.each.tail,
        _.tail.each.tail,
        _.tail
      )
      .using {
        case None                   => None
        case Some(Cons(head, tail)) => Some(Cons(head + 1, tail))
      }

    assertEquals(Cons.copyCount, 2)
  }

  test("optimize number of copy calls 6") {
    val lst: Cons = Cons.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.tail,
        _.tail.each.tail.each.tail,
        _.tail.each.tail,
        _.tail.each.tail.each.tail.each.tail,
        _.tail.each.tail,
        _.tail
      )
      .using {
        case None                   => None
        case Some(Cons(head, tail)) => Some(Cons(head + 1, tail))
      }

    assertEquals(Cons.copyCount, 5)
  }

  test("optimize number of each function delegates 1") {
    val lst: ConsOpt = ConsOpt.fromList(List(1, 2, 3)).get

    lst
      .deltaModifyAll(
        _.tail.each.head,
        _.tail.each.tail.each.head
      )
      .using(_ + 1)

    assertEquals(Opt.eachCount, 2)
  }

  test("optimize number of each function delegates 2") {
    val lst: ConsOpt = ConsOpt.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.tail.each.head,
        _.tail.each.tail.each.head
      )
      .using(_ + 1)

    assertEquals(Opt.eachCount, 2)
  }

  test("optimize number of each function delegates 3") {
    val lst: ConsOpt = ConsOpt.fromList(List(1, 2, 3, 4, 5, 6)).get

    lst
      .deltaModifyAll(
        _.tail.each.tail.each.head,
        _.tail.each.tail.each.tail.each.head
      )
      .using(_ + 1)

    assertEquals(Opt.eachCount, 3)
  }
}

object ModifyAllOptimizedTest {

  case class Cons(head: Int, tail: Option[Cons]) derives Bottom {
    def copy(head: Int = head, tail: Option[Cons] = tail): Cons = {
      Cons.copyCount = Cons.copyCount + 1
      Cons(head, tail)
    }
  }
  object Cons {
    var copyCount                               = 0
    def fromList(list: List[Int]): Option[Cons] = list match {
      case Nil          => None
      case head :: tail =>
        Some(Cons(head, fromList(tail)))
    }
  }

  sealed trait Opt[+A] {
    def get: A
  }
  object Opt {
    var eachCount = 0
    given optBottom[A]: Bottom[Opt[A]] = Bottom.provide(Nada)
  }
  case object Nada extends Opt[Nothing] {
    override def get: Nothing = ???
  }
  case class Just[+A](val a: A) extends Opt[A] derives Bottom {
    override def get: A                      = a
    override def equals(other: Any): Boolean = other match {
      case Just(a1) => a == a1
      case _        => false
    }
  }

  given QuicklensFunctor[Opt] with {
    def map[A](fa: Opt[A], f: A => A): Opt[A] =
        Opt.eachCount = Opt.eachCount + 1
        fa match {
          case Nada    => Nada
          case Just(a) => Just(f(a))
        }
  }

  case class ConsOpt(head: Int, tail: Opt[ConsOpt]) derives Bottom {
    def copy(head: Int = head, tail: Opt[ConsOpt] = tail): ConsOpt = {
      ConsOpt.copyCount = ConsOpt.copyCount + 1
      ConsOpt(head, tail)
    }
  }
  object ConsOpt {
    var copyCount                               = 0
    def fromList(list: List[Int]): Opt[ConsOpt] = list match {
      case Nil          => Nada
      case head :: tail =>
        Just(ConsOpt(head, fromList(tail)))
    }
  }
}
