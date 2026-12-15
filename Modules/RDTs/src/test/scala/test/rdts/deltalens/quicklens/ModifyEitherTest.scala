package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

case class Named(name: String) derives Bottom

case class Aged(age: Int) derives Bottom

case class Eithers(e: Either[Named, Aged]) derives Bottom

case class MoreEithers(e1: Either[Eithers, MoreEithers], e2: Either[Eithers, MoreEithers]) derives Bottom

class ModifyEitherTest extends munit.FunSuite {

  test("modify a single-nested left case class field") {
    assertEquals(
      deltaModify(
        Eithers(Left(Named("boo")))
      )(_.e.eachLeft.name).setTo("moo"),
      Eithers(Left(Named("moo")))
    )
  }

  test("modify a single-nested left case class field (pimped)") {
    assertEquals(
      Eithers(Left(Named("boo")))
        .deltaModify(_.e.eachLeft.name)
        .setTo("moo"),
      Eithers(Left(Named("moo")))
    )
  }

  test("modify a single-nested right case class field") {
    assertEquals(
      deltaModify(
        Eithers(Right(Aged(23)))
      )(_.e.eachRight.age).setTo(32),
      Eithers(Right(Aged(32)))
    )
  }

  test("modify a single-nested right case class field (pimped)") {
    assertEquals(
      Eithers(Right(Aged(23)))
        .deltaModify(_.e.eachRight.age)
        .setTo(32),
      Eithers(Right(Aged(32)))
    )
  }

  test("modify multiple deeply-nested either case class fields") {

    assertEquals(
      deltaModify(
        MoreEithers(
          e1 = Right(
            MoreEithers(
              e1 = Left(Eithers(Right(Aged(23)))),
              e2 = Left(Eithers(Left(Named("boo"))))
            )
          ),
          e2 = Left(Eithers(Left(Named("boo"))))
        )
      )(_.e1.eachRight.e2.eachLeft.e.eachLeft.name)
        .using(_.toUpperCase),
      // the fields not on the path are bottom, i.e., `Left` of the bottom of `Eithers`
      MoreEithers(
        e1 = Right(
          MoreEithers(
            e1 = Left(Eithers(Left(Named("")))),
            e2 = Left(Eithers(Left(Named("BOO"))))
          )
        ),
        e2 = Left(Eithers(Left(Named(""))))
      )
    )
  }

  test("not modify left case class field if it is right") {
    assertEquals(
      deltaModify(
        Eithers(Right(Aged(23)))
      )(_.e.eachLeft.name).setTo("moo"),
      Eithers(Right(Aged(23)))
    )
  }

  test("not modify right case class field if it is left") {
    assertEquals(
      deltaModify(
        Eithers(Left(Named("boo")))
      )(_.e.eachRight.age).setTo(33),
      Eithers(Left(Named("boo")))
    )
  }

  test("allow .eachLeft at then end") {
    assertEquals(
      deltaModify(Left("boo"): Either[String, Int])(_.eachLeft)
        .using(_.toUpperCase),
      Left("BOO")
    )
  }

  test("allow .eachRight at then end") {
    assertEquals(deltaModify(Right(23): Either[String, Int])(_.eachRight).using(_ + 3), Right(26))
  }
}
