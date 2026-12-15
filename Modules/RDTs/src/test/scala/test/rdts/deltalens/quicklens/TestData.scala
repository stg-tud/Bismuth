package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import scala.collection.immutable.{HashMap, ListMap, SortedMap}

object TestData {

  /** Deep structural equality that compares arrays element-wise (Scala's `==`
    * uses reference equality for arrays). Unwraps arrays into sequences and
    * recurses, so nested arrays are compared correctly against nested `Seq`s.
    */
  def deepEquals(a: Any, b: Any): Boolean = (toSeqWrap(a), toSeqWrap(b)) match {
    case (Left(av), Left(bv))   => av == bv
    case (Right(as), Right(bs)) =>
      as.length == bs.length && as.indices.forall(i => deepEquals(as(i), bs(i)))
    case _ => false
  }

  private def toSeqWrap(x: Any): Either[Any, Seq[Any]] = x match {
    case a: Array[?] => Right(a.asInstanceOf[Array[AnyRef]].toIndexedSeq)
    case s: Seq[?]   => Right(s.toIndexedSeq)
    case other       => Left(other)
  }

  def duplicate(s: String): String = s + s

  case class A1(a2: A2) derives Bottom
  case class A2(a3: A3) derives Bottom
  case class A3(a4: A4) derives Bottom
  case class A4(a5: A5) derives Bottom
  case class A5(name: String) derives Bottom

  val a5: A5    = A5("data")
  val a5dup: A5 = A5("datadata")

  val a1: A1       = A1(A2(A3(A4(A5("data")))))
  val a1dup: A1    = A1(A2(A3(A4(A5("datadata")))))
  val a1dupdup: A1 = A1(A2(A3(A4(A5("datadatadatadata")))))
  val a1mod: A1    = A1(A2(A3(A4(A5("mod")))))

  case class APoly[T](poly: T, i: Int) derives Bottom
  val aPoly: APoly[String]    = APoly("data", 1)
  val aPolyDup: APoly[String] = APoly("datadata", 0) // `i` is not on the path, so it is bottom

  case class B1(b2: String, b3: Option[String]) derives Bottom

  val b1: B1       = B1("data", Some("data"))
  val b1dupdup: B1 = B1("datadata", Some("datadata"))

  case class X1(x2: X2) derives Bottom
  case class X2(x3: Option[X3]) derives Bottom
  case class X3(x4: X4) derives Bottom
  case class X4(x5: Option[X5]) derives Bottom
  case class X5(name: String) derives Bottom

  val x4: X4    = X4(Some(X5("data")))
  val x4dup: X4 = X4(Some(X5("datadata")))

  val x4none: X4 = X4(None)

  val x1: X1    = X1(X2(Some(X3(X4(Some(X5("data")))))))
  val x1dup: X1 = X1(X2(Some(X3(X4(Some(X5("datadata")))))))

  val x1none: X1 = X1(X2(None))

  case class Y1(y2: Y2) derives Bottom
  case class Y2(y3: List[Y3]) derives Bottom
  case class Y3(y4: Option[Y4]) derives Bottom
  case class Y4(name: String) derives Bottom

  val y1: Y1       = Y1(Y2(List(Y3(Some(Y4("d1"))), Y3(Some(Y4("d2"))), Y3(None))))
  val y1dup: Y1    = Y1(Y2(List(Y3(Some(Y4("d1d1"))), Y3(Some(Y4("d2d2"))), Y3(None))))
  val y1at1dup: Y1 = Y1(Y2(List(Y3(Some(Y4("d1"))), Y3(Some(Y4("d2d2"))), Y3(None))))

  case class Z1(name: Option[String]) derives Bottom
  val z1: Z1    = Z1(Some("data"))
  val z1dup: Z1 = Z1(Some("datadata"))

  val l1: List[A3] =
    List(A3(A4(A5("d1"))), A3(A4(A5("d2"))), A3(A4(A5("d3"))), A3(A4(A5("d4"))))
  val l1at2dup: List[A3]  = List(A3(A4(A5("d1"))), A3(A4(A5("d2"))), A3(A4(A5("d3d3"))), A3(A4(A5("d4"))))
  val ll1: List[List[A5]] = List(List(A5("d1"), A5("d2")), List(A5("d3"), A5("d4"), A5("d5")), List(A5("d6"), A5("d7")))
  val ll1at2at1dup: List[List[A5]] =
    List(List(A5("d1"), A5("d2")), List(A5("d3"), A5("d4"), A5("d5")), List(A5("d6"), A5("d7d7")))
  val ll1at2eachdup: List[List[A5]] =
    List(List(A5("d1"), A5("d2")), List(A5("d3"), A5("d4"), A5("d5")), List(A5("d6d6"), A5("d7d7")))
  val ll1eachat1dup: List[List[A5]] =
    List(List(A5("d1"), A5("d2d2")), List(A5("d3"), A5("d4d4"), A5("d5")), List(A5("d6"), A5("d7d7")))

  val s1: Seq[A3]       = l1
  val ss1: Seq[Seq[A5]] = ll1

  val is1                              = l1.toIndexedSeq
  val iss1: IndexedSeq[IndexedSeq[A5]] = ss1.map(_.toIndexedSeq).toIndexedSeq

  val ar1: Array[A3]          = s1.toArray
  val arar1: Array[Array[A5]] = ss1.map(_.toArray).toArray

  case class M2(m3: Map[String, A4]) derives Bottom

  val m1: Map[String, A4]    = Map("K1" -> A4(A5("d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3")))
  val m2: M2                 = M2(Map("K1" -> A4(A5("d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3"))))
  val m1dup: Map[String, A4] =
    Map("K1" -> A4(A5("d1d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3")))
  val m1missingdup: Map[String, A4] =
    Map("K1" -> A4(A5("d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3")), "K4" -> A4(A5("d4d4")))
  val m2missingdup: M2 =
    M2(Map("K1" -> A4(A5("d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3")), "K4" -> A4(A5("d4d4"))))
  val m1dupEach: Map[String, A4] =
    Map("K1" -> A4(A5("d1d1")), "K2" -> A4(A5("d2d2")), "K3" -> A4(A5("d3d3")))
  val m2dup: M2                  = M2(Map("K1" -> A4(A5("d1d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3"))))
  val ms1: SortedMap[String, A4] =
    collection.immutable.SortedMap("K1" -> A4(A5("d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3")))
  val mh1: HashMap[String, A4] =
    collection.immutable.HashMap("K1" -> A4(A5("d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3")))
  val ml1: ListMap[String, A4] =
    collection.immutable.ListMap("K1" -> A4(A5("d1")), "K2" -> A4(A5("d2")), "K3" -> A4(A5("d3")))

  case class Type(name: String) derives Bottom
  sealed abstract class Variance derives Bottom {
    val typ: Type
  }
  case class Covariance(typ: Type)     extends Variance derives Bottom
  case class Contravariance(typ: Type) extends Variance derives Bottom
  case class Invariance(typ: Type)     extends Variance derives Bottom

  val invInt: Variance  = Invariance(Type("Int"))
  val invLong: Variance = Invariance(Type("Long"))

  case class Street(name: String) derives Bottom
  case class Address(street: Option[Street]) derives Bottom
  case class Person(addresses: List[Address]) derives Bottom

  val person: Person = Person(List(
    Address(Some(Street("1 Functional Rd."))),
    Address(Some(Street("2 Imperative Dr.")))
  ))

  case class Foo(field: String) derives Bottom
}
