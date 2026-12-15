package rdts.base

import rdts.time.Dots

import scala.collection.immutable.Queue
import scala.compiletime.summonAll
import scala.deriving.Mirror

/** Provides an [[empty]] value of type [[A]]
  *
  * By assumption [[empty]] is the identity of [[Lattice.merge]]
  *
  * That is:
  * ```scala
  * Lattice.merge(empty, x) == Lattice.normalize(x)
  * ```
  */
@FunctionalInterface
trait Bottom[A] {
  def empty: A

  /** Tests if the state is an identity of [[Lattice.merge]], i.e., forall `a` with `isEmpty(a)` we require that `a `merge` b == b`.
    * See [[Bottom]] for cases when an empty element can be generated.
    */
  extension (value: A) def isEmpty: Boolean = value == empty
}

object Bottom {
  case class provide[A](override val empty: A) extends Bottom[A]

  def empty[A](using bottom: Bottom[A]): A               = bottom.empty
  def isEmpty[A](v: A)(using bottom: Bottom[A]): Boolean = bottom.isEmpty(v)
  def apply[A](using bottom: Bottom[A]): Bottom[A]       = bottom

  private object mapBottomInstance extends Bottom[Map[Nothing, Nothing]] {
    override def empty: Map[Nothing, Nothing]                              = Map.empty
    extension (value: Map[Nothing, Nothing]) override def isEmpty: Boolean = value.isEmpty
  }
  given mapBottom[K, V]: Bottom[Map[K, V]] = mapBottomInstance.asInstanceOf

  given optionBottom[V]: Bottom[Option[V]] with {
    override def empty: Option[V]                              = None
    extension (value: Option[V]) override def isEmpty: Boolean = value.isEmpty
  }

  private object setBottomInstance extends Bottom[Set[Nothing]] {
    override val empty: Set[Nothing]                              = Set.empty
    extension (value: Set[Nothing]) override def isEmpty: Boolean = value.isEmpty

  }
  given setBottom[V]: Bottom[Set[V]] = setBottomInstance.asInstanceOf

  given queueBottom[V]: Bottom[Queue[V]] with {
    override def empty: Queue[V]                              = Queue.empty
    extension (value: Queue[V]) override def isEmpty: Boolean = value.isEmpty

  }

  given dots: Bottom[Dots] = Bottom.derived

  given pairBottom[A: Bottom, B: Bottom]: Bottom[(A, B)] = Bottom.derived

  /** Derives the bottom of a case class, singleton, or sum type at compile time, see [[BottomMacro]]. */
  inline def derived[T](using m: Mirror.Of[T]): Bottom[T] = ${ BottomMacro.derive[T] }

  // Assumes that structural equality of Bottom.empty is valid for all factors of product
  inline def deriveStructural[T](using pm: Mirror.ProductOf[T]): Bottom[T] =
      val bottoms = summonAll[Tuple.Map[pm.MirroredElemTypes, Bottom]]
      Bottom.provide(pm.fromProduct(
        Tuple.fromArray:
            bottoms.toArray.mapInPlace(_.asInstanceOf[Bottom[AnyRef]].empty)
      ))
}
