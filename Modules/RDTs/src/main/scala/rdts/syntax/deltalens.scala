package rdts.syntax

import rdts.base.Bottom
import rdts.syntax.QuicklensMacros.*

import scala.annotation.compileTimeOnly
import scala.collection.SortedMap
import scala.reflect.ClassTag

object deltalens {

  // #114: obj shouldn't be inline since we want to reference the parameter by-name, rather then embedding the whole
  // expression whenever obj is used; this is especially important for chained .deltaModify invocations
  extension [S](obj: S)
      /** Create a delta for modifying the given (deeply nested) field accessible in a `case class` hierarchy via
        * `path` on the given `obj`.
        *
        * The result contains the modified field, all case class fields not on the path are replaced by their
        * `Bottom.empty`.
        *
        * You can use `.each` to traverse options, lists, etc.
        */
      inline def deltaModify[A](inline path: S => A): PathModify[S, A] =
        ${ toPathModifyFromFocus('obj, 'path) }

      /** Like [[deltaModify]], but for several paths at once. */
      inline def deltaModifyAll[A](inline path: S => A, inline paths: (S => A)*): PathModify[S, A] = ${
        modifyAllImpl('obj, 'path, 'paths)
      }

      /** `obj`, except where `update` is not `Bottom.empty`, see [[PatchMacro]] for the rules per type.
        *
        * `obj.patch(obj.deltaModify(path).using(f))` is `obj.modify(path).using(f)` (as quicklens would do it),
        * except that a value set to its bottom is indistinguishable from an untouched one and keeps its old value.
        */
      inline def patch(update: S): S = ${ PatchMacro.patch('obj, 'update) }

  case class PathModify[S, A](obj: S, f: (A => A) => S) {

    /** Transform the value of the field(s) using the given function.
      *
      * @return
      *   A delta containing the (deeply nested) field(s) modified.
      */
    def using(mod: A => A): S = f.apply(mod)

    /** An alias for [[using]]. Explicit calls to [[using]] are preferred over this alias, but quicklens provides this
      * option because code auto-formatters (like scalafmt) will generally not keep [[deltaModify]]/[[using]] pairs on the
      * same line, leading to code like
      * {{{
      * x
      *   .deltaModify(_.foo)
      *   .using(newFoo :: _)
      *   .deltaModify(_.bar)
      *   .using(_ + newBar)
      * }}}
      * When using [[apply]], scalafmt will allow
      * {{{
      * x
      *   .deltaModify(_.foo)(newFoo :: _)
      *   .deltaModify(_.bar)(_ + newBar)
      * }}}
      */
    def apply(mod: A => A): S = using(mod)

    /** Transform the value of the field(s) using the given function, if the condition is true.
      *
      * @return
      *   A delta containing the modified field(s) if `condition` is true, otherwise the empty delta (bottom).
      */
    def usingIf(condition: Boolean)(mod: A => A)(using Bottom[S]): S = if condition then using(mod) else Bottom.empty

    /** Set the value of the field(s) to a new value.
      *
      * @return
      *   A delta containing the (deeply nested) field(s) set to the new value.
      */
    def setTo(v: A): S = f.apply(Function.const(v))

    /** Set the value of the field(s) to a new value, if it is defined.
      *
      * @return
      *   A delta containing the field(s) set to the new value if it is defined, otherwise the empty delta (bottom).
      */
    def setToIfDefined(v: Option[A])(using Bottom[S]): S = v.fold(Bottom.empty)(setTo)

    /** Set the value of the field(s) to a new value, if the condition is true.
      *
      * @return
      *   A delta containing the field(s) set to the new value if `condition` is true, otherwise the empty delta
      *   (bottom).
      */
    def setToIf(condition: Boolean)(v: A)(using Bottom[S]): S = if condition then setTo(v) else Bottom.empty
  }

  def modifyLens[T]: LensHelper[T]         = LensHelper[T]()
  def modifyAllLens[T]: MultiLensHelper[T] = MultiLensHelper[T]()

  case class LensHelper[T] private[deltalens] () {

    /** Create a delta lens, where fields not on the path are replaced by `Bottom.empty`. */
    inline def apply[U](inline path: T => U): PathLazyModify[T, U] =
      ${ modifyLensApplyImpl('path) }
  }

  case class MultiLensHelper[T] private[deltalens] () {

    /** Create a delta multi lens, where fields not on any path are replaced by `Bottom.empty`. */
    inline def apply[U](inline path1: T => U, inline paths: (T => U)*): PathLazyModify[T, U] = ${
      modifyAllLensApplyImpl('path1, 'paths)
    }
  }

  /** `doModify` is curried, so that [[using]] returns the generated function itself, without another closure around
    * it (fewer calls to inline for the JIT).
    */
  case class PathLazyModify[T, U](doModify: (U => U) => T => T) { self =>

    /** see [[PathModify.using]] */
    def using(mod: U => U): T => T = doModify(mod)

    /** see [[PathModify.usingIf]] */
    def usingIf(condition: Boolean)(mod: U => U)(using Bottom[T]): T => T =
      if condition then doModify(mod)
      else _ => Bottom.empty

    /** see [[PathModify.setTo]] */
    def setTo(v: U): T => T = doModify(_ => v)

    /** see [[PathModify.setToIfDefined]] */
    def setToIfDefined(v: Option[U])(using Bottom[T]): T => T = v.fold((_: T) => Bottom.empty)(setTo)

    /** see [[PathModify.setToIf]] */
    def setToIf(condition: Boolean)(v: => U)(using Bottom[T]): T => T =
      if condition then setTo(v)
      else _ => Bottom.empty

    def andThenModify[V](f2: PathLazyModify[U, V]): PathLazyModify[T, V] =
      PathLazyModify[T, V](vv => self.doModify(f2.doModify(vv)))
  }

  /** Traversal of all elements (`each`) or the elements matching a condition (`eachWhere`).
    *
    * Sequences are treated as positional structures (see `Lattice.iterableLattice`): untouched positions are filled with
    * the bottom of the element type.
    */
  trait QuicklensFunctor[F[_]] {
    def map[A](fa: F[A], f: A => A): F[A]
    def each[A](fa: F[A], f: A => A): F[A] = map(fa, f)
    def eachWhere[A](fa: F[A], f: A => A, cond: A => Boolean)(using bottom: Bottom[A]): F[A] =
      map(fa, x => if cond(x) then f(x) else bottom.empty)
  }

  object QuicklensFunctor {
    given [S <: ([V] =>> Seq[V])]: QuicklensFunctor[S] with {
      def map[A](fa: S[A], f: A => A): S[A] = fa.map(f).asInstanceOf[S[A]]
    }

    given QuicklensFunctor[Option] with {
      def map[A](fa: Option[A], f: A => A): Option[A] = fa.map(f)
      override def eachWhere[A](fa: Option[A], f: A => A, cond: A => Boolean)(using Bottom[A]): Option[A] =
        fa.filter(cond).map(f)
    }

    given QuicklensFunctor[Array] with {
      def map[A](fa: Array[A], f: A => A): Array[A] =
          given aClassTag: ClassTag[A] = fa.elemTag.asInstanceOf[ClassTag[A]]
          fa.map(f)
    }

    given [K, M <: ([V] =>> Map[K, V])]: QuicklensFunctor[M] with {
      def map[A](fa: M[A], f: A => A): M[A] = {
        val mapped = fa.view.mapValues(f)
        (fa match {
          case sfa: SortedMap[?, ?] => sfa.sortedMapFactory.from(mapped)(using sfa.ordering)
          case _                    => mapped.to(fa.mapFactory)
        }).asInstanceOf[M[A]]
      }

      /** Only the matching entries are part of the delta. */
      override def eachWhere[A](fa: M[A], f: A => A, cond: A => Boolean)(using Bottom[A]): M[A] =
        map(fa.filter((_, v) => cond(v)).asInstanceOf[M[A]], f)
    }
  }

  /** Navigation to a single element. The delta only contains the navigated element: maps drop the other entries,
    * sequences fill the positions before the element with the bottom of the element type and drop the positions after.
    * `atOrElse` on sequences places the modified default at the given index, even beyond the current end.
    */
  trait QuicklensIndexedFunctor[F[_], -I] {
    def at[A](fa: F[A], f: A => A, idx: I)(using Bottom[A]): F[A]
    def atOrElse[A](fa: F[A], f: A => A, idx: I, default: => A)(using Bottom[A]): F[A]
    def index[A](fa: F[A], f: A => A, idx: I)(using Bottom[A]): F[A]
  }

  object QuicklensIndexedFunctor {
    given [S <: ([V] =>> Seq[V])]: QuicklensIndexedFunctor[S, Int] with {
      private def single[A](fa: S[A], idx: Int, value: A)(using bottom: Bottom[A]): S[A] =
          if idx < 0 then throw IndexOutOfBoundsException(idx)
          (fa.iterableFactory.fill(idx)(bottom.empty) :+ value).asInstanceOf[S[A]]
      def at[A](fa: S[A], f: A => A, idx: Int)(using Bottom[A]): S[A] =
        single(fa, idx, f(fa(idx)))
      def atOrElse[A](fa: S[A], f: A => A, idx: Int, default: => A)(using Bottom[A]): S[A] =
        single(fa, idx, f(if fa.isDefinedAt(idx) then fa(idx) else default))
      def index[A](fa: S[A], f: A => A, idx: Int)(using Bottom[A]): S[A] =
        if fa.isDefinedAt(idx) then single(fa, idx, f(fa(idx))) else fa.iterableFactory.empty.asInstanceOf[S[A]]
    }

    given QuicklensIndexedFunctor[Array, Int] with {
      private def single[A](fa: Array[A], idx: Int, value: A)(using bottom: Bottom[A]): Array[A] =
          if idx < 0 then throw IndexOutOfBoundsException(idx)
          given aClassTag: ClassTag[A] = fa.elemTag.asInstanceOf[ClassTag[A]]
          Array.fill(idx)(bottom.empty) :+ value
      def at[A](fa: Array[A], f: A => A, idx: Int)(using Bottom[A]): Array[A] =
        single(fa, idx, f(fa(idx)))
      def atOrElse[A](fa: Array[A], f: A => A, idx: Int, default: => A)(using Bottom[A]): Array[A] =
        single(fa, idx, f(if fa.isDefinedAt(idx) then fa(idx) else default))
      def index[A](fa: Array[A], f: A => A, idx: Int)(using Bottom[A]): Array[A] =
        if fa.isDefinedAt(idx) then single(fa, idx, f(fa(idx))) else fa.take(0)
    }

    /** Only the navigated entry is part of the delta, untouched entries are dropped. Starts from `fa.empty` to keep
      * the kind of map (sorted, list, …).
      */
    given [K, M <: ([V] =>> Map[K, V])]: QuicklensIndexedFunctor[M, K] with {
      private def single[A](fa: M[A], idx: K, value: A): M[A] = fa.empty.updated(idx, value).asInstanceOf[M[A]]
      def at[A](fa: M[A], f: A => A, idx: K)(using Bottom[A]): M[A] =
        single(fa, idx, f(fa(idx)))
      def atOrElse[A](fa: M[A], f: A => A, idx: K, default: => A)(using Bottom[A]): M[A] =
        single(fa, idx, f(fa.applyOrElse(idx, _ => default)))
      def index[A](fa: M[A], f: A => A, idx: K)(using Bottom[A]): M[A] =
        if fa.isDefinedAt(idx) then single(fa, idx, f(fa(idx))) else fa.empty.asInstanceOf[M[A]]
    }
  }

  trait QuicklensEitherFunctor[T[_, _], L, R]:
      def eachLeft[A](e: T[A, R], f: A => A): T[A, R]
      def eachRight[A](e: T[L, A], f: A => A): T[L, A]

  object QuicklensEitherFunctor:
      given [L, R]: QuicklensEitherFunctor[Either, L, R] with
          override def eachLeft[A](e: Either[A, R], f: A => A): Either[A, R]  = e.left.map(f)
          override def eachRight[A](e: Either[L, A], f: A => A): Either[L, A] = e.map(f)

  // Currently only used for [[Option]], but could be used for [[Right]]-biased [[Either]]s.
  trait QuicklensSingleAtFunctor[F[_]]:
      def at[A](fa: F[A], f: A => A): F[A]
      def atOrElse[A](fa: F[A], f: A => A, default: => A): F[A]
      def index[A](fa: F[A], f: A => A): F[A]

  object QuicklensSingleAtFunctor:
      given QuicklensSingleAtFunctor[Option] with
          override def at[A](fa: Option[A], f: A => A): Option[A]                      = Some(fa.map(f).get)
          override def atOrElse[A](fa: Option[A], f: A => A, default: => A): Option[A] = fa.orElse(Some(default)).map(f)
          override def index[A](fa: Option[A], f: A => A): Option[A]                   = fa.map(f)

  trait QuicklensWhen[A]:
      inline def when[B <: A](a: A, f: B => B): A

  object QuicklensWhen:
      given [A]: QuicklensWhen[A] with
          override inline def when[B <: A](a: A, f: B => B): A =
            a match
                case b: B => f(b)
                case _    => a

  extension [F[_]: QuicklensFunctor, A](fa: F[A])
      @compileTimeOnly(canOnlyBeUsedInsideModify("each"))
      def each: A = ???

      @compileTimeOnly(canOnlyBeUsedInsideModify("eachWhere"))
      def eachWhere(cond: A => Boolean): A = ???

  extension [F[_]: ([G[_]] =>> QuicklensIndexedFunctor[G, I]), I, A](fa: F[A])
      @compileTimeOnly(canOnlyBeUsedInsideModify("at"))
      def at(idx: I): A = ???

      @compileTimeOnly(canOnlyBeUsedInsideModify("atOrElse"))
      def atOrElse(idx: I, default: => A): A = ???

      @compileTimeOnly(canOnlyBeUsedInsideModify("index"))
      def index(idx: I): A = ???

  extension [T[_, _]: ([E[_, _]] =>> QuicklensEitherFunctor[E, L, R]), R, L](e: T[L, R])
      @compileTimeOnly(canOnlyBeUsedInsideModify("eachLeft"))
      def eachLeft: L = ???

  extension [T[_, _]: ([E[_, _]] =>> QuicklensEitherFunctor[E, L, R]), L, R](e: T[L, R])
      @compileTimeOnly(canOnlyBeUsedInsideModify("eachRight"))
      def eachRight: R = ???

  extension [F[_]: QuicklensSingleAtFunctor, T](t: F[T])
      @compileTimeOnly(canOnlyBeUsedInsideModify("at"))
      def at: T = ???

      @compileTimeOnly(canOnlyBeUsedInsideModify("atOrElse"))
      def atOrElse(default: => T): T = ???

      @compileTimeOnly(canOnlyBeUsedInsideModify("index"))
      def index: T = ???

  extension [A: QuicklensWhen](value: A)
      @compileTimeOnly(canOnlyBeUsedInsideModify("when"))
      def when[B <: A]: B = ???

  extension [T, U](f1: T => PathModify[T, U])
      def andThenModify[V](f2: U => PathModify[U, V]): T => PathModify[T, V] = (t: T) =>
        PathModify[T, V](t, vv => f1(t).f(u => f2(u).f(vv)))

  private def canOnlyBeUsedInsideModify(method: String) = s"$method can only be used as a path component inside deltaModify"
}
