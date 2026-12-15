package rdts.base

import scala.collection.mutable
import scala.deriving.Mirror
import scala.quoted.*

/** Compile time derivation of [[Lattice]] for case classes, singletons (case objects, enum cases), and sum types
  * (sealed traits, enums).
  *
  * Works like [[BottomMacro]] (and jsoniter-scala): a single expansion handles the whole type tree. Every type that
  * has a `Lattice` instance uses it (summoned once), every type without an instance is derived inline as a pair of
  * methods. For `case class C[A](x: X, y: Y[A])`, where `X` has an instance and `Y` does not, it expands to roughly
  * ```scala
  * val l0 = summon[Lattice[X]]
  * def m1(l: Y[A], r: Y[A]): Y[A]    = new Y(…)
  * def s1(l: Y[A], r: Y[A]): Boolean = …
  * def m2(l: C[A], r: C[A]): C[A]    = new C(l0.merge(l.x, r.x), m1(l.y, r.y))
  * def s2(l: C[A], r: C[A]): Boolean = l0.subsumption(l.x, r.x) && s1(l.y, r.y)
  * new LatticeMacro.DerivedLattice[C[A]]("C", (l, r) => m2(l, r), (l, r) => s2(l, r))
  * ```
  *
  *  - Products merge and compare field wise.
  *  - Sums: values of the same case are merged by the lattice of that case, otherwise the value whose case has the
  *    larger ordinal wins (`enum E { case A, B, C }` gives `A < B < C`). The root may use a different [[Ordering]]
  *    of the ordinals, see [[Lattice.sumLattice]]; nested sums use the natural one.
  *  - Singletons: all values are equal, merge returns the left value.
  *
  * Recursive types are supported: a recursive occurrence calls the method of the enclosing type, an instance that
  * refers to the instance being defined (e.g., `Map[K, Self]` in `case class Self(…) derives Lattice`) is a lazy val.
  *
  * Only put `derives Lattice` on types whose lattice is used directly. A `derives Lattice` on a nested generic class
  * is a `given def` that re-derives its whole lattice on every summon, also when used as a field.
  */
object LatticeMacro {

  final class DerivedLattice[T](label: String, mergeFun: (T, T) => T, subsumptionFun: (T, T) => Boolean)
      extends Lattice[T] {
    override def merge(left: T, right: T): T                = mergeFun(left, right)
    override def subsumption(left: T, right: T): Boolean    = subsumptionFun(left, right)
    override def toString: String                           = s"DerivedLattice[$label]"
  }

  def derive[T: Type](using Quotes): Expr[Lattice[T]] = deriveImpl[T](None)

  def deriveWithOrdering[T: Type](ordering: Expr[Ordering[Int]])(using Quotes): Expr[Lattice[T]] =
    deriveImpl[T](Some(ordering))

  private def deriveImpl[T: Type](rootOrdering: Option[Expr[Ordering[Int]]])(using Quotes): Expr[Lattice[T]] = {
    import quotes.reflect.*

    val owner = Symbol.spliceOwner

    /** How to merge / compare values of one type inside the generated block. */
    final case class Entry(tpe: TypeRepr, merge: (Term, Term) => Term, subsumption: (Term, Term) => Term)

    val entries = mutable.ArrayBuffer.empty[Entry]
    // instances first, so that the methods may refer to all of them
    val vals    = mutable.ArrayBuffer.empty[Statement]
    val methods = mutable.ArrayBuffer.empty[Statement]

    def fail(msg: String): Nothing = report.errorAndAbort(s"cannot derive Lattice[${Type.show[T]}]: $msg")

    def isSingleton(tpe: TypeRepr): Boolean =
      tpe.termSymbol.flags.is(Flags.Enum) || tpe.typeSymbol.flags.is(Flags.Module)

    /** A private constructor is accessible inside the class or its companion. */
    def insideClassOrCompanion(cls: Symbol): Boolean =
        val outer = Iterator.iterate(owner)(_.owner).takeWhile(!_.isNoSymbol).toList
        outer.contains(cls) || outer.contains(cls.companionModule.moduleClass)

    def isCaseClass(tpe: TypeRepr): Boolean = tpe.classSymbol.exists: cls =>
        cls.flags.is(Flags.Case) && !cls.flags.is(Flags.Module) && !cls.flags.is(Flags.Abstract)

    def tupleElems(tpe: TypeRepr): List[TypeRepr] = tpe.dealias match
        case AppliedType(_, List(head, tail)) => head :: tupleElems(tail)
        case _                                => Nil

    def sumMirror(tpe: TypeRepr): Option[(Term, List[TypeRepr])] = tpe.asType match
        case '[t] =>
          Expr.summon[Mirror.SumOf[t]] match
              case Some('{ $m: Mirror.SumOf[t] { type MirroredElemTypes = elems } }) =>
                Some((m.asTerm, tupleElems(TypeRepr.of[elems])))
              case _ => None

    def latticeType(tpe: TypeRepr): TypeRepr = TypeRepr.of[Lattice].appliedTo(tpe)

    def and(checks: List[Term]): Term =
      checks.reduceOption((l, r) => '{ ${ l.asExprOf[Boolean] } && ${ r.asExprOf[Boolean] } }.asTerm)
        .getOrElse(Literal(BooleanConstant(true)))

    def register(entry: Entry): Entry =
        entries += entry
        entry

    /** The definitions enclosing the expansion, e.g., the `given` that is being defined. */
    val enclosing: Set[Symbol] = Iterator.iterate(owner)(_.owner).takeWhile(s => !s.isNoSymbol && !s.isPackageDef).toSet

    /** Instances referring to an enclosing definition (recursive types, e.g., `Map[K, Self]`) are initialized lazily,
      * as that definition is not yet available.
      */
    def refersToEnclosing(tree: Term): Boolean =
        val acc = new TreeAccumulator[Boolean] {
          def foldTree(found: Boolean, tree: Tree)(owner: Symbol): Boolean =
            found || (tree match
                case ref: Ref if enclosing.contains(ref.symbol) => true
                case _                                          => foldOverTree(false, tree)(owner))
        }
        acc.foldTree(false, tree)(owner)

    def useInstance(tpe: TypeRepr, instance: Term): Entry =
        val flags = if refersToEnclosing(instance) then Flags.Lazy else Flags.EmptyFlags
        val sym   = Symbol.newVal(owner, s"l${entries.size}", latticeType(tpe), flags, Symbol.noSymbol)
        vals += ValDef(sym, Some(instance.changeOwner(sym)))
        tpe.asType match
            case '[f] =>
              def lattice = Ref(sym).asExprOf[Lattice[f]]
              register(Entry(
                tpe,
                (l, r) => '{ $lattice.merge(${ l.asExprOf[f] }, ${ r.asExprOf[f] }) }.asTerm,
                (l, r) => '{ $lattice.subsumption(${ l.asExprOf[f] }, ${ r.asExprOf[f] }) }.asTerm
              ))

    /** Declares the merge and subsumption methods of `tpe` and registers them before their bodies are generated,
      * so that recursive occurrences refer to them.
      */
    def methodPair(tpe: TypeRepr)(
        mergeBody: (Term, Term) => Term,
        subsumptionBody: (Term, Term) => Term
    ): Entry =
        val n         = entries.size
        val mergeSym  = Symbol.newMethod(owner, s"m$n", MethodType(List("l", "r"))(_ => List(tpe, tpe), _ => tpe))
        val subSym    =
          Symbol.newMethod(owner, s"s$n", MethodType(List("l", "r"))(_ => List(tpe, tpe), _ => TypeRepr.of[Boolean]))
        val entry     = register(Entry(
          tpe,
          (l, r) => Ref(mergeSym).appliedTo(l, r),
          (l, r) => Ref(subSym).appliedTo(l, r)
        ))
        def body(sym: Symbol, f: (Term, Term) => Term)(params: List[List[Tree]]): Option[Term] = params match
            case List(List(l: Term, r: Term)) => Some(f(l, r).changeOwner(sym))
            case _                            => None
        methods += DefDef(mergeSym, body(mergeSym, mergeBody))
        methods += DefDef(subSym, body(subSym, subsumptionBody))
        entry

    /** Like jsoniter-scala: an existing instance is always used (manual or derived), types without an instance
      * are derived inline. The root is never searched, it is the instance being defined.
      * Singletons are handled directly (all values are equal), as the generic singleton instance would be.
      */
    def latticeOf(tpe: TypeRepr): Entry =
      entries.find(_.tpe =:= tpe).getOrElse:
          if isSingleton(tpe) then derive(tpe, None)
          else
              Implicits.search(latticeType(tpe)) match
                  case found: ImplicitSearchSuccess   => useInstance(tpe, found.tree)
                  case failure: ImplicitSearchFailure =>
                    if isCaseClass(tpe) || sumMirror(tpe).isDefined then derive(tpe, None)
                    else fail(s"no Lattice instance for ${tpe.show}: ${failure.explanation}")

    def derive(tpe: TypeRepr, ordering: Option[Expr[Ordering[Int]]]): Entry =
      if isSingleton(tpe) then register(Entry(tpe, (l, _) => l, (_, _) => Literal(BooleanConstant(true))))
      else if isCaseClass(tpe) then deriveProduct(tpe)
      else
          sumMirror(tpe) match
              case Some((mirror, cases)) => deriveSum(tpe, mirror, cases, ordering)
              case None                  => fail(s"${tpe.show} is not a case class, singleton, or sum type")

    def deriveProduct(tpe: TypeRepr): Entry = {
      val cls  = tpe.classSymbol.get
      val ctor = cls.primaryConstructor
      if (ctor.flags.is(Flags.Private) || ctor.flags.is(Flags.Protected)) && !insideClassOrCompanion(cls) then
          fail(s"the constructor of ${tpe.show} is not accessible here, derive the instance in its companion")
      if ctor.paramSymss.count(ps => ps.forall(!_.isTypeParam)) != 1 then
          fail(s"${tpe.show} has more than one parameter list")

      val fields = cls.caseFields
      // resolved when the method bodies are generated, after this type's methods are registered
      lazy val fieldLattices = fields.map(f => latticeOf(tpe.memberType(f).widenByName))

      methodPair(tpe)(
        (l, r) =>
          if fields.isEmpty then l
          else
              New(Inferred(tpe)).select(ctor).appliedToTypes(tpe.typeArgs).appliedToArgs(
                fields.zip(fieldLattices).map((f, lat) => lat.merge(Select(l, f), Select(r, f)))
              ),
        (l, r) => and(fields.zip(fieldLattices).map((f, lat) => lat.subsumption(Select(l, f), Select(r, f))))
      )
    }

    def deriveSum(
        tpe: TypeRepr,
        mirror: Term,
        cases: List[TypeRepr],
        ordering: Option[Expr[Ordering[Int]]]
    ): Entry = {
      val n         = entries.size
      val mirrorSym = Symbol.newVal(owner, s"sm$n", mirror.tpe.widen, Flags.EmptyFlags, Symbol.noSymbol)
      vals += ValDef(mirrorSym, Some(mirror.changeOwner(mirrorSym)))
      val orderingSym = ordering.map: o =>
          val sym = Symbol.newVal(owner, s"ord$n", TypeRepr.of[Ordering[Int]], Flags.EmptyFlags, Symbol.noSymbol)
          vals += ValDef(sym, Some(o.asTerm.changeOwner(sym)))
          sym

      lazy val caseLattices = cases.map(latticeOf)

      def ordinal(v: Term): Expr[Int] = Select.unique(Ref(mirrorSym), "ordinal").appliedTo(v).asExprOf[Int]

      /** `true` if the ordinal of the left value is smaller */
      def less(lo: Expr[Int], ro: Expr[Int]): Expr[Boolean] = orderingSym match
          case Some(sym) => '{ ${ Ref(sym).asExprOf[Ordering[Int]] }.compare($lo, $ro) < 0 }
          case None      => '{ $lo < $ro }

      /** Applies the operation of the case with ordinal `lo` (both values are known to be of that case). */
      def byCase(lo: Expr[Int], l: Term, r: Term, op: (Entry, Term, Term) => Term, default: Term): Term =
        Match(
          lo.asTerm,
          cases.zip(caseLattices).zipWithIndex.map {
            case ((caseTpe, lat), i) =>
              caseTpe.asType match
                  case '[c] =>
                    val lc = '{ ${ l.asExpr }.asInstanceOf[c] }.asTerm
                    val rc = '{ ${ r.asExpr }.asInstanceOf[c] }.asTerm
                    CaseDef(Literal(IntConstant(i)), None, op(lat, lc, rc))
          } :+ CaseDef(Wildcard(), None, default)
        )

      tpe.asType match
          case '[t] =>
            methodPair(tpe)(
              (l, r) =>
                val (le, re) = (l.asExprOf[t], r.asExprOf[t])
                '{
                  val lo = ${ ordinal(l) }
                  val ro = ${ ordinal(r) }
                  if lo == ro then ${ byCase('lo, l, r, (lat, lc, rc) => lat.merge(lc, rc), l).asExprOf[t] }
                  else if ${ less('lo, 'ro) } then $re
                  else $le
                }.asTerm,
              (l, r) =>
                '{
                  val lo = ${ ordinal(l) }
                  val ro = ${ ordinal(r) }
                  if lo == ro then
                      ${
                        byCase('lo, l, r, (lat, lc, rc) => lat.subsumption(lc, rc), Literal(BooleanConstant(true)))
                          .asExprOf[Boolean]
                      }
                  else ${ less('lo, 'ro) }
                }.asTerm
            )
    }

    val root      = TypeRepr.of[T].dealias
    val rootEntry = derive(root, rootOrdering)

    val result = '{
      new DerivedLattice[T](
        ${ Expr(root.typeSymbol.name) },
        (left: T, right: T) => ${ rootEntry.merge('left.asTerm, 'right.asTerm).asExprOf[T] },
        (left: T, right: T) => ${ rootEntry.subsumption('left.asTerm, 'right.asTerm).asExprOf[Boolean] }
      )
    }
    Block(vals.toList ++ methods.toList, result.asTerm).asExprOf[Lattice[T]]
  }
}
