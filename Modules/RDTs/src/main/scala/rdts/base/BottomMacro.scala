package rdts.base

import scala.collection.mutable
import scala.deriving.Mirror
import scala.quoted.*

/** Compile time derivation of [[Bottom]] for case classes, singletons (case objects, enum cases), and sum types
  * (sealed traits, enums: the bottom of the first case, `isEmpty` checks the ordinal).
  *
  * Works like jsoniter-scala: a single expansion handles the whole type tree. Every type that has a `Bottom`
  * instance uses it (summoned once), every type without an instance is derived inline. For
  * `case class C[A](x: X, y: Y[A])`, where `X` has an instance and `Y` does not, it expands to roughly
  * ```scala
  * val b0 = summon[Bottom[X]]
  * val e1: Y[A] = new Y(…)
  * def ie1(v: Y[A]): Boolean = …
  * val e2: C[A] = new C(b0.empty, e1)
  * def ie2(v: C[A]): Boolean = b0.isEmpty(v.x) && ie1(v.y)
  * new BottomMacro.DerivedBottom[C[A]](e2, v => ie2(v))
  * ```
  * Each distinct type gets one value, shared by all fields of that type.
  *
  * Thus, only put `derives Bottom` on types whose bottom is used directly. A `derives Bottom` on a nested generic
  * class is a `given def` that re-derives its whole bottom on every summon, also when used as a field.
  * Recursive types need an explicit instance for the recursive occurrence.
  */
object BottomMacro {

  final class DerivedBottom[T](override val empty: T, isEmptyFun: T => Boolean) extends Bottom[T] {
    extension (value: T) override def isEmpty: Boolean = isEmptyFun(value)
  }

  def derive[T: Type](using Quotes): Expr[Bottom[T]] = {
    import quotes.reflect.*

    val owner = Symbol.spliceOwner

    /** How to refer to the bottom of one type inside the generated block. */
    final case class Entry(tpe: TypeRepr, empty: () => Term, isEmpty: Term => Term)

    val entries    = mutable.ArrayBuffer.empty[Entry]
    val defs       = mutable.ArrayBuffer.empty[Statement]
    val inProgress = mutable.ArrayBuffer.empty[TypeRepr]

    def fail(msg: String): Nothing = report.errorAndAbort(s"cannot derive Bottom[${Type.show[T]}]: $msg")

    def isSingleton(tpe: TypeRepr): Boolean =
      tpe.termSymbol.flags.is(Flags.Enum) || tpe.typeSymbol.flags.is(Flags.Module)

    def singletonRef(tpe: TypeRepr): Term =
      Ref(if tpe.termSymbol.flags.is(Flags.Enum) then tpe.termSymbol else tpe.typeSymbol.companionModule)

    /** A private constructor is accessible inside the class or its companion. */
    def insideClassOrCompanion(cls: Symbol): Boolean =
        val outer = Iterator.iterate(owner)(_.owner).takeWhile(!_.isNoSymbol).toList
        outer.contains(cls) || outer.contains(cls.companionModule.moduleClass)

    def isCaseClass(tpe: TypeRepr): Boolean = tpe.classSymbol.exists: cls =>
        cls.flags.is(Flags.Case) && !cls.flags.is(Flags.Module) && !cls.flags.is(Flags.Abstract)

    def bottomType(tpe: TypeRepr): TypeRepr = TypeRepr.of[Bottom].appliedTo(tpe)

    def register(entry: Entry): Entry =
        entries += entry
        entry

    def useInstance(tpe: TypeRepr, instance: Term): Entry =
        val sym = Symbol.newVal(owner, s"b${entries.size}", bottomType(tpe), Flags.EmptyFlags, Symbol.noSymbol)
        defs += ValDef(sym, Some(instance.changeOwner(sym)))
        register(Entry(tpe, () => Select.unique(Ref(sym), "empty"), v => Select.unique(Ref(sym), "isEmpty").appliedTo(v)))

    def sumMirror(tpe: TypeRepr): Option[(Term, TypeRepr)] = tpe.asType match
        case '[t] =>
          Expr.summon[Mirror.SumOf[t]] match
              case Some('{ $m: Mirror.SumOf[t] { type MirroredElemTypes = elems } }) =>
                TypeRepr.of[elems].dealias match
                    case AppliedType(_, List(head, _)) => Some((m.asTerm, head))
                    case _                             => None
              case _ => None

    def isDerivable(tpe: TypeRepr): Boolean = isSingleton(tpe) || isCaseClass(tpe) || sumMirror(tpe).isDefined

    def derive(tpe: TypeRepr): Entry =
      if isSingleton(tpe) then register(Entry(tpe, () => singletonRef(tpe), _ => Literal(BooleanConstant(true))))
      else if isCaseClass(tpe) then deriveProduct(tpe)
      else
          sumMirror(tpe) match
              case Some((mirror, head)) => deriveSum(tpe, mirror, head)
              case None                 => fail(s"${tpe.show} is not a case class, singleton, or sum type")

    /** Like jsoniter-scala: an existing instance is always used (manual or derived), types without an instance
      * are derived inline. The root is never searched, it is the instance being defined.
      */
    def bottomOf(tpe: TypeRepr): Entry =
      entries.find(_.tpe =:= tpe).getOrElse:
          Implicits.search(bottomType(tpe)) match
              case found: ImplicitSearchSuccess => useInstance(tpe, found.tree)
              case failure: ImplicitSearchFailure =>
                if inProgress.exists(_ =:= tpe) then
                    fail(s"recursive type ${tpe.show} needs a Bottom instance")
                else if isDerivable(tpe) then derive(tpe)
                else fail(s"no Bottom instance for ${tpe.show}: ${failure.explanation}")

    /** The bottom of a sum is the bottom of its first case (ordinal 0). */
    def deriveSum(tpe: TypeRepr, mirror: Term, head: TypeRepr): Entry = {
      inProgress += tpe
      val headBottom = bottomOf(head)
      inProgress -= tpe

      val n         = entries.size
      val mirrorSym = Symbol.newVal(owner, s"m$n", mirror.tpe.widen, Flags.EmptyFlags, Symbol.noSymbol)
      defs += ValDef(mirrorSym, Some(mirror.changeOwner(mirrorSym)))
      val isEmptySym =
        Symbol.newMethod(owner, s"ie$n", MethodType(List("v"))(_ => List(tpe), _ => TypeRepr.of[Boolean]))
      defs += DefDef(
        isEmptySym,
        {
          case List(List(v: Term)) =>
            val isHead    = Select.unique(Ref(mirrorSym), "ordinal").appliedTo(v).asExprOf[Int]
            val headEmpty = head.asType match
                case '[h] => headBottom.isEmpty('{ ${ v.asExpr }.asInstanceOf[h] }.asTerm).asExprOf[Boolean]
            Some('{ $isHead == 0 && $headEmpty }.asTerm.changeOwner(isEmptySym))
          case _ => None
        }
      )
      register(Entry(tpe, headBottom.empty, v => Ref(isEmptySym).appliedTo(v)))
    }

    def deriveProduct(tpe: TypeRepr): Entry = {
      val cls  = tpe.classSymbol.get
      val ctor = cls.primaryConstructor
      if (ctor.flags.is(Flags.Private) || ctor.flags.is(Flags.Protected)) && !insideClassOrCompanion(cls) then
          fail(s"the constructor of ${tpe.show} is not accessible here, derive the instance in its companion")
      if ctor.paramSymss.count(ps => ps.forall(!_.isTypeParam)) != 1 then
          fail(s"${tpe.show} has more than one parameter list")

      inProgress += tpe
      val fields      = cls.caseFields
      val fieldBottom = fields.map(f => bottomOf(tpe.memberType(f).widenByName))
      inProgress -= tpe

      val n        = entries.size
      val emptySym = Symbol.newVal(owner, s"e$n", tpe, Flags.EmptyFlags, Symbol.noSymbol)
      defs += ValDef(
        emptySym,
        Some(New(Inferred(tpe)).select(ctor).appliedToTypes(tpe.typeArgs).appliedToArgs(fieldBottom.map(_.empty())))
      )

      val isEmptySym =
        Symbol.newMethod(owner, s"ie$n", MethodType(List("v"))(_ => List(tpe), _ => TypeRepr.of[Boolean]))
      defs += DefDef(
        isEmptySym,
        {
          case List(List(v: Term)) =>
            val checks = fields.zip(fieldBottom).map((f, b) => b.isEmpty(Select(v, f)))
            Some(checks.reduceOption((l, r) => '{ ${ l.asExprOf[Boolean] } && ${ r.asExprOf[Boolean] } }.asTerm)
              .getOrElse(Literal(BooleanConstant(true))).changeOwner(isEmptySym))
          case _ => None
        }
      )
      register(Entry(tpe, () => Ref(emptySym), v => Ref(isEmptySym).appliedTo(v)))
    }

    val root = TypeRepr.of[T].dealias
    val rootEntry = derive(root)

    val result = '{
      new DerivedBottom[T](
        ${ rootEntry.empty().asExprOf[T] },
        (value: T) => ${ rootEntry.isEmpty('value.asTerm).asExprOf[Boolean] }
      )
    }
    Block(defs.toList, result.asTerm).asExprOf[Bottom[T]]
  }
}
