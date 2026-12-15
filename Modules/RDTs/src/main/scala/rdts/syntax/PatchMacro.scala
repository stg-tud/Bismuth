package rdts.syntax

import rdts.base.Bottom

import scala.collection.mutable
import scala.deriving.Mirror
import scala.quoted.*

/** Implements [[deltalens.patch]]: walks the structure of the type at compile time, generating one method per type
  * (so recursive types work), and only needs [[Bottom]] instances for leaves, like `deltaModify`.
  *
  *   - case classes: field-wise
  *   - `Option`: `None` keeps the base, otherwise patches the content
  *   - `Map`: entries of the update are patched into the base, other entries are kept
  *   - `Seq`: positional, untouched positions are bottom (as produced by `at`/`eachWhere`), the longer side provides the rest
  *   - singletons: replaced (there is only one value, so no Bottom needed)
  *   - sums (sealed traits, enums): `Bottom.empty` keeps the base, otherwise the same case is patched with the rules
  *     above (enum cases/case objects are replaced, case classes field-wise), a different case replaces the base
  *   - everything else: replaced, unless the update is `Bottom.empty`
  */
object PatchMacro {

  /** A missing Bottom, caught by enclosing case classes to fall back to treating them as leaves. */
  private final class MissingBottom(val msg: String) extends Exception(msg, null, false, false)

  def patch[T: Type](base: Expr[T], update: Expr[T])(using Quotes): Expr[T] = {
    import quotes.reflect.*

    val owner   = Symbol.spliceOwner
    val entries = mutable.ArrayBuffer.empty[(TypeRepr, Symbol)]
    val vals    = mutable.ArrayBuffer.empty[Statement]
    val methods = mutable.ArrayBuffer.empty[Statement]

    val optionSym = TypeRepr.of[Option[Any]].typeSymbol
    val mapSym    = TypeRepr.of[Map[Any, Any]].typeSymbol
    val seqSym    = TypeRepr.of[Seq[Any]].typeSymbol

    def fail(msg: String): Nothing = report.errorAndAbort(s"cannot patch ${Type.show[T]}: $msg")

    def isSingleton(tpe: TypeRepr): Boolean =
      tpe.termSymbol.flags.is(Flags.Enum) || tpe.typeSymbol.flags.is(Flags.Module)

    def isCaseClass(tpe: TypeRepr): Boolean = tpe.classSymbol.exists: cls =>
        val ctor = cls.primaryConstructor
        cls.flags.is(Flags.Case) && !cls.flags.is(Flags.Module) && !cls.flags.is(Flags.Abstract) &&
        !ctor.flags.is(Flags.Private) && !ctor.flags.is(Flags.Protected) &&
        ctor.paramSymss.count(ps => ps.forall(!_.isTypeParam)) == 1

    def baseArgs(tpe: TypeRepr, sym: Symbol): Option[List[TypeRepr]] =
      if tpe.derivesFrom(sym) then Some(tpe.baseType(sym).typeArgs) else None

    /** Call of the generated patch method for `tpe`. */
    def call(tpe: TypeRepr)(b: Term, u: Term): Term = Ref(methodFor(tpe)).appliedTo(b, u)

    def methodFor(tpe: TypeRepr): Symbol =
      entries.find(_._1 =:= tpe).map(_._2).getOrElse:
          val sym = Symbol.newMethod(
            owner,
            s"patch${entries.size}",
            MethodType(List("base", "update"))(_ => List(tpe, tpe), _ => tpe)
          )
          entries += tpe -> sym
          methods += DefDef(
            sym,
            {
              case List(List(b: Term, u: Term)) => Some(body(tpe, b, u).changeOwner(sym))
              case _                            => None
            }
          )
          sym

    def body(tpe: TypeRepr, b: Term, u: Term): Term = tpe.asType match
        case '[t] =>
          if isSingleton(tpe) then u
          else if tpe.typeSymbol == optionSym then
              tpe.baseType(optionSym).typeArgs.head.asType match
                  case '[a] =>
                    val (bo, uo) = (b.asExprOf[Option[a]], u.asExprOf[Option[a]])
                    '{
                      if $uo.isEmpty then $bo
                      else if $bo.isEmpty then $uo
                      else Some(${ call(TypeRepr.of[a])('{ $bo.get }.asTerm, '{ $uo.get }.asTerm).asExprOf[a] })
                    }.asTerm
          else
              baseArgs(tpe, mapSym) match
                  case Some(List(kt, vt)) =>
                    (kt.asType, vt.asType).runtimeChecked match
                        case ('[k], '[v]) =>
                          val (bm, um) = (b.asExprOf[Map[k, v]], u.asExprOf[Map[k, v]])
                          '{
                            if $um.isEmpty then $bm.asInstanceOf[t]
                            else
                                $um.foldLeft($bm) { (current, entry) =>
                                  current.updatedWith(entry._1) {
                                    case Some(old) =>
                                      Some(${ call(TypeRepr.of[v])('old.asTerm, '{ entry._2 }.asTerm).asExprOf[v] })
                                    case None => Some(entry._2)
                                  }
                                }.asInstanceOf[t]
                          }.asTerm
                  case _ =>
                    baseArgs(tpe, seqSym) match
                        case Some(List(at)) =>
                          at.asType match
                              case '[a] =>
                                val (bs, us) = (b.asExprOf[Seq[a]], u.asExprOf[Seq[a]])
                                '{
                                  if $us.isEmpty then $bs.asInstanceOf[t]
                                  else
                                      val bi = $bs.iterator
                                      val ui = $us.iterator
                                      val patched = bi.zip(ui).map { (l, r) =>
                                        ${ call(TypeRepr.of[a])('l.asTerm, 'r.asTerm).asExprOf[a] }
                                      }
                                      (patched ++ bi ++ ui).to($bs.iterableFactory).asInstanceOf[t]
                                }.asTerm
                        case _ =>
                          sumMirror(tpe) match
                              case Some((mirror, cases)) => sum[t](tpe, mirror, cases, b, u)
                              case None => product[t](tpe, b, u)

    def tupleElems(tpe: TypeRepr): List[TypeRepr] = tpe.dealias match
        case AppliedType(_, List(head, tail)) => head :: tupleElems(tail)
        case _                                => Nil

    def sumMirror(tpe: TypeRepr): Option[(Term, List[TypeRepr])] = tpe.asType match
        case '[t] =>
          Expr.summon[Mirror.SumOf[t]] match
              case Some('{ $m: Mirror.SumOf[t] { type MirroredElemTypes = elems } }) =>
                Some((m.asTerm, tupleElems(TypeRepr.of[elems])))
              case _ => None

    def sum[t: Type](tpe: TypeRepr, mirror: Term, cases: List[TypeRepr], b: Term, u: Term): Term =
        val mirrorSym = Symbol.newVal(owner, s"mirror${vals.size}", mirror.tpe.widen, Flags.EmptyFlags, Symbol.noSymbol)
        vals += ValDef(mirrorSym, Some(mirror.changeOwner(mirrorSym)))
        def ordinal(v: Term): Expr[Int] = Select.unique(Ref(mirrorSym), "ordinal").appliedTo(v).asExprOf[Int]
        val bottom   = bottomOf[t](tpe)
        val (bt, ut) = (b.asExprOf[t], u.asExprOf[t])
        '{
          if $bottom.isEmpty($ut) then $bt
          else
              val bo = ${ ordinal(b) }
              if bo != ${ ordinal(u) } then $ut
              else
                  ${
                    Match(
                      'bo.asTerm,
                      cases.zipWithIndex.map { (caseTpe, i) =>
                        caseTpe.asType match
                            case '[c] =>
                              val patched = call(caseTpe)(
                                '{ $bt.asInstanceOf[c] }.asTerm,
                                '{ $ut.asInstanceOf[c] }.asTerm
                              )
                              CaseDef(Literal(IntConstant(i)), None, '{ ${ patched.asExprOf[c] }.asInstanceOf[t] }.asTerm)
                      } :+ CaseDef(Wildcard(), None, ut.asTerm)
                    ).asExprOf[t]
                  }
        }.asTerm

    /** Case classes are patched field-wise if all fields can be patched. Otherwise (e.g., RDTs like
      * `LastWriterWins`, whose internals have no Bottom) they are a leaf, generated code for the fields is discarded.
      */
    def product[t: Type](tpe: TypeRepr, b: Term, u: Term): Term =
      if !isCaseClass(tpe) then leaf[t](tpe, b, u)
      else
          val cls    = tpe.classSymbol.get
          val fields = cls.caseFields
          if fields.isEmpty then u
          else
              val (ne, nv, nm) = (entries.size, vals.size, methods.size)
              try
                  New(Inferred(tpe)).select(cls.primaryConstructor).appliedToTypes(tpe.typeArgs)
                    .appliedToArgs(fields.map { f =>
                      call(tpe.memberType(f).widenByName)(Select(b, f), Select(u, f))
                    })
              catch
                  case _: MissingBottom =>
                    entries.dropRightInPlace(entries.size - ne)
                    vals.dropRightInPlace(vals.size - nv)
                    methods.dropRightInPlace(methods.size - nm)
                    leaf[t](tpe, b, u)

    def bottomOf[t: Type](tpe: TypeRepr): Expr[Bottom[t]] =
      Implicits.search(TypeRepr.of[Bottom[t]]) match
          case found: ImplicitSearchSuccess =>
            val sym = Symbol.newVal(owner, s"bottom${vals.size}", TypeRepr.of[Bottom[t]], Flags.EmptyFlags, Symbol.noSymbol)
            vals += ValDef(sym, Some(found.tree.changeOwner(sym)))
            Ref(sym).asExprOf[Bottom[t]]
          case failure: ImplicitSearchFailure =>
            throw MissingBottom(s"no Bottom instance for ${tpe.show}: ${failure.explanation}")

    def leaf[t: Type](tpe: TypeRepr, b: Term, u: Term): Term =
        val bottom   = bottomOf[t](tpe)
        val (bt, ut) = (b.asExprOf[t], u.asExprOf[t])
        '{ if $bottom.isEmpty($ut) then $bt else $ut }.asTerm

    val root   = TypeRepr.of[T].dealias
    val result =
      try call(root)(base.asTerm, update.asTerm)
      catch case missing: MissingBottom => fail(missing.msg)
    Block(vals.toList ++ methods.toList, result).asExprOf[T]
  }
}
