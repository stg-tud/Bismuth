package benchmarks.b2026derivation

import org.openjdk.jmh.annotations.*
import rdts.base.{Bottom, Lattice, ReplicaId}
import rdts.datatypes.{GrowOnlyCounter, LastWriterWins, MultiVersionRegister, ReplicatedList, ReplicatedSet}

import java.util.concurrent.TimeUnit
import scala.compiletime.summonAll
import scala.deriving.Mirror

/** Cost of derived `Bottom` and `Lattice` instances on a wide and deep case class structure.
  *
  *  - `Mono*`: monomorphic classes, `derives` yields cached instances (`lazy val`).
  *  - `Poly*`: generic classes, `derives` yields `given def`s, every summon re-derives the whole instance tree.
  *
  * Only the roots (`*Book`, and `MonoMeta` for the single level comparison) derive `Bottom` and `Lattice`, nested
  * types are derived inline by the macros (one shared value / method per type).
  *  - `cached*`: the poly instances bound once to a `val` at the use site.
  *  - `Hand*`: hand written instances for `Meta`, as a baseline for the derived ones.
  */
object DerivationBench {

  given Bottom[String] = Bottom.provide("")
  // required by the derived instances of the generic classes (type class bound on A), unused by the fields
  given Lattice[String] = Lattice.assertEquals

  // ----- monomorphic -----

  case class MonoMeta(
      title: LastWriterWins[String],
      description: LastWriterWins[String],
      tags: ReplicatedSet[String],
      views: GrowOnlyCounter,
      owner: MultiVersionRegister[String],
  ) derives Bottom, Lattice

  case class MonoSection(
      meta: MonoMeta,
      paragraphs: ReplicatedList[String],
      likes: GrowOnlyCounter,
      status: LastWriterWins[String],
  )

  case class MonoChapter(meta: MonoMeta, intro: MonoSection, body: MonoSection, outro: MonoSection)

  case class MonoBook(
      meta: MonoMeta,
      first: MonoChapter,
      second: MonoChapter,
      third: MonoChapter,
      contributors: ReplicatedSet[String],
  ) derives Bottom, Lattice

  // ----- polymorphic (same shape) -----

  case class PolyMeta[A](
      title: LastWriterWins[A],
      description: LastWriterWins[A],
      tags: ReplicatedSet[A],
      views: GrowOnlyCounter,
      owner: MultiVersionRegister[A],
  )

  case class PolySection[A](
      meta: PolyMeta[A],
      paragraphs: ReplicatedList[A],
      likes: GrowOnlyCounter,
      status: LastWriterWins[A],
  )

  case class PolyChapter[A](meta: PolyMeta[A], intro: PolySection[A], body: PolySection[A], outro: PolySection[A])

  case class PolyBook[A](
      meta: PolyMeta[A],
      first: PolyChapter[A],
      second: PolyChapter[A],
      third: PolyChapter[A],
      contributors: ReplicatedSet[A],
  ) derives Bottom, Lattice

  // ----- previous, Mirror based Bottom derivation (one level) -----

  object MirrorBottom {
    inline def derived[T](using pm: Mirror.ProductOf[T]): Bottom[T] =
        val bottoms = summonAll[Tuple.Map[pm.MirroredElemTypes, Bottom]]
        ProductBottom(pm, bottoms)

    class ProductBottom[T](pm: Mirror.ProductOf[T], bottoms: Tuple) extends Bottom[T] {
      override val empty: T =
        pm.fromProduct(
          Tuple.fromArray:
              bottoms.toArray.mapInPlace(_.asInstanceOf[Bottom[AnyRef]].empty)
        )
      extension (value: T)
          override def isEmpty: Boolean =
            value.asInstanceOf[Product].productIterator.zipWithIndex.forall: (v, i) =>
                bottoms.productElement(i).asInstanceOf[Bottom[Any]].isEmpty(v)
    }
  }

  case class MirrorMeta(
      title: LastWriterWins[String],
      description: LastWriterWins[String],
      tags: ReplicatedSet[String],
      views: GrowOnlyCounter,
      owner: MultiVersionRegister[String],
  )
  object MirrorMeta { given Bottom[MirrorMeta] = MirrorBottom.derived }

  case class PolyMirrorMeta[A](
      title: LastWriterWins[A],
      description: LastWriterWins[A],
      tags: ReplicatedSet[A],
      views: GrowOnlyCounter,
      owner: MultiVersionRegister[A],
  )
  object PolyMirrorMeta { given [A: Bottom]: Bottom[PolyMirrorMeta[A]] = MirrorBottom.derived }

  /** previous, Mirror based Lattice derivation */
  object MirrorLattice {
    inline def derived[T <: Product](using pm: Mirror.ProductOf[T]): Lattice[T] =
      ProductLattice[T](summonAll[Tuple.Map[pm.MirroredElemTypes, Lattice]], pm)

    class ProductLattice[T <: Product](lattices: Tuple, pm: Mirror.ProductOf[T]) extends Lattice[T] {
      private def lat(i: Int): Lattice[Any] = lattices.productElement(i).asInstanceOf[Lattice[Any]]
      override def merge(left: T, right: T): T =
        pm.fromProduct(new Product {
          def canEqual(that: Any): Boolean = false
          def productArity: Int            = lattices.productArity
          def productElement(i: Int): Any  = lat(i).merge(left.productElement(i), right.productElement(i))
        })
      override def subsumption(left: T, right: T): Boolean = Range(0, lattices.productArity).forall { i =>
        lat(i).subsumption(left.productElement(i), right.productElement(i))
      }
    }
  }
  object MirrorMetaLattice { given Lattice[MirrorMeta] = MirrorLattice.derived }

  // ----- hand written baseline (one level) -----

  case class HandMeta(
      title: LastWriterWins[String],
      description: LastWriterWins[String],
      tags: ReplicatedSet[String],
      views: GrowOnlyCounter,
      owner: MultiVersionRegister[String],
  )
  object HandMeta {
    private val lwwB = Bottom[LastWriterWins[String]]
    private val rsB  = Bottom[ReplicatedSet[String]]
    private val gcB  = Bottom[GrowOnlyCounter]
    private val mvrB = Bottom[MultiVersionRegister[String]]
    private val lwwL = summon[Lattice[LastWriterWins[String]]]
    private val rsL  = summon[Lattice[ReplicatedSet[String]]]
    private val gcL  = summon[Lattice[GrowOnlyCounter]]
    private val mvrL = summon[Lattice[MultiVersionRegister[String]]]

    given bottom: Bottom[HandMeta] with {
      override val empty: HandMeta = HandMeta(lwwB.empty, lwwB.empty, rsB.empty, gcB.empty, mvrB.empty)
      extension (v: HandMeta)
          override def isEmpty: Boolean =
            lwwB.isEmpty(v.title) && lwwB.isEmpty(v.description) && rsB.isEmpty(v.tags) && gcB.isEmpty(v.views) &&
            mvrB.isEmpty(v.owner)
    }
    given lattice: Lattice[HandMeta] with {
      override def merge(l: HandMeta, r: HandMeta): HandMeta = HandMeta(
        lwwL.merge(l.title, r.title),
        lwwL.merge(l.description, r.description),
        rsL.merge(l.tags, r.tags),
        gcL.merge(l.views, r.views),
        mvrL.merge(l.owner, r.owner)
      )
      override def subsumption(l: HandMeta, r: HandMeta): Boolean =
        lwwL.subsumption(l.title, r.title) && lwwL.subsumption(l.description, r.description) &&
        rsL.subsumption(l.tags, r.tags) && gcL.subsumption(l.views, r.views) && mvrL.subsumption(l.owner, r.owner)
    }
  }
}

@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Warmup(iterations = 3, time = 1000, timeUnit = TimeUnit.MILLISECONDS)
@Measurement(iterations = 3, time = 1000, timeUnit = TimeUnit.MILLISECONDS)
@Fork(3)
@Threads(1)
@State(Scope.Thread)
class DerivationBench {
  import DerivationBench.{*, given}

  given replicaId: ReplicaId = ReplicaId.predefined("derivation-bench")

  // instances cached at the use site
  val cachedPolyBottom: Bottom[PolyBook[String]]   = Bottom[PolyBook[String]]
  val cachedPolyLattice: Lattice[PolyBook[String]] = summon[Lattice[PolyBook[String]]]

  var mono: MonoBook              = scala.compiletime.uninitialized
  var monoDelta: MonoBook         = scala.compiletime.uninitialized
  var poly: PolyBook[String]      = scala.compiletime.uninitialized
  var polyDelta: PolyBook[String] = scala.compiletime.uninitialized
  var monoMetaV: MonoMeta         = scala.compiletime.uninitialized
  var monoMetaD: MonoMeta         = scala.compiletime.uninitialized
  var mirrorMetaD: MirrorMeta     = scala.compiletime.uninitialized
  var mirrorMetaV: MirrorMeta     = scala.compiletime.uninitialized
  var handMetaV: HandMeta         = scala.compiletime.uninitialized
  var handMetaD: HandMeta         = scala.compiletime.uninitialized

  @Setup
  def setup(): Unit = {
    def lww(s: String) = LastWriterWins.now(s)

    def monoMeta(n: String) = MonoMeta(
      lww(s"$n title"),
      lww(s"$n description"),
      ReplicatedSet.empty[String].add(n),
      GrowOnlyCounter.zero.inc(),
      MultiVersionRegister.empty[String].write(n)
    )
    def monoSection(n: String) =
      MonoSection(monoMeta(n), ReplicatedList.empty[String].appendAll(List("a", "b", "c")), GrowOnlyCounter.zero, lww(n))
    def monoChapter(n: String) =
      MonoChapter(monoMeta(n), monoSection(s"$n.intro"), monoSection(s"$n.body"), monoSection(s"$n.outro"))
    mono = MonoBook(monoMeta("book"), monoChapter("1"), monoChapter("2"), monoChapter("3"), ReplicatedSet.empty)

    def polyMeta(n: String) = PolyMeta[String](
      lww(s"$n title"),
      lww(s"$n description"),
      ReplicatedSet.empty[String].add(n),
      GrowOnlyCounter.zero.inc(),
      MultiVersionRegister.empty[String].write(n)
    )
    def polySection(n: String) =
      PolySection(polyMeta(n), ReplicatedList.empty[String].appendAll(List("a", "b", "c")), GrowOnlyCounter.zero, lww(n))
    def polyChapter(n: String) =
      PolyChapter(polyMeta(n), polySection(s"$n.intro"), polySection(s"$n.body"), polySection(s"$n.outro"))
    poly = PolyBook(polyMeta("book"), polyChapter("1"), polyChapter("2"), polyChapter("3"), ReplicatedSet.empty)

    // deltas: a small change deep in the structure, everything else bottom
    val mb = Bottom[MonoBook].empty
    monoDelta = mb.copy(second =
      mb.second.copy(body = mb.second.body.copy(meta = mb.second.body.meta.copy(views = GrowOnlyCounter.zero.inc())))
    )
    val pb = Bottom[PolyBook[String]].empty
    polyDelta = pb.copy(second =
      pb.second.copy(body = pb.second.body.copy(meta = pb.second.body.meta.copy(views = GrowOnlyCounter.zero.inc())))
    )

    monoMetaV = monoMeta("meta")
    monoMetaD = Bottom[MonoMeta].empty.copy(views = GrowOnlyCounter.zero.inc())
    handMetaV = HandMeta(monoMetaV.title, monoMetaV.description, monoMetaV.tags, monoMetaV.views, monoMetaV.owner)
    mirrorMetaV = MirrorMeta(monoMetaV.title, monoMetaV.description, monoMetaV.tags, monoMetaV.views, monoMetaV.owner)
    mirrorMetaD = Bottom[MirrorMeta].empty.copy(views = GrowOnlyCounter.zero.inc())
    handMetaD = Bottom[HandMeta].empty.copy(views = GrowOnlyCounter.zero.inc())
  }

  // --- obtaining instances ---

  @Benchmark def summonMonoBottom(): Bottom[MonoBook]           = Bottom[MonoBook]
  @Benchmark def summonPolyBottom(): Bottom[PolyBook[String]]   = Bottom[PolyBook[String]]
  @Benchmark def summonMonoLattice(): Lattice[MonoBook]         = summon[Lattice[MonoBook]]
  @Benchmark def summonPolyLattice(): Lattice[PolyBook[String]] = summon[Lattice[PolyBook[String]]]

  // --- Bottom ---

  @Benchmark def emptyMono(): MonoBook               = Bottom[MonoBook].empty
  @Benchmark def emptyPoly(): PolyBook[String]       = Bottom[PolyBook[String]].empty
  @Benchmark def emptyPolyCached(): PolyBook[String] = cachedPolyBottom.empty

  /** worst case: the value is empty, all fields are traversed */
  @Benchmark def isEmptyMonoOnEmpty(): Boolean = Bottom[MonoBook].isEmpty(Bottom[MonoBook].empty)
  @Benchmark def isEmptyMono(): Boolean        = Bottom[MonoBook].isEmpty(monoDelta)
  @Benchmark def isEmptyPoly(): Boolean        = Bottom[PolyBook[String]].isEmpty(polyDelta)
  @Benchmark def isEmptyPolyCached(): Boolean  = cachedPolyBottom.isEmpty(polyDelta)

  // --- Lattice ---

  @Benchmark def mergeMono(): MonoBook               = summon[Lattice[MonoBook]].merge(mono, monoDelta)
  @Benchmark def mergePoly(): PolyBook[String]       = summon[Lattice[PolyBook[String]]].merge(poly, polyDelta)
  @Benchmark def mergePolyCached(): PolyBook[String] = cachedPolyLattice.merge(poly, polyDelta)

  @Benchmark def subsumptionMono(): Boolean       = summon[Lattice[MonoBook]].subsumption(monoDelta, mono)
  @Benchmark def subsumptionPoly(): Boolean       = summon[Lattice[PolyBook[String]]].subsumption(polyDelta, poly)
  @Benchmark def subsumptionPolyCached(): Boolean = cachedPolyLattice.subsumption(polyDelta, poly)

  // --- derived vs. hand written (single level) ---

  @Benchmark def emptyMetaDerived(): MonoMeta = Bottom[MonoMeta].empty
  @Benchmark def emptyMetaMirror(): MirrorMeta          = Bottom[MirrorMeta].empty
  @Benchmark def isEmptyMetaMirror(): Boolean            = Bottom[MirrorMeta].isEmpty(mirrorMetaD)
  @Benchmark def summonPolyMetaMacro(): Bottom[PolyMeta[String]]        = Bottom.derived[PolyMeta[String]]
  @Benchmark def summonPolyMetaMirror(): Bottom[PolyMirrorMeta[String]] = Bottom[PolyMirrorMeta[String]]
  @Benchmark def emptyMetaHand(): HandMeta               = Bottom[HandMeta].empty
  @Benchmark def isEmptyMetaDerived(): Boolean           = Bottom[MonoMeta].isEmpty(monoMetaD)
  @Benchmark def isEmptyMetaHand(): Boolean              = Bottom[HandMeta].isEmpty(handMetaD)
  @Benchmark def mergeMetaDerived(): MonoMeta            = summon[Lattice[MonoMeta]].merge(monoMetaV, monoMetaD)
  @Benchmark def mergeMetaMirror(): MirrorMeta =
    MirrorMetaLattice.given_Lattice_MirrorMeta.merge(mirrorMetaV, mirrorMetaD)
  @Benchmark def subsumptionMetaMirror(): Boolean =
    MirrorMetaLattice.given_Lattice_MirrorMeta.subsumption(mirrorMetaD, mirrorMetaV)
  @Benchmark def mergeMetaHand(): HandMeta               = summon[Lattice[HandMeta]].merge(handMetaV, handMetaD)
  @Benchmark def subsumptionMetaDerived(): Boolean       = summon[Lattice[MonoMeta]].subsumption(monoMetaD, monoMetaV)
  @Benchmark def subsumptionMetaHand(): Boolean          = summon[Lattice[HandMeta]].subsumption(handMetaD, handMetaV)
}
