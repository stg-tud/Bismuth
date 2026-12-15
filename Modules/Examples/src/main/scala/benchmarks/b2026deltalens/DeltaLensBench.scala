package benchmarks.b2026deltalens

import org.openjdk.jmh.annotations.*
import rdts.base.{Bottom, ReplicaId}
import rdts.datatypes.{GrowOnlyCounter, LastWriterWins, MultiVersionRegister, ReplicatedList, ReplicatedSet}
import rdts.syntax.deltalens.*
// only `modify`, the other path extensions (`each`, …) would clash with the delta lens ones
import com.softwaremill.quicklens.modify

import java.util.concurrent.TimeUnit

/** Compares `modify` of the original quicklens against `deltaModify` on a wide and deep case class structure, where
  * the untouched siblings along the path are filled from the root's `Bottom.empty`.
  *
  * Two variants of the same shape exist:
  *  - `Mono*`: monomorphic classes, `derives Bottom` yields a cached `given` whose `empty` is a `val`.
  *  - `Poly*`: classes with a type parameter, `derives Bottom` yields a `given def`, so each summon rebuilds the
  *    bottom value.
  *
  * Only the roots derive `Bottom`, the nested classes are derived inline (see `rdts.base.BottomMacro`).
  */
object DeltaLensBench {

  given Bottom[String] = Bottom.provide("")

  // ----- monomorphic structure -----

  case class MonoMeta(
      title: LastWriterWins[String],
      description: LastWriterWins[String],
      tags: ReplicatedSet[String],
      views: GrowOnlyCounter,
      owner: MultiVersionRegister[String],
  )

  case class MonoSection(
      meta: MonoMeta,
      paragraphs: ReplicatedList[String],
      likes: GrowOnlyCounter,
      status: LastWriterWins[String],
  )

  case class MonoChapter(
      meta: MonoMeta,
      intro: MonoSection,
      body: MonoSection,
      outro: MonoSection,
  )

  case class MonoBook(
      meta: MonoMeta,
      first: MonoChapter,
      second: MonoChapter,
      third: MonoChapter,
      contributors: ReplicatedSet[String],
  ) derives Bottom

  // ----- polymorphic structure (same shape) -----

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

  case class PolyChapter[A](
      meta: PolyMeta[A],
      intro: PolySection[A],
      body: PolySection[A],
      outro: PolySection[A],
  )

  case class PolyBook[A](
      meta: PolyMeta[A],
      first: PolyChapter[A],
      second: PolyChapter[A],
      third: PolyChapter[A],
      contributors: ReplicatedSet[A],
  ) derives Bottom
}

@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Warmup(iterations = 3, time = 1000, timeUnit = TimeUnit.MILLISECONDS)
@Measurement(iterations = 3, time = 1000, timeUnit = TimeUnit.MILLISECONDS)
@Fork(3)
@Threads(1)
@State(Scope.Thread)
class DeltaLensBench {
  import DeltaLensBench.{*, given}

  given replicaId: ReplicaId = ReplicaId.predefined("delta-lens-bench")

  var mono: MonoBook         = scala.compiletime.uninitialized
  var poly: PolyBook[String] = scala.compiletime.uninitialized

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
  }

  // --- shallow path (one product level) ---

  @Benchmark def monoShallowModify(): MonoBook = mono.modify(_.contributors).using(_.add("x"))
  @Benchmark def monoShallowDelta(): MonoBook  = mono.deltaModify(_.contributors).using(_.add("x"))
  @Benchmark def polyShallowModify(): PolyBook[String] = poly.modify(_.contributors).using(_.add("x"))
  @Benchmark def polyShallowDelta(): PolyBook[String]  = poly.deltaModify(_.contributors).using(_.add("x"))

  // --- deep path (four product levels, bottoms of nested levels are taken from the root's bottom) ---

  @Benchmark def monoDeepModify(): MonoBook =
    mono.modify(_.second.body.meta.views).using(_.inc())
  @Benchmark def monoDeepDelta(): MonoBook =
    mono.deltaModify(_.second.body.meta.views).using(_.inc())
  @Benchmark def polyDeepModify(): PolyBook[String] =
    poly.modify(_.second.body.meta.views).using(_.inc())
  @Benchmark def polyDeepDelta(): PolyBook[String] =
    poly.deltaModify(_.second.body.meta.views).using(_.inc())

  // --- pre-defined lenses: the bottom instances are summoned once when the lens is created ---

  val monoShallowLens: MonoBook => MonoBook = modifyLens[MonoBook](_.contributors).using(_.add("x"))
  val polyShallowLens: PolyBook[String] => PolyBook[String] =
    modifyLens[PolyBook[String]](_.contributors).using(_.add("x"))
  val monoDeepLens: MonoBook => MonoBook = modifyLens[MonoBook](_.second.body.meta.views).using(_.inc())
  val polyDeepLens: PolyBook[String] => PolyBook[String] =
    modifyLens[PolyBook[String]](_.second.body.meta.views).using(_.inc())

  @Benchmark def monoShallowDeltaLens(): MonoBook         = monoShallowLens(mono)
  @Benchmark def polyShallowDeltaLens(): PolyBook[String] = polyShallowLens(poly)
  @Benchmark def monoDeepDeltaLens(): MonoBook            = monoDeepLens(mono)
  @Benchmark def polyDeepDeltaLens(): PolyBook[String]    = polyDeepLens(poly)

  // --- baseline: cost of just obtaining the bottom ---

  @Benchmark def monoBottom(): MonoBook         = Bottom[MonoBook].empty
  @Benchmark def polyBottom(): PolyBook[String] = Bottom[PolyBook[String]].empty
}
