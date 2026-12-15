package benchmarks.b2026patch

import org.openjdk.jmh.annotations.*
import rdts.base.{Bottom, Lattice, ReplicaId}
import rdts.datatypes.{GrowOnlyCounter, LastWriterWins, MultiVersionRegister, ReplicatedList, ReplicatedSet}
import rdts.syntax.deltalens.*
// only `modify`, the other path extensions (`each`, …) would clash with the delta lens ones
import com.softwaremill.quicklens.modify

import java.util.concurrent.TimeUnit

/** Cost of `patch` (applying a delta lens delta) on the structure of the delta lens and derivation benchmarks.
  *
  *  - `patch*`: patching a precomputed delta, compared against `merge` of the derived lattice.
  *  - `roundtrip*`: `deltaModify` followed by `patch`, compared against quicklens `modify` (same result).
  *  - `Mono*` / `Poly*`: monomorphic / generic classes. `patch` needs no instances for case classes, only `Bottom`
  *    for leaves, which are summoned at the call site (per call for generic leaves).
  *  - `Library`: a map with many entries, where only one is part of the delta.
  */
object PatchBench {

  given Bottom[String] = Bottom.provide("")

  // ----- monomorphic -----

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
  ) derives Bottom, Lattice

  case class MonoChapter(meta: MonoMeta, intro: MonoSection, body: MonoSection, outro: MonoSection)

  case class MonoBook(
      meta: MonoMeta,
      first: MonoChapter,
      second: MonoChapter,
      third: MonoChapter,
      contributors: ReplicatedSet[String],
  ) derives Bottom, Lattice

  case class MonoLibrary(sections: Map[String, MonoSection]) derives Bottom, Lattice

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
  ) derives Bottom
  // explicit, as `derives Lattice` would require an (unused) `Lattice[A]`
  object PolyBook { given [A]: Lattice[PolyBook[A]] = Lattice.derived }
}

@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Warmup(iterations = 3, time = 1000, timeUnit = TimeUnit.MILLISECONDS)
@Measurement(iterations = 3, time = 1000, timeUnit = TimeUnit.MILLISECONDS)
@Fork(3)
@Threads(1)
@State(Scope.Thread)
class PatchBench {
  import PatchBench.{*, given}

  given replicaId: ReplicaId = ReplicaId.predefined("patch-bench")

  var mono: MonoBook                 = scala.compiletime.uninitialized
  var monoDeepDelta: MonoBook        = scala.compiletime.uninitialized
  var monoShallowDelta: MonoBook     = scala.compiletime.uninitialized
  var monoEmpty: MonoBook            = scala.compiletime.uninitialized
  var poly: PolyBook[String]         = scala.compiletime.uninitialized
  var polyDeepDelta: PolyBook[String] = scala.compiletime.uninitialized
  var library: MonoLibrary           = scala.compiletime.uninitialized
  var libraryDelta: MonoLibrary      = scala.compiletime.uninitialized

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

    monoDeepDelta = mono.deltaModify(_.second.body.meta.views).using(_.inc())
    monoShallowDelta = mono.deltaModify(_.contributors).using(_.add("x"))
    monoEmpty = Bottom[MonoBook].empty
    polyDeepDelta = poly.deltaModify(_.second.body.meta.views).using(_.inc())

    library = MonoLibrary(Range(0, 100).map(i => s"s$i" -> monoSection(s"s$i")).toMap)
    libraryDelta = library.deltaModify(_.sections.at("s50").likes).using(_.inc())
  }

  // --- applying a delta: patch vs. merge ---

  @Benchmark def patchMonoDeep(): MonoBook          = mono.patch(monoDeepDelta)
  @Benchmark def mergeMonoDeep(): MonoBook          = mono.merge(monoDeepDelta)
  @Benchmark def patchMonoShallow(): MonoBook       = mono.patch(monoShallowDelta)
  @Benchmark def mergeMonoShallow(): MonoBook       = mono.merge(monoShallowDelta)
  @Benchmark def patchPolyDeep(): PolyBook[String]  = poly.patch(polyDeepDelta)
  @Benchmark def mergePolyDeep(): PolyBook[String]  = poly.merge(polyDeepDelta)
  @Benchmark def patchLibrary(): MonoLibrary        = library.patch(libraryDelta)
  @Benchmark def mergeLibrary(): MonoLibrary        = library.merge(libraryDelta)

  /** worst case: all leaves are compared to their bottom */
  @Benchmark def patchMonoEmpty(): MonoBook = mono.patch(monoEmpty)

  // --- deltaModify + patch vs. quicklens modify ---

  @Benchmark def roundtripMonoDeep(): MonoBook =
    mono.patch(mono.deltaModify(_.second.body.meta.views).using(_.inc()))
  @Benchmark def modifyMonoDeep(): MonoBook =
    mono.modify(_.second.body.meta.views).using(_.inc())
  @Benchmark def roundtripPolyDeep(): PolyBook[String] =
    poly.patch(poly.deltaModify(_.second.body.meta.views).using(_.inc()))
  @Benchmark def modifyPolyDeep(): PolyBook[String] =
    poly.modify(_.second.body.meta.views).using(_.inc())
  @Benchmark def roundtripLibrary(): MonoLibrary =
    library.patch(library.deltaModify(_.sections.at("s50").likes).using(_.inc()))
  @Benchmark def modifyLibrary(): MonoLibrary =
    library.modify(_.sections.at("s50").likes).using(_.inc())
}
